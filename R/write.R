#' Write records to a file
#'
#' Writes RIS or `.bib`, depending on the extension of the file. What the format
#' does not know is written in addition, so that [read_refs()] can restore it: in
#' RIS as lines `M2  - field: value`, which Zotero imports into the field Extra, in
#' `.bib` as custom fields that LaTeX ignores. A line break inside such a value is
#' written as ` ¶ ` in RIS. Notes from the databases go to Extra too.
#'
#' After writing, the text is read back and compared with `refs`. If something
#' could not be stored, a warning says what. The columns `source_file`,
#' `merged_from` and `article` are not written, and neither are columns that you
#' have added, such as `excluded`. Use `readr::write_rds()` to keep everything.
#'
#' @param refs Table of records, see [read_refs()].
#' @param file Path to the new file, with the extension `.ris` or `.bib`.
#' @param dialect Names of types and fields in `.bib`: `"biblatex"` or `"bibtex"`.
#' @param overwrite Allow to overwrite a file from which `refs` were read?
#'
#' @return `refs`, invisibly.
#' @export
#' @examples
#' refs <- tibble::tibble(item_type = "journalArticle", title = "Planning")
#' file <- tempfile(fileext = ".ris")
#' refs |> write_refs(file)
#' readLines(file)
write_refs <- function(refs, file, dialect = c("biblatex", "bibtex"), overwrite = FALSE) {
  dialect <- rlang::arg_match(dialect)
  extension <- str_to_lower(tools::file_ext(file))
  if (!extension %in% c("ris", "bib")) {
    abort("`file` must have the extension .ris or .bib.")
  }

  sources <- unlist(str_split(refs[["source_file"]] %||% character(), "; "))
  if (!overwrite && file.exists(file) && basename(file) %in% sources) {
    abort(c(
      str_c("`refs` were read from ", basename(file), ", it would be overwritten."),
      i = "Choose another name, or use `overwrite = TRUE`."
    ))
  }

  complete <- complete_refs(refs) |> complete_types()
  extra <- keep(extra_columns(refs), \(column) has_values(refs[[column]]))
  if (length(extra) > 0) {
    warn(c(
      str_c("These columns are not written to the file: ", str_flatten_comma(extra), "."),
      i = "Use `readr::write_rds()` to keep them, or turn them into tags."
    ))
  }
  lines <- switch(extension, ris = write_ris(complete), bib = write_bib(complete, dialect))
  text <- str_c(lines, "\n", collapse = "")

  # Binary mode keeps the same line endings on all systems.
  connection <- file(file, "wb")
  on.exit(close(connection))
  writeBin(charToRaw(enc2utf8(text)), connection)

  invisible(refs)
}

complete_types <- function(refs) {
  unknown <- setdiff(refs$item_type, c(item_types$item_type, NA))
  if (length(unknown) > 0) {
    abort(c(
      str_c("Unknown `item_type`: ", str_flatten_comma(unknown), "."),
      i = "Use the types of Zotero, such as \"journalArticle\"."
    ))
  }
  mutate(refs, item_type = coalesce(.data$item_type, "document"))
}

# Type for the file: the original one if it can be written, else the usual one.
choose_type <- function(refs, format) {
  map <- filter(type_map, .data$format == .env$format, .data$write)
  is_original <- str_c(refs$item_type, refs$source_type) %in% str_c(map$item_type, map$type)
  usual <- map$type[match(refs$item_type, map$item_type)]

  no_type <- unique(refs$item_type[is.na(usual)])
  if (length(no_type) > 0) {
    warn(str_c(
      "These types have no counterpart in the file and are written as a general one: ",
      str_flatten_comma(no_type), "."
    ))
  }
  general <- map$type[match("document", map$item_type)]
  if_else(is_original, refs$source_type, coalesce(usual, general))
}

# Text fields in a long table with the tag they have in the file. The tag is
# missing when the format has none, or when it would be read as another field.
# Both dialects of .bib are read together, so `read_formats` can have more formats.
find_tags <- function(refs, format, read_formats = format) {
  writable <- filter(field_map, .data$format == .env$format, .data$write)
  readable <- filter(field_map, .data$format %in% read_formats, .data$read) |>
    distinct(.data$item_type, .data$tag, .keep_all = TRUE)
  shared <- writable |>
    distinct(.data$tag, .data$field) |>
    filter(n() > 1, all(.data$field %in% shared_fields), .by = "tag")

  # The row for the type of the record has precedence over a general one.
  find_row <- function(map, item_type, name) {
    keys <- str_c(coalesce(map$item_type, "any"), map[[name]])
    \(x) coalesce(match(str_c(item_type, x), keys), match(str_c("any", x), keys))
  }

  values <- refs |>
    mutate(record = row_number()) |>
    select("record", "item_type", all_of(field_names)) |>
    pivot_longer(all_of(field_names), names_to = "field", values_drop_na = TRUE)

  row <- find_row(writable, values$item_type, "field")(values$field)
  tag <- writable$tag[row]
  read_as <- readable$field[find_row(readable, values$item_type, "tag")(tag)]
  is_safe <- values$field == read_as | tag %in% shared$tag

  mutate(
    values,
    tag = if_else(coalesce(is_safe, FALSE), .env$tag, NA),
    order = writable$priority[row]
  )
}

# Fields that can share one tag, as they are told apart by their values.
shared_fields <- c("issn", "isbn", "pmid", "pmcid", "extra")

# Those of the `values` that are not the same in the records read back.
find_unwritten <- function(values, written) {
  anti_join(
    values, long_values(written),
    join_by("record", "field", "value", "copy")
  )
}

warn_unwritten <- function(unwritten) {
  if (nrow(unwritten) == 0) {
    return(invisible())
  }
  examples <- utils::head(unwritten, 5)
  warn(c(
    str_c(nrow(unwritten), " values could not be written exactly:"),
    set_names(
      str_c("record ", examples$record, ", ", examples$field, ": ", str_trunc(examples$value, 60)),
      "*"
    )
  ))
}
