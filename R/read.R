#' Read citation files
#'
#' Reads RIS, PubMed (`.nbib`) and BibTeX or BibLaTeX (`.bib`) files into one
#' table. The format is recognised from the content, not from the file name.
#'
#' Every record is one row and the columns are the fields of Zotero in
#' snake_case. Nothing in the file is dropped: what has no column is kept in
#' `other`.
#'
#' @param files Paths to the files.
#'
#' @return A tibble with one row per record. Besides the fields of Zotero it has
#'   these columns:
#'   * `item_type`: type of the record in Zotero, such as `journalArticle`,
#'   * `source_type`: original type in the file,
#'   * `creators`: list of tables with `role`, `family`, `given` and `literal`
#'     (institutions),
#'   * `tags`: list of character vectors,
#'   * `other`: list of tables with `field` and `value`,
#'   * `source_file`: name of the file.
#' @export
#' @examples
#' file <- tempfile(fileext = ".ris")
#' writeLines(c(
#'   "TY  - JOUR",
#'   "AU  - Doe, Jane",
#'   "TI  - Planning in the Tower of London",
#'   "PY  - 2020",
#'   "ER  - "
#' ), file)
#' read_refs(file)
read_refs <- function(files) {
  missing_files <- discard(files, file.exists)
  if (length(missing_files) > 0) {
    abort(str_c("File not found: ", str_flatten_comma(missing_files)))
  }
  if (length(files) == 0) {
    abort("`files` must have at least one path.")
  }

  files |>
    map(\(file) {
      lines <- read_text(file)
      format <- detect_format(lines, file)
      mutate(parse_refs(lines, format, file), source_file = basename(file))
    }) |>
    list_rbind()
}

# Web of Science mixes two kinds of line endings (\r and \n) in one file.
# Without unifying them, some records would be lost.
read_text <- function(file) {
  bytes <- readBin(file, "raw", file.size(file))
  if (identical(bytes[1:3], as.raw(c(0xef, 0xbb, 0xbf)))) {
    bytes <- bytes[-(1:3)]
  }

  text <- if (stringi::stri_enc_isutf8(list(bytes))) {
    stringi::stri_encode(bytes, "UTF-8", "UTF-8")
  } else {
    warn(str_c(basename(file), " is not in UTF-8, reading it as Windows-1252."))
    stringi::stri_encode(bytes, "windows-1252", "UTF-8")
  }
  str_split_1(text, "\r\n?|\n")
}

# The first field decides, as the word PMID can be also in notes of a RIS file.
detect_format <- function(lines, file) {
  starts <- c(ris = "^TY  -", nbib = "^PMID-", bib = "^\\s*@\\s*\\w+\\s*[{(]")
  first_line <- map_int(starts, \(pattern) str_which(lines, pattern)[1])

  if (all(is.na(first_line))) {
    abort(str_c("No records found in ", file, ". Use a RIS, .nbib or .bib file."))
  }
  names(which.min(first_line))
}

parse_refs <- function(lines, format, file) {
  switch(
    format,
    ris = parse_ris(lines, file),
    nbib = parse_nbib(lines, file),
    bib = parse_bib(lines, file)
  )
}

# RIS and nbib have the same structure: a line starts with a tag, or continues
# the previous one. The result has one row per field of a record.
split_fields <- function(lines, pattern, start, separator, file) {
  parsed <- tibble(line = lines) |>
    mutate(
      is_new = str_detect(.data$line, pattern),
      position = cumsum(.data$is_new),
      tag = if_else(.data$is_new, str_trim(str_sub(.data$line, 1, 4)), NA),
      value = str_trim(if_else(.data$is_new, str_sub(.data$line, 7), .data$line)),
      record = cumsum(.data$is_new & .data$tag %in% start)
    )

  ignored <- filter(parsed, .data$record == 0, .data$line != "")
  if (nrow(ignored) > 0) {
    warn(str_c(
      "Ignored ", nrow(ignored), " lines before the first record in ", basename(file), "."
    ))
  }

  parsed <- filter(parsed, .data$record > 0)
  # Most fields have one line, so only the others go through the slower joining.
  is_long <- parsed$position %in% parsed$position[!parsed$is_new]
  long <- parsed[is_long, ] |>
    summarise(
      record = first(.data$record),
      tag = first(.data$tag),
      value = str_trim(str_flatten(.data$value, separator)),
      .by = "position"
    )

  bind_rows(parsed[!is_long, c("record", "position", "tag", "value")], long) |>
    arrange(.data$position)
}

# Item types -------------------------------------------------------------------

# Find the Zotero type for the types used in the format.
translate_types <- function(type, format) {
  map <- filter(type_map, .data$format %in% .env$format, .data$read)
  map$item_type[match(type, map$type)]
}

warn_unknown_types <- function(type, item_type, file) {
  unknown <- unique(replace_na(type[is.na(item_type)], "missing type"))
  if (length(unknown) > 0) {
    warn(str_c(
      "Unknown types in ", basename(file), " were read as \"document\": ",
      str_flatten_comma(unknown), "."
    ))
  }
  coalesce(item_type, "document")
}

# From fields to the table -----------------------------------------------------

# Every row of `fields` is one value with these columns:
#   record, position: where it was in the file,
#   tag: its name in the file,
#   field: column in the table, if it is already known. "other" means that the
#     value belongs to the column `other`, whatever the tag usually means,
#   is_own: TRUE for a value that write_refs() has added, because the standard
#     tag could not store it exactly. It replaces the value of that tag.
# `types` has one row per record, `creators` one row per person.
build_refs <- function(fields, types, creators, format) {
  n <- nrow(types)
  fields$is_own <- (fields[["is_own"]] %||% FALSE) %in% TRUE
  fields <- fields |>
    filter(!is.na(.data$value), .data$value != "") |>
    left_join(select(types, "record", "item_type"), join_by("record")) |>
    find_fields(format)

  own <- filter(fields, .data$is_own)
  is_replaced <- !fields$is_own &
    str_c(fields$record, fields$field) %in% str_c(own$record, own$field)
  fields <- fields[!is_replaced, ]

  tags <- fields |>
    filter(.data$field == "tags") |>
    distinct(.data$record, .data$value)
  tag_list <- rep(list(character()), n)
  tag_list[unique(tags$record)] <- split(tags$value, factor(tags$record, unique(tags$record)))

  known <- fields |>
    filter(.data$field %in% field_names) |>
    arrange(.data$record, .data$priority, .data$position) |>
    distinct(.data$record, .data$field, .data$value, .keep_all = TRUE) |>
    mutate(rank = row_number(), .by = c("record", "field"))

  joined <- known |>
    filter(.data$field %in% joined_fields) |>
    summarise(value = str_flatten(.data$value, "; "), .by = c("record", "field"))
  single <- filter(known, !.data$field %in% joined_fields)

  columns <- bind_rows(joined, filter(single, .data$rank == 1)) |>
    select("record", "field", "value") |>
    pivot_wider(names_from = "field", values_from = "value")

  # A second value of the same field, such as two titles, must not be lost.
  other <- bind_rows(
    filter(fields, .data$field == "other"),
    filter(single, .data$rank > 1)
  ) |>
    arrange(.data$record, .data$position) |>
    select("record", field = "tag", "value")

  refs <- types |>
    left_join(columns, join_by("record")) |>
    mutate(
      creators = creators |>
        mutate(primary = primary_role(types$item_type[.data$record])) |>
        sort_creators() |>
        select("record", all_of(names(empty_creators))) |>
        split_records(n, empty_creators),
      tags = tag_list,
      other = split_records(other, n, empty_other)
    )

  refs[setdiff(field_names, names(refs))] <- NA_character_
  select(refs, all_of(c(
    "item_type", "source_type", "creators", field_names, "tags", "other"
  )))
}

# Look the tags up in the conversion table. A row for the item type of the record
# has precedence over a general one. Unknown tags belong to `other`.
find_fields <- function(fields, format) {
  map <- field_map |>
    filter(.data$format %in% .env$format, .data$read) |>
    distinct(.data$item_type, .data$tag, .keep_all = TRUE) |>
    select("item_type", "tag", "field", "priority")

  fields |>
    left_join(
      filter(map, !is.na(.data$item_type)),
      join_by("item_type", "tag"), suffix = c("", "_type")
    ) |>
    left_join(
      filter(map, is.na(.data$item_type)) |> select(!"item_type"),
      join_by("tag"), suffix = c("", "_any")
    ) |>
    mutate(
      field = coalesce(.data$field, .data$field_type, .data$field_any, "other"),
      priority = coalesce(.data$priority, .data$priority_any, 0L)
    ) |>
    select(!c("field_type", "field_any", "priority_any"))
}

# Rows of `creators` for fields with names, in the order of the file.
find_creators <- function(fields, types, format) {
  map <- filter(creator_map, .data$format %in% .env$format, .data$read) |>
    distinct(.data$tag, .data$role)

  fields |>
    inner_join(map, join_by("tag")) |>
    filter(.data$value != "") |>
    mutate(role = if_else(
      .data$role == "primary",
      primary_role(types$item_type[.data$record]),
      .data$role
    ))
}
