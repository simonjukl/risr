#' Compare records before and after a change
#'
#' Finds records and fields that were lost, added or changed. Use it to check
#' that an edit or a conversion did only what you wanted.
#'
#' Records are paired by their identifiers and titles, so their order does not
#' matter. Records that [merge_refs()] stored in `merged_from` do not count as
#' lost. Columns that you have added are compared too, unless they are lists. The
#' columns `source_file`, `merged_from` and `article` are not compared.
#'
#' @param before,after Tables of records, see [read_refs()].
#'
#' @return A tibble with one row per difference, empty when there is none:
#'   * `change`: `"lost"`, `"added"` or `"changed"`,
#'   * `record_before`, `record_after`: row numbers in the two tables,
#'   * `field`: name of the field, `"(record)"` for a whole record,
#'   * `before`, `after`: the values, or the title of a whole record.
#' @export
#' @examples
#' before <- tibble::tibble(title = "Planning", doi = "10.1000/1", volume = "3")
#' after <- tibble::tibble(title = "Planning", doi = "10.1000/1", volume = "4")
#' before |> compare_refs(after)
compare_refs <- function(before, after) {
  merged <- after[["merged_from"]]
  before <- complete_refs(before)
  after <- complete_refs(after)

  pairs <- pair_records(before, after)
  is_lost <- !seq_len(nrow(before)) %in% pairs$record_before &
    !record_key(before) %in% merged_keys(merged)

  bind_rows(
    compare_pairs(before, after, pairs),
    whole_records(before, which(is_lost), "lost"),
    whole_records(after, setdiff(seq_len(nrow(after)), pairs$record_after), "added")
  ) |>
    arrange(coalesce(.data$record_before, Inf), .data$record_after)
}

compare_pairs <- function(before, after, pairs) {
  old <- long_values(before, extra_columns(before)) |>
    inner_join(pairs, join_by("record" == "record_before"), keep = TRUE) |>
    rename(before = "value")
  new <- long_values(after, extra_columns(after)) |>
    inner_join(pairs, join_by("record" == "record_after"), keep = TRUE) |>
    rename(after = "value")

  by_value <- join_by("record_before", "record_after", "field", "copy", "before" == "after")
  lost <- anti_join(old, new, by_value) |> select(!c("record", "copy"))
  added <- anti_join(new, old, join_by(
    "record_before", "record_after", "field", "copy", "after" == "before"
  )) |>
    select(!c("record", "copy"))

  # A list can lose one value and gain another one, which is not a change of it.
  is_list <- \(field) str_detect(field, "^(tags|other: .*)$")
  bind_rows(
    full_join(
      filter(lost, !is_list(.data$field)), filter(added, !is_list(.data$field)),
      join_by("record_before", "record_after", "field")
    ),
    filter(lost, is_list(.data$field)),
    filter(added, is_list(.data$field))
  ) |>
    mutate(change = case_when(
      is.na(.data$after) ~ "lost",
      is.na(.data$before) ~ "added",
      .default = "changed"
    )) |>
    select("change", "record_before", "record_after", "field", "before", "after")
}

whole_records <- function(refs, rows, change) {
  title <- coalesce(refs$title[rows], "(no title)")
  is_lost <- change == "lost"
  tibble(
    change = rep(change, length(rows)),
    record_before = if (is_lost) rows else NA_integer_,
    record_after = if (is_lost) NA_integer_ else rows,
    field = "(record)",
    before = if (is_lost) title else NA_character_,
    after = if (is_lost) NA_character_ else title
  )
}

# One row per value. Creators are one value, because their order matters. `extra`
# are names of columns out of the data model.
long_values <- function(refs, extra = character()) {
  extra <- discard(extra, \(column) is.list(refs[[column]]))
  refs <- mutate(refs, record = row_number())

  text <- refs |>
    select("record", all_of(c(text_columns(), extra))) |>
    mutate(across(all_of(extra), as.character)) |>
    pivot_longer(!"record", names_to = "field", values_drop_na = TRUE)

  creators <- stack_records(refs$creators) |>
    mutate(primary = primary_role(refs$item_type[.data$record])) |>
    sort_creators() |>
    mutate(
      # Braces tell an institution with a comma from a person.
      literal = str_replace(.data$literal, "^(.*,.*)$", "{\\1}"),
      name = str_c(
        format_names(.data$family, .data$given, .data$literal), " (", .data$role, ")"
      )
    ) |>
    summarise(value = str_flatten(.data$name, "; "), .by = "record") |>
    mutate(field = "creators")

  tags <- tibble(
    record = rep(refs$record, lengths(refs$tags)),
    field = "tags",
    value = as.character(unlist(refs$tags))
  )
  other <- stack_records(refs$other, empty_other) |>
    mutate(field = str_c("other: ", .data$field))

  bind_rows(text, creators, tags, other) |>
    mutate(copy = number_copies(str_c(.data$record, .data$field, .data$value, sep = "|")))
}

# 1 for the first occurrence of a value, 2 for the second one and so on.
number_copies <- function(x) {
  copies <- rep(1L, length(x))
  # Repeated values are rare and grouping is slow, so only they are grouped.
  is_repeated <- x %in% x[duplicated(x)]
  copies[is_repeated] <- stats::ave(copies[is_repeated], x[is_repeated], FUN = seq_along)
  copies
}

# Pairing ----------------------------------------------------------------------

record_key <- function(refs) {
  parts <- refs[c("title", "date", "doi", "pmid", "archive_location", "source_type")]
  do.call(str_c, c(map(parts, \(x) coalesce(x, "")), sep = "|"))
}

merged_keys <- function(merged) {
  originals <- list_rbind(discard(as.list(merged), is.null))
  if (nrow(originals) == 0) character() else record_key(complete_refs(originals))
}

# From the most to the least reliable way to recognise the same record.
pair_keys <- function() {
  list(
    record_key,
    \(refs) refs$pmid,
    \(refs) str_c(refs$archive, refs$archive_location, sep = "|"),
    \(refs) str_c(refs$doi, clean_text(refs$title), sep = "|"),
    \(refs) str_c(clean_text(refs$title), refs$date, sep = "|"),
    \(refs) clean_text(refs$title),
    \(refs) refs$doi
  )
}

# Records with the same key are paired in the order of the table.
pair_records <- function(before, after) {
  no_pairs <- tibble(record_before = integer(), record_after = integer())
  reduce(pair_keys(), .init = no_pairs, \(pairs, key) {
    new_pairs <- inner_join(
      unpaired(before, key, pairs$record_before),
      unpaired(after, key, pairs$record_after),
      join_by("key", "copy"), suffix = c("_before", "_after")
    )
    bind_rows(pairs, select(new_pairs, "record_before", "record_after"))
  })
}

unpaired <- function(refs, key, paired) {
  tibble(record = seq_len(nrow(refs)), key = key(refs)) |>
    filter(!is.na(.data$key), !.data$record %in% paired) |>
    mutate(copy = row_number(), .by = "key")
}
