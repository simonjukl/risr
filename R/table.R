# The shape of the table with records and its building blocks.

empty_creators <- tibble::tibble(
  role = character(), family = character(),
  given = character(), literal = character()
)

empty_other <- tibble::tibble(field = character(), value = character())

# Columns with one text per record.
text_columns <- function() c("item_type", "source_type", field_names)

# Several values of these fields are joined, as Zotero has one field for them.
joined_fields <- c("issn", "isbn", "language")

# Columns that the user or functions such as mark_excluded() have added.
extra_columns <- function(refs) {
  setdiff(names(refs), c(
    text_columns(), "creators", "tags", "other", "source_file", "merged_from", "article",
    # It only repeats what `excluded` says.
    if ("excluded" %in% names(refs)) "is_excluded"
  ))
}

# Add missing columns and unify missing values, so that the other functions work
# also with tables that the user has changed or created.
complete_refs <- function(refs, call = rlang::caller_env()) {
  if (!is.data.frame(refs)) {
    abort("`refs` must be a table of records, for example from `read_refs()`.", call = call)
  }

  missing_text <- setdiff(text_columns(), names(refs))
  refs <- as_tibble(refs)
  refs[missing_text] <- NA_character_
  refs$creators <- refs[["creators"]] %||% list(empty_creators)
  refs$tags <- refs[["tags"]] %||% list(character())
  refs$other <- refs[["other"]] %||% list(empty_other)

  refs |>
    mutate(
      across(all_of(text_columns()), \(x) na_if(as.character(x), "")),
      creators = map(.data$creators, complete_creators),
      tags = map(.data$tags, \(x) unique(discard(as.character(x), \(tag) tag %in% c(NA, "")))),
      other = map(.data$other, \(x) x %||% empty_other)
    )
}

complete_creators <- function(creators) {
  if (is.null(creators)) {
    return(empty_creators)
  }
  creators[setdiff(names(empty_creators), names(creators))] <- NA_character_
  creators[names(empty_creators)]
}

# Turn a long table into a list with one table for every record.
split_records <- function(data, n, empty) {
  result <- rep(list(empty), n)
  if (nrow(data) > 0) {
    nested <- nest(data, .by = "record")
    result[nested$record] <- nested$data
  }
  result
}

# The opposite of split_records(). `empty` gives the columns when there are no
# records at all.
stack_records <- function(tables, empty = empty_creators) {
  if (length(tables) == 0) {
    return(tibble(record = integer(), empty))
  }
  list_rbind(unname(tables), names_to = "record")
}

primary_role <- function(item_type) {
  item_types$primary_role[match(item_type, item_types$item_type)] |>
    coalesce("author")
}

# Creators with the main role go first, then by role. The order within a role
# is kept, it is the order of authors in the article.
sort_creators <- function(creators) {
  arrange(
    creators, .data$record, .data$role != .data$primary, .data$role
  )
}
