#' Mark records that do not need screening
#'
#' Adds the column `excluded` with the reason. Nothing is removed, so the list of
#' excluded records stays available:
#'
#' ```r
#' refs <- mark_excluded(refs, languages = c("en", "cs"))
#' filter(refs, is.na(excluded))  # for screening
#' filter(refs, !is.na(excluded)) # excluded, with the reason
#' ```
#'
#' An article is excluded for its language only when no database lists it in one
#' of the accepted languages. All the records in `merged_from` are therefore
#' checked too, so use this after [merge_refs()]. Articles with an unknown
#' language stay.
#'
#' @param refs Table of records, see [read_refs()].
#' @param languages Codes of accepted languages, such as `c("en", "cs")`.
#' @param journals Regular expression for names of excluded journals. Case does
#'   not matter.
#' @param types Excluded types of records, such as `"book"`, as in `item_type`.
#'
#' @return `refs` with the column `excluded`: `"journal"`, `"language"`, `"type"`,
#'   or `NA` for the records that stay. Reasons that are already in the column are
#'   kept, so the function can be used repeatedly and you can add your own.
#' @export
#' @examples
#' refs <- tibble::tibble(
#'   title = c("Planning", "Planen", "Turm"),
#'   language = c("en", "de", NA),
#'   publication_title = c("Notes and Queries", "Turm", "Turm")
#' )
#' mark_excluded(refs, languages = c("en", "cs"), journals = "^notes (and|&) queries$")
mark_excluded <- function(refs, languages = NULL, journals = NULL, types = NULL) {
  complete <- complete_refs(refs)
  unknown_types <- setdiff(types, item_types$item_type)
  if (length(unknown_types) > 0) {
    abort(str_c("Unknown item types: ", str_flatten_comma(unknown_types), "."))
  }

  is_journal <- if (is.null(journals)) {
    FALSE
  } else {
    str_detect(complete$publication_title, regex(journals, ignore_case = TRUE)) %in% TRUE
  }
  is_language <- !is.null(languages) & !has_language(refs, clean_language(languages))

  reason <- case_when(
    is_journal ~ "journal",
    is_language ~ "language",
    complete$item_type %in% types ~ "type",
    .default = rep(NA_character_, nrow(refs))
  )
  refs$excluded <- coalesce(refs[["excluded"]], reason)
  refs
}

# Is a record in one of the languages, according to any database? TRUE also when
# no database knows the language.
has_language <- function(refs, accepted) {
  known <- numbered_originals(refs) |>
    select("record", "language") |>
    separate_longer_delim("language", "; ") |>
    mutate(language = clean_language(.data$language)) |>
    filter(!str_to_lower(.data$language) %in% c(NA, "", "und", "undefined", "mul", "multiple"))

  records <- seq_len(nrow(refs))
  !records %in% known$record | records %in% known$record[known$language %in% accepted]
}
