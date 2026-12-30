#' Mark records that do not need screening
#'
#' `mark_excluded()` takes conditions as [dplyr::filter()] does, but they say what
#' to exclude. The name of a condition is the reason, you can choose any. Nothing is
#' removed, the table only gets two columns: `is_excluded` with `TRUE` or `FALSE`,
#' and `excluded` with the reason.
#'
#' ```r
#' refs <- refs |>
#'   mark_excluded(
#'     language = !has_language(c("en", "cs")),
#'     type = item_type %in% c("book", "thesis"),
#'     old = date < "2000",
#'     no_abstract = is.na(abstract_note)
#'   )
#' refs |> filter_out(is_excluded) # for screening
#' refs |> filter(is_excluded)     # excluded, with the reason
#' ```
#'
#' A condition can use any column of the table, also those that you have added.
#' All columns from [read_refs()] can be used even if `refs` does not have them. When
#' a condition is `NA`, because the value is missing, the record stays.
#'
#' `has_language()` finds records in any of the languages. The databases can differ,
#' so all the records in `merged_from` are checked too and one of them is enough. It
#' is `TRUE` also when no database knows the language, so that such records are not
#' excluded. It can be used in [dplyr::filter()] as well.
#'
#' @param refs Table of records, see [read_refs()]. Use the result of
#'   [merge_refs()], so that every article is there only once.
#' @param ... Named conditions, `TRUE` for the records to exclude. The first one that
#'   is `TRUE` gives the reason.
#' @param languages Codes or names of languages, such as `c("en", "cs")`.
#'
#' @return `mark_excluded()` returns `refs` with the columns `excluded`, the name of
#'   the condition or `NA` for the records that stay, and `is_excluded`. Reasons that
#'   are already in `excluded` are kept, so the function can be used repeatedly. You
#'   can also write your own reasons there, `mark_excluded(refs)` then updates
#'   `is_excluded`. Remove the column `excluded` first if you have changed the
#'   conditions.
#'   `has_language()` returns a logical vector.
#' @export
#' @examples
#' refs <- tibble::tibble(
#'   title = c("Planning", "Planen", "Turm"),
#'   language = c("en", "de", NA),
#'   date = c("1998-05", "2020", "2021"),
#'   publication_title = c("Towers", "Turm", "Notes and Queries")
#' )
#' refs |>
#'   mark_excluded(
#'     language = !has_language(c("en", "cs")),
#'     journal = grepl("^notes (and|&) queries$", publication_title, ignore.case = TRUE),
#'     old = date < "2000"
#'   )
#'
#' refs |> dplyr::filter(has_language("en"))
mark_excluded <- function(refs, ...) {
  conditions <- rlang::enquos(...)
  if (!all(rlang::have_name(conditions))) {
    abort(c(
      "Every condition must have a name, which is the reason.",
      i = "For example `old = date < \"2000\"`."
    ))
  }

  complete <- ungroup(complete_refs(refs))
  reasons <- map2(conditions, names(conditions), \(condition, name) {
    is_excluded <- mutate(complete, "{name}" := !!condition, .keep = "none")[[name]]
    if (!is.logical(is_excluded)) {
      abort(c(
        str_c("`", name, "` must be a condition that is TRUE or FALSE for every record."),
        i = "For example `type = item_type == \"book\"`."
      ))
    }
    if_else(is_excluded, name, NA, missing = NA)
  })

  before <- as.character(refs[["excluded"]] %||% rep(NA_character_, nrow(refs)))
  refs$excluded <- reduce(unname(reasons), coalesce, .init = before)
  refs$is_excluded <- !is.na(refs$excluded)
  refs
}

#' @rdname mark_excluded
#' @export
has_language <- function(languages) {
  # The table that the condition is about.
  refs <- pick(everything())
  known <- numbered_originals(refs) |>
    select("record", "language") |>
    separate_longer_delim("language", "; ") |>
    mutate(language = clean_language(.data$language)) |>
    filter(!str_to_lower(.data$language) %in% c(NA, "", "und", "undefined", "mul", "multiple"))

  records <- seq_len(nrow(refs))
  !records %in% known$record |
    records %in% known$record[known$language %in% clean_language(languages)]
}
