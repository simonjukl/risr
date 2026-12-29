#' Keep only new records
#'
#' When a search is repeated later, most of its results were already found the
#' last time. This keeps only the records of articles that are not in `known`.
#' Articles are compared by the same rules as in [match_refs()].
#'
#' If `known` was merged by [merge_refs()], its original records in `merged_from`
#' are compared too, so an article is recognised in any database.
#'
#' @param refs Table with the results of the new search, see [read_refs()].
#' @param known Table with the records found before, best saved by [saveRDS()].
#'   Files with merged records do not have the original ones, so a few articles
#'   may not be recognised.
#'
#' @return The rows of `refs` that are not in `known`.
#' @export
#' @examples
#' known <- tibble::tibble(title = "Planning", doi = "10.1000/1")
#' refs <- tibble::tibble(
#'   title = c("Planning", "Towers"), doi = c("10.1000/1", "10.1000/2")
#' )
#' new_refs(refs, known)
new_refs <- function(refs, known) {
  records <- complete_refs(refs) |> select(any_of(c(text_columns(), "creators", "tags", "other", "source_file")))
  old <- original_refs(known) |> complete_refs() |>
    select(any_of(c(text_columns(), "creators", "tags", "other", "source_file")))

  article <- match_articles(bind_rows(records, old))
  is_old <- seq_along(article) > nrow(refs)
  refs[!article[!is_old] %in% article[is_old], ]
}

# The records from before merging. Those that were not merged stay as they are.
original_refs <- function(refs) {
  merged <- refs[["merged_from"]] %||% rep(list(NULL), nrow(refs))
  is_merged <- !map_lgl(merged, is.null)
  bind_rows(refs[!is_merged, setdiff(names(refs), "merged_from")], merged[is_merged])
}
