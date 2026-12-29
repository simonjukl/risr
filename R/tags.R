#' Work with tags
#'
#' Keywords from databases would flood the list of tags in Zotero, so they are
#' usually replaced by your own tags. Give your own tags a prefix with a colon,
#' such as `src:` for the database and `q:` for the search, so that they can be
#' told apart later.
#'
#' * `add_tags()` adds tags to all records.
#' * `remove_tags()` removes the tags that match a pattern, or all of them.
#' * `has_tag()` finds records with a tag, for use in [dplyr::filter()].
#' * `count_tags()` lists the tags with the number of records.
#'
#' @param refs Table of records, see [read_refs()].
#' @param tags For `add_tags()` a character vector of tags to add. For
#'   `has_tag()` the column `tags`.
#' @param pattern Regular expression, tags that match it are removed. All tags
#'   are removed when it is missing.
#' @param except Regular expression, tags that match it are always kept.
#' @param tag The tag to look for. With more tags, a record needs at least one.
#'
#' @return `add_tags()` and `remove_tags()` return `refs` with changed tags,
#'   `has_tag()` a logical vector and `count_tags()` a tibble with the columns
#'   `tag` and `n`.
#' @name tags
#' @examples
#' refs <- tibble::tibble(
#'   title = c("One", "Two"),
#'   tags = list(c("planning", "src:scopus"), "src:wos")
#' )
#'
#' refs |>
#'   remove_tags(except = "^src:") |>
#'   add_tags("q:A") |>
#'   count_tags()
#'
#' dplyr::filter(refs, has_tag(tags, "src:wos"))
NULL

#' @rdname tags
#' @export
add_tags <- function(refs, tags) {
  if (!is.character(tags)) {
    abort("`tags` must be a character vector.")
  }
  change_tags(refs, \(old) union(old, tags))
}

#' @rdname tags
#' @export
remove_tags <- function(refs, pattern = NULL, except = NULL) {
  change_tags(refs, \(old) {
    is_removed <- if (is.null(pattern)) rep(TRUE, length(old)) else str_detect(old, pattern)
    is_kept <- if (is.null(except)) FALSE else str_detect(old, except)
    old[!is_removed | is_kept]
  })
}

#' @rdname tags
#' @export
has_tag <- function(tags, tag) {
  map_lgl(tags, \(x) any(tag %in% x))
}

#' @rdname tags
#' @export
count_tags <- function(refs) {
  tibble(tag = as.character(unlist(map(refs[["tags"]], unique)))) |>
    count(.data$tag, sort = TRUE)
}

change_tags <- function(refs, change) {
  old <- refs[["tags"]] %||% rep(list(character()), nrow(refs))
  refs$tags <- map(old, \(x) change(as.character(x)))
  refs
}
