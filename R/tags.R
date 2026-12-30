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
#' refs |> dplyr::filter(has_tag(tags, "src:wos"))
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

#' Rename tags or turn them into a column
#'
#' `rename_tags()` renames tags, for example to join their variants. Tags that
#' become the same are kept only once. `tags_to_column()` copies the tags with a
#' prefix, such as `src:`, to a column of the same name.
#'
#' @param refs Table of records, see [read_refs()].
#' @param ... New names with the old ones, such as
#'   `"tower of london" = c("Tower of London test", "TOL")`.
#' @param ignore_case Find the old names in any case? The new name then also
#'   replaces its own variants, such as `Tower of London`.
#' @param prefix Prefix of the tags with the colon.
#' @param column Name of the new column, by default the prefix without the colon.
#'
#' @return `refs` with renamed tags, or with a new text column. More tags of one
#'   record are separated by `"; "`, a record without them has `NA`.
#' @export
#' @examples
#' refs <- tibble::tibble(tags = list(c("TOL", "src:wos"), c("Tower of London", "src:scopus")))
#'
#' refs |>
#'   rename_tags("tower of london" = "TOL", ignore_case = TRUE) |>
#'   count_tags()
#'
#' refs |> tags_to_column("src:")
rename_tags <- function(refs, ..., ignore_case = FALSE) {
  renamed <- rlang::list2(...)
  if (length(renamed) == 0 || !rlang::is_named(renamed) || !all(map_lgl(renamed, is.character))) {
    abort("Use new names with the old ones, such as `\"new\" = c(\"old\", \"older\")`.")
  }
  if (ignore_case) {
    renamed <- map2(renamed, names(renamed), c)
  }
  unify <- if (ignore_case) str_to_lower else identity
  old <- unify(unlist(renamed, use.names = FALSE))
  new <- rep(names(renamed), lengths(renamed))
  if (n_distinct(old, new) > n_distinct(old)) {
    abort("One old tag cannot have two new names.")
  }

  change_tags(refs, \(tags) unique(coalesce(new[match(unify(tags), old)], tags)))
}

#' @rdname rename_tags
#' @export
tags_to_column <- function(refs, prefix, column = str_remove(prefix, ":$")) {
  if (column %in% names(refs)) {
    abort(str_c("`refs` already have the column `", column, "`. Choose another `column`."))
  }
  tags <- refs[["tags"]] %||% rep(list(character()), nrow(refs))
  refs[[column]] <- map_chr(tags, \(x) {
    found <- as.character(x)[str_starts(x, fixed(prefix))]
    if (length(found) == 0) NA else str_flatten(str_sub(found, str_length(prefix) + 1), "; ")
  })
  refs
}
