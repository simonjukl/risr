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

#' Add tags from another copy of the records
#'
#' When you have screened the articles in Zotero and tagged them there, export them
#' to RIS and use `update_tags()` to add the new tags to your table. The table keeps
#' everything that the export does not have, such as the original records of merged
#' articles and the articles excluded before the screening.
#'
#' Only tags are added, nothing is removed or changed. The same records are recognised
#' by PMID, DOI, title and date. A record is skipped when more records would fit, such
#' as two editorials without DOI, so that it does not get a tag of another one.
#'
#' @param refs Table of records to which the tags are added.
#' @param from Table with the same records and new tags, see [read_refs()].
#'
#' @return `refs` with more tags. A warning tells how many records were not found in
#'   the other table. Articles that [mark_excluded()] has marked are not expected in
#'   `from`.
#' @export
#' @examples
#' refs <- tibble::tibble(title = c("One", "Two"), tags = list("src:wos", "src:scopus"))
#' screened <- tibble::tibble(title = c("Two", "One"), tags = list("ex:abstract", character()))
#'
#' refs |>
#'   update_tags(screened) |>
#'   count_tags()
update_tags <- function(refs, from) {
  records <- complete_refs(refs)
  from <- complete_refs(from)
  pairs <- pair_unique(records, from)

  is_expected <- is.na(refs[["excluded"]] %||% rep(NA, nrow(refs)))
  warn_unpaired(
    records$title[setdiff(which(is_expected), pairs$record_before)],
    "{n} of `refs` not found in `from`, no tags were added to:"
  )
  warn_unpaired(
    from$title[setdiff(seq_len(nrow(from)), pairs$record_after)],
    "{n} of `from` not found in `refs`, their tags were not used:"
  )

  tags <- records$tags
  tags[pairs$record_before] <- map2(
    tags[pairs$record_before], from$tags[pairs$record_after], union
  )
  refs$tags <- tags
  refs
}

# Pairs of records whose key is unique in both tables.
pair_unique <- function(before, after) {
  no_pairs <- tibble(record_before = integer(), record_after = integer())
  reduce(pair_keys(), .init = no_pairs, \(pairs, key) {
    new_pairs <- inner_join(
      unique_keys(before, key), unique_keys(after, key),
      join_by("key"), suffix = c("_before", "_after")
    ) |>
      filter(
        !.data$record_before %in% pairs$record_before,
        !.data$record_after %in% pairs$record_after
      )
    bind_rows(pairs, select(new_pairs, "record_before", "record_after"))
  })
}

unique_keys <- function(refs, key) {
  keys <- key(refs)
  is_unique <- !is.na(keys) & !keys %in% keys[duplicated(keys)]
  tibble(record = which(is_unique), key = keys[is_unique])
}

warn_unpaired <- function(titles, message) {
  if (length(titles) == 0) {
    return(invisible())
  }
  n <- str_c(length(titles), if (length(titles) == 1) " record" else " records")
  shown <- str_trunc(coalesce(utils::head(titles, 5), "(no title)"), 70)
  more <- length(titles) - length(shown)
  warn(c(
    str_replace(message, fixed("{n}"), n),
    set_names(c(shown, if (more > 0) str_c("and ", more, " more")), "*")
  ))
}
