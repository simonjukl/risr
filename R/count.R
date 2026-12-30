#' Count records for the PRISMA diagram
#'
#' Counts records in every step of the search: found in databases, removed as
#' duplicates, excluded before the screening and left for the screening.
#'
#' @param refs Table from [merge_refs()], which knows the original records from
#'   `merged_from`. Use [mark_excluded()] on it to count the excluded ones too, and
#'   do not remove them.
#'
#' @return A tibble with the columns `step` (`"identified"`, `"duplicates"`,
#'   `"excluded"` or `"to screen"`), `detail` (the database or the reason, `NA` for
#'   the total) and `n`.
#' @export
#' @examples
#' refs <- tibble::tibble(
#'   title = c("Planning", "Planning", "Planen"), doi = c("10.1000/1", "10.1000/1", NA),
#'   language = c("en", "en", "de"), tags = list("src:wos", "src:scopus", "src:wos")
#' )
#' refs |>
#'   match_refs() |>
#'   merge_refs() |>
#'   mark_excluded(language = !has_language("en")) |>
#'   prisma_counts()
prisma_counts <- function(refs) {
  if (is.null(refs[["merged_from"]])) {
    abort("`refs` must have the column `merged_from`. Run `merge_refs()` first.")
  }
  originals <- numbered_originals(refs)
  excluded <- refs[["excluded"]] %||% rep(NA_character_, nrow(refs))

  bind_rows(
    tibble(step = "identified", n = nrow(originals)),
    count(tibble(step = "identified", detail = find_source(originals)), .data$step, .data$detail),
    tibble(step = "duplicates", n = nrow(originals) - nrow(refs)),
    tibble(step = "excluded", n = sum(!is.na(excluded))),
    count(tibble(step = "excluded", detail = excluded[!is.na(excluded)]), .data$step, .data$detail),
    tibble(step = "to screen", n = sum(is.na(excluded)))
  ) |>
    select("step", "detail", "n")
}

#' Compare what the databases found
#'
#' `count_sources()` shows how many articles each database found and how many of
#' them no other database has. `count_overlap()` counts articles by the exact
#' combination of databases that found them.
#'
#' The databases are taken from the tags `src:`, or from the original records when
#' there are no such tags.
#'
#' @param refs Table from [merge_refs()] with one row per article. Duplicates must be
#'   merged first, because only a merged record knows all databases that found it.
#'
#' @return `count_sources()` returns a tibble with the columns `source`, `n` (all
#'   articles) and `only_here`. `count_overlap()` returns the columns `sources` and
#'   `n`.
#' @export
#' @examples
#' refs <- tibble::tibble(tags = list(c("src:wos", "src:scopus"), "src:wos", "src:wos"))
#' count_sources(refs)
#' count_overlap(refs)
count_sources <- function(refs) {
  article_sources(refs) |>
    mutate(is_only = n() == 1, .by = "record") |>
    summarise(n = n(), only_here = sum(.data$is_only), .by = "source") |>
    arrange(desc(.data$n), .data$source)
}

#' @rdname count_sources
#' @export
count_overlap <- function(refs) {
  article_sources(refs) |>
    arrange(.data$record, .data$source) |>
    summarise(sources = str_flatten(.data$source, "; "), .by = "record") |>
    count(.data$sources, sort = TRUE)
}

# One row for each database that found the article.
article_sources <- function(refs) {
  tags <- refs[["tags"]] %||% rep(list(character()), nrow(refs))
  tagged <- tibble(
    record = rep(seq_len(nrow(refs)), lengths(tags)), tag = as.character(unlist(tags))
  ) |>
    filter(str_starts(.data$tag, "src:")) |>
    mutate(source = str_remove(.data$tag, "^src:"))

  originals <- numbered_originals(refs)
  detected <- tibble(record = originals$record, source = find_source(originals)) |>
    filter(!.data$record %in% tagged$record)

  found <- bind_rows(tagged, detected) |>
    distinct(.data$record, .data$source)

  # Before merging every record has one database, so nothing seems to overlap.
  is_merged <- !is.null(refs[["merged_from"]]) || anyDuplicated(found$record) > 0
  if (!is_merged && n_distinct(found$source) > 1) {
    warn(c(
      "No record in `refs` comes from more than one database.",
      i = "Merge duplicates by `match_refs()` and `merge_refs()` first."
    ))
  }
  found
}
