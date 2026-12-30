#' Count records for the PRISMA diagram
#'
#' Counts records in every step of the search: found in databases, removed as
#' duplicates, excluded before the screening and left for the screening.
#'
#' `prisma_counts()` returns one number per row. `table_prisma()` has a column for
#' every database and can also show what was excluded during the screening. An article
#' found by more databases is counted in each of them, but only once in `total`, so
#' the databases do not add up to it.
#'
#' @param refs Table from [merge_refs()], which knows the original records from
#'   `merged_from`. Use [mark_excluded()] on it to count the excluded ones too, and
#'   do not remove them.
#' @param screening Reasons from the column `excluded` that belong to the screening,
#'   in the order of its phases. The other reasons are shown before it. Use it when
#'   the screening is finished, because all articles that are left count as included.
#'
#' @return `prisma_counts()` returns a tibble with the columns `step` (`"identified"`, `"duplicates"`,
#'   `"excluded"` or `"to screen"`), `detail` (the database or the reason, `NA` for
#'   the total) and `n`. All reasons count as excluded before the screening.
#'
#'   `table_prisma()` returns a tibble with the column `step`, a column for every
#'   database and `total`. It can be passed to `knitr::kable()` and similar functions.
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
#'
#' # Tags from the screening say why an article was excluded.
#' refs |>
#'   match_refs() |>
#'   merge_refs() |>
#'   add_tags("ex:abstract") |>
#'   mark_excluded(
#'     language = !has_language("en"),
#'     abstract = has_tag(tags, "ex:abstract")
#'   ) |>
#'   table_prisma(screening = "abstract")
prisma_counts <- function(refs) {
  check_merged(refs)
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

#' @rdname prisma_counts
#' @export
table_prisma <- function(refs, screening = NULL) {
  check_merged(refs)
  if (!is.null(screening) && !is.character(screening)) {
    abort("`screening` must be names of reasons from the column `excluded`.")
  }
  excluded <- as.character(refs[["excluded"]] %||% rep(NA, nrow(refs)))
  records <- find_source(numbered_originals(refs))
  found <- article_sources(refs)
  # The database with the most articles goes first.
  sources <- union(count(found, .data$source, sort = TRUE)$source, records)

  count_step <- function(step, found, total) {
    n <- map_int(set_names(sources), \(source) sum(found == source))
    tibble(step = step, !!!n, total = total)
  }
  count_articles <- function(step, is_in) {
    count_step(step, found$source[is_in[found$record]], sum(is_in))
  }
  count_reasons <- function(reasons) {
    map(reasons, \(x) count_articles(str_c("Excluded: ", x), excluded %in% x))
  }

  bind_rows(
    count_step("Records identified", records, length(records)),
    count_articles("Articles after deduplication", rep(TRUE, nrow(refs))),
    count_reasons(setdiff(sort(unique(excluded)), screening)),
    count_articles("To screen", is.na(excluded) | excluded %in% screening),
    count_reasons(screening),
    if (!is.null(screening)) count_articles("Included", is.na(excluded))
  )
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
