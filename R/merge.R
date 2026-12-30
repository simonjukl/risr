#' Merge records of the same article
#'
#' Makes one record from all records with the same number in `article`, which is
#' added by [match_refs()].
#'
#' The best record is the one with an abstract, then the one from the first
#' database in `sources`. Its missing fields are filled in from the others and
#' tags are joined, so that they show which databases found the article. When
#' the values differ, the best record is used. The original records are kept in
#' the column `merged_from`.
#'
#' Pages always come from one record, and so do the title and language.
#'
#' A published article always goes before its preprint, whatever the database. What
#' describes only the preprint, such as its DOI, date, publication or PMID, is not
#' used even when the published record does not have it. The abstract, creators and
#' other fields can still be filled in from the preprint. Preprints are recognised by
#' the type, the DOI or the name of the server, such as bioRxiv or PsyArXiv.
#'
#' The type `document` means that the database did not know a better one, so it is
#' used only when no other record has any. If some databases have a conference
#' paper and the others a journal article, the article is used. Different types
#' can be checked by [review_values()].
#'
#' @param refs Table of records with the column `article`.
#' @param decisions Decisions about uncertain duplicates from [uncertain_refs()],
#'   or a path to a `.csv` file with them.
#' @param sources Databases from the most to the least reliable, as in the tags
#'   `src:`. Academic Search Ultimate is last, because it often gives pages of
#'   the PDF (1-10) instead of the article number.
#'
#' @return `refs` with one row per article and without the column `article`. The
#'   column `merged_from` has a table of the original records, or `NULL` if there
#'   was only one.
#' @export
#' @examples
#' refs <- tibble::tibble(
#'   title = c("Planning in towers", "Planning in Towers."),
#'   doi = "10.1000/1",
#'   volume = c(NA, "3"),
#'   tags = list("src:scopus", "src:wos")
#' )
#' refs |>
#'   match_refs() |>
#'   merge_refs()
merge_refs <- function(refs, decisions = NULL,
                       sources = c("pubmed", "psycinfo", "scopus", "wos", "asu")) {
  check_article(refs)
  decisions <- read_if_path(decisions)

  complete <- complete_refs(refs)
  if (!is.null(decisions)) {
    check_decisions(decisions)
    complete$article <- apply_decisions(refs$article, complete, decisions)
  }
  complete$merged_from <- refs[["merged_from"]] %||% rep(list(NULL), nrow(refs))
  ranked <- complete |>
    mutate(
      source_order = coalesce(match(find_source(complete), sources), length(sources) + 1L),
      row = row_number(),
      is_preprint = is_preprint(complete)
    ) |>
    # Preprints of articles that have also a published record.
    mutate(is_replaced = .data$is_preprint & !all(.data$is_preprint), .by = "article") |>
    arrange(
      .data$article, .data$is_replaced, is.na(.data$abstract_note), .data$source_order, .data$row
    ) |>
    mutate(
      size = n(),
      # Rank of the record that gives both the title and its language.
      titled = coalesce(
        which(!is.na(.data$title) & !is.na(.data$language) & !.data$is_replaced)[1], 1L
      ),
      typed = best_type(.data$item_type, .data$is_replaced),
      .by = "article"
    )

  is_single <- ranked$size == 1
  merged <- merge_groups(ranked[!is_single, ])

  bind_rows(ranked[is_single, ], merged) |>
    arrange(match(.data$article, unique(complete$article))) |>
    select(!any_of(c("article", rank_columns))) |>
    # Columns that only make the table complete are not needed in the result.
    select(any_of(names(refs)), where(has_values), "merged_from")
}

# Columns that merge_refs() adds only for itself.
rank_columns <- c(
  "source_order", "row", "is_preprint", "is_replaced", "size", "titled", "typed"
)

# Other databases than PubMed often have preprints as journal articles. Cold Spring
# Harbor has the same prefix for its journals, but only preprints have numbers.
is_preprint <- function(refs) {
  doi <- str_c(
    "10\\.(1101|64898)/[0-9.]+(v\\d+)?$|10\\.48550/|10\\.21203/rs|10\\.2139/ssrn|",
    "10\\.(31234|31219|31235|35542)/|10\\.20944/preprints|10\\.26434/chemrxiv|10\\.36227/techrxiv"
  )
  server <- "\\b\\w*rxiv\\b|^research square|^ssrn\\b"
  refs$item_type %in% "preprint" |
    coalesce(str_detect(refs$doi, regex(doi, ignore_case = TRUE)), FALSE) |
    coalesce(str_detect(refs$publication_title, regex(server, ignore_case = TRUE)), FALSE)
}

# These say where and when one version was published, so they are not mixed.
version_fields <- c(
  "date", "publication_title", "journal_abbreviation", "volume", "issue", "pages",
  "num_pages", "number", "section", "edition", "series", "series_number", "series_title",
  "version_number", "status", "type", "publisher", "place", "doi", "url", "issn", "isbn",
  "pmid", "pmcid", "archive", "archive_location", "library_catalog", "access_date", "rights"
)

# Which of the records gives the type.
best_type <- function(types, is_replaced = FALSE) {
  known <- which(!types %in% c("document", NA))
  published <- which(!types %in% c("document", NA) & !is_replaced)
  if (length(published) > 0) {
    known <- published
  }
  if (setequal(types[known], c("journalArticle", "conferencePaper"))) {
    return(known[match("journalArticle", types[known])])
  }
  c(known, which(!is.na(types)), 1L)[1]
}

has_values <- function(column) {
  if (is.list(column)) any(map_int(column, NROW) > 0) else !all(is.na(column))
}

merge_groups <- function(ranked) {
  if (nrow(ranked) == 0) {
    return(ranked)
  }

  originals <- ranked |>
    select(!all_of(rank_columns))
  special <- c("item_type", "source_type", "title", "language", "source_file", "creators", "tags", "other", "merged_from")
  plain <- setdiff(names(originals), c("article", special))

  fill_text <- \(x, from) coalesce(x[from], first(x, na_rm = TRUE))
  merged <- ranked |>
    mutate(across(all_of(version_fields), \(x) replace(x, .data$is_replaced, NA))) |>
    summarise(
      # The type and its original name describe the same record.
      across(c("item_type", "source_type"), \(x) x[.data$typed[1]]),
      across(all_of(plain), \(x) if (is.list(x)) x[1] else first(x, na_rm = TRUE)),
      title = fill_text(.data$title, .data$titled[1]),
      language = fill_text(.data$language, .data$titled[1]),
      creators = first_filled(.data$creators),
      tags = list(unique(unlist(.data$tags)) %||% character()),
      other = list(distinct(list_rbind(.data$other))),
      across(any_of("source_file"), \(x) str_flatten(unique(discard(x, is.na)), "; ")),
      .by = "article"
    )

  groups <- split(originals, factor(originals$article, unique(originals$article)))
  merged$merged_from <- unname(map(groups, original_records))
  merged
}

# The first table that has any rows.
first_filled <- function(tables) {
  tables[coalesce(which(map_int(tables, nrow) > 0)[1], 1L)]
}

# Records that were merged before are replaced by their originals.
original_records <- function(group) {
  is_merged <- !map_lgl(group$merged_from, is.null)
  plain <- select(group[!is_merged, ], !c("article", "merged_from"))
  bind_rows(plain, list_rbind(group$merged_from[is_merged]))
}

# The opposite of merging. Records that were not merged stay as they are, `record`
# is the number of the merged record.
numbered_originals <- function(refs) {
  merged <- refs[["merged_from"]] %||% rep(list(NULL), nrow(refs))
  is_merged <- !map_lgl(merged, is.null)
  numbered <- mutate(refs, record = row_number())

  bind_rows(
    numbered[!is_merged, setdiff(names(numbered), "merged_from")],
    list_rbind(map2(merged[is_merged], which(is_merged), \(x, i) mutate(x, record = i)))
  ) |>
    complete_refs() |>
    arrange(.data$record)
}
