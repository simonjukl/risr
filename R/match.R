# Only letters and digits, so that case, accents and punctuation do not matter.
clean_text <- function(x) {
  x |>
    str_remove_all("<[^>]+>") |>
    str_replace_all("&amp;|&", " and ") |>
    stringi::stri_trans_general("Any-Latin; Latin-ASCII") |>
    str_to_lower() |>
    str_remove_all("[^a-z0-9]") |>
    na_if("")
}

#' Find records of the same article
#'
#' Two records are the same article when they share one of these:
#'
#' * the PMID, or another ID of the same database (EID, accession number),
#' * the DOI (chapters also need the same title, a book can share one DOI),
#' * the title, year and first page,
#' * the title, year and first author, if a page number is missing or one database
#'   gives the pages of the PDF (1-10) and another one the article number,
#' * the first author, year, volume and first page (translated titles).
#'
#' When in doubt, the records are kept apart. Different titles or DOIs within one
#' database mean different texts. The database is taken from the tag `src:`, or
#' from the record itself when there is no such tag.
#'
#' The result can be checked before the records are merged by [merge_refs()].
#'
#' @param refs Table of records, see [read_refs()].
#'
#' @return `refs` with the column `article`. Records with the same number are the
#'   same article.
#' @export
#' @examples
#' refs <- tibble::tibble(
#'   title = c("Planning in towers", "Planning in Towers.", "Editorial"),
#'   doi = c("10.1000/1", "10.1000/1", NA)
#' )
#' match_refs(refs)
match_refs <- function(refs) {
  mutate(refs, article = match_articles(complete_refs(refs)))
}

match_articles <- function(refs) {
  find_articles(match_keys(describe_records(refs)), nrow(refs))
}

# Everything needed to compare a record with the others.
describe_records <- function(refs) {
  creators <- stack_records(refs$creators) |>
    mutate(primary = primary_role(refs$item_type[.data$record])) |>
    sort_creators() |>
    distinct(.data$record, .keep_all = TRUE)
  first_author <- coalesce(creators$family, creators$literal)[
    match(seq_len(nrow(refs)), creators$record)
  ]
  eid <- filter(stack_records(refs$other, empty_other), .data$field == "EID") |>
    distinct(.data$record, .keep_all = TRUE)

  refs |>
    mutate(
      record = row_number(),
      source = find_source(refs),
      source_id = coalesce(
        eid$value[match(.data$record, eid$record)], .data$archive_location, .data$pmid
      ),
      is_chapter = .data$item_type %in% c(
        "book", "bookSection", "dictionaryEntry", "encyclopediaArticle"
      ),
      doi = str_to_lower(str_extract(.data$doi, "10\\.\\S+")),
      title = clean_text(.data$title),
      author = clean_text(first_author),
      year = str_extract(.data$date, "\\d{4}"),
      volume = str_extract(.data$volume, "\\d+"),
      page = str_extract(str_to_lower(.data$pages), "[a-z]*\\d+"),
      page_kind = case_when(
        str_detect(.data$pages, "^1-\\d+$") ~ "from one",
        str_detect(.data$pages, "-") ~ "range",
        !is.na(.data$pages) ~ "single"
      )
    ) |>
    select(
      "record", "source", "source_id", "pmid", "is_chapter", "doi", "title", "author",
      "year", "volume", "page", "page_kind"
    )
}

# Which database the record comes from: "scopus", "wos", ...
find_source <- function(refs) {
  source_tags <- map(refs$tags, \(x) str_remove(str_subset(x, "^src:"), "^src:"))
  first_tag <- map_chr(source_tags, 1, .default = NA)
  # A merged record has tags of all its databases, so they do not say which one
  # the data come from.
  tag <- if_else(lengths(source_tags) == 1, first_tag, NA)
  archive <- str_to_lower(refs$archive)
  is_wos <- str_starts(refs$archive_location, "WOS:")

  detected <- case_when(
    str_detect(archive, "academic search") ~ "asu",
    str_detect(archive, "psycinfo") ~ "psycinfo",
    !is.na(archive) ~ archive,
    is_wos ~ "wos",
    !is.na(refs$pmid) ~ "pubmed"
  )
  coalesce(tag, detected, first_tag, refs[["source_file"]], "unknown")
}

# Records with the same key are the same article. A key is not created when any
# of its parts is missing, because str_c() with NA gives NA.
match_keys <- function(records) {
  records |>
    mutate(
      id = str_c(.data$source, .data$source_id, sep = "|"),
      doi_only = if_else(.data$is_chapter, NA, .data$doi),
      doi_title = str_c(.data$doi, .data$title, sep = "|"),
      title_page = str_c(.data$title, .data$year, .data$page, sep = "|"),
      title_author = str_c(.data$title, .data$year, .data$author, sep = "|"),
      place = str_c(.data$author, .data$year, .data$volume, .data$page, sep = "|")
    ) |>
    pivot_longer(
      c("id", "pmid", "doi_only", "doi_title", "title_page", "title_author", "place"),
      names_to = "rule", values_to = "key", values_drop_na = TRUE
    ) |>
    mutate(key = str_c(.data$rule, ": ", .data$key)) |>
    # A key of a single record does not match anything.
    filter(.data$key %in% .data$key[duplicated(.data$key)]) |>
    mutate(
      # Different pages mean different texts, for example an abstract and a paper.
      same_page = has_same_page(.data$page, .data$page_kind, .data$volume),
      # Two titles in one database mean two texts, not a translation.
      one_title = has_one_value(.data$source, coalesce(.data$title, "")),
      # The same holds for two DOIs in one database.
      one_doi = has_one_value(.data$source, .data$doi),
      .by = "key"
    ) |>
    filter(
      .data$rule != "title_author" | .data$same_page,
      !.data$rule %in% c("pmid", "doi_only", "place") | .data$one_title,
      .data$rule %in% c("id", "pmid", "doi_only", "doi_title") | .data$one_doi
    ) |>
    select("record", "key")
}

# Some databases give the pages of the PDF (1-10) and others the number of the
# article (e38855). This is not a conflict when the volume is the same.
has_same_page <- function(page, kind, volume) {
  is_pdf <- kind %in% "from one"
  others <- unique(page[!is_pdf & !is.na(page)])
  if (!any(is_pdf) || length(others) == 0) {
    return(n_distinct(page, na.rm = TRUE) <= 1)
  }
  length(others) == 1 && !any(kind %in% "range") &&
    !anyNA(volume) && n_distinct(volume) == 1
}

# Does every database have at most one distinct value?
has_one_value <- function(source, value) {
  pairs <- unique(str_c(source, value, sep = "|"))
  !anyDuplicated(source[match(pairs[!is.na(pairs)], str_c(source, value, sep = "|"))])
}

# If A matches B and B matches C, all three are one article. Every record starts
# as its own article and takes over the lowest number among its matches, until
# nothing changes.
find_articles <- function(keys, n) {
  if (nrow(keys) == 0) {
    return(seq_len(n))
  }

  spread <- function(article) {
    lowest <- keys |>
      mutate(article = article[.data$record]) |>
      mutate(article = min(.data$article), .by = "key") |>
      summarise(article = min(.data$article), .by = "record")
    new <- replace(article, lowest$record, lowest$article)
    if (identical(new, article)) article else spread(new)
  }

  article <- spread(seq_len(n))
  match(article, unique(article))
}
