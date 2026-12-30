refs <- tibble::tibble(
  item_type = "journalArticle",
  title = c("Planen", "Planning", "Planning", "Another"),
  language = c(NA, "en", "en", NA),
  abstract_note = c("Abstract", NA, NA, NA),
  volume = c("1", "2", NA, NA),
  issue = c(NA, NA, "7", NA),
  edition = c(NA, "first", "second", NA),
  creators = list(
    NULL, tibble::tibble(role = "author", family = "Doe", given = "J"), NULL, NULL
  ),
  tags = list(c("src:wos", "q:A"), c("src:scopus", "q:A"), "src:asu", "src:wos"),
  other = list(tibble::tibble(field = "WE", value = "x"), NULL, NULL, NULL),
  source_file = c("wos.ris", "scopus.ris", "asu.ris", "wos.ris"),
  article = c(1L, 1L, 1L, 2L)
)

test_that("the best record is completed from the others", {
  result <- merge_refs(refs)

  expect_equal(nrow(result), 2)
  expect_equal(result$volume, c("1", NA))
  expect_equal(result$issue, c("7", NA))
  # Scopus goes before Academic Search Ultimate.
  expect_equal(result$edition, c("first", NA))
  expect_equal(result$creators[[1]]$family, "Doe")
  expect_setequal(result$tags[[1]], c("src:wos", "src:scopus", "src:asu", "q:A"))
  expect_equal(result$other[[1]]$value, "x")
  expect_equal(result$source_file, c("wos.ris; scopus.ris; asu.ris", "wos.ris"))
  expect_false("article" %in% names(result))
})

test_that("the title and language come from one record", {
  result <- merge_refs(refs)
  expect_equal(c(result$title[1], result$language[1]), c("Planning", "en"))
})

test_that("the original records are kept", {
  result <- merge_refs(refs)

  expect_equal(nrow(result$merged_from[[1]]), 3)
  expect_equal(result$merged_from[[1]]$volume, c("1", "2", NA))
  expect_null(result$merged_from[[2]])
  expect_false(any(compare_refs(refs, result)$change == "lost" &
    compare_refs(refs, result)$field == "(record)"))
})

test_that("merging twice keeps all original records", {
  first <- merge_refs(refs)
  first$article <- 1L
  second <- merge_refs(first)

  expect_equal(nrow(second), 1)
  expect_equal(nrow(second$merged_from[[1]]), 4)
  expect_setequal(second$merged_from[[1]]$title, c("Planen", "Planning", "Another"))
})

test_that("nothing changes when there are no duplicates", {
  single <- refs[c(2, 4), ]
  result <- merge_refs(match_refs(single))
  expect_equal(nrow(compare_refs(single, result)), 0)
  expect_error(merge_refs(single[c("title")]), "match_refs")
})

# The preprint has an abstract and comes from the best database.
versions <- tibble::tibble(
  item_type = c("preprint", "journalArticle"), title = c("Towers: a preprint", "Towers"),
  doi = c("10.1101/2023.01.02.123456", "10.1000/1"), date = c("2023-01-02", "2024"),
  publication_title = c("bioRxiv : the preprint server", "Journal of Towers"),
  volume = c(NA, "3"), pmid = c("1", NA), language = c("en", NA),
  abstract_note = c("Abstract", NA), tags = list("src:pubmed", "src:asu"), article = 1L
)
version_columns <- c("item_type", "title", "doi", "date", "publication_title", "volume")

test_that("a published article goes before its preprint", {
  published <- versions[2, version_columns]
  expect_equal(merge_refs(versions)[version_columns], published)
  expect_equal(merge_refs(versions[2:1, ])[version_columns], published)
  expect_equal(merge_refs(versions, sources = c("pubmed", "asu"))[version_columns], published)

  result <- merge_refs(versions)
  # Only what does not depend on the version is filled in.
  expect_equal(result$abstract_note, "Abstract")
  expect_equal(result$language, "en")
  expect_equal(result$pmid, NA_character_)
  expect_equal(result$merged_from[[1]]$pmid, c(NA, "1"))
  expect_setequal(result$tags[[1]], c("src:pubmed", "src:asu"))
})

test_that("missing data of the published article are not taken from the preprint", {
  versions$doi[2] <- NA
  versions$date[2] <- NA
  result <- merge_refs(versions)
  expect_equal(result$publication_title, "Journal of Towers")
  expect_true(all(is.na(c(result[["doi"]], result[["date"]]))))
  expect_setequal(result$merged_from[[1]]$doi, c("10.1101/2023.01.02.123456", NA))
})

test_that("a preprint is recognised also when a database has it as an article", {
  versions$item_type <- c("journalArticle", "conferencePaper")
  expect_equal(merge_refs(versions)$item_type, "conferencePaper")
  versions$publication_title[1] <- NA
  expect_equal(merge_refs(versions)$doi, "10.1000/1")

  refs <- complete_refs(tibble::tibble(
    doi = c(
      "10.1101/123456", "10.1101/2023.01.02.123456v2", "10.31234/osf.io/abcde",
      "10.48550/arXiv.2301.00001", "10.1101/gr.123456.123", "10.1000/1", NA, NA, NA
    ),
    publication_title = c(rep(NA, 6), "medRxiv", "Journal of Towers", NA)
  ))
  expect_equal(is_preprint(refs), c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, TRUE, FALSE, FALSE))
})

test_that("preprints without a published article are merged as before", {
  versions$item_type <- "preprint"
  result <- merge_refs(versions)
  expect_equal(result$doi, "10.1101/2023.01.02.123456")
  expect_equal(result$volume, "3")
})
