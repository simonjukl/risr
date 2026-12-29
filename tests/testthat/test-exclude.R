refs <- tibble::tibble(
  title = c("One", "Two", "Three", "Four", "Five"),
  item_type = c("journalArticle", "journalArticle", "journalArticle", "book", "journalArticle"),
  language = c("en", "de", "undefined", "English", "de; en"),
  publication_title = c("Notes & Queries", "A", "A", NA, "Notes")
)

test_that("records are marked with the reason and nothing is removed", {
  result <- mark_excluded(
    refs, languages = "English", journals = "^notes (and|&) queries$", types = "book"
  )
  expect_equal(result$excluded, c("journal", "language", NA, "type", NA))
  expect_equal(result[names(refs)], refs)
})

test_that("nothing is excluded without a rule and own reasons are kept", {
  expect_true(all(is.na(mark_excluded(refs)$excluded)))
  marked <- mark_excluded(refs, languages = "en")
  marked$excluded[1] <- "retracted"
  expect_equal(mark_excluded(marked, types = "journalArticle")$excluded[1:2], c("retracted", "language"))
  expect_error(mark_excluded(refs, types = "article"), "article")
})

test_that("one accepted language in any database is enough", {
  duplicates <- tibble::tibble(
    title = "Planning", doi = "10.1000/1", language = c("de", "en"),
    abstract_note = c("x", NA), tags = list("src:pubmed", "src:wos")
  )
  merged <- merge_refs(match_refs(duplicates))
  expect_equal(merged$language, "de")
  expect_equal(mark_excluded(merged, languages = "en")$excluded, NA_character_)
  expect_equal(mark_excluded(merged, languages = "fr")$excluded, "language")
})
