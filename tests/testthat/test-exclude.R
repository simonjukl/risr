refs <- tibble::tibble(
  title = c("One", "Two", "Three", "Four", "Five"),
  item_type = c("journalArticle", "journalArticle", "journalArticle", "book", "journalArticle"),
  language = c("en", "de", "undefined", "English", "de; en"),
  publication_title = c("Notes & Queries", "A", "A", NA, "Notes")
)

test_that("records are marked with the name of the condition and nothing is removed", {
  result <- mark_excluded(
    refs,
    journal = str_detect(publication_title, "(?i)^notes (and|&) queries$"),
    language = !has_language("English"),
    `is a book` = item_type %in% "book"
  )
  expect_equal(result$excluded, c("journal", "language", NA, "is a book", NA))
  expect_equal(result$is_excluded, c(TRUE, TRUE, FALSE, TRUE, FALSE))
  expect_equal(result[names(refs)], refs)
})

test_that("the first condition gives the reason and a missing value excludes nothing", {
  result <- mark_excluded(refs, a = publication_title == "A", b = title %in% c("Two", "Five"))
  expect_equal(result$excluded, c(NA, "a", "a", NA, "b"))
})

test_that("conditions can use added columns, variables and columns that are missing", {
  refs$mine <- 1:5
  limit <- 4
  result <- mark_excluded(refs, late = mine > limit, no_abstract = is.na(abstract_note) & mine < 2)
  expect_equal(result$excluded, c("no_abstract", NA, NA, NA, "late"))
  expect_named(result, c(names(refs), "excluded", "is_excluded"))
  # The same name as a column does not change what other conditions see.
  result <- mark_excluded(refs, mine = mine == 1, other = mine == 2)
  expect_equal(result$excluded[1:2], c("mine", "other"))
})

test_that("nothing is excluded without a condition and own reasons are kept", {
  expect_true(all(is.na(mark_excluded(refs)$excluded)))
  marked <- mark_excluded(refs, language = !has_language("en"))
  marked$excluded[1] <- "retracted"
  expect_equal(mark_excluded(marked)$is_excluded, c(TRUE, TRUE, FALSE, FALSE, FALSE))
  marked <- mark_excluded(marked, type = item_type == "journalArticle")
  expect_equal(marked$excluded[1:3], c("retracted", "language", "type"))
  expect_equal(mark_excluded(refs[0, ], old = date < "2000")$excluded, character())
})

test_that("conditions must have names and be TRUE or FALSE", {
  expect_error(mark_excluded(refs, date < "2000"), "name")
  expect_error(mark_excluded(refs, types = "book"), "types")
  expect_error(mark_excluded(refs, languages = c("en", "cs")), "languages")
  expect_error(mark_excluded(refs, x = no_such_column == 1), "no_such_column")
})

test_that("one accepted language in any database is enough", {
  duplicates <- tibble::tibble(
    title = "Planning", doi = "10.1000/1", language = c("de", "en"),
    abstract_note = c("x", NA), tags = list("src:pubmed", "src:wos")
  )
  merged <- merge_refs(match_refs(duplicates))
  expect_equal(merged$language, "de")
  expect_equal(mark_excluded(merged, language = !has_language("en"))$excluded, NA_character_)
  expect_equal(mark_excluded(merged, language = !has_language("fr"))$excluded, "language")
})

test_that("has_language() can be used in filter()", {
  expect_equal(dplyr::filter(refs, has_language("en"))$title, c("One", "Three", "Four", "Five"))
})

test_that("records that stay can be written and compared without a warning", {
  file <- withr::local_tempfile(fileext = ".ris")
  marked <- mark_excluded(
    dplyr::mutate(refs, source_type = c("JOUR", "JOUR", "JOUR", "BOOK", "JOUR"), language = "en"),
    type = item_type == "book"
  )
  to_screen <- dplyr::filter(marked, !is_excluded)
  expect_no_warning(write_refs(to_screen, file))
  expect_equal(nrow(compare_refs(to_screen, read_refs(file))), 0)
  expect_warning(write_refs(marked, file), "excluded")
})
