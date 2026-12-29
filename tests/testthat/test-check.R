test_that("missing and suspicious values are listed", {
  refs <- tibble::tibble(
    item_type = c("journalArticle", "journalArticle", "book", "book", "book"),
    title = c("One", "Two", "Three", "Four", "Five"),
    date = c("2020-05", "in press", "2020", "2020", "2020"),
    doi = "10.1000/1", abstract_note = c("x", NA, "x", "x", "x"),
    pages = c("21-10", "1-10", "50-60", NA, "1-300"),
    publication_title = c("A", "A", NA, "Another book", "FIVE")
  )
  result <- check_refs(refs)

  expect_equal(result$record, c(1, 2, 2, 2, 3, 4))
  expect_equal(result$problem, c(
    "pages_reversed", "no_abstract", "no_year", "pages_from_one",
    "chapter_as_book", "chapter_as_book"
  ))
  expect_equal(result$value, c("21-10", NA, "in press", "1-10", "50-60", "Another book"))
})

test_that("good records have no problem", {
  refs <- tibble::tibble(title = "One", doi = "1", abstract_note = "x", date = "2020", pages = "e12")
  expect_equal(nrow(check_refs(refs)), 0)
})
