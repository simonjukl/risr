# Records of one article differ only in the columns given in `...`.
records <- function(...) {
  tibble::tibble(
    item_type = "journalArticle", title = "Planning in towers", date = "2020", ...
  )
}
person <- function(family) {
  purrr::map(family, \(x) tibble::tibble(role = "author", family = x, given = "J"))
}
is_same <- function(refs) dplyr::n_distinct(match_refs(refs)$article) == 1

test_that("records with the same DOI are one article", {
  expect_true(is_same(records(doi = c("10.1000/A", "https://doi.org/10.1000/a"))))
  expect_false(is_same(records(doi = c("10.1000/a", "10.1000/b"))))
})

test_that("the same title is not enough", {
  expect_false(is_same(tibble::tibble(title = rep("Editorial", 2), date = "2020")))
  expect_false(is_same(records(pages = c("1", NA))))
})

test_that("title, year and page are enough despite accents and case", {
  refs <- records(pages = c("10-21", "10"))
  refs$title <- c("Pl\u00e1nov\u00e1n\u00ed: v\u011b\u017ee", "PLANOVANI - Veze.")
  expect_true(is_same(refs))
})

test_that("different pages of the same title mean an abstract and an article", {
  refs <- records(creators = person(c("Doe", "Doe")), volume = "1", pages = c("S12-S13", "100-110"))
  expect_false(is_same(refs))
  refs$pages <- c(NA, "100-110")
  expect_true(is_same(refs))
})

test_that("pages of the PDF are not in conflict with the article number", {
  refs <- records(creators = person(c("Doe", "Doe")), volume = "1", pages = c("1-10", "e38855"))
  expect_true(is_same(refs))
  expect_false(is_same(dplyr::mutate(refs, volume = c("1", "2"))))
  expect_false(is_same(dplyr::mutate(refs, pages = c("1-10", "50-60"))))
})

test_that("chapters that share the DOI of the book stay apart", {
  refs <- records(doi = "10.1000/book", archive = c("Scopus", "Other"))
  refs$title <- c("Chapter one", "Chapter two")
  expect_true(is_same(refs))
  expect_false(is_same(dplyr::mutate(refs, item_type = "bookSection")))
})

test_that("translated titles match by author, year, volume and page", {
  refs <- records(
    creators = person(c("Doe", "Doe")), volume = "4", pages = "10-21",
    tags = list("src:scopus", "src:wos")
  )
  refs$title <- c("Planning", "Pl\u00e1nov\u00e1n\u00ed")
  expect_true(is_same(refs))
  # Two titles in one database are two texts.
  expect_false(is_same(dplyr::mutate(refs, tags = list("src:wos"))))
})

test_that("two DOIs in one database mean two texts", {
  refs <- records(pages = "10", doi = c("10.1000/a", "10.1000/b"), tags = list("src:wos"))
  expect_false(is_same(refs))
  expect_true(is_same(dplyr::mutate(refs, tags = list("src:wos", "src:scopus"))))
})

test_that("records are connected through other records", {
  refs <- records(
    doi = c("10.1000/a", NA, "10.1000/a", NA), pages = c("5", "7", "7", "9")
  )
  expect_equal(match_refs(refs)$article, c(1, 1, 1, 2))
})

test_that("the database is recognised with and without tags", {
  refs <- complete_refs(tibble::tibble(
    archive = c("Academic Search Ultimate", "APA PsycInfo", NA, NA, NA, "Scopus"),
    archive_location = c("1", "2", "WOS:3", NA, NA, NA),
    pmid = c(NA, NA, NA, "4", NA, NA),
    tags = list(NULL, NULL, NULL, NULL, NULL, c("q:A", "src:mine"))
  ))
  expect_equal(find_source(refs), c("asu", "psycinfo", "wos", "pubmed", "unknown", "mine"))
})

test_that("the same PMID connects different databases", {
  refs <- records(pmid = "123", tags = list("src:scopus", "src:pubmed"))
  refs$title <- c("Planning", "Pl\u00e1nov\u00e1n\u00ed")
  expect_true(is_same(refs))
  expect_false(is_same(dplyr::mutate(refs, pmid = c("123", "124"))))
})
