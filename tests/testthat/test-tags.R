refs <- tibble::tibble(
  title = c("One", "Two", "Three"),
  tags = list(c("planning", "src:scopus"), c("planning", "Planning, motor"), character())
)

test_that("tags are added once and to all records", {
  result <- add_tags(refs, c("q:A", "src:scopus"))

  expect_equal(result$tags[[1]], c("planning", "src:scopus", "q:A"))
  expect_equal(result$tags[[3]], c("q:A", "src:scopus"))
  expect_equal(add_tags(tibble::tibble(title = "One"), "q:A")$tags, list("q:A"))
  expect_error(add_tags(refs, 1), "character")
})

test_that("tags are removed by a pattern or all, except the protected ones", {
  expect_equal(remove_tags(refs)$tags, rep(list(character()), 3))
  expect_equal(remove_tags(refs, "^planning$")$tags[[2]], "Planning, motor")
  expect_equal(remove_tags(refs, except = "^(src|q):")$tags[[1]], "src:scopus")
  expect_equal(remove_tags(refs, "p", except = "^src:")$tags[[1]], "src:scopus")
})

test_that("has_tag() works in filter() and looks for whole tags", {
  expect_equal(dplyr::filter(refs, has_tag(tags, "planning"))$title, c("One", "Two"))
  expect_equal(has_tag(refs$tags, "plan"), rep(FALSE, 3))
  expect_equal(has_tag(refs$tags, c("src:scopus", "x")), c(TRUE, FALSE, FALSE))
})

test_that("tags are counted from the most frequent one", {
  expect_equal(
    count_tags(refs),
    tibble::tibble(tag = c("planning", "Planning, motor", "src:scopus"), n = c(2L, 1L, 1L))
  )
  expect_equal(nrow(count_tags(refs[3, ])), 0)
})

test_that("the example from the documentation replaces database keywords", {
  file <- withr::local_tempfile(fileext = ".ris")
  read_test("TY  - JOUR", "TI  - One", "KW  - Humans", "KW  - Male", "ER  - ") |>
    remove_tags() |>
    add_tags(c("src:scopus", "q:A")) |>
    write_refs(file)

  expect_equal(read_refs(file)$tags, list(c("src:scopus", "q:A")))
})
