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

test_that("variants of a tag are joined", {
  refs <- tibble::tibble(tags = list(c("TOL", "Tower of London", "x"), "tower of london test", NULL))

  expect_equal(
    rename_tags(refs, "tower of london" = c("tol", "Tower of London test"), ignore_case = TRUE)$tags,
    list(c("tower of london", "x"), "tower of london", character())
  )
  expect_equal(rename_tags(refs, "tower" = "TOL")$tags[[1]], c("tower", "Tower of London", "x"))
  expect_error(rename_tags(refs, "TOL"), "new names")
  expect_error(rename_tags(refs, "a" = "TOL", "b" = "TOL"), "two new names")
})

test_that("tags with a prefix are copied to a column", {
  refs <- tibble::tibble(tags = list(c("src:wos", "src:asu", "q:A"), "not src:x", NULL))
  expect_equal(tags_to_column(refs, "src:")$src, c("wos; asu", NA, NA))
  expect_equal(tags_to_column(refs, "q:", "query")$query, c("A", NA, NA))
  expect_error(tags_to_column(refs, "tags:"), "already")
})

test_that("tags from a screened copy are added to the same records", {
  refs <- tibble::tibble(
    title = c("One", "Two", "Three"), doi = c("10.1000/1", NA, NA),
    tags = list("src:wos", "src:scopus", "src:wos")
  )
  # Another order, a corrected title and a tag that is already there.
  screened <- tibble::tibble(
    title = c("Three", "One, corrected", "Two"), doi = c(NA, "10.1000/1", NA),
    tags = list(c("src:wos", "ex:fulltext"), "ex:abstract", character())
  )
  result <- expect_no_warning(update_tags(refs, screened))
  expect_equal(result$tags, list(
    c("src:wos", "ex:abstract"), "src:scopus", c("src:wos", "ex:fulltext")
  ))
  expect_equal(result[c("title", "doi")], refs[c("title", "doi")])
})

test_that("tags are not added to a record that may be another one", {
  refs <- tibble::tibble(title = c("Editorial", "Editorial", "One"), tags = list("a", "b", "c"))
  screened <- tibble::tibble(title = c("Editorial", "One"), tags = list("ex:abstract", "ex:abstract"))

  suppressWarnings({
    expect_warning(result <- update_tags(refs, screened), "2 records of `refs`")
    expect_warning(update_tags(refs, screened), "1 record of `from`")
  })
  expect_equal(result$tags, list("a", "b", c("c", "ex:abstract")))
  # Excluded articles were not screened, so they are not missing.
  refs$excluded <- c("language", "language", NA)
  expect_no_warning(update_tags(refs, screened[2, ]))
})
