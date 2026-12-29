refs <- tibble::tibble(
  item_type = "journalArticle", title = c("One", "Two", "Three"),
  date = c("2001", "2002", "2003"), volume = c("1", NA, "3"),
  tags = list(c("a", "b"), character(), "c")
)

test_that("identical tables have no difference in any order", {
  expect_equal(nrow(compare_refs(refs, refs)), 0)
  expect_equal(nrow(compare_refs(refs, refs[3:1, ])), 0)
})

test_that("changed, added and lost values are listed", {
  after <- dplyr::mutate(refs, volume = c("9", "2", NA))
  result <- compare_refs(refs, after)

  expect_equal(result$change, c("changed", "added", "lost"))
  expect_equal(result$field, rep("volume", 3))
  expect_equal(result$before, c("1", NA, "3"))
  expect_equal(result$after, c("9", "2", NA))
})

test_that("tags are compared one by one", {
  after <- refs
  after$tags[[1]] <- c("b", "x")
  result <- compare_refs(refs, after)

  expect_equal(result$change, c("lost", "added"))
  expect_equal(c(result$before[1], result$after[2]), c("a", "x"))
})

test_that("whole records are lost and added", {
  after <- dplyr::bind_rows(refs[-2, ], tibble::tibble(title = "Four"))
  result <- compare_refs(refs, after)

  expect_equal(result$change, c("lost", "added"))
  expect_equal(result$field, rep("(record)", 2))
  expect_equal(result$record_before, c(2, NA))
  expect_equal(result$record_after, c(NA, 3))
})

test_that("the order of authors matters", {
  people <- tibble::tibble(role = "author", family = c("Doe", "Roe"), given = "J")
  before <- dplyr::mutate(refs[1, ], creators = list(people))
  after <- dplyr::mutate(refs[1, ], creators = list(people[2:1, ]))

  expect_equal(compare_refs(before, after)$field, "creators")
})

test_that("columns added by the user are compared", {
  before <- tibble::tibble(title = c("One", "Two"), excluded = c("language", NA), mine = 1:2)
  after <- tibble::tibble(title = c("One", "Two"), mine = c(1, 3))
  result <- compare_refs(before, after)

  expect_equal(result$field, c("excluded", "mine"))
  expect_equal(result$change, c("lost", "changed"))
  expect_equal(nrow(compare_refs(before, before)), 0)
})
