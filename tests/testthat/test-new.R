known <- tibble::tibble(
  title = c("Planning", "Towers"), doi = c("10.1000/1", NA), date = "2020",
  pages = c(NA, "5"), tags = list("src:scopus", "src:wos")
)

test_that("only new records stay, without any change", {
  refs <- tibble::tibble(
    title = c("PLANNING", "Towers", "Hanoi", "Hanoi"), doi = c("10.1000/1", NA, "10.1000/3", NA),
    date = "2020", pages = c(NA, "5-9", "1", "1"), mine = 1:4
  )
  expect_equal(new_refs(refs, known), refs[3:4, ])
  expect_equal(new_refs(refs, known[0, ]), refs)
  expect_equal(nrow(new_refs(refs, refs)), 0)
})

test_that("the original records of merged articles are recognised", {
  duplicates <- tibble::tibble(
    title = c("Planen", "Planning"), doi = "10.1000/1", archive_location = c("1", "2"),
    abstract_note = c("Text", NA), tags = list("src:asu", "src:wos")
  )
  merged <- merge_refs(match_refs(duplicates))
  again <- tibble::tibble(title = "Changed", archive_location = "2", tags = list("src:wos"))

  expect_equal(nrow(merged), 1)
  expect_equal(nrow(new_refs(again, merged)), 0)
})
