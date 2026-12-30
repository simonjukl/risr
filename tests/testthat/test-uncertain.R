refs <- match_refs(tibble::tibble(
  title = c("Towers", "Towers", "Towers", "Planning", "Hanoi", "Hanoi"),
  date = c("2018", "2019", "2020", "2020", "2001", "2002"),
  archive_location = as.character(1:6), tags = list("src:wos"),
  abstract_note = c("One, \"two\"", NA, "\u010d; x\nnew line", NA, NA, NA)
))

test_that("articles with the same title are listed in groups", {
  result <- uncertain_refs(refs)

  expect_equal(result$group, c(1, 1, 1, 2, 2))
  expect_equal(result$ids, paste0("wos:", c(1, 2, 3, 5, 6)))
  expect_true(all(is.na(result$decision)))
  expect_error(uncertain_refs(dplyr::select(refs, !article)), "match_refs")
  expect_equal(nrow(uncertain_refs(refs[4, ])), 0)
})

test_that("decisions are used in merging", {
  decisions <- uncertain_refs(refs)
  expect_equal(nrow(merge_refs(refs, decisions)), 6)

  decisions$decision <- c("a", "b", "a", "?", "?")
  result <- merge_refs(refs, decisions)
  expect_equal(nrow(result), 5)
  expect_equal(result$merged_from[[1]]$archive_location, c("1", "3"))
})

test_that("a file with decisions is the same after reading, also from Excel", {
  decisions <- uncertain_refs(refs)
  decisions$decision[1:2] <- "a"
  file <- withr::local_tempfile(fileext = ".csv")
  write_decisions(decisions, file)

  expect_equal(read_decisions(file), decisions)
  expect_equal(nrow(merge_refs(refs, file)), 5)

  writeLines(c("group;decision;ids", "1;a;wos:1", "1;a;wos:2"), file)
  expect_equal(nrow(merge_refs(refs, file)), 5)
  writeLines("group;ids", file)
  expect_error(read_decisions(file), "decision")
  # A wrong path must not look like no decisions.
  expect_error(read_decisions("missing.csv"), "missing.csv")
  expect_error(merge_refs(refs, "missing.csv"), "missing.csv")
})

test_that("decisions are found again in the next export", {
  old <- uncertain_refs(refs)
  old$decision <- c("a", "a", "b", "a", "b")
  # Different order and one more record with the same title.
  more <- tibble::tibble(title = "Hanoi", date = "2009", archive_location = "7", tags = list("src:wos"))
  again <- dplyr::bind_rows(more, refs[6:1, ]) |> match_refs() |> uncertain_refs(old)

  decision <- \(id) again$decision[again$ids == id]
  expect_equal(c(decision("wos:1"), decision("wos:2"), decision("wos:3")), c("a", "a", "b"))
  expect_equal(c(decision("wos:5"), decision("wos:6")), c("a", "b"))
  expect_equal(decision("wos:7"), NA_character_)
})
