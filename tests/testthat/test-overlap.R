refs <- tibble::tibble(tags = list(
  c("src:wos", "src:scopus"), c("src:wos", "src:scopus"), "src:wos", "src:wos", "src:pubmed"
))

test_that("the table of overlap has numbers below and shares above the diagonal", {
  cells <- overlap_cells(refs)
  labels <- matrix(cells$label, 3, byrow = TRUE)

  expect_equal(levels(cells$row), c("wos", "scopus", "pubmed"))
  expect_equal(labels, rbind(
    c("4", "50 %", "0 %"),
    c("2", "2", "0 %"),
    c("0", "0", "1")
  ))
  expect_error(overlap_cells(tibble::tibble(title = "One")[0, ]), "database")
})

test_that("the overlap is also a table of text", {
  expect_equal(table_overlap(refs), tibble::tibble(
    source = c("wos", "scopus", "pubmed"),
    wos = c("4", "2", "0"), scopus = c("50 %", "2", "0"), pubmed = c("0 %", "0 %", "1")
  ))
})

test_that("records that were not merged are reported", {
  records <- tibble::tibble(title = "One", tags = list("src:wos", "src:scopus"))
  expect_warning(table_overlap(records), "merge_refs")
  expect_warning(count_sources(match_refs(records)), "merge_refs")
  # Merged articles may really have no overlap.
  merged <- merge_refs(match_refs(dplyr::mutate(records, title = c("One", "Another"))))
  expect_no_warning(table_overlap(merged))
  # One database has nothing to overlap with.
  expect_no_warning(count_sources(records[1, ]))
})

test_that("small shares are not rounded to nothing", {
  expect_equal(format_share(c(0, 0.001, 0.5, 0.999, 1)), c("0 %", "< 1 %", "50 %", "> 99 %", "100 %"))
})

test_that("the plot can be drawn", {
  skip_if_not_installed("ggplot2")
  plot <- plot_overlap(refs)
  expect_s3_class(plot, "ggplot")
  expect_no_error(ggplot2::ggplot_build(plot))
  # One database is enough.
  expect_no_error(ggplot2::ggplot_build(plot_overlap(refs[5, ])))
})
