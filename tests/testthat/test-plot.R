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
