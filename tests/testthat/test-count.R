refs <- tibble::tibble(
  title = c("One", "One", "Two", "Three"), doi = c("10.1000/1", "10.1000/1", NA, NA),
  language = c("en", "en", "de", "en"), tags = list("src:wos", "src:scopus", "src:wos", "src:wos")
)
merged <- merge_refs(match_refs(refs))

test_that("counts for PRISMA add up", {
  result <- prisma_counts(mark_excluded(merged, language = !has_language("en")))
  n <- \(step, detail = NA) result$n[result$step == step & result$detail %in% detail]

  expect_equal(n("identified"), 4)
  expect_equal(c(n("identified", "wos"), n("identified", "scopus")), c(3, 1))
  expect_equal(n("duplicates"), 1)
  expect_equal(c(n("excluded"), n("excluded", "language")), c(1, 1))
  expect_equal(n("to screen"), 2)
  expect_equal(n("identified") - n("duplicates") - n("excluded"), n("to screen"))
  expect_error(prisma_counts(refs), "merge_refs")
})

test_that("the contribution of databases is counted with and without tags", {
  expect_equal(count_sources(merged), tibble::tibble(
    source = c("wos", "scopus"), n = c(3L, 1L), only_here = c(2L, 0L)
  ))
  expect_equal(count_overlap(merged), tibble::tibble(sources = c("wos", "scopus; wos"), n = 2:1))

  detected <- dplyr::mutate(refs, tags = NULL, archive = c("Scopus", "Other", "Other", "Other"))
  expect_equal(count_sources(merge_refs(match_refs(detected)))$n, c(3, 1))
})

test_that("the PRISMA table counts databases in every phase", {
  marked <- merged |>
    mark_excluded(language = !has_language("en"), abstract = title == "Three")

  result <- table_prisma(marked, screening = c("abstract", "fulltext"))
  expect_equal(result, tibble::tibble(
    step = c(
      "Records identified", "Articles after deduplication", "Excluded: language",
      "To screen", "Excluded: abstract", "Excluded: fulltext", "Included"
    ),
    wos = c(3L, 3L, 1L, 2L, 1L, 0L, 1L),
    scopus = c(1L, 1L, 0L, 1L, 0L, 0L, 1L),
    total = c(4L, 3L, 1L, 2L, 1L, 0L, 1L)
  ))

  # Without phases all reasons are before the screening and nothing is included.
  expect_equal(table_prisma(marked)$step[3:5], c(
    "Excluded: abstract", "Excluded: language", "To screen"
  ))
  expect_equal(table_prisma(merged)$total, c(4, 3, 3))
  expect_error(table_prisma(refs), "merge_refs")
  expect_error(table_prisma(marked, screening = 1), "reasons")
})
