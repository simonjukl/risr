nbib_record <- c(
  "",
  "PMID- 1234567",
  "STAT- MEDLINE",
  "IS  - 1234-5678 (Print)",
  "IS  - 1234-5678 (Linking)",
  "DP  - 2003 Jul 31",
  "TI  - Planning in a tower: ",
  "      a study of towers.",
  "PG  - 351-4",
  "LID - 10.1000/abc [doi]",
  "AB  - The first line of the abstract",
  "      and the second line.",
  "FAU - Doe, Jane Mary",
  "AU  - Doe JM",
  "AD  - Department of Towers.",
  "FAU - Roe, Richard",
  "AU  - Roe R",
  "CN  - Tower Group, London",
  "LA  - eng",
  "PT  - Journal Article",
  "PT  - Randomized Controlled Trial",
  "TA  - J Towers",
  "JT  - Journal of towers",
  "MH  - *Problem Solving",
  "OT  - towers",
  "AID - S0012 [pii]",
  "AID - 10.1000/abc [doi]",
  "PMC - PMC123"
)

test_that("a PubMed record is read", {
  refs <- read_test(nbib_record, ext = ".nbib")

  expect_equal(refs$item_type, "journalArticle")
  expect_equal(refs$source_type, "Journal Article; Randomized Controlled Trial")
  expect_equal(refs$title, "Planning in a tower: a study of towers.")
  expect_equal(refs$abstract_note, "The first line of the abstract and the second line.")
  expect_equal(refs$date, "2003-07-31")
  expect_equal(refs$pages, "351-354")
  expect_equal(refs$doi, "10.1000/abc")
  expect_equal(refs$issn, "1234-5678")
  expect_equal(refs$pmid, "1234567")
  expect_equal(refs$pmcid, "PMC123")
  expect_equal(refs$language, "en")
  expect_equal(refs$tags, list(c("*Problem Solving", "towers")))
  expect_equal(refs$creators[[1]]$family, c("Doe", "Roe", NA))
  expect_equal(refs$creators[[1]]$literal, c(NA, NA, "Tower Group, London"))
})

test_that("nothing from a PubMed record is lost", {
  refs <- read_test(nbib_record, ext = ".nbib")

  expect_equal(other_values(refs, "STAT"), "MEDLINE")
  expect_equal(other_values(refs, "AID"), "S0012 [pii]")
  expect_equal(other_values(refs, "IS"), c("1234-5678 (Print)", "1234-5678 (Linking)"))
  expect_equal(other_values(refs, "AD"), "Doe, Jane Mary: Department of Towers.")
  # The short name says nothing new.
  expect_length(other_values(refs, "AU"), 0)
})

test_that("short names are used only when needed", {
  refs <- read_test("PMID- 1", "AU  - van Doe JM", "JT  - J", ext = ".nbib")
  expect_equal(refs$creators[[1]]$family, "van Doe")
  expect_equal(refs$creators[[1]]$given, "JM")

  refs <- read_test("PMID- 1", "FAU - Doe, Jane", "AU  - Doe JX", "JT  - J", ext = ".nbib")
  expect_equal(other_values(refs, "AU"), "Doe JX")
})

test_that("several files are joined into one table", {
  ris <- write_test_file("TY  - JOUR", "TI  - One", "ER  - ")
  nbib <- write_test_file(nbib_record, ext = ".nbib")
  refs <- read_refs(c(ris, nbib))

  expect_equal(refs$source_file, basename(c(ris, nbib)))
})

test_that("shortened pages are expanded", {
  expect_equal(
    expand_pages(c("351-4", "1668-82", "S45-9", "e123", "10-21", "99-101", NA)),
    c("351-354", "1668-1682", "S45-S49", "e123", "10-21", "99-101", NA)
  )
})

test_that("only dates that lose nothing are converted", {
  expect_equal(
    parse_date(c("2003 Jul 31", "2003 July", "Nov 1, 2024", "6 May 1999", "2003-13", "2003 Mar-Apr", NA)),
    c("2003-07-31", "2003-07", "2024-11-01", "1999-05-06", NA, NA, NA)
  )
})
