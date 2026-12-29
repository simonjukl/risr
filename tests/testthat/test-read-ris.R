test_that("a simple record is read", {
  refs <- read_test(
    "TY  - JOUR",
    "AU  - Doe, Jane",
    "AU  - Tower Research Group",
    "A2  - Roe, Richard",
    "TI  - Planning ahead",
    "T2  - Journal of Towers",
    "PY  - 2020",
    "VL  - 3",
    "IS  - 2",
    "SP  - 10",
    "EP  - 21",
    "DO  - https://doi.org/10.1000/ABC",
    "KW  - planning",
    "KW  - towers",
    "KW  - planning",
    "ER  - "
  )

  expect_equal(nrow(refs), 1)
  expect_equal(refs$item_type, "journalArticle")
  expect_equal(refs$source_type, "JOUR")
  expect_equal(refs$publication_title, "Journal of Towers")
  expect_equal(refs$date, "2020")
  expect_equal(refs$pages, "10-21")
  expect_equal(refs$doi, "10.1000/ABC")
  expect_equal(refs$tags, list(c("planning", "towers")))
  expect_equal(refs$creators[[1]], tibble::tibble(
    role = c("author", "author", "editor"),
    family = c("Doe", NA, "Roe"),
    given = c("Jane", NA, "Richard"),
    literal = c(NA, "Tower Research Group", NA)
  ))
  expect_true(is.na(refs$url))
})

test_that("the table always has the same columns", {
  refs <- read_test("TY  - JOUR", "TI  - A", "ER  - ")
  expect_named(refs, c(
    "item_type", "source_type", "creators", field_names, "tags", "other", "source_file"
  ))
})

test_that("mixed line endings do not lose records", {
  text <- "TY  - JOUR\rTI  - One\nER  -\r\n\r\nTY  - JOUR\nTI  - Two\rER  -\r"
  file <- withr::local_tempfile()
  writeBin(charToRaw(text), file)

  expect_equal(read_refs(file)$title, c("One", "Two"))
})

test_that("a byte order mark does not hide the first record", {
  file <- withr::local_tempfile()
  writeBin(c(as.raw(c(0xef, 0xbb, 0xbf)), charToRaw("TY  - JOUR\nTI  - One\nER  - \n")), file)

  expect_equal(read_refs(file)$title, "One")
})

test_that("a file in Windows-1252 is converted with a warning", {
  file <- withr::local_tempfile()
  writeBin(c(charToRaw("TY  - JOUR\nTI  - Caf"), as.raw(0xe9), charToRaw("\nER  - \n")), file)

  expect_warning(refs <- read_refs(file), "Windows-1252")
  expect_equal(refs$title, "Caf\u00e9")
})

test_that("the format is recognised by the first field, not by the word PMID", {
  refs <- read_test(
    "TY  - JOUR", "TI  - One", "N1  - see", "PMID- 1234", "ER  - ",
    ext = ".txt"
  )
  expect_equal(refs$title, "One")
  expect_equal(other_values(refs, "note"), "see\nPMID- 1234")
  expect_error(read_test("nothing here"), "No records")
  expect_error(read_refs("missing.ris"), "not found")
})

test_that("a field can continue on the next lines", {
  refs <- read_test(
    "TY  - JOUR", "TI  - One", "AB  - First line", "", "second line", "ER  - "
  )
  expect_equal(refs$abstract_note, "First line\n\nsecond line")
})

test_that("the year comes from PY and the rest of the date from DA", {
  date <- \(...) read_test("TY  - JOUR", ..., "ER  - ")$date

  expect_equal(date("DA  - MAR 6", "PY  - 2025"), "2025-03-06")
  expect_equal(date("DA  - OCT", "PY  - 2025"), "2025-10")
  expect_equal(date("DA  - MAR-APR", "PY  - 2025"), "2025 MAR-APR")
  expect_equal(date("PY  - 2003", "DA  - 2003/07/31/"), "2003-07-31")
  expect_equal(date("PY  - 2003//"), "2003")
  expect_equal(date("Y1  - 2003/07/31/7-31-2003"), "2003-07-31")
  # EBSCO invents the first day, the text after it is more reliable.
  expect_equal(date("Y1  - 2026/06/01/Jun2026"), "2026-06")
  expect_equal(date("Y1  - 2026/06/01/Jun26"), "2026-06")
  expect_equal(date("Y1  - 2024/01/01/2024"), "2024")
  expect_equal(date("Y1  - 2024/11/01/Nov 1, 2024"), "2024-11-01")
  expect_equal(date("Y1  - 2010/01/01/Winter2010"), "Winter2010")
})

test_that("a date from another year is kept in other", {
  refs <- read_test("TY  - JOUR", "PY  - 2021", "DA  - 2020 SEP 15", "ER  - ")
  expect_equal(refs$date, "2021")
  expect_equal(other_values(refs, "DA"), "2020 SEP 15")
})

test_that("broken types from Scopus are repaired", {
  type <- \(x) read_test(paste("TY  -", x), "TI  - A", "ER  - ")

  expect_equal(type("label.ris.referenceType.BOOK_CHAPTER")$item_type, "bookSection")
  expect_equal(type("label.ris.referenceType.SHORT_SURVEY")$item_type, "journalArticle")
  expect_equal(
    type("label.ris.referenceType.CONFERENCE_REVIEW.p")$item_type, "conferencePaper"
  )
  expect_equal(
    type("label.ris.referenceType.SHORT_SURVEY")$source_type,
    "label.ris.referenceType.SHORT_SURVEY"
  )
})

test_that("chapters that Web of Science marks as books are recognised", {
  book <- \(title, id) {
    read_test("TY  - BOOK", paste("TI  -", title), "T2  - PLANNING BOOK", paste("AN  -", id), "ER  -")
  }

  expect_equal(book("Towers", "WOS:1")$item_type, "bookSection")
  expect_equal(book("Towers", "WOS:1")$publication_title, "PLANNING BOOK")
  expect_equal(book("Planning book", "WOS:1")$item_type, "book")
  # Elsewhere T2 of a book is its series.
  expect_equal(book("Towers", "1")$item_type, "book")
  expect_equal(book("Towers", "1")$series, "PLANNING BOOK")
})

test_that("an unknown type is read as a document with a warning", {
  expect_warning(refs <- read_test("TY  - XYZ", "TI  - A", "ER  - "), "XYZ")
  expect_equal(refs$item_type, "document")
  expect_equal(refs$source_type, "XYZ")
})

test_that("languages are unified", {
  language <- \(x) read_test("TY  - JOUR", paste("LA  -", x), "ER  - ")$language

  expect_equal(c(language("eng"), language("English"), language("en")), rep("en", 3))
  expect_equal(language("Spanish; English"), "es; en")
  expect_equal(language("Klingon"), "Klingon")
})

test_that("ISSN and ISBN are told apart and all are kept", {
  refs <- read_test(
    "TY  - CHAP", "SN  - 1234567X (ISSN); 978-801234567-8 (ISBN); 8012345678 (ISBN)",
    "SN  - 1234-567X", "SN  - 8765-4321", "ER  - "
  )
  expect_equal(refs$issn, "1234-567X; 8765-4321")
  expect_equal(refs$isbn, "978-801234567-8; 8012345678")
  expect_equal(nrow(refs$other[[1]]), 0)
})

test_that("pages come from SP and EP or from the article number", {
  refs <- \(...) read_test("TY  - JOUR", ..., "ER  - ")

  expect_equal(refs("SP  - 5", "EP  - 5")$pages, "5")
  expect_equal(refs("SP  - N.PAG", "EP  - N.PAG")$pages, NA_character_)
  expect_equal(refs("C7  - e38855")$pages, "e38855")
  both <- refs("SP  - 1", "EP  - 10", "C7  - e38855")
  expect_equal(both$pages, "1-10")
  expect_equal(other_values(both, "C7"), "e38855")
  expect_equal(other_values(refs("EP  - 10"), "EP"), "10")
})

test_that("unknown fields and second values are kept in other", {
  refs <- read_test(
    "TY  - JOUR", "TI  - One", "T1  - Two", "WE  - Index", "WE  - Second index",
    "N1  - Cited By: 3", "N1  - EID: 2-s2.0-1", "ER  - "
  )
  expect_equal(refs$title, "One")
  expect_equal(refs$other[[1]], tibble::tibble(
    field = c("T1", "WE", "WE", "note", "EID"),
    value = c("Two", "Index", "Second index", "Cited By: 3", "2-s2.0-1")
  ))
})

test_that("ID is a citation key only when it does not repeat AN", {
  key <- \(...) read_test("TY  - JOUR", ..., "ER  - ")$citation_key

  expect_equal(key("ID  - doe2020"), "doe2020")
  expect_equal(key("AN  - 123", "ID  - 123"), NA_character_)
})

test_that("C2 is the PMID only in Scopus", {
  scopus <- read_test("TY  - JOUR", "C2  - 12345678", "DB  - Scopus", "ER  - ")
  expect_equal(scopus$pmid, "12345678")
  expect_equal(nrow(scopus$other[[1]]), 0)

  refs <- read_test("TY  - JOUR", "C2  - 12345678", "DB  - Other", "ER  - ")
  expect_equal(refs$pmid, NA_character_)
  expect_equal(other_values(refs, "C2"), "12345678")
  expect_equal(other_values(read_test("TY  - JOUR", "C2  - text", "DB  - Scopus"), "C2"), "text")
})
