# Everything except source_file must be the same after writing and reading.
expect_round_trip <- function(refs, ext = ".ris", ...) {
  file <- withr::local_tempfile(fileext = ext)
  expect_no_warning(write_refs(refs, file, ...))
  back <- read_refs(file)
  expected <- refs[setdiff(names(refs), "source_file")]
  expect_equal(back[names(expected)], expected)
}

# A record with every field of Zotero filled in.
full_refs <- function(item_type) {
  values <- purrr::set_names(paste("Value of", field_names), field_names)
  values[c("date", "original_date", "access_date")] <- c("2003-07-31", "1999", "2026-12-29 10:30")
  values[c("pages", "issn", "isbn")] <- c("10-21", "1234-567X; 8765-4321", "978-801234567-8")
  values[c("pmid", "pmcid", "language")] <- c("123", "PMC123", "en; cs")
  values[c("doi", "citation_key", "url")] <- c("10.1000/a_b", "doe2003", "https://example.org/a_b?c=1&d=%20")

  tibble::tibble(
    item_type = item_type, source_type = NA_character_, !!!values,
    creators = purrr::map(primary_role(item_type), \(role) tibble::tibble(
      role = role, family = c("Doe", "Plato", NA), given = c("Jane", NA, NA),
      literal = c(NA, NA, "Tower Group")
    )),
    tags = list(c("q:A", "planning")),
    other = list(tibble::tibble(field = c("note", "WE", "WE"), value = c("Cited By: 3", "One", "Two")))
  )
}

reference_types <- setdiff(item_types$item_type, c("annotation", "attachment", "note"))

test_that("all fields of all item types survive writing to RIS", {
  refs <- full_refs(reference_types)
  refs$source_type <- choose_type(refs, "ris")
  expect_round_trip(refs)
})

test_that("what was read is the same after writing", {
  expect_round_trip(read_test(nbib_record, ext = ".nbib"))
  expect_round_trip(read_test(
    "TY  - label.ris.referenceType.BOOK_CHAPTER", "TI  - One", "T1  - Two",
    "SN  - 12345678 (ISSN); 978-801234567-8 (ISBN)", "SN  - unknown", "AN  - 12", "ID  - 12",
    "Y1  - 2010/01/01/Winter2010", "Y2  - 2026/12/29/", "EP  - 5", "C7  - e1",
    "N1  - Cited By: 3", "N1  - https://example.org", "ER  - "
  ))
})

test_that("unusual values survive", {
  refs <- function(...) {
    tibble::tibble(item_type = "journalArticle", source_type = "JOUR", ...)
  }
  expect_round_trip(refs(date = c("in press", "2003 Mar-Apr", "2003-07", "Winter 2010", "2003 Mar")))
  expect_round_trip(refs(pages = c("5", "S1-S9", "C1-2-C1-9", "1-5, 7", "e12", "12-+")))
  expect_round_trip(refs(issn = c("unknown", "12345678"), isbn = c("123", NA)))
  expect_round_trip(refs(doi = "https://doi.org/10.1/1", language = "English"))
  expect_round_trip(refs(archive_location = "12", citation_key = "12"))
  expect_round_trip(refs(abstract_note = "One\n\nTY  - JOUR\nER  - x\nend"))
  expect_round_trip(tibble::tibble(item_type = "book", source_type = "BOOK", pages = "12", num_pages = NA_character_))
  expect_round_trip(tibble::tibble(item_type = "book", source_type = "BOOK", pages = "1-9", num_pages = "300"))
  expect_round_trip(tibble::tibble(item_type = "report", source_type = "RPRT", series = "A", series_title = "B"))
})

test_that("creators that RIS cannot express survive", {
  creators <- tibble::tibble(
    role = c("author", "bookAuthor", "editor"),
    family = c(NA, "Doe", NA), given = c(NA, "Jane", NA),
    literal = c("Department of Towers, London", NA, "Tower Group")
  )
  expect_round_trip(tibble::tibble(
    item_type = "journalArticle", source_type = "JOUR",
    creators = list(dplyr::arrange(creators, role != "author", role))
  ))
})

test_that("notes and other fields keep their names", {
  other <- tibble::tibble(
    field = c("note", "note", "note", "AU", "SN", "EID"),
    value = c("EID: 1", "title: not a title", "plain\ntext", "Doe J", "x", "2")
  )
  expect_round_trip(tibble::tibble(
    item_type = "journalArticle", source_type = "JOUR", title = "One", other = list(other)
  ))
})

test_that("the exact type is stored when RIS has only a similar one", {
  refs <- full_refs(c("podcast", "journalArticle"))
  file <- withr::local_tempfile(fileext = ".ris")
  write_refs(refs, file)
  lines <- readLines(file)

  expect_equal(grep("^TY", lines, value = TRUE), c("TY  - SOUND", "TY  - JOUR"))
  expect_equal(grep("item_type", lines, value = TRUE), "N1  - item_type: podcast")
})

test_that("standard programs get standard tags", {
  refs <- tibble::tibble(
    title = "Planning", date = "2003-07", pages = "10-21", publication_title = "Towers",
    creators = list(tibble::tibble(role = "author", family = "Doe", given = "Jane")),
    tags = list(c("a", "b")), item_type = "journalArticle"
  )
  file <- withr::local_tempfile(fileext = ".ris")
  write_refs(refs, file)

  expect_equal(readLines(file), c(
    "TY  - JOUR", "AU  - Doe, Jane", "TI  - Planning", "T2  - Towers",
    "SP  - 10", "EP  - 21", "PY  - 2003", "DA  - 2003/07//",
    "KW  - a", "KW  - b", "ER  - ", ""
  ))
})

test_that("a value that cannot be stored is reported", {
  refs <- tibble::tibble(item_type = "journalArticle", title = " spaces around ")
  file <- withr::local_tempfile(fileext = ".ris")
  expect_warning(write_refs(refs, file), "record 1, title")
})

test_that("the original file is not overwritten by accident", {
  file <- write_test_file("TY  - JOUR", "TI  - One", "ER  - ")
  refs <- read_refs(file)

  expect_error(write_refs(refs, file), "overwritten")
  expect_no_error(write_refs(refs, file, overwrite = TRUE))
  expect_error(write_refs(refs, "refs.docx"), "extension")
  expect_error(write_refs(dplyr::mutate(refs, item_type = "CONF"), tempfile(fileext = ".ris")), "CONF")
})
