test_that("all fields of all item types survive writing to .bib", {
  purrr::walk(c("biblatex", "bibtex"), \(dialect) {
    refs <- full_refs(reference_types)
    refs$citation_key <- paste0("key", seq_along(reference_types))
    refs$source_type <- "original"
    expect_round_trip(refs, ".bib", dialect = dialect)
  })
})

test_that("records from other formats survive", {
  refs <- read_test(nbib_record, ext = ".nbib")
  refs$citation_key <- "doe2003"
  expect_round_trip(refs, ".bib")
  expect_round_trip(refs, ".bib", dialect = "bibtex")
})

test_that("special characters and dates survive in both dialects", {
  texts <- c(
    "50% & $5 #1 a_b {c} ~ ^ \\alpha", "unbalanced } brace", "a--b ''q'' ---",
    "\u010ce\u0161tina \u0142\u00f3d\u017a \u00df \u1ebf \u4e2d\u6587", "one\n\ntwo\nthree",
    "H<sub>2</sub>O <i>in <b>vivo</b></i>", "<span class=\"nocase\">DNA</span> test", "nb\u00a0sp\ufeff!"
  )
  refs <- tibble::tibble(
    item_type = "journalArticle", source_type = "article", title = texts, abstract_note = texts,
    date = c("in press", "2003 Mar-Apr", "2003-07", "2003-07-31", "2003", "2003 Mar", NA, "2003/2004"),
    pages = c("5", "S1-S9", "C1-2-C1-9", "1-5, 7", "e12", "12-+", "1--2", NA),
    language = c("en", "English", "Klingon", "en; cs", NA, NA, NA, NA),
    issn = c("1234-5678; 8765-4321", "unknown", "12345678", NA, NA, NA, NA, NA),
    url = "https://example.org/a%20b_c#d&e~f", citation_key = letters[1:8]
  )
  expect_round_trip(refs, ".bib")
  expect_round_trip(refs, ".bib", dialect = "bibtex")
})

test_that("all kinds of names survive", {
  creators <- tibble::tibble(
    role = c(rep("author", 6), "editor", "seriesEditor"),
    family = c("van der Doe", "Plato", NA, "Smith", "Dvo\u0159\u00e1k", NA, "Roe", "Poe"),
    given = c("Jane", NA, NA, "John, Jr.", "A. and B.", NA, "R", "E"),
    literal = c(NA, NA, "Towers and Planning, Inc.", NA, NA, "others", NA, NA)
  )
  refs <- tibble::tibble(
    item_type = "journalArticle", source_type = "article", title = "One",
    creators = list(creators, creators[1:7, ]), citation_key = c("a", "b")
  )
  expect_round_trip(refs, ".bib")
  expect_round_trip(refs, ".bib", dialect = "bibtex")
})

test_that("other fields keep their names", {
  other <- tibble::tibble(
    field = c("note", "note", "WE", "AD", "AD", "title", "file", "Month"),
    value = c("a", "b", "c", "d", "e", "f", "g", "h")
  )
  refs <- tibble::tibble(
    item_type = "document", source_type = "misc", title = "One",
    other = list(other), citation_key = "a"
  )
  expect_round_trip(refs, ".bib")
})

test_that("dialects use their own names", {
  refs <- tibble::tibble(
    item_type = c("newspaperArticle", "thesis", "webpage"), title = c("\u010caj", "T", "W"),
    publication_title = c("News", NA, NA), type = c(NA, "Master's thesis", NA),
    date = "2003-07", publisher = c(NA, "U", NA), citation_key = c("a", "b", "c")
  )
  lines <- function(dialect) {
    file <- withr::local_tempfile(fileext = ".bib")
    write_refs(refs, file, dialect)
    readLines(file, encoding = "UTF-8")
  }

  biblatex <- lines("biblatex")
  expect_equal(grep("^@", biblatex, value = TRUE), c("@article{a,", "@thesis{b,", "@online{c,"))
  expect_true(all(c(
    "  title = {\u010caj},", "  journaltitle = {News},", "  date = {2003-07},",
    "  zoterotype = {newspaperArticle}"
  ) %in% biblatex))

  bibtex <- lines("bibtex")
  expect_equal(grep("^@", bibtex, value = TRUE), c("@article{a,", "@mastersthesis{b,", "@misc{c,"))
  expect_true(all(c(
    "  title = {{\\v C}aj},", "  journal = {News},", "  year = {2003},", "  school = {U},"
  ) %in% bibtex))
  expect_true(any(grepl("^  month = jul,?$", bibtex)))
})

test_that("records without a citation key get a unique one", {
  refs <- tibble::tibble(
    title = c("The Planning", "The planning", "X"), date = "2020",
    creators = list(
      tibble::tibble(role = "author", family = "D\u00f6e"),
      tibble::tibble(role = "author", family = "Doe"), NULL
    ),
    citation_key = c(NA, NA, "doe2020planning")
  )
  file <- withr::local_tempfile(fileext = ".bib")
  write_refs(refs, file)
  expect_equal(
    read_refs(file)$citation_key, c("doe2020planning_1", "doe2020planning_2", "doe2020planning")
  )
})

test_that("tags with a comma survive with a warning", {
  refs <- tibble::tibble(title = "A", tags = list(c("Models, Psychological", "a; b", "c")))
  file <- withr::local_tempfile(fileext = ".bib")
  expect_warning(write_refs(refs, file), "comma")
  expect_equal(read_refs(file)$tags, refs$tags)
})
