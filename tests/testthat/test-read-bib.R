read_bib <- function(...) read_test(..., ext = ".bib")

test_that("a BibTeX entry is read", {
  refs <- read_bib(
    "% comment with an e@mail",
    "@string{jt = \"Journal of Towers\"}",
    "@comment{anything {here}}",
    "@Article{doe2020,",
    "  Author = {Doe, Jane and Richard van der Roe and {Tower Group, London} and Smith, Jr., John},",
    "  title = \"The {DNA} of {\\\"o}ther, quoted towers\",",
    "  journal = jt # { and } # \"Planning\", year = 2020, month = mar,",
    "  number = 4, pages = {10--21},",
    "  doi = {https://doi.org/10.1000/a_b}, url = {https://example.org/a%20b_c},",
    "  keywords = {planning, towers},",
    "  custom = {a {b {c}} d}, zoterotype = {magazineArticle}",
    "}"
  )

  expect_equal(nrow(refs), 1)
  expect_equal(refs$citation_key, "doe2020")
  expect_equal(refs$item_type, "magazineArticle")
  expect_equal(refs$source_type, "Article")
  expect_equal(refs$title, "The <span class=\"nocase\">DNA</span> of \u00f6ther, quoted towers")
  expect_equal(refs$publication_title, "Journal of Towers and Planning")
  expect_equal(refs$date, "2020-03")
  expect_equal(refs$issue, "4")
  expect_equal(refs$pages, "10-21")
  expect_equal(refs$doi, "10.1000/a_b")
  expect_equal(refs$url, "https://example.org/a%20b_c")
  expect_equal(refs$tags, list(c("planning", "towers")))
  expect_equal(other_values(refs, "custom"), "a b c d")
  expect_equal(refs$creators[[1]]$family, c("Doe", "van der Roe", NA, "Smith"))
  expect_equal(refs$creators[[1]]$given, c("Jane", "Richard", NA, "John, Jr."))
  expect_equal(refs$creators[[1]]$literal, c(NA, NA, "Tower Group, London", NA))
})

test_that("BibLaTeX names are read", {
  refs <- read_bib(
    "@inproceedings{a, title={A}, booktitle={B}, date={2020-05-01}, location={Prague},",
    "  eventtitle={C}, language={english and czech}}",
    "@online{b, title={W}, urldate={2026-12-29}}"
  )
  expect_equal(refs$item_type, c("conferencePaper", "webpage"))
  expect_equal(refs$publication_title[1], "B")
  expect_equal(refs$date[1], "2020-05-01")
  expect_equal(refs$place[1], "Prague")
  expect_equal(refs$conference_name[1], "C")
  expect_equal(refs$language[1], "en; cs")
  expect_equal(refs$access_date[2], "2026-12-29")
})

test_that("the kind of a thesis is kept", {
  refs <- read_bib(
    "@phdthesis{a, title={A}, school={U}}", "@mastersthesis{b, title={B}, type={Diploma thesis}}"
  )
  expect_equal(refs$item_type, rep("thesis", 2))
  expect_equal(refs$type, c("PhD thesis", "Diploma thesis"))
  expect_equal(refs$publisher[1], "U")
})

test_that("the meaning of number depends on the type", {
  refs <- read_bib(
    "@article{a, number={1}}", "@book{b, number={2}}", "@techreport{c, number={3}}"
  )
  expect_equal(refs$issue, c("1", NA, NA))
  expect_equal(refs$series_number, c(NA, "2", NA))
  expect_equal(refs$number, c(NA, NA, "3"))
})

test_that("repeated fields, unknown types and missing keys lose nothing", {
  expect_warning(
    refs <- read_bib("@strange{a, title={One}, title={Two}}", "@misc{title={Three}}"), "strange"
  )
  expect_equal(refs$title, c("One", "Three"))
  expect_equal(other_values(refs, "title"), "Two")
  expect_equal(refs$citation_key, c("a", NA))
})

test_that("a year next to another date is kept", {
  refs <- read_bib("@misc{a, date={2020-01}, year={2019}}", "@misc{b, date={2020-01}, year={2020}}")
  expect_equal(refs$date, c("2020-01", "2020-01"))
  expect_equal(other_values(refs, "year"), "2019")
  expect_equal(nrow(refs$other[[2]]), 0)
})

test_that("unbalanced braces are reported with the entry", {
  expect_error(read_bib("@misc{a, title={A}}", "@misc{b, title={B}", "@misc{c, title={C}}"), "@misc\\{b")
})

test_that("LaTeX is converted to UTF-8", {
  expect_equal(
    from_latex(c(
      "T{\\\"o}wers, \\v{c}aj, \\v caj, na\\\"{\\i}ve, \\'{\\i}, {\\ss}, \\o{} x",
      "{Whole title}", "1--2 ``q'' \\& 5\\%", "\\foo{x} y", "wrapped\n   line", "a\n\nb"
    )),
    c(
      "T\u00f6wers, \u010daj, \u010daj, na\u00efve, \u00ed, \u00df, \u00f8 x",
      "Whole title", "1\u20132 \u201cq\u201d & 5%", "\\foo{x} y", "wrapped line", "a\n\nb"
    )
  )
})
