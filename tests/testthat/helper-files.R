# Save lines to a temporary file, by default with Unix line endings.
write_test_file <- function(..., ext = ".ris", sep = "\n", env = parent.frame()) {
  file <- withr::local_tempfile(fileext = ext, .local_envir = env)
  text <- paste0(paste(c(...), collapse = sep), sep)
  writeBin(charToRaw(enc2utf8(text)), file)
  file
}

read_test <- function(..., ext = ".ris", sep = "\n") {
  read_refs(write_test_file(..., ext = ext, sep = sep))
}

other_values <- function(refs, field) {
  other <- refs$other[[1]]
  other$value[other$field == field]
}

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
