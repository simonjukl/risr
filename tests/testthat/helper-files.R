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
