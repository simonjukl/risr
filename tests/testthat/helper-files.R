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
