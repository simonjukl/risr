# Cleaning of single values, common to all formats.

# Dates ------------------------------------------------------------------------

month_pattern <- str_c(
  "(?i:(jan)(?:uary)?|(feb)(?:ruary)?|(mar)(?:ch)?|(apr)(?:il)?|(may)|(jun)e?|",
  "(jul)y?|(aug)(?:ust)?|(sep)(?:t(?:ember)?)?|(oct)(?:ober)?|(nov)(?:ember)?|",
  "(dec)(?:ember)?)\\.?"
) |>
  str_replace_all("\\((\\w{3})\\)", "\\1")

month_number <- function(x) {
  str_pad(match(str_to_lower(str_sub(x, 1, 3)), str_to_lower(month.abb)), 2, pad = "0")
}

# Join parts of a date to YYYY, YYYY-MM or YYYY-MM-DD.
iso_date <- function(year, month = NA, day = NA) {
  month <- str_pad(na_if(month, ""), 2, pad = "0")
  day <- str_pad(na_if(day, ""), 2, pad = "0")
  date <- case_when(
    is.na(month) ~ year,
    is.na(day) ~ str_c(year, "-", month),
    .default = str_c(year, "-", month, "-", day)
  )
  # Fill in the missing parts only to check that the date exists.
  is_real <- !is.na(as.Date(str_c(date, str_sub("0000-01-01", str_length(date) + 1)), "%Y-%m-%d"))
  if_else(is_real, date, NA)
}

# Dates in words and numbers as YYYY-MM-DD. The result is NA for all that would
# lose something, such as "2003 Mar-Apr" or "Winter 2010".
parse_date <- function(x) {
  m <- month_pattern
  day <- "(\\d{1,2})"
  year <- "(\\d{4})"

  ymd <- str_match(x, str_c("^", year, "(?:[-/]", day, "(?:[-/]", day, ")?)?$"))
  year_first <- str_match(x, str_c("^", year, " ?(", m, ")(?: ", day, ")?$"))
  month_first <- str_match(x, str_c("^(", m, ")(?: ", day, ",)? ?", year, "$"))
  day_first <- str_match(x, str_c("^", day, "\\.? (", m, ") ", year, "$"))

  coalesce(
    iso_date(ymd[, 2], ymd[, 3], ymd[, 4]),
    iso_date(year_first[, 2], month_number(year_first[, 3]), year_first[, 4]),
    iso_date(month_first[, 4], month_number(month_first[, 2]), month_first[, 3]),
    iso_date(day_first[, 4], month_number(day_first[, 3]), day_first[, 2])
  )
}

# A date that cannot be parsed stays as it is.
clean_date <- function(x) coalesce(parse_date(x), x)

# Pages ------------------------------------------------------------------------

# PubMed shortens the last page: 351-4 means 351-354.
expand_pages <- function(x) {
  str_replace_all(x, "\\b[A-Za-z]*\\d+-\\d+\\b", \(range) {
    parts <- str_match(range, "^([A-Za-z]*)(\\d+)-(\\d+)$")
    missing_digits <- pmax(str_length(parts[, 3]) - str_length(parts[, 4]), 0)
    if_else(
      missing_digits > 0,
      str_c(
        parts[, 2], parts[, 3], "-",
        parts[, 2], str_sub(parts[, 3], 1, missing_digits), parts[, 4]
      ),
      range
    )
  })
}

join_pages <- function(first, last) {
  if_else(is.na(last) | first == last, first, str_c(first, "-", last))
}

# Identifiers ------------------------------------------------------------------

clean_doi <- function(x) {
  str_remove(x, "^(?i)(https?://(dx\\.)?doi\\.org/|doi:\\s*)")
}

# One field can have several ISSN and ISBN, with notes such as (ISSN) or (Print).
# ISSN has 8 digits, ISBN 10 or 13. Returns one row per number. What is not a
# number is kept as the original value for the column `other`.
split_serials <- function(fields) {
  numbers <- fields |>
    mutate(serial = str_extract_all(.data$value, "\\d[\\dXx-]{6,16}")) |>
    unnest("serial") |>
    mutate(
      digits = str_to_upper(str_remove_all(.data$serial, "-")),
      field = case_when(
        str_length(.data$digits) == 8 ~ "issn",
        str_length(.data$digits) %in% c(10, 13) ~ "isbn"
      )
    ) |>
    filter(!is.na(.data$field)) |>
    distinct(.data$record, .data$digits, .keep_all = TRUE)

  has_note <- fields$value |>
    str_remove_all("\\d[\\dXx-]{6,16}|(?i)\\((issn|isbn)\\)|[;,\\s]") != ""

  numbers |>
    mutate(value = if_else(
      .data$field == "issn",
      str_c(str_sub(.data$digits, 1, 4), "-", str_sub(.data$digits, 5, 8)),
      .data$serial
    )) |>
    select(!c("serial", "digits")) |>
    bind_rows(mutate(fields[has_note, ], field = "other"))
}

# Languages --------------------------------------------------------------------

# Every database writes languages differently: eng, English, en.
clean_language <- function(x) {
  code <- language_map$code[match(str_to_lower(x), language_map$name)]
  coalesce(code, x)
}

split_languages <- function(fields) {
  fields |>
    separate_longer_delim("value", regex("\\s*;\\s*")) |>
    mutate(value = clean_language(.data$value))
}

# Names ------------------------------------------------------------------------

# "Family, Given" is a person, a name without a comma is an institution. The comma
# in "Family," says that it is a person without a given name.
parse_names <- function(x) {
  is_person <- str_detect(x, ",")
  parts <- str_split_fixed(x, "\\s*,\\s*", 2)
  tibble(
    family = if_else(is_person, na_if(parts[, 1], ""), NA),
    given = if_else(is_person, na_if(parts[, 2], ""), NA),
    literal = if_else(is_person, NA, x)
  )
}

format_names <- function(family, given, literal) {
  person <- str_c(coalesce(family, ""), ", ", coalesce(given, ""))
  if_else(is.na(literal), str_trim(person), literal)
}
