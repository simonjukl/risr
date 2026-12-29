# RIS: every line is a tag of two characters, two spaces, a hyphen and a value.

ris_pattern <- "^[A-Z][A-Z0-9]  -( |$)"

parse_ris <- function(lines, file) {
  fields <- lines |>
    split_fields(ris_pattern, start = "TY", separator = "\n", file = file) |>
    filter(.data$tag != "ER") |>
    read_ris_notes()

  types <- read_ris_types(fields, file)
  fields <- filter(fields, !.data$tag %in% "TY", !.data$field %in% c("item_type", "source_type"))

  creators <- read_ris_creators(fields, types)
  creator_tags <- creator_map$tag[creator_map$format == "ris"]

  fields |>
    filter(!.data$tag %in% creator_tags, !.data$field %in% "creator") |>
    read_ris_values() |>
    build_refs(types, creators, "ris")
}

# Notes ------------------------------------------------------------------------

# Data that RIS does not know are written as "N1  - field: value". Here they are
# put back. Other notes stay in `other` as "note".
read_ris_notes <- function(fields) {
  own_names <- c(field_names, "item_type", "source_type", "creator")
  note <- str_match(fields$value, regex("^([A-Za-z][\\w-]*): (.+)$", dotall = TRUE))
  is_note <- fields$tag == "N1"
  has_name <- is_note & !is.na(note[, 2])
  # An unknown item type would break the table, so it stays a plain note.
  has_name <- has_name &
    (!note[, 2] %in% "item_type" | note[, 3] %in% item_types$item_type)

  fields <- fields |>
    mutate(
      field = case_when(
        has_name & note[, 2] %in% own_names ~ note[, 2],
        is_note ~ "other"
      ),
      tag = case_when(has_name ~ note[, 2], is_note ~ "note", .default = .data$tag),
      value = if_else(has_name, note[, 3], .data$value)
    )
  fields
}

# Types ------------------------------------------------------------------------

read_ris_types <- function(fields, file) {
  first_value <- function(name) {
    rows <- filter(fields, .data$field %in% name) |> distinct(.data$record, .keep_all = TRUE)
    rows$value[match(types$record, rows$record)]
  }

  types <- filter(fields, .data$tag == "TY") |>
    select("record", type = "value") |>
    mutate(type = na_if(.data$type, ""))

  # Scopus exports broken names: label.ris.referenceType.CONFERENCE_REVIEW.p
  short_type <- types$type |>
    str_remove("^label\\.ris\\.referenceType\\.") |>
    str_remove("\\.[a-z]+$")

  known_type <- first_value("item_type")
  item_type <- translate_types(short_type, "ris")
  item_type[!is.na(known_type)] <- known_type[!is.na(known_type)]
  item_type <- warn_unknown_types(types$type, item_type, file)

  types |>
    mutate(
      item_type = if_else(
        is.na(known_type) & .data$record %in% find_wos_chapters(fields),
        "bookSection", .env$item_type
      ),
      source_type = coalesce(first_value("source_type"), .data$type)
    ) |>
    select("record", "item_type", "source_type")
}

# Web of Science marks chapters as books. The title of a chapter differs from the
# title of the book (T2).
find_wos_chapters <- function(fields) {
  is_wos <- fields$tag == "AN" & str_starts(fields$value, "WOS:")
  books <- intersect(
    fields$record[is_wos],
    fields$record[fields$tag == "TY" & fields$value == "BOOK"]
  )
  titles <- fields |>
    filter(.data$record %in% books, .data$tag %in% c("TI", "T2")) |>
    mutate(value = clean_text(.data$value)) |>
    filter(n_distinct(.data$value) > 1, .by = "record")
  unique(titles$record)
}

# Creators ---------------------------------------------------------------------

read_ris_creators <- function(fields, types) {
  named <- find_creators(filter(fields, is.na(.data$field)), types, "ris")
  named <- bind_cols(select(named, "record", "role"), parse_names(named$value))

  # Creators that RIS cannot express are all in notes, see write_ris_creators().
  notes <- filter(fields, .data$field %in% "creator")
  parts <- str_split_fixed(notes$value, fixed(" | "), 4)
  parts[parts == ""] <- NA
  noted <- tibble(
    record = notes$record,
    role = parts[, 1], family = parts[, 2], given = parts[, 3], literal = parts[, 4]
  )

  bind_rows(filter(named, !.data$record %in% noted$record), noted)
}

# Values -----------------------------------------------------------------------

read_ris_values <- function(fields) {
  # A field from a note replaces the shortened version in the standard tag.
  noted <- filter(fields, .data$field %in% field_names)
  fields <- filter(fields, !.data$field %in% field_names)

  is_tag <- function(...) is.na(fields$field) & fields$tag %in% c(...)
  special <- is_tag("SN", "LA", "SP", "EP", "DA", "Y1", "PY", "KW", "DE")

  accession <- filter(fields, .data$tag == "AN")
  extra_id <- str_match(fields$value, "^(PMID|PMCID): (\\S+)$")

  plain <- fields |>
    mutate(
      field = case_when(
        !is.na(.data$field) ~ .data$field,
        # EBSCO repeats the accession number as ID, it is not a citation key.
        .data$tag == "ID" &
          str_c(.data$record, .data$value) %in% str_c(accession$record, accession$value) ~ "other",
        .data$tag == "M2" & !is.na(extra_id[, 2]) ~ str_to_lower(extra_id[, 2]),
        .data$tag == "M2" ~ "extra"
      ),
      value = case_when(
        .data$tag == "M2" & !is.na(extra_id[, 2]) ~ extra_id[, 3],
        .data$tag == "DO" ~ clean_doi(.data$value),
        .data$tag == "Y2" ~ read_ris_date(.data$value),
        .default = .data$value
      )
    )

  bind_rows(
    plain[!special, ],
    split_serials(fields[is_tag("SN"), ]),
    split_languages(fields[is_tag("LA"), ]),
    # EndNote puts all keywords into one field with several lines.
    separate_longer_delim(fields[is_tag("KW", "DE"), ], "value", "\n"),
    read_ris_pages(fields[is_tag("SP", "EP"), ]),
    choose_ris_date(fields[is_tag("DA", "Y1", "PY"), ])
  ) |>
    filter(!str_c(.data$record, .data$field) %in% str_c(noted$record, noted$field)) |>
    bind_rows(noted)
}

read_ris_pages <- function(fields) {
  # EBSCO writes N.PAG when the pages are not known.
  fields <- filter(fields, .data$value != "N.PAG", .data$value != "")
  first_rows <- distinct(fields, .data$record, .data$tag, .keep_all = TRUE)
  first <- filter(first_rows, .data$tag == "SP")
  last <- filter(first_rows, .data$tag == "EP")
  last_page <- last$value[match(first$record, last$record)]

  pages <- first |>
    mutate(
      # Without the last page, SP can be also the number of pages of a book.
      field = if_else(is.na(last_page), NA, "pages"),
      value = join_pages(.data$value, last_page)
    )

  used <- c(first$position, last$position[last$record %in% first$record])
  bind_rows(pages, filter(fields, !.data$position %in% used))
}

# RIS dates have the form YYYY/MM/DD/other information.
split_ris_date <- function(x) {
  parts <- str_match(x, "^(\\d{4})(?:/(\\d{0,2}))?(?:/(\\d{0,2}))?(?:/(.*))?$")
  tibble(
    year = parts[, 2],
    iso = iso_date(parts[, 2], parts[, 3], parts[, 4]),
    rest = if_else(is.na(parts[, 2]), x, na_if(str_trim(parts[, 5]), ""))
  )
}

read_ris_date <- function(x) {
  date <- split_ris_date(x)
  if_else(is.na(date$rest), date$iso, str_c(date$iso, " ", date$rest)) |>
    coalesce(x)
}

# The year is in PY, the full date in DA or Y1. Web of Science has only a month
# and a day in DA. EBSCO invents the first day of the month, so when the rest of
# the field has the date in words (2026/06/01/Jun2026), it is more reliable.
choose_ris_date <- function(fields) {
  years <- filter(fields, .data$tag == "PY") |> distinct(.data$record, .keep_all = TRUE)
  py <- str_extract(years$value[match(fields$record, years$record)], "\\d{4}")
  parts <- split_ris_date(fields$value)
  year <- coalesce(parts$year, py)
  rest <- parts$rest
  short_year <- str_match(rest, str_c("^", month_pattern, " ?(\\d{2})$"))[, 2]

  text <- case_when(
    is.na(rest) ~ parts$iso,
    !is.na(parse_date(rest)) ~ parse_date(rest),
    # A date in numbers only repeats the first part of the field.
    !is.na(parts$year) & str_detect(rest, "^[\\d\\s/.-]+$") ~ parts$iso,
    !is.na(short_year) & short_year == str_sub(year, 3) ~ str_sub(parts$iso, 1, 7),
    str_detect(rest, coalesce(year, "\\d{4}")) ~ rest,
    .default = clean_date(str_c(year, " ", rest))
  ) |>
    coalesce(fields$value)

  dates <- fields |>
    mutate(
      text = .env$text,
      # Without PY, any date fits.
      fits = str_detect(.data$text, coalesce(py, ".")),
      order = match(.data$tag, c("DA", "Y1", "PY"))
    ) |>
    arrange(.data$record, !.data$fits, .data$order, .data$position) |>
    mutate(
      chosen = first(.data$text),
      # Nothing is lost when the chosen date says the same or more.
      is_repeated = str_starts(.data$chosen, fixed(.data$text)) |
        .data$text == str_extract(.data$chosen, "\\d{4}"),
      rank = row_number(),
      .by = "record"
    ) |>
    filter(.data$rank == 1 | !coalesce(.data$is_repeated, FALSE)) |>
    mutate(
      field = if_else(.data$rank == 1, "date", "other"),
      value = if_else(.data$rank == 1, .data$text, .data$value)
    )

  select(dates, all_of(names(fields)))
}

