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
    filter(!(is.na(.data$field) & .data$tag %in% creator_tags), !.data$field %in% "creator") |>
    read_ris_values() |>
    build_refs(types, creators, "ris")
}

# Extra and notes --------------------------------------------------------------

# Data that RIS does not know are written as "M2  - field: value", which Zotero
# imports into the field Extra. Every value has one line there, so line breaks are
# replaced by a mark.
line_mark <- " \u00b6 "
id_pattern <- "^(PMID|PMCID): (\\S+)$"

# Here the data are put back. They can be also in notes (N1), which older versions
# wrote. Other notes stay in `other` as "note", other lines of M2 are in `extra`.
read_ris_notes <- function(fields) {
  # Zotero exports Extra as one field with several lines.
  fields <- bind_rows(
    filter(fields, .data$tag != "M2"),
    separate_longer_delim(filter(fields, .data$tag == "M2"), "value", "\n")
  ) |>
    arrange(.data$position)

  own_names <- c(field_names, "item_type", "source_type", "creator")
  note <- str_match(fields$value, regex("^([A-Za-z][\\w-]*): (.+)$", dotall = TRUE))
  is_note <- fields$tag == "N1"
  is_extra <- fields$tag == "M2" & !str_detect(fields$value, id_pattern)
  has_name <- (is_note | is_extra) & !is.na(note[, 2])
  # An unknown item type would break the table, so it stays a plain note.
  has_name <- has_name &
    (!note[, 2] %in% "item_type" | note[, 3] %in% item_types$item_type)
  value <- if_else(is_extra, str_replace_all(note[, 3], fixed(line_mark), "\n"), note[, 3])

  fields |>
    mutate(
      field = case_when(
        has_name & note[, 2] %in% own_names ~ note[, 2],
        has_name | is_note ~ "other"
      ),
      tag = case_when(has_name ~ note[, 2], is_note ~ "note", .default = .data$tag),
      value = if_else(has_name, .env$value, .data$value)
    ) |>
    join_plain_extra(is_extra & !has_name)
}

join_plain_extra <- function(fields, is_plain) {
  lines <- fields[is_plain & fields$value != "", ] |>
    mutate(value = str_flatten(.data$value, "\n"), .by = "record") |>
    distinct(.data$record, .keep_all = TRUE)
  arrange(bind_rows(fields[!is_plain, ], lines), .data$position)
}

# One line for a value that RIS does not know. A note is used only for what could
# not be read back from Extra.
write_ris_extra <- function(lines) {
  is_safe <- str_detect(lines$name, "^[A-Za-z][\\w-]*$") &
    !lines$name %in% c("PMID", "PMCID") &
    !str_detect(lines$value, fixed(line_mark))
  one_line <- str_replace_all(lines$value, "\n", line_mark)
  mutate(
    lines,
    tag = if_else(is_safe, "M2", "N1"),
    value = str_c(.data$name, ": ", if_else(is_safe, one_line, .data$value))
  )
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

  # Creators that RIS cannot express are all in Extra, see write_ris().
  notes <- filter(fields, .data$field %in% "creator")
  parts <- str_split_fixed(notes$value, "\\s*\\|\\s*", 4)
  parts[parts == ""] <- NA
  noted <- tibble(
    record = notes$record,
    role = parts[, 1], family = parts[, 2], given = parts[, 3], literal = parts[, 4]
  )

  bind_rows(filter(named, !.data$record %in% noted$record), noted)
}

# Values -----------------------------------------------------------------------

read_ris_values <- function(fields) {
  noted <- filter(fields, .data$field %in% field_names) |> mutate(is_own = TRUE)
  fields <- filter(fields, !.data$field %in% field_names)

  is_tag <- function(...) is.na(fields$field) & fields$tag %in% c(...)
  special <- is_tag("SN", "LA", "SP", "EP", "DA", "Y1", "PY", "KW", "DE")

  accession <- filter(fields, .data$tag == "AN")
  # Scopus has the PMID in C2, which has other meanings elsewhere.
  scopus <- fields$record[fields$tag == "DB" & fields$value == "Scopus"]
  is_pmid <- fields$record %in% scopus & str_detect(fields$value, "^\\d{1,8}$")
  extra_id <- str_match(fields$value, id_pattern)

  plain <- fields |>
    mutate(
      field = case_when(
        !is.na(.data$field) ~ .data$field,
        # EBSCO repeats the accession number as ID, it is not a citation key.
        .data$tag == "ID" &
          str_c(.data$record, .data$value) %in% str_c(accession$record, accession$value) ~ "other",
        .data$tag == "C2" & !is_pmid ~ "other",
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

# Writing ----------------------------------------------------------------------

# Returns the lines of the file. The standard tags are written first and read
# back. What they did not keep is then added to Extra.
write_ris <- function(refs) {
  lines <- standard_ris_lines(refs)
  written <- parse_ris(format_ris(lines), "the new file")
  values <- long_values(refs)
  unwritten <- find_unwritten(values, written)

  # These tags would be read as another field, so the line in Extra is enough.
  is_misleading <- lines$tag %in% c("SN", "ID") |
    lines$tag == "SP" & lines$field == "pages" | lines$field == "extra"
  is_unwritten <- str_c(lines$record, lines$field) %in% str_c(unwritten$record, unwritten$field)
  lines <- lines[!(is_misleading & is_unwritten), ]

  notes <- unwritten |>
    filter(.data$field %in% c(field_names, "item_type", "source_type")) |>
    mutate(name = .data$field)
  creators <- refs$creators |>
    stack_records() |>
    filter(.data$record %in% unwritten$record[unwritten$field == "creators"]) |>
    mutate(
      across(!"record", \(x) coalesce(x, "")),
      field = "creators", name = "creator",
      value = str_c(.data$role, .data$family, .data$given, .data$literal, sep = " | ")
    )

  added <- write_ris_extra(bind_rows(notes, creators)) |> mutate(order = 2000)
  lines <- bind_rows(lines, added) |>
    select("record", "field", "tag", "value", "order")
  text <- format_ris(lines)
  warn_unwritten(find_unwritten(values, parse_ris(text, "the new file")))
  text
}

# One row per line with `order` of the lines within a record.
standard_ris_lines <- function(refs) {
  type <- choose_type(refs, "ris")
  read_type <- translate_types(type, "ris")
  records <- seq_len(nrow(refs))

  types <- bind_rows(
    tibble(record = records, field = "type", tag = "TY", value = type, order = -2),
    # The exact type is needed already when the standard tags are read back.
    tibble(
      record = records, field = "item_type", tag = "M2",
      value = if_else(
        coalesce(read_type == refs$item_type, FALSE), NA, str_c("item_type: ", refs$item_type)
      ),
      order = 2000
    )
  )

  creators <- stack_records(refs$creators) |>
    mutate(
      field = "creators",
      role = if_else(
        .data$role == primary_role(refs$item_type[.data$record]), "primary", .data$role
      ),
      value = format_names(.data$family, .data$given, .data$literal),
      order = -1
    ) |>
    inner_join(
      filter(creator_map, .data$format == "ris", .data$write) |> select("role", "tag"),
      join_by("role")
    )

  tags <- tibble(
    record = rep(records, lengths(refs$tags)),
    field = "tags", tag = "KW", value = as.character(unlist(refs$tags)), order = 1000
  )

  other <- stack_records(refs$other, empty_other) |>
    mutate(name = .data$field, field = "other", order = 3000) |>
    write_ris_extra()

  bind_rows(types, creators, standard_ris_values(refs), tags, other) |>
    filter(!is.na(.data$value)) |>
    select("record", "field", "tag", "value", "order")
}

standard_ris_values <- function(refs) {
  values <- find_tags(refs, "ris") |> filter(!is.na(.data$tag))

  pages <- filter(values, .data$field == "pages")
  range <- str_match(pages$value, "^([^-]+)-([^-]+)$")
  dates <- filter(values, .data$field == "date")
  # Zotero would join the lines of one field, so each has its own.
  extra <- filter(values, .data$field == "extra") |> separate_longer_delim("value", "\n")

  values |>
    filter(!.data$field %in% c("pages", "date", "extra")) |>
    mutate(value = case_when(
      .data$field == "access_date" ~ write_ris_date(.data$value),
      .data$field == "pmid" ~ str_c("PMID: ", .data$value),
      .data$field == "pmcid" ~ str_c("PMCID: ", .data$value),
      .default = .data$value
    )) |>
    bind_rows(
      extra,
      mutate(pages, value = coalesce(range[, 2], .data$value)),
      mutate(pages, tag = "EP", value = range[, 3], order = .data$order + 0.5),
      mutate(dates, tag = "PY", value = str_extract(.data$value, "\\d{4}"), order = .data$order - 0.5),
      mutate(dates, value = write_ris_date(.data$value))
    )
}

# YYYY/MM/DD/other information. Dates without a year cannot be written this way.
write_ris_date <- function(x) {
  parts <- str_match(x, "^(\\d{4})(?:-(\\d{2}))?(?:-(\\d{2}))?(?: (.+))?$")
  year <- str_extract(x, "\\d{4}")
  if_else(
    is.na(parts[, 2]),
    str_c(year, "///", x),
    str_c(
      parts[, 2], "/", coalesce(parts[, 3], ""), "/", coalesce(parts[, 4], ""), "/",
      coalesce(parts[, 5], "")
    )
  )
}

format_ris <- function(lines) {
  end <- tibble(record = unique(lines$record), tag = "ER", value = "\n", order = Inf)

  bind_rows(lines, end) |>
    arrange(.data$record, .data$order) |>
    mutate(
      # A line inside a value must not look like a new field.
      value = str_replace_all(.data$value, "\n(?=[A-Z][A-Z0-9]  -( |\n|$))", "\n "),
      line = str_c(.data$tag, "  - ", .data$value)
    ) |>
    pull("line") |>
    str_split("\n") |>
    list_c()
}
