# PubMed: tags have up to four characters, long values continue on lines that
# start with spaces.

parse_nbib <- function(lines, file) {
  fields <- lines |>
    split_fields("^[A-Z][A-Z0-9 ]{3}- ", start = "PMID", separator = " ", file = file) |>
    mutate(field = NA_character_)

  types <- read_nbib_types(fields, file)
  fields <- filter(fields, .data$tag != "PT")

  creators <- read_nbib_creators(fields, types)
  creator_tags <- creator_map$tag[creator_map$format == "nbib"]

  fields |>
    drop_short_names() |>
    add_author_names() |>
    filter(!.data$tag %in% creator_tags) |>
    read_nbib_values() |>
    build_refs(types, creators, "nbib")
}

# A record has several publication types. All are kept in `source_type`, as they
# also show, for example, randomized controlled trials.
read_nbib_types <- function(fields, file) {
  map <- filter(type_map, .data$format == "nbib", .data$read)

  types <- fields |>
    summarise(
      source_type = na_if(str_flatten(.data$value[.data$tag == "PT"], "; "), ""),
      type_row = suppressWarnings(min(match(.data$value[.data$tag == "PT"], map$type), na.rm = TRUE)),
      in_journal = any(.data$tag == "JT"),
      .by = "record"
    ) |>
    mutate(
      item_type = map$item_type[if_else(is.finite(.data$type_row), .data$type_row, NA)],
      item_type = if_else(
        is.na(.data$item_type) & .data$in_journal, "journalArticle", .data$item_type
      )
    )

  types$item_type <- warn_unknown_types(types$source_type, types$item_type, file)
  select(types, "record", "item_type", "source_type")
}

# FAU has full names, AU the same names with initials. AU is used only when the
# full names are missing.
read_nbib_creators <- function(fields, types) {
  full <- find_creators(fields, types, "nbib") |>
    mutate(value = if_else(.data$tag == "CN" | str_detect(.data$value, ","), .data$value, str_c(.data$value, ",")))
  has_full <- unique(fields$record[fields$tag == "FAU"])

  short <- fields |>
    filter(.data$tag == "AU", !.data$record %in% has_full) |>
    mutate(
      value = str_replace(.data$value, "^(.+) (\\p{Lu}+)$", "\\1, \\2"),
      value = if_else(str_detect(.data$value, ","), .data$value, str_c(.data$value, ",")),
      role = primary_role(types$item_type[.data$record])
    )

  creators <- bind_rows(full, short) |>
    arrange(.data$record, .data$position)
  names <- parse_names(creators$value) |>
    mutate(
      # The name of an institution can have a comma.
      is_group = creators$tag == "CN",
      family = if_else(.data$is_group, NA, .data$family),
      given = if_else(.data$is_group, NA, .data$given),
      literal = if_else(.data$is_group, creators$value, .data$literal)
    ) |>
    select(!"is_group")
  bind_cols(select(creators, "record", "role"), names)
}

# Drop AU when it says nothing more than FAU: "Doe JM" and "Doe, Jane Mary".
drop_short_names <- function(fields) {
  is_full <- fields$tag == "FAU"
  names <- parse_names(fields$value[is_full])
  initials <- str_remove_all(coalesce(names$given, ""), "(?<=\\p{L})\\p{Ll}+|[^\\p{L}]")
  expected <- str_trim(str_c(coalesce(names$family, names$literal), " ", initials))
  known <- str_c(fields$record[is_full], clean_text(expected))

  has_full <- fields$record %in% fields$record[is_full]
  is_repeated <- fields$tag == "AU" &
    (!has_full | str_c(fields$record, clean_text(fields$value)) %in% known)
  fields[!is_repeated, ]
}

# Affiliations and ORCID follow their author. The name is added to them, so that
# the link is not lost.
add_author_names <- function(fields) {
  fields |>
    mutate(author = if_else(.data$tag %in% c("FAU", "CN"), .data$value, NA)) |>
    group_by(.data$record) |>
    fill("author") |>
    ungroup() |>
    mutate(value = if_else(
      .data$tag %in% c("AD", "AUID") & !is.na(.data$author),
      str_c(.data$author, ": ", .data$value),
      .data$value
    )) |>
    select(!"author")
}

read_nbib_values <- function(fields) {
  # LID and AID have several identifiers, only the one with [doi] is a DOI.
  is_doi <- str_detect(fields$value, fixed("[doi]"))
  is_serial <- fields$tag %in% c("IS", "ISBN")

  fields |>
    mutate(
      field = if_else(.data$tag %in% c("AID", "LID") & !is_doi, "other", .data$field),
      value = case_when(
        .data$tag %in% c("AID", "LID") & is_doi ~ str_remove(.data$value, "\\s*\\[doi\\]"),
        .data$tag == "DP" ~ clean_date(.data$value),
        .data$tag == "PG" ~ expand_pages(.data$value),
        .data$tag == "LA" ~ clean_language(.data$value),
        .default = .data$value
      )
    ) |>
    filter(!is_serial) |>
    bind_rows(split_serials(fields[is_serial, ]))
}
