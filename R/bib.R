# BibTeX and BibLaTeX differ only in names of types and fields, so one reader
# knows the names of both.

bib_formats <- c("bibtex", "biblatex")

# These fields are not in LaTeX, a percent sign in an URL is only a percent sign.
verbatim_tags <- c("doi", "url")

parse_bib <- function(lines, file) {
  fields <- split_bib(str_flatten(lines, "\n"), file) |>
    read_bib_names()

  types <- read_bib_types(fields, file)
  creators <- read_bib_creators(fields, types)
  creator_tags <- creator_map$tag[creator_map$format %in% bib_formats]

  fields |>
    filter(
      !.data$tag %in% c("(type)", creator_tags),
      !.data$field %in% c("item_type", "source_type", "creators")
    ) |>
    read_bib_values(types) |>
    build_refs(types, creators, bib_formats)
}

# Structure of the file --------------------------------------------------------

# Returns one row per field with `record`, `position`, `tag` and `value`. The type
# and the key of an entry are in the rows "(type)" and "(key)".
#
# The text is split at the characters that are not inside braces or quotes. They
# are first replaced by control characters, which do not occur in texts.
split_bib <- function(text, file) {
  # Numbers of characters are faster than the characters themselves.
  char <- utf8ToInt(text)
  is_char <- \(x) char == utf8ToInt(x)
  depth <- cumsum(is_char("{") - is_char("}"))
  if (any(depth < 0) || depth[length(depth)] != 0) {
    abort(c(
      str_c("Braces in ", basename(file), " are not balanced."),
      i = str_c("Check the entry ", find_unbalanced(text), " and those near it.")
    ))
  }

  opens <- is_char("{") & depth == 1
  closes <- is_char("}") & depth == 0
  # Quotes count from the start of their entry.
  quotes <- cumsum(is_char("\"") & depth == 1)
  quotes <- quotes - c(0, quotes[opens])[cumsum(opens) + 1]
  is_top <- depth == 1 & quotes %% 2 == 0

  separators <- list(
    "\u001f" = is_top & is_char(","), "\u001d" = is_top & is_char("="),
    "\u001c" = is_top & is_char("#"), "\u001e" = opens | closes
  )
  marked <- reduce(names(separators), .init = char, \(char, separator) {
    replace(char, separators[[separator]], utf8ToInt(separator))
  })

  # Texts outside and inside of entries take turns.
  parts <- str_split_1(intToUtf8(marked), "\u001e")
  is_inside <- seq_along(parts) %% 2 == 0
  entries <- tibble(
    type = str_match(parts[!is_inside][seq_len(sum(is_inside))], "@\\s*(\\w+)\\s*$")[, 2],
    body = parts[is_inside]
  ) |>
    filter(!is.na(.data$type), !str_to_lower(.data$type) %in% c("comment", "preamble"))

  is_macro <- str_to_lower(entries$type) == "string"
  macros <- read_macros(split_entries(entries[is_macro, ]))
  split_entries(entries[!is_macro, ]) |>
    mutate(value = join_values(.data$value, macros))
}

# The first entry that starts inside of another one, or the last one.
find_unbalanced <- function(text) {
  entries <- str_split_1(text, "\n(?=\\s*@\\s*\\w+\\s*\\{)")
  is_wrong <- str_count(entries, fixed("{")) != str_count(entries, fixed("}"))
  str_extract(entries[is_wrong][1], "@[^,\n]*")
}

split_entries <- function(entries) {
  entries |>
    mutate(record = row_number()) |>
    separate_longer_delim("body", "\u001f") |>
    mutate(
      is_first = !duplicated(.data$record),
      parts = str_split_fixed(.data$body, "\u001d", 2),
      # The key is the only part without a name.
      is_key = .data$is_first & !str_detect(.data$body, "\u001d"),
      tag = if_else(.data$is_key, "(key)", str_trim(.data$parts[, 1])),
      value = str_trim(if_else(.data$is_key, .data$parts[, 1], .data$parts[, 2]))
    ) |>
    select("record", "tag", "value", "type", "is_first") |>
    add_types() |>
    filter(.data$tag != "") |>
    mutate(position = row_number())
}

add_types <- function(fields) {
  types <- filter(fields, .data$is_first) |>
    mutate(tag = "(type)", value = str_c("{", .data$type, "}"))
  bind_rows(types, fields) |>
    arrange(.data$record) |>
    select("record", "tag", "value")
}

# Abbreviations defined by @string. A later one can use the previous ones.
read_macros <- function(fields) {
  fields <- filter(fields, !str_starts(.data$tag, fixed("(")))
  months <- set_names(month.abb, str_to_lower(month.abb))
  reduce(seq_len(nrow(fields)), .init = months, \(macros, i) {
    macros[str_to_lower(fields$tag[i])] <- join_values(fields$value[i], macros)
    macros
  })
}

# A value is {text}, "text", a number or an abbreviation. More of them can be
# joined by #.
join_values <- function(value, macros) {
  is_joined <- str_detect(value, "\u001c")
  result <- clean_part(value, macros)
  result[is_joined] <- map_chr(
    str_split(value[is_joined], "\\s*\u001c\\s*"),
    \(parts) str_flatten(clean_part(parts, macros))
  )
  str_trim(result)
}

clean_part <- function(part, macros) {
  is_text <- str_detect(part, "^[{\"]")
  macro <- unname(macros[str_to_lower(part)])
  if_else(is_text, str_sub(part, 2, -2), coalesce(macro, part))
}

# Names of fields --------------------------------------------------------------

# Data that .bib does not know are in custom fields, see write_bib().
read_bib_names <- function(fields) {
  name <- str_to_lower(fields$tag)
  own <- str_match(name, "^zotero_(\\w+)$")[, 2]
  own[name == "zoterotype"] <- "item_type"
  own_names <- c(field_names, "item_type", "source_type", "creators")
  other <- str_match(fields$tag, "^other_(.+)_\\d+$")[, 2]

  map <- filter(field_map, .data$format %in% bib_formats, .data$read)
  creator_tags <- creator_map$tag[creator_map$format %in% bib_formats]
  known <- c(map$tag, creator_tags, "month", "day")

  fields |>
    mutate(
      field = case_when(
        own %in% own_names ~ own,
        !is.na(other) ~ "other"
      ),
      is_own = own %in% own_names,
      # Unknown names keep their case.
      tag = case_when(
        !is.na(other) ~ other,
        name %in% known ~ name,
        .default = .data$tag
      )
    )
}

read_bib_types <- function(fields, file) {
  entry_type <- filter(fields, .data$tag == "(type)")
  first_value <- function(name) {
    rows <- filter(fields, .data$field %in% name)
    rows$value[match(entry_type$record, rows$record)]
  }

  own_type <- first_value("item_type")
  own_type[!own_type %in% item_types$item_type] <- NA
  found_type <- coalesce(own_type, translate_types(str_to_lower(entry_type$value), bib_formats))

  tibble(
    record = entry_type$record,
    item_type = warn_unknown_types(entry_type$value, found_type, file),
    source_type = coalesce(from_latex(first_value("source_type")), entry_type$value)
  )
}

# Creators ---------------------------------------------------------------------

read_bib_creators <- function(fields, types) {
  named <- fields |>
    filter(is.na(.data$field)) |>
    find_creators(types, bib_formats) |>
    mutate(value = str_replace_all(.data$value, "\\s+", " ")) |>
    mutate(value = hide_groups(.data$value)) |>
    separate_longer_delim("value", regex(" and ", ignore_case = TRUE)) |>
    mutate(value = str_trim(.data$value)) |>
    filter(.data$value != "")
  named <- bind_cols(select(named, "record", "role"), parse_bib_names(named$value))

  # Creators that .bib cannot express are all in one custom field.
  own <- filter(fields, .data$field %in% "creators") |>
    mutate(value = from_latex(.data$value)) |>
    separate_longer_delim("value", "\n")
  parts <- str_split_fixed(own$value, "\\s*\\|\\s*", 4)
  parts[parts == ""] <- NA
  own <- tibble(
    record = own$record,
    role = parts[, 1], family = parts[, 2], given = parts[, 3], literal = parts[, 4]
  )

  bind_rows(filter(named, !.data$record %in% own$record), own)
}

# Inside of braces, spaces and commas do not separate anything. They are replaced
# by characters from the private use area until the names are split.
hide_groups <- function(x) {
  group <- "\\{(?:[^{}]|\\{(?:[^{}]|\\{[^{}]*\\})*\\})*\\}"
  str_replace_all(x, group, \(text) {
    str_replace_all(text, c(" " = "\ue010", "," = "\ue011", ";" = "\ue012"))
  })
}

show_groups <- function(x) {
  str_replace_all(x, c("\ue010" = " ", "\ue011" = ",", "\ue012" = ";"))
}

# "Family, Given", "Family, Jr., Given", "Given von Family" or {Institution}.
parse_bib_names <- function(x) {
  comma <- str_split_fixed(x, "\\s*,\\s*", 3)
  n_commas <- str_count(x, ",")
  words <- str_match(x, "^(.*?) ((?:\\p{Ll}[^ ]* )+[^ ]+|[^ ]+)$")
  is_group <- str_detect(x, "^\\{(?!\\\\).*\\}$") & !str_detect(x, "[ ,]") | x == "others"

  names <- tibble(
    family = case_when(
      is_group ~ NA,
      n_commas > 0 ~ comma[, 1],
      !is.na(words[, 3]) ~ words[, 3],
      .default = x
    ),
    given = case_when(
      is_group ~ NA,
      n_commas == 1 ~ comma[, 2],
      n_commas > 1 ~ str_c(comma[, 3], ", ", comma[, 2]),
      .default = words[, 2]
    ),
    literal = if_else(is_group, x, NA)
  )
  mutate(names, across(everything(), \(name) na_if(from_latex(show_groups(name)), "")))
}

# Values -----------------------------------------------------------------------

read_bib_values <- function(fields, types) {
  is_verbatim <- fields$tag %in% verbatim_tags & !fields$is_own
  is_title <- fields$tag == "title" | fields$field %in% "title"
  keywords <- fields$tag == "keywords" & !fields$is_own
  is_date <- fields$tag %in% c("year", "month", "day", "date") & !fields$is_own

  value <- fields$value
  is_text <- !is_verbatim & !keywords
  value[is_text] <- from_latex(value[is_text], protect = is_title[is_text])
  value[is_verbatim] <- str_replace_all(value[is_verbatim], "\\\\([_%&#$~])", "\\1")

  tag <- if_else(fields$is_own, "", fields$tag)
  values <- fields |>
    mutate(value = case_when(
      .env$tag == "doi" ~ clean_doi(.env$value),
      .env$tag == "pages" ~ str_replace_all(.env$value, "\\s*(--+|[\u2013\u2014])\\s*", "-"),
      .default = .env$value
    ))
  # These go through values one by one, so only the needed ones are taken.
  is_serial <- tag %in% c("issn", "isbn")
  is_language <- tag %in% c("language", "langid")
  values$value[is_serial] <- clean_serials(values$value[is_serial])
  values$value[is_language] <- read_bib_languages(values$value[is_language])

  bind_rows(
    values[!keywords & !is_date, ],
    split_keywords(values[keywords, ]),
    choose_bib_date(values[is_date, ]),
    default_thesis_types(fields, types)
  )
}

# Numbers without notes are unified, everything else stays as it is.
clean_serials <- function(x) {
  is_clean <- str_detect(x, "^(\\d[\\dXx-]{6,16}([;,]\\s*|\\s+|$))+$") %in% TRUE
  serials <- str_split(x[is_clean], "[;,\\s]+")
  x[is_clean] <- map_chr(serials, \(serial) {
    is_plain_issn <- str_detect(serial, "^\\d{7}[\\dXx]$")
    serial[is_plain_issn] <- str_replace(serial[is_plain_issn], "^(.{4})", "\\1-")
    str_flatten(unique(serial[serial != ""]), "; ")
  })
  x
}

read_bib_languages <- function(x) {
  convert_unique(x, \(value) {
    language <- str_split_1(value, "\\s*(;|,|\\band\\b)\\s*")
    str_flatten(clean_language(language), "; ")
  })
}

# Convert every different value only once.
convert_unique <- function(x, convert) {
  values <- unique(x)
  map_chr(values, convert)[match(x, values)]
}

# Keywords are separated by commas, some databases use semicolons. A keyword that
# has one of them is in braces.
split_keywords <- function(fields) {
  hidden <- hide_groups(str_replace_all(fields$value, "\\s*\n\\s*", " "))
  separator <- if_else(str_detect(hidden, ";"), ";", ",")
  fields |>
    mutate(value = str_split(.env$hidden, .env$separator)) |>
    unnest("value") |>
    mutate(value = str_trim(from_latex(show_groups(str_trim(.data$value)))))
}

# BibLaTeX has the date in one field, BibTeX in the year, month and day.
choose_bib_date <- function(fields) {
  wide <- fields |>
    distinct(.data$record, .data$tag, .keep_all = TRUE) |>
    select("record", "tag", "value") |>
    pivot_wider(names_from = "tag", values_from = "value")
  wide[setdiff(c("date", "year", "month", "day"), names(wide))] <- NA_character_

  month_name <- if_else(
    str_detect(wide$month, "^\\d{1,2}$"), month.abb[suppressWarnings(as.integer(wide$month))],
    wide$month
  )
  parts <- str_c(
    wide$year,
    if_else(is.na(month_name), "", str_c(" ", month_name)),
    if_else(is.na(wide$day), "", str_c(" ", wide$day))
  )
  date <- coalesce(wide$date, clean_date(parts))

  chosen <- tibble(record = wide$record, tag = "date", field = "date", value = date)
  # A month without a year, or a year next to a different date, is not lost.
  used <- if_else(
    is.na(wide$date), !is.na(wide$year), str_sub(wide$date, 1, 4) == wide$year
  )
  leftover <- filter(
    fields, .data$tag != "date", !.data$record %in% wide$record[used %in% TRUE]
  ) |>
    mutate(field = "other")
  bind_rows(filter(chosen, !is.na(.data$value)), leftover) |>
    mutate(is_own = FALSE, position = coalesce(.data$position, 0L))
}

# The kind of a thesis is only in the type of the entry.
default_thesis_types <- function(fields, types) {
  defaults <- c(phdthesis = "PhD thesis", mastersthesis = "Master's thesis")
  tibble(
    record = types$record, position = 0L, tag = "type", field = "type", is_own = FALSE,
    value = unname(defaults[str_to_lower(types$source_type)])
  ) |>
    filter(
      !is.na(.data$value),
      !.data$record %in% fields$record[fields$tag == "type" | fields$field %in% "type"]
    )
}

# Writing ----------------------------------------------------------------------

# Returns the lines of the file. The standard fields are written first and read
# back. What they did not keep is then added as custom fields.
write_bib <- function(refs, dialect) {
  keys <- make_citation_keys(refs)
  type <- choose_bib_type(refs, dialect)
  values <- long_values(refs)
  comma_tags <- str_subset(unique(unlist(refs$tags)), ",")
  if (length(comma_tags) > 0) {
    warn(c(
      str_c(length(comma_tags), " tags have a comma, which separates tags in .bib."),
      i = "`read_refs()` reads them correctly, other programs may split them.",
      "*" = str_flatten(utils::head(comma_tags, 3), "; ")
    ))
  }

  lines <- bind_rows(
    standard_bib_fields(refs, dialect),
    write_bib_types(refs, type),
    write_bib_other(refs)
  )
  written <- parse_bib(format_bib(lines, type, keys), "the new file")
  unwritten <- find_unwritten(values, written)

  own <- unwritten |>
    filter(.data$field %in% c(field_names, "source_type")) |>
    mutate(tag = str_c("zotero_", .data$field), value = to_latex(.data$value))
  creators <- stack_records(refs$creators) |>
    filter(.data$record %in% unwritten$record[unwritten$field == "creators"]) |>
    mutate(across(!"record", \(x) coalesce(x, ""))) |>
    summarise(
      value = to_latex(str_flatten(
        str_c(.data$role, " | ", .data$family, " | ", .data$given, " | ", .data$literal), "\n"
      )),
      .by = "record"
    ) |>
    mutate(tag = "zotero_creators")

  lines <- bind_rows(lines, mutate(bind_rows(own, creators), order = 2000))
  text <- format_bib(lines, type, keys)
  warn_unwritten(find_unwritten(values, parse_bib(text, "the new file")))
  text
}

choose_bib_type <- function(refs, dialect) {
  type <- choose_type(refs, dialect)
  is_masters <- refs$item_type == "thesis" & type == "phdthesis" &
    str_detect(coalesce(refs$type, ""), "(?i)master|diplom|bachelor")
  if_else(is_masters, "mastersthesis", type)
}

# The exact type goes to a custom field when .bib has only a similar one.
write_bib_types <- function(refs, type) {
  records <- seq_len(nrow(refs))
  is_exact <- translate_types(type, bib_formats) == refs$item_type
  bind_rows(
    tibble(record = records, tag = "zoterotype", value = if_else(is_exact, NA, refs$item_type)),
    # Without it, a type such as "PhD thesis" would be read from the entry.
    tibble(
      record = records, tag = "zotero_source_type",
      value = if_else(refs$source_type == type, NA, to_latex(refs$source_type))
    )
  ) |>
    mutate(order = 2000)
}

standard_bib_fields <- function(refs, dialect) {
  is_ascii <- dialect == "bibtex"
  records <- seq_len(nrow(refs))

  values <- find_tags(refs, dialect, bib_formats) |>
    filter(!is.na(.data$tag), .data$field != "citation_key")
  dates <- filter(values, .data$field == "date")

  texts <- values |>
    filter(.data$field != "date") |>
    mutate(value = case_when(
      .data$tag %in% verbatim_tags ~ .data$value,
      .data$field == "pages" ~ str_replace_all(to_latex(.data$value), "-(\\{\\})?", "--"),
      .default = to_latex(.data$value, is_ascii, protect = .data$field == "title")
    ))
  is_language <- values$field[values$field != "date"] == "language"
  texts$value[is_language] <- write_bib_languages(
    values$value[values$field == "language"]
  )

  creators <- stack_records(refs$creators) |>
    mutate(
      role = if_else(
        .data$role == primary_role(refs$item_type[.data$record]), "primary", .data$role
      ),
      value = write_bib_names(.data$family, .data$given, .data$literal, is_ascii)
    ) |>
    inner_join(
      filter(creator_map, .data$format == dialect, .data$write) |>
        select("role", "tag", order = "priority"),
      join_by("role")
    ) |>
    summarise(
      value = str_flatten(.data$value, " and "),
      order = first(.data$order) / 1000,
      .by = c("record", "tag")
    )

  tags <- tibble(
    record = rep(records, lengths(refs$tags)), value = as.character(unlist(refs$tags))
  ) |>
    mutate(
      has_separator = str_detect(.data$value, "[,;]"),
      value = to_latex(.data$value, is_ascii),
      value = if_else(.data$has_separator, str_c("{", .data$value, "}"), .data$value)
    ) |>
    summarise(value = str_flatten(.data$value, ", "), .by = "record") |>
    mutate(tag = "keywords", order = 1000)

  bind_rows(texts, write_bib_dates(dates, dialect), creators, tags) |>
    select("record", "tag", "value", "order")
}

# BibLaTeX understands only dates such as 2003-07-31. Other dates go to the year,
# which can be any text.
write_bib_dates <- function(dates, dialect) {
  parts <- str_match(dates$value, "^(\\d{4})(?:-(\\d{2}))?(?:-(\\d{2}))?$")
  is_date <- !is.na(parts[, 1])
  text <- to_latex(dates$value, dialect == "bibtex")

  if (dialect == "biblatex") {
    return(mutate(dates, tag = if_else(is_date, "date", "year"), value = text))
  }
  month <- str_to_lower(month.abb)[as.integer(parts[, 3])]
  bind_rows(
    mutate(dates, tag = "year", value = if_else(is_date, parts[, 2], text)),
    mutate(dates, tag = "month", value = month, order = .data$order + 0.1),
    mutate(dates, tag = "day", value = parts[, 4], order = .data$order + 0.2)
  )
}

write_bib_languages <- function(x) {
  convert_unique(x, \(value) {
    language <- str_split_1(value, "; ")
    name <- language_map$name[match(language, language_map$code)]
    str_flatten(coalesce(name, to_latex(language)), " and ")
  })
}

write_bib_names <- function(family, given, literal, is_ascii) {
  # Words that would split the name must be in braces.
  protect <- function(x) {
    if_else(str_detect(x, "(?i)(^| )and( |$)"), str_c("{", to_latex(x, is_ascii), "}"), to_latex(x, is_ascii))
  }
  suffix <- str_match(given, "^(.*), ((?:Jr|Sr|[IVX]+)\\.?)$")
  person <- case_when(
    is.na(given) ~ str_c(protect(family), ","),
    !is.na(suffix[, 1]) ~ str_c(protect(family), ", ", suffix[, 3], ", ", protect(suffix[, 2])),
    .default = str_c(protect(coalesce(family, "")), ", ", protect(given))
  )
  case_when(
    literal == "others" ~ "others",
    !is.na(literal) ~ str_c("{", to_latex(literal, is_ascii), "}"),
    .default = person
  )
}

# Other fields keep their name when it is free. Otherwise, or when there are more
# of them, they are written as other_name_1, other_name_2...
write_bib_other <- function(refs) {
  map <- filter(field_map, .data$format %in% bib_formats)
  reserved <- c(map$tag, creator_map$tag, "month", "day")

  stack_records(refs$other, empty_other) |>
    mutate(name = str_to_lower(.data$field)) |>
    mutate(n = n(), i = row_number(), .by = c("record", "name")) |>
    mutate(
      is_free = .data$n == 1 & !.data$name %in% str_to_lower(reserved) &
        str_detect(.data$name, "^[a-z][a-z0-9-]*$") & !str_starts(.data$name, "zotero"),
      tag = if_else(
        .data$is_free, .data$field, str_c("other_", .data$field, "_", .data$i)
      ),
      value = to_latex(.data$value),
      order = 3000
    ) |>
    select("record", "tag", "value", "order")
}

# Records without a key get one from the author, year and title: doe2020planning.
make_citation_keys <- function(refs) {
  creators <- stack_records(refs$creators) |> distinct(.data$record, .keep_all = TRUE)
  author <- coalesce(creators$family, creators$literal)[match(seq_len(nrow(refs)), creators$record)]
  words <- str_split(str_remove_all(coalesce(refs$title, ""), "<[^>]+>"), "[\\s-]+")
  long_word <- map_chr(words, \(x) discard(x, \(word) str_length(word) < 4)[1])

  new <- str_c(
    coalesce(str_trunc(clean_text(author), 20, ellipsis = ""), ""),
    coalesce(str_extract(refs$date, "\\d{4}"), ""),
    coalesce(str_trunc(clean_text(long_word), 20, ellipsis = ""), "")
  )
  new <- if_else(str_detect(new, "^[a-z]"), new, str_c("ref", new))

  own <- na_if(str_remove_all(refs$citation_key, "[\\s,{}()\"'#%~\\\\=@]"), "")
  if (anyDuplicated(own[!is.na(own)])) {
    warn("Some records have the same citation key, a number was added to the repeated ones.")
  }
  # Existing keys go first, so that a new one never takes their name.
  order <- order(is.na(own))
  keys <- coalesce(own, new)
  keys[order] <- make.unique(keys[order], sep = "_")
  keys
}

format_bib <- function(lines, type, keys) {
  # Names of months are abbreviations known to every BibTeX style.
  fields <- lines |>
    filter(!is.na(.data$value)) |>
    arrange(.data$record, .data$order) |>
    mutate(line = if_else(
      .data$tag == "month",
      str_c("  ", .data$tag, " = ", .data$value),
      str_c("  ", .data$tag, " = {", .data$value, "}")
    )) |>
    summarise(fields = str_flatten(.data$line, ",\n"), .by = "record")

  body <- fields$fields[match(seq_along(keys), fields$record)]
  str_c("@", type, "{", keys, ",\n", coalesce(body, ""), "\n}\n") |>
    str_split("\n") |>
    list_c()
}
