# Creates R/sysdata.rda from the Zotero schema and the conversion tables.
# Run from the root of the package: source("data-raw/zotero.R")
#
# A row with an empty type or tag says that the format has no counterpart. When
# several rows share a tag, the first one that fits the item type is used.

library(dplyr)
library(purrr)
library(stringr)
library(tidyr)
library(tibble)

schema <- jsonlite::fromJSON("https://api.zotero.org/schema", simplifyVector = FALSE)

to_snake_case <- function(x) {
  x |>
    str_replace_all("(?<=[a-z])(?=[A-Z])", "_") |>
    str_to_lower()
}

# Fields of Zotero -------------------------------------------------------------

# `field` is the column in the table, `zotero_field` the name used by the type.
item_fields <- schema$itemTypes |>
  map(\(type) {
    tibble(
      item_type = type$itemType,
      zotero_field = map_chr(type$fields, "field"),
      field = to_snake_case(map_chr(type$fields, \(x) x$baseField %||% x$field))
    )
  }) |>
  list_rbind()

item_roles <- schema$itemTypes |>
  map(\(type) {
    tibble(
      item_type = type$itemType,
      role = map_chr(type$creatorTypes, "creatorType"),
      primary = map_lgl(type$creatorTypes, \(x) x$primary %||% FALSE)
    )
  }) |>
  list_rbind()

item_types <- tibble(item_type = map_chr(schema$itemTypes, "itemType")) |>
  left_join(filter(item_roles, primary), join_by(item_type)) |>
  mutate(primary_role = coalesce(role, "author")) |>
  select(item_type, primary_role)

# Columns people look at most go first, the others follow alphabetically.
first_fields <- c(
  "title", "date", "publication_title", "volume", "issue", "pages", "doi",
  "abstract_note", "language", "url", "issn", "isbn", "pmid", "pmcid"
)
field_names <- union(first_fields, sort(unique(item_fields$field)))
stopifnot(setequal(field_names, item_fields$field))

# Conversion tables ------------------------------------------------------------

read_table <- function(name) {
  read.csv(
    file.path("data-raw", name),
    na.strings = "", encoding = "UTF-8", colClasses = "character"
  ) |>
    as_tibble() |>
    mutate(across(any_of(c("read", "write")), as.logical))
}

type_map <- read_table("types.csv")
# Several item types that share a row are separated by a semicolon.
field_map <- read_table("fields.csv") |>
  separate_longer_delim(item_type, ";") |>
  mutate(priority = row_number())
creator_map <- read_table("creators.csv") |>
  mutate(priority = row_number())

language_map <- read_table("languages.csv") |>
  mutate(name = str_c(name, coalesce(alias, ""), code, sep = ";")) |>
  select(code, name) |>
  separate_longer_delim(name, ";") |>
  mutate(name = str_to_lower(name)) |>
  filter(name != "")

stopifnot(
  type_map$item_type %in% item_types$item_type,
  field_map$field %in% c(field_names, "tags"),
  field_map$item_type %in% c(NA, item_types$item_type),
  creator_map$role %in% c("primary", item_roles$role),
  !anyDuplicated(language_map$name)
)

usethis::use_data(
  item_types, item_fields, item_roles, field_names,
  type_map, field_map, creator_map, language_map,
  internal = TRUE, overwrite = TRUE
)
