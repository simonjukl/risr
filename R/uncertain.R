#' Check uncertain duplicates by hand
#'
#' `uncertain_refs()` lists articles that share the title with another one, but
#' [match_refs()] did not find enough to call them the same. They can be a
#' conference abstract and a paper, or one article with different details.
#'
#' Fill in the column `decision` and give the result to [merge_refs()]:
#'
#' * Articles of one group with the same text, such as `a` and `a`, are the same
#'   and will be merged.
#' * Articles with different texts, such as `a` and `b`, stay apart.
#' * An empty decision or `?` means that you do not know, they stay apart too.
#'
#' Records are recognised by their IDs from databases, not by the number of the
#' row. The decisions are therefore valid also for the next export: give them to
#' `uncertain_refs()` and only the new groups will be left to decide.
#'
#' @param refs Table of records with the column `article` from [match_refs()].
#' @param decisions Table with the previous decisions, or a path to a `.csv`.
#' @param file Path to a `.csv` file. It can be edited in Excel.
#'
#' @return `uncertain_refs()` and `read_decisions()` return a tibble with one row
#'   per article: `group` (articles with the same title), `decision`, `ids`,
#'   `databases` and the main fields. `write_decisions()` returns `decisions`,
#'   invisibly.
#' @export
#' @examples
#' refs <- tibble::tibble(
#'   title = "Planning in towers", date = c("2019", "2020"),
#'   doi = c("10.1000/1", "10.1000/2")
#' ) |>
#'   match_refs()
#'
#' decisions <- refs |> uncertain_refs()
#' decisions
#'
#' decisions$decision <- c("a", "a")
#' refs |> merge_refs(decisions)
uncertain_refs <- function(refs, decisions = NULL) {
  check_article(refs)
  complete <- complete_refs(refs)
  records <- complete |>
    mutate(
      record = row_number(),
      clean_title = clean_text(.data$title),
      database = find_source(complete),
      author = first_authors(complete)
    ) |>
    filter(!is.na(.data$clean_title))

  # One article can have more titles, such as a translation, so it can be in more
  # groups. Groups that share an article are joined.
  titles <- records |>
    filter(n_distinct(.data$article) > 1, .by = "clean_title") |>
    distinct(.data$article, .data$clean_title)
  articles <- unique(titles$article)
  groups <- find_articles(
    tibble(record = match(titles$article, articles), key = titles$clean_title),
    length(articles)
  )

  ids <- record_ids(complete)
  result <- records |>
    filter(.data$article %in% articles) |>
    mutate(group = groups[match(.data$article, .env$articles)]) |>
    arrange(.data$group, .data$date, .data$record) |>
    summarise(
      ids = str_flatten(unique(ids[.data$record]), " | "),
      databases = str_flatten_comma(unique(.data$database)),
      across(all_of(shown_fields), \(x) first(x, na_rm = TRUE)),
      .by = c("group", "article")
    ) |>
    mutate(group = match(.data$group, unique(.data$group))) |>
    mutate(decision = find_decisions(.data$ids, .data$group, read_if_path(decisions)))

  select(result, "group", "decision", all_of(shown_fields), "databases", "ids")
}

# What helps to decide.
shown_fields <- c(
  "title", "author", "date", "publication_title", "volume", "issue", "pages",
  "item_type", "language", "doi", "abstract_note"
)

check_article <- function(refs, call = rlang::caller_env()) {
  if (is.null(refs[["article"]])) {
    abort("`refs` must have the column `article`. Run `match_refs()` first.", call = call)
  }
}

first_authors <- function(refs) {
  creators <- stack_records(refs$creators) |>
    mutate(primary = primary_role(refs$item_type[.data$record])) |>
    sort_creators() |>
    mutate(n = n(), .by = "record") |>
    distinct(.data$record, .keep_all = TRUE)
  name <- coalesce(creators$literal, creators$family)
  name <- if_else(creators$n > 1, str_c(name, " et al."), name)
  name[match(seq_len(nrow(refs)), creators$record)]
}

# An ID that the same record will have also in the next export.
record_ids <- function(refs) {
  records <- describe_records(refs)
  coalesce(
    str_c(records$source, ":", records$source_id),
    str_c("doi:", records$doi, ":", records$title),
    str_c("title:", coalesce(records$title, ""), ":", coalesce(records$year, ""), ":", coalesce(records$page, ""))
  )
}

split_ids <- function(ids) str_split(ids, fixed(" | "))

# Previous decisions for articles with the given IDs. An article that would take
# over two different decisions has to be decided again. So does a whole group
# when its decisions come from more groups, as their texts are not comparable.
find_decisions <- function(ids, group, decisions) {
  if (is.null(decisions) || length(ids) == 0) {
    return(rep(NA_character_, length(ids)))
  }
  known <- decisions |>
    filter(!is.na(.data$decision)) |>
    select("ids", old_group = "group", "decision") |>
    mutate(id = split_ids(.data$ids)) |>
    unnest("id") |>
    distinct(.data$id, .data$old_group, .data$decision)

  found <- tibble(row = seq_along(ids), group = group, id = split_ids(ids)) |>
    unnest("id") |>
    inner_join(known, join_by("id"), relationship = "many-to-many") |>
    distinct(.data$row, .data$group, .data$old_group, .data$decision) |>
    filter(n_distinct(.data$old_group) == 1, .by = "group") |>
    filter(n() == 1, .by = "row")
  found$decision[match(seq_along(ids), found$row)]
}

# Files ------------------------------------------------------------------------

#' @rdname uncertain_refs
#' @export
write_decisions <- function(decisions, file) {
  check_decisions(decisions)
  write_table(decisions, file)
}

write_table <- function(decisions, file) {
  text <- utils::capture.output(
    utils::write.csv(decisions, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  )
  # Excel recognises UTF-8 only by the byte order mark.
  bytes <- c(as.raw(c(0xef, 0xbb, 0xbf)), charToRaw(enc2utf8(str_c(text, "\n", collapse = ""))))
  writeBin(bytes, file)
  invisible(decisions)
}

#' @rdname uncertain_refs
#' @export
read_decisions <- function(file) {
  decisions <- read_table(file)
  check_decisions(decisions)
  mutate(decisions, group = as.integer(.data$group), decision = na_if(str_trim(.data$decision), ""))
}

read_table <- function(file) {
  if (!file.exists(file)) {
    abort(str_c("File not found: ", file))
  }
  lines <- read_text(file)
  # Czech Excel saves .csv with semicolons.
  separator <- if (str_detect(lines[1], ";")) ";" else ","
  utils::read.csv(
    text = lines, sep = separator, colClasses = "character", na.strings = "",
    check.names = FALSE, encoding = "UTF-8"
  ) |>
    as_tibble()
}

read_if_path <- function(decisions) {
  if (is.character(decisions)) read_decisions(decisions) else decisions
}

check_decisions <- function(decisions, call = rlang::caller_env()) {
  missing <- setdiff(c("group", "decision", "ids"), names(decisions))
  if (length(missing) > 0) {
    abort(str_c("Decisions must have the columns ", str_flatten_comma(missing), "."), call = call)
  }
}

# Applying decisions -----------------------------------------------------------

# Give the same number to articles that the user has marked as the same.
apply_decisions <- function(article, refs, decisions) {
  same <- decisions |>
    filter(!is.na(.data$decision), .data$decision != "?") |>
    mutate(id = split_ids(.data$ids), key = str_c(.data$group, "|", .data$decision)) |>
    unnest("id")
  decided <- tibble(record = seq_along(article), id = record_ids(refs)) |>
    inner_join(select(same, "id", "key"), join_by("id"), relationship = "many-to-many")

  matched <- tibble(record = seq_along(article), key = str_c("article: ", article))
  find_articles(bind_rows(matched, select(decided, "record", "key")), length(article))
}
