#' Choose between different values of merged records
#'
#' Databases do not always agree about an article, for example one has it as a
#' conference paper and another one as a journal article. [merge_refs()] chooses
#' one value and here you can check the choice.
#'
#' * `conflicting_values()` lists the articles whose original records differ.
#' * `review_values()` opens an app that shows them one by one. Click the right
#'   value in any column where the records differ, not only in `fields`. The values
#'   used now are selected. Every choice is saved to `file` at once and the review
#'   can continue later.
#' * `apply_values()` puts the chosen values into the table.
#'
#' | button | key | meaning |
#' | --- | --- | --- |
#' | Use selected | `Enter` | save the selected values and go on |
#' | Back | `b` | return to the previous article |
#' | Skip | `k` | go on without a decision |
#' | Rows, Columns | `l` | turn the table around |
#'
#' The list on the left shows all articles, those with a tick are decided. Click an
#' article to go to it. The width of the list and of the columns can be changed by
#' dragging their right edge, a double click resets it.
#'
#' A click on the name of a database, or its key `1` to `9`, selects all values of
#' that record. Use it when the type, publication and pages should come from one
#' record, then change single values if needed.
#'
#' Small differences do not count as a conflict: case, accents and punctuation, or
#' the month when the year is the same. The type `document` means an unknown type,
#' so it is not in conflict with any other.
#'
#' @param refs Table from [merge_refs()] with the original records in
#'   `merged_from`.
#' @param fields Which fields have to be checked, any of `"item_type"`, `"title"`,
#'   `"creators"`, `"date"`, `"publication_title"`, `"conference_name"`,
#'   `"series"`, `"volume"`, `"issue"`, `"pages"`, `"publisher"`, `"language"`,
#'   `"doi"`, `"pmid"`, `"issn"` and `"isbn"`.
#' @param file Path to a `.csv` file with the choices. It is created if it does not
#'   exist.
#' @param layout Show the records in `"columns"` or in `"rows"` at first?
#' @param values Table with the choices, or a path to a `.csv` file.
#'
#' @return `conflicting_values()` returns a tibble with one row per article and
#'   field: `title`, `field`, `values` (ID of each record and its value),
#'   `decision` (empty, for the ID of the record that is right) and `ids`.
#'   `review_values()` returns a Shiny app and `apply_values()` returns `refs` with
#'   the chosen values. The original records in `merged_from` do not change.
#' @export
#' @examples
#' refs <- tibble::tibble(
#'   item_type = c("conferencePaper", "journalArticle"), title = "Planning",
#'   doi = "10.1000/1", archive_location = c("1", "2"),
#'   tags = list("src:scopus", "src:wos")
#' ) |>
#'   match_refs() |>
#'   merge_refs()
#'
#' values <- conflicting_values(refs)
#' values
#'
#' values$decision <- "scopus:1"
#' apply_values(refs, values)$item_type
#'
#' if (interactive()) {
#'   review_values(refs, "values.csv")
#'   apply_values(refs, "values.csv")
#' }
conflicting_values <- function(refs, fields = "item_type") {
  find_conflicts(refs, show_originals(refs), fields) |>
    select("title", "field", "values", "decision", "ids")
}

# Fields that can be chosen. The title goes before the language, see
# apply_values().
value_fields <- c(
  Type = "item_type", Title = "title", Authors = "creators", Date = "date",
  Publication = "publication_title", Conference = "conference_name", Series = "series",
  Volume = "volume", Issue = "issue", Pages = "pages", Publisher = "publisher",
  Language = "language", DOI = "doi", PMID = "pmid", ISSN = "issn", ISBN = "isbn"
)

check_fields <- function(fields, call = rlang::caller_env()) {
  unknown <- setdiff(fields, value_fields)
  if (length(unknown) > 0) {
    abort(str_c("These fields cannot be chosen: ", str_flatten_comma(unknown), "."), call = call)
  }
}

check_merged <- function(refs, call = rlang::caller_env()) {
  if (is.null(refs[["merged_from"]])) {
    abort("`refs` must have the column `merged_from`. Run `merge_refs()` first.", call = call)
  }
}

# Original records of the merged articles with all values as texts.
show_originals <- function(refs) {
  originals <- numbered_originals(refs) |>
    filter(n() > 1, .by = "record")
  show_values(originals) |>
    mutate(
      record = originals$record, id = record_ids(originals),
      database = find_source(originals), abstract = originals$abstract_note
    )
}

show_values <- function(refs) {
  names <- filter(long_values(refs), .data$field == "creators")
  refs |>
    mutate(creators = str_remove_all(
      names$value[match(row_number(), names$record)], fixed(" (author)")
    )) |>
    select(all_of(unname(value_fields)))
}

# Values that differ only a little are the same here.
simplify_value <- function(value, field) {
  field <- rep_len(field, length(value))
  case_when(
    field == "item_type" ~ na_if(value, "document"),
    field == "date" ~ coalesce(str_extract(value, "\\d{4}"), value),
    field == "doi" ~ str_to_lower(value),
    .default = coalesce(clean_text(value), value)
  )
}

find_conflicts <- function(refs, shown, fields, call = rlang::caller_env()) {
  check_merged(refs, call)
  check_fields(fields, call)

  shown |>
    select("record", "id", all_of(fields)) |>
    pivot_longer(all_of(fields), names_to = "field", values_drop_na = TRUE) |>
    mutate(simple = simplify_value(.data$value, .data$field)) |>
    filter(n_distinct(.data$simple, na.rm = TRUE) > 1, .by = c("record", "field")) |>
    summarise(
      values = str_flatten(str_c(.data$id, " = ", .data$value), " | "),
      ids = str_flatten(.data$id, " | "),
      .by = c("record", "field")
    ) |>
    mutate(title = refs$title[.data$record], decision = NA_character_)
}

#' @rdname conflicting_values
#' @export
apply_values <- function(refs, values) {
  check_merged(refs)
  chosen <- read_values(values) |>
    filter(!is.na(.data$decision), .data$decision != "?")
  check_fields(chosen$field)

  originals <- numbered_originals(refs)
  row <- match(chosen$decision, record_ids(originals))
  if (anyNA(row)) {
    warn(c(
      str_c(sum(is.na(row)), " choices are about records that are not in `refs`:"),
      set_names(utils::head(chosen$decision[is.na(row)], 5), "*")
    ))
  }

  # These always come from the same record. The language can still be chosen
  # separately, because it is applied after the title.
  together <- list(item_type = "source_type", title = "language")
  reduce(intersect(value_fields, chosen$field), .init = refs, \(refs, field) {
    rows <- row[chosen$field == field & !is.na(row)]
    reduce(c(field, together[[field]]), .init = refs, \(refs, column) {
      copy_values(refs, originals, rows, column)
    })
  })
}

copy_values <- function(refs, originals, rows, column) {
  value <- originals[[column]][rows]
  is_known <- if (is.list(value)) map_int(value, NROW) > 0 else !is.na(value)
  current <- refs[[column]] %||% rep(NA_character_, nrow(refs))
  current[originals$record[rows[is_known]]] <- value[is_known]
  refs[[column]] <- current
  refs
}

read_values <- function(values, call = rlang::caller_env()) {
  if (is.character(values)) {
    values <- read_table(values)
  }
  missing <- setdiff(c("title", "field", "values", "decision", "ids"), names(values))
  if (length(missing) > 0) {
    abort(str_c("Values must have the columns ", str_flatten_comma(missing), "."), call = call)
  }
  mutate(values, decision = na_if(str_trim(.data$decision), ""))
}

# App --------------------------------------------------------------------------

#' @rdname conflicting_values
#' @export
review_values <- function(refs, file, fields = "item_type",
                          layout = c("columns", "rows")) {
  layout <- rlang::arg_match(layout)
  rlang::check_installed("shiny", reason = "to review values in an app.")
  saved <- if (file.exists(file)) read_values(file)
  shown <- show_originals(refs)
  conflicts <- find_conflicts(refs, shown, fields) |>
    arrange(.data$record, match(.data$field, .env$fields)) |>
    mutate(group = match(.data$record, unique(.data$record)))
  if (nrow(conflicts) == 0) {
    abort("There are no different values to review.")
  }
  current <- show_values(complete_refs(refs))
  titles <- distinct(conflicts, .data$group, .data$title)$title
  shiny::shinyApp(values_ui(titles, layout), values_server(conflicts, shown, current, saved, file))
}

# Take the decisions from the saved choices about the same articles.
fill_decisions <- function(conflicts, saved) {
  if (is.null(saved)) {
    return(conflicts)
  }
  mutate(conflicts, decision = map2_chr(.data$ids, .data$field, \(ids, field) {
    found <- saved$decision[saved$field == field & saved$decision %in% split_ids(ids)[[1]]]
    c(found, NA)[1]
  }))
}

# Number of the record that is selected in each field: the saved one, else the one
# with the value used now.
select_values <- function(records, current, saved) {
  map_int(set_names(value_fields), \(field) {
    chosen <- saved$decision[saved$field == field]
    coalesce(
      match(TRUE, records$id %in% chosen),
      match(current[[field]], records[[field]], incomparables = NA)
    )
  })
}

# Save the picked numbers of records. Fields that did not have to be checked are
# saved only when the user has changed them.
save_picks <- function(saved, picks, records, selected, title, required) {
  picks <- picks[!is.na(picks)]
  changed <- names(picks)[!picks == selected[names(picks)]]
  # The language would follow the title, so the one on the screen is saved.
  followers <- if ("title" %in% changed) "language"
  before <- saved$field[saved$decision %in% records$id]
  fields <- intersect(names(picks), c(required, changed, followers, before))

  new <- tibble(
    title = title, field = fields,
    values = map_chr(fields, \(field) {
      known <- !is.na(records[[field]])
      str_flatten(str_c(records$id[known], " = ", records[[field]][known]), " | ")
    }),
    decision = records$id[picks[fields]],
    ids = str_flatten(records$id, " | ")
  )
  old <- if (!is.null(saved)) {
    filter(saved, !(.data$decision %in% records$id & .data$field %in% fields))
  }
  bind_rows(old, new)
}

values_server <- function(conflicts, shown, current, saved, file) {
  # Shared by all sessions, so that nothing is lost when the page is reloaded or
  # opened twice.
  choices <- shiny::reactiveVal(saved)

  function(input, output, session) {
    state <- shiny::reactiveValues(
      group = next_group(fill_decisions(conflicts, shiny::isolate(choices())))
    )
    n_groups <- max(conflicts$group)

    # Everything about the article on the screen.
    article <- shiny::reactive({
      rows <- filter(conflicts, .data$group == state$group)
      records <- filter(shown, .data$record == rows$record[1])
      now <- current[rows$record[1], ]
      list(
        records = records, title = rows$title[1], required = rows$field,
        selected = select_values(records, now, choices())
      )
    })

    shiny::observeEvent(input$action, {
      action <- input$action$type
      group <- state$group

      if (action == "back") {
        state$group <- if (is.na(group)) n_groups else max(group - 1, 1)
      } else if (action == "jump") {
        state$group <- as.integer(input$action$group)
      } else if (is.na(group)) {
        return()
      } else if (action == "skip") {
        state$group <- if (group == n_groups) NA else group + 1
      } else if (action == "use") {
        shown_now <- article()
        picks <- shown_now$selected
        clicked <- unlist(input$action$picks)
        picks[names(clicked)] <- as.integer(clicked)
        choices(save_picks(
          choices(), picks, shown_now$records, shown_now$selected,
          shown_now$title, shown_now$required
        ))
        save_file(write_table(choices(), file), file)
        state$group <- next_group(fill_decisions(conflicts, choices()), group)
      }
    })

    shiny::observe(update_sidebar(
      session, state$group, is_decided(fill_decisions(conflicts, choices()))
    ))
    shiny::observeEvent(input$close, shiny::stopApp(invisible(choices())))

    output$review <- shiny::renderUI({
      if (is.na(state$group)) show_end(file) else show_article(article())
    })
    output$progress <- shiny::renderText({
      decided <- sum(is_decided(fill_decisions(conflicts, choices())))
      show_progress("Article ", state$group, n_groups, decided)
    })
  }
}

# Fields that differ have a radio button in every cell.
show_article <- function(article) {
  tags <- shiny::tags
  records <- article$records

  # Selects everything from one record, so that its values stay together.
  headers <- map(seq_len(nrow(records)), \(i) {
    tags$button(
      type = "button", class = "whole", value = i, title = "Select all values of this record",
      records$database[i], tags$kbd(i)
    )
  })
  show_cell <- function(i, field) {
    values <- records[[field]]
    text <- if (field == "doi") show_doi(values[i]) else values[i]
    if (n_distinct(values, na.rm = TRUE) == 1) {
      return(tags$td(text))
    }
    is_conflict <- n_distinct(simplify_value(values, field), na.rm = TRUE) > 1
    tags$td(class = if (is_conflict) "differs", tags$label(
      tags$input(
        type = "radio", class = "value", name = field, value = i,
        checked = if (i %in% article$selected[[field]]) NA
      ),
      tags$span(text)
    ))
  }
  show_records(records, headers, value_fields, show_cell, records$abstract)
}

values_ui <- function(labels, layout) {
  review_page(
    title = "Review values", heading = "Which values are right?",
    buttons = list(
      review_button("use", "Use selected", "Enter"), review_button("back", "Back", "b"),
      review_button("skip", "Skip", "k")
    ),
    labels = labels, script = "values.js", layout = layout
  )
}
