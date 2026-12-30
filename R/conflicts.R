#' Choose between different values of merged records
#'
#' Databases do not always agree about an article, for example one has it as a
#' conference paper and another one as a journal article. [merge_refs()] chooses
#' one value and here you can check the choice.
#'
#' * `conflicting_values()` lists the articles whose original records differ.
#' * `review_values()` opens an app that shows them one by one. Click the right
#'   value in any field where the records differ, not only in `fields`. The values
#'   used now are selected. If no database is right, write your own value, or choose
#'   the type from the list. Every choice is saved to `file` at once and the review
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
#' dragging their right edge, a double click resets it. Drag the name of a field to
#' change the order of fields, a double click on it restores the original order.
#' The browser remembers these settings for the next time.
#'
#' Fields that the chosen type does not have in Zotero are dimmed. Their values can
#' still be chosen and are not lost.
#'
#' All metadata are shown, the less important ones at the end. Tags, other fields,
#' the original type and the file are only for information: [merge_refs()] has
#' already joined the tags and other fields of all records.
#'
#' A click on the name of a database, or its key `1` to `9`, selects all values of
#' that record. Use it when the type, publication and pages should come from one
#' record, then change single values if needed.
#'
#' An own value replaces the selected one. A click into its empty field copies the
#' selected value, so it is enough to correct it; `Esc` returns to the selected one.
#' Write every creator on a separate line, such as `Doe, Jane` or
#' `Roe, Richard (editor)`. A name without a comma is an institution. `Enter` starts
#' a new line there, so use `Ctrl` + `Enter` to save the article.
#'
#' Click the bin next to a field to remove its value from the article, another click
#' takes it back. Deleting the whole text does the same. The values from databases
#' are then crossed out.
#' Types are shown with their names in Zotero and in `.bib`, where BibTeX goes first
#' if BibLaTeX has a different one.
#'
#' Small differences do not count as a conflict: case, accents and punctuation, or
#' the month when the year is the same. The type `document` means an unknown type,
#' so it is not in conflict with any other.
#'
#' @param refs Table from [merge_refs()] with the original records in
#'   `merged_from`.
#' @param fields Which fields have to be checked: `"item_type"`, `"creators"` or any
#'   field of Zotero, such as `"date"` or `"publication_title"`.
#' @param file Path to a `.csv` file with the choices. It is created before the app
#'   starts if it does not exist, so `apply_values()` can use it even when nothing
#'   was chosen.
#' @param layout Show the records in `"columns"` or in `"rows"` at first?
#' @param values Table with the choices, or a path to a `.csv` file.
#'
#' @return `conflicting_values()` returns a tibble with one row per article and
#'   field: `title`, `field`, `values` (ID of each record and its value),
#'   `decision` (empty, for the ID of the record that is right), `own` (empty, for
#'   your own value, which is used instead of the decision, or `<remove>` for no
#'   value at all) and `ids`.
#'   `review_values()` returns a Shiny app, or a message and invisibly the table of
#'   choices when there is nothing to review. `apply_values()` returns `refs` with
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
#' refs |> apply_values(values) |> dplyr::pull(item_type)
#'
#' if (interactive()) {
#'   refs |> review_values("values.csv")
#'   refs |> apply_values("values.csv")
#' }
conflicting_values <- function(refs, fields = "item_type") {
  find_conflicts(refs, show_originals(refs), fields) |>
    select("title", "field", "values", "decision", "own", "ids")
}

check_fields <- function(fields, call = rlang::caller_env()) {
  unknown <- setdiff(fields, value_fields())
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
      database = find_source(originals)
    )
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
      values = list_values(.data$id, .data$value),
      ids = str_flatten(.data$id, " | "),
      .by = c("record", "field")
    ) |>
    mutate(
      title = refs$title[.data$record], decision = NA_character_, own = NA_character_
    )
}

# Long texts, such as abstracts, would make the file unreadable.
list_values <- function(id, value) {
  known <- !is.na(value)
  str_flatten(str_c(id[known], " = ", str_trunc(value[known], 200)), " | ")
}

#' @rdname conflicting_values
#' @export
apply_values <- function(refs, values) {
  check_merged(refs)
  chosen <- read_values(values) |>
    filter(!is.na(.data$own) | !.data$decision %in% c(NA, "?"))
  check_fields(chosen$field)
  check_types(chosen$own[chosen$field == "item_type"])

  originals <- numbered_originals(refs)
  row <- match(choice_key(chosen), record_ids(originals))
  if (anyNA(row)) {
    warn(c(
      str_c(sum(is.na(row)), " choices are about records that are not in `refs`:"),
      set_names(utils::head(choice_key(chosen)[is.na(row)], 5), "*")
    ))
  }

  # These always come from the same record. The language can still be chosen
  # separately, because it is applied after the title.
  together <- list(item_type = "source_type", title = "language")
  reduce(intersect(value_fields(), chosen$field), .init = refs, \(refs, field) {
    is_row <- chosen$field == field & !is.na(row)
    is_own <- is_row & !is.na(chosen$own)
    refs <- reduce(c(field, together[[field]]), .init = refs, \(refs, column) {
      copy_values(refs, originals, row[is_row & !is_own], column)
    })
    write_own(refs, originals$record[row[is_own]], field, chosen$own[is_own])
  })
}

# ID of a record that shows which article the choice is about.
choice_key <- function(values) {
  if_else(is.na(values$own), values$decision, str_split_i(values$ids, fixed(" | "), 1))
}

check_types <- function(types, call = rlang::caller_env()) {
  unknown <- setdiff(types, c(item_types$item_type, NA))
  if (length(unknown) > 0) {
    abort(str_c("Unknown item types: ", str_flatten_comma(unknown), "."), call = call)
  }
}

# Written instead of an own value when the field should be empty.
remove_mark <- "<remove>"

write_own <- function(refs, records, field, own) {
  if (length(records) == 0) {
    return(refs)
  }
  own <- na_if(own, remove_mark)
  if (field == "creators") {
    refs$creators[records] <- map(own, parse_creators)
    return(refs)
  }
  refs[[field]] <- refs[[field]] %||% rep(NA_character_, nrow(refs))
  refs[[field]][records] <- switch(field,
    date = clean_date(own),
    doi = clean_doi(own),
    pages = expand_pages(str_replace_all(own, "\\s*[\u2013\u2014]\\s*", "-")),
    language = clean_language(own),
    own
  )
  if (field == "item_type" && !is.null(refs[["source_type"]])) {
    # The original name belonged to the type that was wrong.
    refs$source_type[records] <- NA
  }
  refs
}

# The opposite of the text from show_values().
parse_creators <- function(text) {
  if (is.na(text)) {
    return(empty_creators)
  }
  names <- str_split_1(text, ";") |> str_squish()
  names <- names[names != ""]
  role <- str_match(names, " \\((\\w+)\\)$")[, 2]
  role[!role %in% item_roles$role] <- NA
  names <- if_else(is.na(role), names, str_remove(names, " \\(\\w+\\)$"))

  # Braces are around an institution with a comma.
  institution <- str_match(names, "^\\{(.*)\\}$")[, 2]
  parse_names(names) |>
    mutate(
      role = coalesce(.env$role, "author"),
      family = if_else(is.na(institution), .data$family, NA),
      given = if_else(is.na(institution), .data$given, NA),
      literal = coalesce(institution, .data$literal)
    ) |>
    select(all_of(names(empty_creators)))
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
  # The column can be left out.
  values$own <- values[["own"]] %||% rep(NA_character_, nrow(values))
  values |>
    mutate(
      decision = na_if(str_squish(as.character(.data$decision)), ""),
      own = na_if(clean_own(as.character(.data$own), .data$field), "")
    )
}

# Creators can be on separate lines.
clean_own <- function(own, field) {
  str_squish(if_else(field == "creators", str_replace_all(own, "\\s*\\n\\s*", "; "), own))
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
  # Only choices are saved, so there are no rows yet.
  no_choices <- select(conflicts[0, ], "title", "field", "values", "decision", "own", "ids")
  create_file(no_choices, file)
  if (nrow(conflicts) == 0) {
    rlang::inform("There are no different values to review. Continue with `apply_values()`.")
    return(invisible(saved %||% no_choices))
  }
  current <- show_values(complete_refs(refs))
  titles <- distinct(conflicts, .data$group, .data$title)$title
  shiny::shinyApp(values_ui(titles, layout), values_server(conflicts, shown, current, saved, file))
}

# Take the decisions from the saved choices about the same articles. An own value
# is a decision too.
fill_decisions <- function(conflicts, saved) {
  if (is.null(saved)) {
    return(conflicts)
  }
  key <- choice_key(saved)
  mutate(conflicts, decision = map2_chr(.data$ids, .data$field, \(ids, field) {
    c(key[saved$field == field & key %in% split_ids(ids)[[1]]], NA)[1]
  }))
}

# Saved own values of the article, named by the field.
own_values <- function(records, saved) {
  if (is.null(saved)) {
    return(character())
  }
  own <- filter(saved, !is.na(.data$own), choice_key(saved) %in% records$id)
  set_names(own$own, own$field)
}

# Number of the record that is selected in each field: the saved one, else the one
# with the value used now.
select_values <- function(records, current, saved) {
  map_int(set_names(value_fields()), \(field) {
    chosen <- saved$decision[saved$field == field]
    coalesce(
      match(TRUE, records$id %in% chosen),
      match(current[[field]], records[[field]], incomparables = NA)
    )
  })
}

# Save the picked numbers of records and the own values, which have precedence.
# Fields that did not have to be checked are saved only when the user has changed
# them.
save_picks <- function(saved, picks, own, records, selected, title, required) {
  picks <- picks[!is.na(picks)]
  changed <- names(picks)[!picks == selected[names(picks)]]
  # The language would follow the title, so the one on the screen is saved.
  followers <- if ("title" %in% changed) "language"
  is_before <- if (is.null(saved)) logical() else choice_key(saved) %in% records$id
  before <- saved$field[is_before]
  picked <- intersect(names(picks), c(required, changed, followers, before))
  fields <- intersect(value_fields(), c(picked, names(own)))

  new <- tibble(
    title = title, field = fields,
    values = map_chr(fields, \(field) list_values(records$id, records[[field]])),
    decision = if_else(fields %in% names(own), NA, records$id[picks[fields]]),
    own = unname(own[fields]),
    ids = str_flatten(records$id, " | ")
  )
  old <- saved[!(is_before & saved$field %in% c(fields, before)), ]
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
        selected = select_values(records, now, choices()),
        own = own_values(records, choices())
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
        own <- unlist(input$action$own) %||% character()
        own <- set_names(clean_own(own, names(own) %||% character()), names(own))
        choices(save_picks(
          choices(), picks, own[own != ""], shown_now$records, shown_now$selected,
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
    text <- show_text(field, values[i])
    if (n_distinct(values, na.rm = TRUE) == 1 || field %in% other_fields) {
      return(tags$td(text))
    }
    is_conflict <- field %in% main_fields &&
      n_distinct(simplify_value(values, field), na.rm = TRUE) > 1
    tags$td(class = if (is_conflict) "differs", tags$label(
      tags$input(
        type = "radio", class = "value", name = field, value = i,
        checked = if (i %in% article$selected[[field]]) NA
      ),
      text
    ))
  }
  show_own <- function(field, name) {
    own <- article$own[field]
    label <- str_c("Your value: ", name)
    tags$td(if (field == "item_type") {
      types <- citable_types()
      tags$select(
        class = "own", name = field, `aria-label` = label,
        tags$option(value = "", "as selected"),
        map2(types, type_label(types), \(type, text) {
          tags$option(value = type, selected = if (type %in% own) NA, text)
        })
      )
    } else {
      is_removed <- own %in% remove_mark
      text <- if (is_removed) "" else coalesce(own, "")
      tags$div(
        class = "own-value",
        tags$textarea(
          class = "own", name = field, rows = 1, `aria-label` = label,
          `data-removed` = if (is_removed) NA, placeholder = "edit",
          if (field == "creators") name_lines(text) else text
        ),
        if (!all(is.na(records[[field]]))) remove_button(field, name)
      )
    })
  }
  show_records(
    records, headers, c(value_fields(), other_fields), show_cell, show_own,
    always = c(
      "item_type", "title", "creators", "date", "publication_title", "volume",
      "issue", "pages", "doi"
    )
  )
}

# A bin that can be switched on and off.
remove_button <- function(field, name) {
  shiny::tags$button(
    type = "button", class = "remove", value = field, `aria-pressed` = "false",
    `aria-label` = str_c("Remove the value: ", name),
    shiny::HTML(str_c(
      '<svg viewBox="0 0 16 16" width="13" height="13" aria-hidden="true" fill="none" ',
      'stroke="currentColor" stroke-width="1.4" stroke-linecap="round">',
      '<path d="M2.5 4h11M6 4V2.3h4V4M4 4l.7 9.7h6.6L12 4M6.7 6.7v4.5M9.3 6.7v4.5"/></svg>'
    ))
  )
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
