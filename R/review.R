#' Review uncertain duplicates in an app
#'
#' Opens a Shiny app that shows the groups from [uncertain_refs()] one by one,
#' with the differences highlighted. Every decision is saved to `file` at once, so
#' the work can be interrupted at any time. When the app is opened again, it goes
#' to the first group without a decision.
#'
#' | button | key | meaning |
#' | --- | --- | --- |
#' | Same | `s` | the ticked articles are the same, or all if none is ticked |
#' | Different | `d` | all the remaining articles are different |
#' | Don't know | `n` | the remaining articles stay apart, as `?` |
#' | Back | `b` | return to the previous group |
#' | Skip | `k` | go on without a decision |
#' | Rows, Columns | `l` | turn the table around |
#'
#' The list on the left shows all groups, those with a tick are decided. Click a
#' group to go to it. Articles can be ticked also by the keys `1` to `9`. A decided group can be
#' decided again, the new decision replaces the old one.
#'
#' The width of the list and of the columns can be changed by dragging their right
#' edge, a double click resets it.
#'
#' The app needs the package shiny.
#'
#' @param refs Table of records with the column `article` from [match_refs()].
#' @param file Path to a `.csv` file with decisions. It is created if it does not
#'   exist, otherwise the review continues.
#' @param layout Show the records in `"columns"` or in `"rows"` at first?
#'
#' @return A Shiny app, which starts when it is printed. Then use the file in
#'   [merge_refs()].
#' @export
#' @examples
#' refs <- tibble::tibble(title = "Planning", date = c("2019", "2020")) |>
#'   match_refs()
#'
#' if (interactive()) {
#'   review_refs(refs, "decisions.csv")
#'   merge_refs(refs, "decisions.csv")
#' }
review_refs <- function(refs, file, layout = c("columns", "rows")) {
  layout <- rlang::arg_match(layout)
  rlang::check_installed("shiny", reason = "to review duplicates in an app.")
  previous <- if (file.exists(file)) read_decisions(file)
  decisions <- uncertain_refs(refs, previous)
  if (nrow(decisions) == 0) {
    abort("There are no uncertain duplicates to review.")
  }
  groups <- summarise(
    decisions, label = str_c(first(.data$title), " (", n(), ")"), .by = "group"
  )
  shiny::shinyApp(
    review_ui(groups$label, layout),
    review_server(decisions, unused_decisions(decisions, previous), file)
  )
}

# Previous decisions about articles that are not in the table now, for example
# from another search. They stay in the file.
unused_decisions <- function(decisions, previous) {
  if (is.null(previous)) {
    return(NULL)
  }
  used <- unlist(split_ids(decisions$ids))
  previous |>
    filter(!map_lgl(split_ids(.data$ids), \(id) any(id %in% used))) |>
    mutate(group = match(.data$group, unique(.data$group)) + max(decisions$group))
}

# Decisions --------------------------------------------------------------------

# Labels a, b, ..., z, aa, ab, ...
decision_labels <- c(letters, str_c(rep(letters, each = 26), rep(letters, 26)))

# Decide about one group. `ticked` are the numbers of its articles.
decide_group <- function(decisions, group, action, ticked = integer()) {
  in_group <- which(decisions$group == group)
  current <- decisions$decision[in_group]
  # A group that is already decided starts again.
  if (!anyNA(current)) {
    current[] <- NA
  }

  open <- which(is.na(current))
  chosen <- if (length(ticked) == 0) open else intersect(ticked, open)
  free <- setdiff(decision_labels, current)
  if (action == "same") {
    current[chosen] <- free[1]
    # The last article cannot be the same as any other.
    if (sum(is.na(current)) == 1) {
      current[is.na(current)] <- free[2]
    }
  } else if (action == "different") {
    current[open] <- free[seq_along(open)]
  } else if (action == "unknown") {
    current[open] <- "?"
  }

  decisions$decision[in_group] <- current
  decisions
}

is_decided <- function(decisions) {
  groups <- summarise(decisions, decided = !anyNA(.data$decision), .by = "group")
  groups$decided[order(groups$group)]
}

# The first undecided group after the current one, else the first undecided at
# all. NA when everything is decided.
next_group <- function(decisions, current = 0) {
  open <- which(!is_decided(decisions))
  c(open[open > current], open)[1]
}

# App --------------------------------------------------------------------------

review_server <- function(decisions, unused, file) {
  # Shared by all sessions, so that nothing is lost when the page is reloaded or
  # opened twice.
  current <- shiny::reactiveVal(decisions)

  function(input, output, session) {
    state <- shiny::reactiveValues(group = next_group(shiny::isolate(current())))
    n_groups <- max(decisions$group)

    shiny::observeEvent(input$action, {
      action <- input$action$type
      group <- state$group

      if (action == "back") {
        state$group <- if (is.na(group)) n_groups else max(group - 1, 1)
      } else if (action == "skip") {
        state$group <- if (is.na(group) || group == n_groups) NA else group + 1
      } else if (action == "jump") {
        state$group <- as.integer(input$action$group)
      } else if (!is.na(group)) {
        # The app sends numbers of rows as texts.
        ticked <- as.integer(unlist(input$action$rows))
        current(decide_group(current(), group, action, ticked))
        save_file(write_decisions(bind_rows(current(), unused), file), file)
        if (is_decided(current())[group]) {
          state$group <- next_group(current(), group)
        }
      }
    })

    shiny::observe(update_sidebar(session, state$group, is_decided(current())))
    shiny::observeEvent(input$close, shiny::stopApp(invisible(current())))

    output$review <- shiny::renderUI({
      if (is.na(state$group)) {
        return(show_end(file))
      }
      show_group(filter(current(), .data$group == state$group))
    })
    output$progress <- shiny::renderText({
      decided <- sum(is_decided(current()))
      show_progress("Group ", state$group, n_groups, decided)
    })
  }
}

# Fields whose values differ are highlighted.
show_group <- function(group) {
  tags <- shiny::tags
  fields <- c(
    Title = "title", Author = "author", Date = "date", Publication = "publication_title",
    Volume = "volume", Issue = "issue", Pages = "pages", Type = "item_type",
    Language = "language", DOI = "doi", Databases = "databases"
  )
  differs <- map_lgl(set_names(fields), \(field) {
    # The databases differ nearly always and it does not mean anything.
    value <- group[[field]]
    field != "databases" && n_distinct(coalesce(clean_text(value), value), na.rm = TRUE) > 1
  })
  headers <- map(seq_len(nrow(group)), \(i) {
    tags$label(
      tags$input(type = "checkbox", class = "pick", value = i), i,
      if (!is.na(group$decision[i])) tags$span(str_c("(", group$decision[i], ")"))
    )
  })
  show_cell <- function(i, field) {
    value <- group[[field]][i]
    tags$td(
      class = if (differs[[field]]) "differs",
      switch(field, doi = show_doi(value), item_type = type_label(value), value)
    )
  }
  show_records(group, headers, fields, show_cell, group$abstract_note)
}

review_ui <- function(labels, layout) {
  review_page(
    title = "Review duplicates", heading = "Are these the same article?",
    buttons = list(
      review_button("same", "Same", "s"), review_button("different", "Different", "d"),
      review_button("unknown", "Don't know", "n"), review_button("back", "Back", "b"),
      review_button("skip", "Skip", "k")
    ),
    labels = labels, script = "duplicates.js", layout = layout
  )
}
