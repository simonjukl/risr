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
#'
#' Articles can be ticked also by the keys `1` to `9`. A decided group can be
#' decided again, the new decision replaces the old one.
#'
#' The app needs the package shiny.
#'
#' @param refs Table of records with the column `article` from [match_refs()].
#' @param file Path to a `.csv` file with decisions. It is created if it does not
#'   exist, otherwise the review continues.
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
review_refs <- function(refs, file) {
  rlang::check_installed("shiny", reason = "to review duplicates in an app.")
  previous <- if (file.exists(file)) read_decisions(file)
  decisions <- uncertain_refs(refs, previous)
  if (nrow(decisions) == 0) {
    abort("There are no uncertain duplicates to review.")
  }
  shiny::shinyApp(
    review_ui(),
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
  function(input, output, session) {
    state <- shiny::reactiveValues(
      decisions = decisions, group = next_group(decisions)
    )
    n_groups <- max(decisions$group)

    shiny::observeEvent(input$action, {
      action <- input$action$type
      group <- state$group

      if (action == "back") {
        state$group <- if (is.na(group)) n_groups else max(group - 1, 1)
      } else if (action == "skip") {
        state$group <- if (is.na(group) || group == n_groups) NA else group + 1
      } else if (!is.na(group)) {
        # The app sends numbers of rows as texts.
        ticked <- as.integer(unlist(input$action$rows))
        state$decisions <- decide_group(state$decisions, group, action, ticked)
        save_file(write_decisions(bind_rows(state$decisions, unused), file), file)
        if (is_decided(state$decisions)[group]) {
          state$group <- next_group(state$decisions, group)
        }
      }
    })

    shiny::observeEvent(input$close, shiny::stopApp(invisible(state$decisions)))

    output$review <- shiny::renderUI({
      if (is.na(state$group)) {
        return(show_end(file))
      }
      show_group(filter(state$decisions, .data$group == state$group))
    })
    output$progress <- shiny::renderText({
      decided <- sum(is_decided(state$decisions))
      show_progress("Group ", state$group, n_groups, decided)
    })
  }
}

# Excel locks an open file. The decisions stay in the app and the next successful
# saving writes all of them.
save_file <- function(saving, file) {
  tryCatch(
    suppressWarnings(saving),
    error = \(e) shiny::showNotification(
      str_c("Could not save ", basename(file), ". Is it open in another program?"),
      type = "error", duration = NULL
    )
  )
}

show_end <- function(file) {
  shiny::tags$p("Everything has been shown. The decisions are in ", shiny::tags$code(file), ".")
}

show_progress <- function(name, group, n_groups, decided) {
  position <- if (is.na(group)) "" else str_c(name, group, " of ", n_groups, ", ")
  str_c(position, decided, " decided")
}

show_abstract <- function(abstract, columns, open) {
  tags <- shiny::tags
  if (!is.na(abstract)) {
    tags$tr(class = "abstract", tags$td(), tags$td(), tags$td(
      colspan = columns,
      tags$details(open = if (open) NA, tags$summary("Abstract"), abstract)
    ))
  }
}

# One article per row. Columns whose values differ are highlighted.
show_group <- function(group) {
  tags <- shiny::tags
  columns <- c(
    Title = "title", Author = "author", Date = "date", Publication = "publication_title",
    Volume = "volume", Issue = "issue", Pages = "pages", Type = "item_type",
    Language = "language", DOI = "doi", Databases = "databases"
  )
  differs <- map_lgl(columns, \(column) {
    # The databases differ nearly always and it does not mean anything.
    column != "databases" && n_distinct(coalesce(clean_text(group[[column]]), group[[column]]), na.rm = TRUE) > 1
  })

  show_row <- function(i) {
    cells <- map(seq_along(columns), \(j) {
      value <- group[[columns[j]]][i]
      class <- if (is.na(value)) "missing" else if (differs[j]) "differs"
      tags$td(class = class, coalesce(value, "\u2013"))
    })
    shiny::tagList(
      tags$tr(
        tags$td(tags$label(
          tags$input(type = "checkbox", class = "pick", value = i), i
        )),
        tags$td(class = "decision", coalesce(group$decision[i], "")),
        cells
      ),
      show_abstract(group$abstract_note[i], length(columns), open = nrow(group) <= 3)
    )
  }

  tags$table(
    tags$thead(tags$tr(tags$th(), tags$th(), map(names(columns), tags$th))),
    tags$tbody(map(seq_len(nrow(group)), show_row))
  )
}

review_ui <- function() {
  review_page(
    title = "Review duplicates", heading = "Are these the same article?",
    buttons = list(
      review_button("same", "Same", "s"), review_button("different", "Different", "d"),
      review_button("unknown", "Don't know", "n"), review_button("back", "Back", "b"),
      review_button("skip", "Skip", "k")
    ),
    script = review_js
  )
}

review_button <- function(action, label, key) {
  shiny::tags$button(
    type = "button", class = "action", `data-action` = action, label, shiny::tags$kbd(key)
  )
}

# The page of both apps. `script` defines sendAction(), which is called by buttons.
review_page <- function(title, heading, buttons, script) {
  tags <- shiny::tags
  shiny::fluidPage(
    title = title,
    tags$head(
      tags$style(shiny::HTML(review_css)),
      tags$script(shiny::HTML(script)), tags$script(shiny::HTML(buttons_js))
    ),
    tags$header(
      tags$h1(heading),
      tags$p(shiny::textOutput("progress", inline = TRUE)),
      buttons,
      shiny::actionButton("close", "Close")
    ),
    shiny::uiOutput("review")
  )
}

review_css <- "
  header { position: sticky; top: 0; background: #fff; padding: 12px 0; z-index: 1; }
  header h1 { font-size: 22px; margin: 0 0 4px; }
  button.action { margin-right: 6px; padding: 6px 12px; }
  kbd { margin-left: 6px; color: #444; background: #eee; box-shadow: none; }
  table { width: 100%; border-collapse: collapse; }
  th, td { padding: 6px 8px; text-align: left; vertical-align: top; }
  tbody tr:not(.abstract) { border-top: 1px solid #ccc; }
  td.differs { background: #fff0c2; }
  label.pick-value { display: flex; gap: 6px; font-weight: normal; margin: 0; cursor: pointer; }
  label.pick-value:has(:checked) { font-weight: bold; }
  td.missing { color: #767676; }
  td.decision { font-weight: bold; }
  summary { display: list-item; cursor: pointer; }
  table.values { table-layout: fixed; }
  table.values th:first-child { width: 110px; }
  table.values tr { border-top: 1px solid #ccc; }
  table.values td { overflow-wrap: anywhere; }
  tr.abstract td { padding-top: 0; color: #333; max-width: 0; }
"

# One event carries the action and the ticked rows, so that they always belong
# to the group on the screen.
review_js <- "
  function sendAction(type) {
    var rows = Array.from(document.querySelectorAll('.pick:checked')).map(x => x.value);
    Shiny.setInputValue('action', {type: type, rows: rows}, {priority: 'event'});
  }
  document.addEventListener('keydown', function(event) {
    if (event.ctrlKey || event.metaKey || event.altKey || event.repeat) return;
    var keys = {s: 'same', d: 'different', n: 'unknown', b: 'back', k: 'skip'};
    if (keys[event.key]) sendAction(keys[event.key]);
    var box = document.querySelectorAll('.pick')[Number(event.key) - 1];
    if (/^[1-9]$/.test(event.key) && box) box.checked = !box.checked;
  });
"

buttons_js <- "
  document.addEventListener('click', function(event) {
    var button = event.target.closest('button.action');
    if (button) { sendAction(button.dataset.action); button.blur(); }
  });
"
