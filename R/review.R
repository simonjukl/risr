#' Review uncertain duplicates in an app
#'
#' Opens a Shiny app that shows the groups from [uncertain_refs()] one by one,
#' with the differences highlighted in yellow. Small ones, such as case and
#' punctuation, do not count. Every decision is saved to `file` at once, so
#' the work can be interrupted at any time. When the app is opened again, it goes
#' to the first group without a decision.
#'
#' The file is created before the app starts, so [merge_refs()] can use it even when
#' nothing was decided. Articles without a decision stay apart.
#'
#' | button | key | meaning |
#' | --- | --- | --- |
#' | Same | `s` | the ticked articles are the same, or all without a decision if none is ticked |
#' | Different | `d` | all the remaining articles are different |
#' | Don't know | `n` | the remaining articles stay apart, as `?` |
#' | Back | `b` | return to the previous group |
#' | Skip | `k` | go on without a decision |
#' | Rows, Columns | `l` | turn the table around |
#'
#' The list on the left shows all groups, those with a tick are decided and have the
#' result next to it: same, different, don't know, or mixed when only some articles are
#' the same. Click a group to go to it and see the decision above the table and next to
#' the number of each article. Articles can be ticked also by the keys `1` to `9`. A decided group can be
#' decided again, the new decision replaces the old one.
#'
#' Same needs at least two articles. With only one ticked nothing is saved and the app
#' asks for the other ones. To add an article to one that is already decided, tick both.
#'
#' The width of the list and of the columns can be changed by dragging their right
#' edge, a double click resets it. Drag the name of a field to change the order of
#' fields, a double click on it restores the original order. The browser remembers
#' these settings for the next time.
#'
#' The app needs the package shiny.
#'
#' @param refs Table of records with the column `article` from [match_refs()].
#' @param file Path to a `.csv` file with decisions. It is created if it does not
#'   exist, otherwise the review continues.
#' @param layout Show the records in `"columns"` or in `"rows"` at first?
#'
#' @return A Shiny app, which starts when it is printed. Then use the file in
#'   [merge_refs()]. When there are no uncertain duplicates, a message says so and
#'   the empty table of decisions is returned invisibly instead of the app.
#' @export
#' @examples
#' refs <- tibble::tibble(title = "Planning", date = c("2019", "2020")) |>
#'   match_refs()
#'
#' if (interactive()) {
#'   refs |> review_refs("decisions.csv")
#'   refs |> merge_refs("decisions.csv")
#' }
review_refs <- function(refs, file, layout = c("columns", "rows")) {
  layout <- rlang::arg_match(layout)
  rlang::check_installed("shiny", reason = "to review duplicates in an app.")
  previous <- if (file.exists(file)) read_decisions(file)
  decisions <- uncertain_refs(refs, previous)
  create_file(decisions, file)
  if (nrow(decisions) == 0) {
    rlang::inform("There are no uncertain duplicates to review. Continue with `merge_refs()`.")
    return(invisible(decisions))
  }
  groups <- summarise(
    decisions, label = str_c(first(.data$title), " (", n(), ")"), .by = "group"
  )
  details <- article_details(refs, decisions)
  shiny::shinyApp(
    review_ui(groups$label, layout),
    review_server(decisions, details, unused_decisions(decisions, previous), file)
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
  if (action == "same") {
    chosen <- if (length(ticked) == 0) open else ticked
    # Articles that were already the same as a ticked one stay the same.
    old <- setdiff(current[chosen], c(NA, "?"))
    label <- c(old, setdiff(decision_labels, current))[1]
    current[union(chosen, which(current %in% old))] <- label
    # The last article cannot be the same as any other.
    if (sum(is.na(current)) == 1) {
      current[is.na(current)] <- setdiff(decision_labels, current)[1]
    }
  } else if (action == "different") {
    current[open] <- setdiff(decision_labels, current)[seq_along(open)]
  } else if (action == "unknown") {
    current[open] <- "?"
  }

  decisions$decision[in_group] <- current
  decisions
}

# One article cannot be the same as nothing.
is_enough <- function(decisions, group, ticked) {
  current <- decisions$decision[decisions$group == group]
  n_open <- if (anyNA(current)) sum(is.na(current)) else length(current)
  (if (length(ticked) == 0) n_open else length(ticked)) > 1
}

# What was decided about the articles of one group, as a sentence.
describe_decision <- function(decision) {
  if (all(is.na(decision))) {
    return("")
  }
  if (all(decision %in% "?")) {
    return("Saved: don't know")
  }
  same <- same_articles(decision)
  is_single <- !decision %in% c(NA, "?") & lengths(same) == 0
  if (all(is_single)) {
    return("Saved: all are different")
  }
  if (all(lengths(same) == length(decision) - 1)) {
    return("Saved: all are the same")
  }

  say <- function(articles, text) {
    if (length(articles) > 0) {
      str_c(list_articles(articles), if (length(articles) == 1) " is " else " are ", text)
    }
  }
  groups <- unique(map2(which(lengths(same) > 0), same[lengths(same) > 0], \(i, x) sort(c(i, x))))
  str_c("Saved: ", str_flatten(c(
    map_chr(groups, say, "the same"),
    say(which(is_single), "different"),
    say(which(decision %in% "?"), "unknown"),
    say(which(is.na(decision)), "not decided yet")
  ), "; "))
}

# The same as a note for every article.
describe_articles <- function(decision) {
  same <- same_articles(decision)
  case_when(
    is.na(decision) ~ NA,
    decision == "?" ~ "don't know",
    lengths(same) > 0 ~ str_c("same as ", map_chr(same, list_articles)),
    .default = "different"
  )
}

# One word for the list of groups, empty when the group is not decided.
summarise_decisions <- function(decisions) {
  map_chr(split(decisions$decision, decisions$group), \(decision) {
    n_same <- lengths(same_articles(decision))
    if (anyNA(decision)) {
      ""
    } else if (all(decision == "?")) {
      "don't know"
    } else if (all(n_same == length(decision) - 1)) {
      "same"
    } else if (all(n_same == 0 & decision != "?")) {
      "different"
    } else {
      "mixed"
    }
  }) |>
    unname()
}

# Numbers of the other articles with the same decision.
same_articles <- function(decision) {
  map(seq_along(decision), \(i) {
    if (decision[i] %in% c(NA, "?")) integer() else setdiff(which(decision == decision[i]), i)
  })
}

list_articles <- function(articles) str_flatten_comma(articles, last = " and ")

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

review_server <- function(decisions, details, unused, file) {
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
        if (action == "same" && !is_enough(current(), group, ticked)) {
          shiny::showNotification(
            "Nothing was saved. Tick at least two articles that are the same.",
            type = "warning"
          )
          return()
        }
        current(decide_group(current(), group, action, ticked))
        save_file(write_decisions(bind_rows(current(), unused), file), file)
        if (is_decided(current())[group]) {
          state$group <- next_group(current(), group)
        }
      }
    })

    shiny::observe(update_sidebar(
      session, state$group, is_decided(current()), summarise_decisions(current())
    ))
    shiny::observeEvent(input$close, shiny::stopApp(invisible(current())))

    output$review <- shiny::renderUI({
      if (is.na(state$group)) {
        return(show_end(file))
      }
      in_group <- decisions$group == state$group
      show_group(current()[in_group, ], details[in_group, ])
    })
    output$decision <- shiny::renderText({
      describe_decision(current()$decision[decisions$group == state$group])
    })
    output$progress <- shiny::renderText({
      decided <- sum(is_decided(current()))
      show_progress("Group ", state$group, n_groups, decided)
    })
  }
}

# All metadata of the articles in `decisions`. An article with more records is
# shown as it would be after merging.
article_details <- function(refs, decisions) {
  first_id <- map_chr(split_ids(decisions$ids), 1)
  article <- refs$article[match(first_id, record_ids(complete_refs(refs)))]
  used <- refs[refs$article %in% article, ]
  merge_refs(used) |>
    complete_refs() |>
    show_values() |>
    slice(match(.env$article, unique(used$article))) |>
    mutate(databases = decisions$databases)
}

# Fields whose values differ are highlighted.
show_group <- function(group, details) {
  tags <- shiny::tags
  differs <- map_lgl(set_names(main_fields), \(field) {
    value <- details[[field]]
    n_distinct(coalesce(clean_text(value), value), na.rm = TRUE) > 1
  })
  notes <- describe_articles(group$decision)
  headers <- map(seq_len(nrow(group)), \(i) {
    tags$label(
      tags$input(type = "checkbox", class = "pick", value = i), i,
      if (!is.na(notes[i])) tags$span(class = "saved", notes[i])
    )
  })
  show_cell <- function(i, field) {
    tags$td(
      class = if (field %in% main_fields && differs[[field]]) "differs",
      show_text(field, details[[field]][i])
    )
  }
  fields <- c(value_fields(), other_fields)
  fields <- append(fields, c(Databases = "databases"), length(main_fields))
  show_records(details, headers, fields, show_cell)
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
