# Parts shared by the apps review_refs() and review_values(). Styles and scripts
# are in inst/app.

app_file <- function(name) {
  path <- system.file("app", name, package = "risr", mustWork = TRUE)
  shiny::HTML(str_c(readLines(path, encoding = "UTF-8"), collapse = "\n"))
}

# `labels` are the items in the list on the left. `script` is the file that
# defines sendAction(), which is called by the buttons.
review_page <- function(title, heading, buttons, labels, script, layout) {
  tags <- shiny::tags
  items <- map2(labels, seq_along(labels), \(label, i) {
    tags$li(tags$button(
      type = "button", class = "jump", value = i, title = label,
      tags$span(class = "number", i), tags$span(class = "label-text", label)
    ))
  })
  shiny::fluidPage(
    title = title,
    tags$head(
      tags$style(app_file("review.css")),
      tags$script(app_file("page.js")), tags$script(app_file(script))
    ),
    tags$div(
      class = "layout", `data-layout` = layout,
      tags$nav(`aria-label` = "All items", tags$ol(unname(items))),
      tags$div(class = "resizer"),
      tags$main(
        tags$header(
          tags$h1(heading),
          tags$p(shiny::textOutput("progress", inline = TRUE)),
          buttons,
          tags$button(
            type = "button", class = "toggle", title = "Show records in rows or in columns",
            tags$span(id = "layout-name", "Rows"), tags$kbd("l")
          ),
          shiny::actionButton("close", "Close")
        ),
        shiny::uiOutput("review")
      )
    )
  )
}

review_button <- function(action, label, key) {
  shiny::tags$button(
    type = "button", class = "action", `data-action` = action, label, shiny::tags$kbd(key)
  )
}

# Records in columns, page.js can turn the table around. `headers` has one tag for
# every record. `show_cell` makes a cell from the number of the record and a field,
# `show_own` makes the input for an own value, if there should be any. The fields
# in `always` are shown even when no record has them.
show_records <- function(records, headers, fields, show_cell, abstracts,
                         show_own = NULL, always = character()) {
  tags <- shiny::tags
  rows <- seq_len(nrow(records))
  # Fields without any value would only take space.
  fields <- fields[map_lgl(fields, \(field) {
    field %in% always || !all(is.na(records[[field]]))
  })]

  tags$table(
    class = "records",
    tags$thead(tags$tr(
      tags$th(), map(headers, tags$th), if (!is.null(show_own)) tags$th("Your value")
    )),
    tags$tbody(
      map2(unname(fields), names(fields), \(field, name) {
        tags$tr(tags$th(name), map(rows, \(i) {
          if (is.na(records[[field]][i])) show_missing() else show_cell(i, field)
        }), if (!is.null(show_own)) show_own(field, name))
      }),
      if (!all(is.na(abstracts))) {
        tags$tr(tags$th("Abstract"), map(abstracts, \(text) {
          if (is.na(text)) show_missing() else tags$td(tags$div(class = "abstract", text))
        }), if (!is.null(show_own)) tags$td())
      }
    )
  )
}

show_missing <- function() shiny::tags$td(class = "missing", "\u2013")

show_doi <- function(doi) {
  shiny::tags$a(href = str_c("https://doi.org/", doi), target = "_blank", rel = "noopener", doi)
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

# Mark the current and the decided items. The list itself is not drawn again, so
# it does not lose its position.
update_sidebar <- function(session, group, decided) {
  session$sendCustomMessage(
    "sidebar", list(group = if (is.na(group)) 0 else group, decided = as.list(which(decided)))
  )
}

show_end <- function(file) {
  shiny::tags$p("Everything has been shown. The decisions are in ", shiny::tags$code(file), ".")
}

show_progress <- function(name, group, n_groups, decided) {
  position <- if (is.na(group)) "" else str_c(name, group, " of ", n_groups, ", ")
  str_c(position, decided, " decided")
}

# Types ------------------------------------------------------------------------

# Name of a type in words, in Zotero and in .bib, such as "Web page (webpage,
# @misc / @online)". When the dialects differ, BibTeX goes first and BibLaTeX second.
type_label <- function(item_type) {
  words <- item_type |>
    str_replace_all("([A-Z])", " \\1") |>
    str_to_sentence() |>
    str_replace("^Tv ", "TV ")
  bibtex <- bib_type(item_type, "bibtex")
  biblatex <- bib_type(item_type, "biblatex")
  bib <- if_else(bibtex == biblatex, str_c("@", bibtex), str_c("@", bibtex, " / @", biblatex))
  str_c(words, " (", item_type, coalesce(str_c(", ", bib), ""), ")")
}

# The usual type in .bib, see choose_type().
bib_type <- function(item_type, format) {
  map <- filter(type_map, .data$format == .env$format, .data$write)
  map$type[match(item_type, map$item_type)]
}

# Notes and attachments are not references, so they cannot be chosen.
citable_types <- function() {
  sort(item_types$item_type[!is.na(bib_type(item_types$item_type, "bibtex"))])
}
