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
          tags$p(
            shiny::textOutput("progress", inline = TRUE),
            shiny::textOutput("decision", inline = TRUE),
            tags$span(class = "legend", "Different values are yellow")
          ),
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
show_records <- function(records, headers, fields, show_cell, show_own = NULL,
                         always = character()) {
  tags <- shiny::tags
  # Fields without any value would only take space.
  used <- fields[map_lgl(fields, \(field) {
    field %in% always || !all(is.na(records[[field]]))
  })]
  show_field <- function(field, name) {
    cells <- map(seq_len(nrow(records)), \(i) {
      if (is.na(records[[field]][i])) show_missing() else show_cell(i, field)
    })
    own <- if (is.null(show_own)) {
      NULL
    } else if (field %in% value_fields()) {
      show_own(field, name)
    } else {
      tags$td()
    }
    tags$tr(tags$th(
      class = "field", `data-field` = field,
      # Only where the type can be chosen, values.js dims fields that it does not have.
      `data-types` = if (!is.null(show_own)) types_with(field),
      title = "Drag to change the order", name
    ), cells, own)
  }

  tags$table(
    # All fields, also those not used now, to remember their order.
    class = "records", `data-fields` = str_flatten(fields, ","),
    tags$thead(tags$tr(
      tags$th(), map(headers, tags$th),
      if (!is.null(show_own)) tags$th(`data-field` = "own", "Your value")
    )),
    tags$tbody(map2(unname(used), names(used), show_field))
  )
}

show_missing <- function() shiny::tags$td(class = "missing", "\u2013")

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

# The next step needs the file even when nothing is decided in the app. A file that
# exists is not touched, so its decisions cannot be lost.
create_file <- function(table, file, call = rlang::caller_env()) {
  if (file.exists(file)) {
    return(invisible())
  }
  tryCatch(
    suppressWarnings(write_table(table, file)),
    error = \(e) abort(
      str_c("Could not create the file ", file, ". Does its folder exist?"), call = call
    )
  )
}

# Mark the current and the decided items. `results` are short texts shown next to
# them. The list itself is not drawn again, so it does not lose its position.
update_sidebar <- function(session, group, decided, results = character()) {
  session$sendCustomMessage("sidebar", list(
    group = if (is.na(group)) 0 else group,
    decided = as.list(which(decided)), results = as.list(results)
  ))
}

show_end <- function(file) {
  shiny::tags$p("Everything has been shown. The decisions are in ", shiny::tags$code(file), ".")
}

show_progress <- function(name, group, n_groups, decided) {
  position <- if (is.na(group)) "" else str_c(name, group, " of ", n_groups, ", ")
  str_c(position, decided, " decided")
}

# Fields -----------------------------------------------------------------------

# The most important fields go first. Differences are highlighted only in them.
main_fields <- c(
  Type = "item_type", Title = "title", Authors = "creators", Date = "date",
  Publication = "publication_title", Conference = "conference_name", Series = "series",
  Volume = "volume", Issue = "issue", Pages = "pages", Publisher = "publisher",
  Language = "language", DOI = "doi", PMID = "pmid", ISSN = "issn", ISBN = "isbn"
)

# All fields whose value can be chosen, named by their labels.
value_fields <- function() {
  rest <- setdiff(field_names, c(main_fields, "abstract_note"))
  labels <- str_to_sentence(str_replace_all(rest, "_", " "))
  labels[rest == "url"] <- "URL"
  labels[rest == "pmcid"] <- "PMCID"
  # Zotero has two different fields called type.
  labels[rest == "type"] <- "Kind"
  c(main_fields, Abstract = "abstract_note", set_names(rest, labels))
}

# Types that have the field in Zotero. Creators and the type itself belong to all.
types_with <- function(field) {
  if (field %in% field_names) {
    str_flatten(unique(item_fields$item_type[item_fields$field == field]), " ")
  }
}

# These are only shown.
other_fields <- c(
  Tags = "tags", `Other fields` = "other", `Original type` = "source_type",
  `Source file` = "source_file"
)

# All metadata as texts.
show_values <- function(refs) {
  names <- filter(long_values(refs), .data$field == "creators")
  refs$source_file <- refs[["source_file"]] %||% rep(NA_character_, nrow(refs))
  join <- \(x) if (length(x) == 0) NA else str_flatten(x, "; ")
  refs |>
    mutate(
      creators = str_remove_all(
        names$value[match(row_number(), names$record)], fixed(" (author)")
      ),
      tags = map_chr(.data$tags, join),
      other = map_chr(.data$other, \(x) join(str_c(x$field, ": ", x$value)))
    ) |>
    select(all_of(unname(c(value_fields(), other_fields))))
}

# One value as text that page.js can find.
show_text <- function(field, value) {
  shiny::tags$span(
    class = if (field %in% c("abstract_note", "creators", "tags", "other")) "text long" else "text",
    `data-field` = field,
    `data-type` = if (field == "item_type") value,
    switch(field,
      doi = show_link(str_c("https://doi.org/", value), value),
      url = if (str_detect(value, "^https?://")) show_link(value, value) else value,
      item_type = type_label(value),
      creators = name_lines(value),
      value
    )
  )
}

# Every name on its own line, review.css keeps the line breaks.
name_lines <- function(text) str_replace_all(text, fixed("; "), "\n")

show_link <- function(url, text) {
  shiny::tags$a(href = url, target = "_blank", rel = "noopener", text)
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
