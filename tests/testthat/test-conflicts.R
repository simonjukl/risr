refs <- tibble::tibble(
  item_type = c("conferencePaper", "journalArticle", "document", "journalArticle", "bookSection", "journalArticle"),
  source_type = c("CONF", "JOUR", "GEN", "JOUR", "CHAP", "JOUR"),
  title = c("One", "ONE", "Two", "Two", "Three", "Three"),
  doi = c("10.1000/1", "10.1000/1", "10.1000/2", "10.1000/2", "10.1000/3", "10.1000/3"),
  date = c("2020", "2021-05", "2020", "2020-01", "2020", "2020"),
  creators = list(
    tibble::tibble(role = "author", family = "Doe", given = "J"),
    tibble::tibble(role = "author", family = "Doe", given = "Jane"), NULL, NULL, NULL, NULL
  ),
  archive_location = as.character(1:6), abstract_note = c("x", NA, "x", NA, "x", NA),
  tags = rep(list("src:scopus", "src:wos"), 3)
)
merged <- merge_refs(match_refs(refs))

test_that("an unknown type does not win and an article wins over a conference paper", {
  expect_equal(merged$item_type, c("journalArticle", "journalArticle", "bookSection"))
  expect_equal(merged$source_type, c("JOUR", "JOUR", "CHAP"))
  expect_equal(best_type(c(NA, "document")), 2)
  expect_equal(best_type(c("document", "thesis", "book")), 2)
  expect_equal(best_type(NA_character_), 1)
})

test_that("different values are listed, small differences are not", {
  result <- conflicting_values(merged)
  expect_equal(result$title, merged$title[c(1, 3)])
  expect_equal(result$values[1], "scopus:1 = conferencePaper | wos:2 = journalArticle")
  expect_true(all(is.na(result$decision)))

  expect_equal(conflicting_values(merged, c("title", "date", "creators"))$field, c("date", "creators"))
  expect_error(conflicting_values(merged, "nonsense"), "nonsense")
  expect_error(conflicting_values(refs), "merge_refs")
})

test_that("chosen values are applied with those that belong to them", {
  values <- conflicting_values(merged, c("item_type", "creators"))
  values$decision <- c("scopus:1", "wos:2", NA)
  result <- apply_values(merged, values)

  expect_equal(result$item_type, c("conferencePaper", "journalArticle", "bookSection"))
  expect_equal(result$source_type[1], "CONF")
  expect_equal(result$creators[[1]]$given, "Jane")
  expect_equal(result$merged_from, merged$merged_from)
  expect_equal(apply_values(merged, values[0, ]), merged)

  values$decision[1] <- "scopus:99"
  expect_warning(apply_values(merged, values), "scopus:99")
})

test_that("the app saves the selected values and continues where it ended", {
  skip_if_not_installed("shiny")
  file <- withr::local_tempfile(fileext = ".csv")
  act <- \(session, type, picks = list()) session$setInputs(action = list(type = type, picks = picks))

  shiny::testServer(review_values(merged, file), {
    expect_equal(state$group, 1)
    expect_equal(article()$selected[["item_type"]], 2)
    # The type is saved always, other fields only when they were changed.
    act(session, "use", list(item_type = "1", date = "1", creators = "2"))
    expect_equal(state$group, 2)
    expect_equal(read_values(file)$field, c("item_type", "creators"))
  })
  shiny::testServer(review_values(merged, file), {
    expect_equal(state$group, 2)
    session$setInputs(action = list(type = "jump", group = "1"))
    expect_equal(state$group, 1)
    expect_equal(article()$selected[["item_type"]], 1)
    act(session, "use", list(item_type = "2", creators = "2"))
    act(session, "use")
    expect_true(is.na(state$group))
  })

  saved <- read_values(file)
  expect_equal(saved$decision[saved$field == "item_type"], c("wos:2", "scopus:5"))
  result <- apply_values(merged, file)
  expect_equal(result$item_type, merged$item_type)
  expect_equal(result$creators[[1]]$given, "Jane")
})

test_that("the file exists even when the app is closed without a choice", {
  skip_if_not_installed("shiny")
  file <- withr::local_tempfile(fileext = ".csv")
  shiny::testServer(review_values(merged, file), expect_equal(state$group, 1))
  expect_equal(names(read_values(file)), names(conflicting_values(merged)))
  expect_equal(apply_values(merged, file), merged)
  expect_error(apply_values(merged, "missing.csv"), "missing.csv")

  # An existing file is not changed only by opening the app.
  shiny::testServer(review_values(merged, file), {
    session$setInputs(action = list(type = "use", picks = list(item_type = "1")))
  })
  before <- readBin(file, "raw", 1e5)
  shiny::testServer(review_values(merged, file), expect_equal(state$group, 2))
  expect_message(review_values(merged[2, ], file), "no different")
  expect_equal(readBin(file, "raw", 1e5), before)
  expect_equal(read_values(file)$decision, "scopus:1")
})

test_that("no different values give a message and an empty table", {
  skip_if_not_installed("shiny")
  file <- withr::local_tempfile(fileext = ".csv")
  expect_message(review_values(merged[2, ], file), "no different")
  expect_equal(apply_values(merged[2, ], file), merged[2, ])

  # Not even one article was merged.
  apart <- merge_refs(match_refs(refs[c(1, 3), ]))
  expect_equal(nrow(conflicting_values(apart)), 0)
  file <- withr::local_tempfile(fileext = ".csv")
  expect_message(review_values(apart, file), "no different")
  expect_equal(apply_values(apart, file), apart)
})

test_that("choices stay when the page is reloaded", {
  skip_if_not_installed("shiny")
  file <- withr::local_tempfile(fileext = ".csv")
  app <- review_values(merged, file)
  use <- list(type = "use", picks = list())

  shiny::testServer(app, session$setInputs(action = use))
  shiny::testServer(app, {
    expect_equal(state$group, 2)
    session$setInputs(action = use)
  })
  expect_equal(nrow(read_values(file)), 2)
})

test_that("own values are used instead of those from databases", {
  own <- tibble::tribble(
    ~field, ~own,
    "item_type", "webpage",
    "title", "My title",
    "creators", "Doe, Jane; {Tower, Inc.}; WHO; Roe, R. (editor)",
    "pages", "351 \u2013 4",
    "doi", "https://doi.org/10.1000/9",
    "language", "English"
  ) |>
    dplyr::mutate(title = "One", values = "", decision = "scopus:1", ids = "scopus:1 | wos:2")
  result <- apply_values(merged, own)

  expect_equal(result$item_type, c("webpage", merged$item_type[-1]))
  expect_equal(result$source_type, c(NA, merged$source_type[-1]))
  expect_equal(result$title[1], "My title")
  expect_equal(result$pages[1], "351-354")
  expect_equal(result$doi[1], "10.1000/9")
  expect_equal(result$language, c("en", NA, NA))
  expect_equal(result$creators[[1]], tibble::tibble(
    role = c("author", "author", "author", "editor"), family = c("Doe", NA, NA, "Roe"),
    given = c("Jane", NA, NA, "R."), literal = c(NA, "Tower, Inc.", "WHO", NA)
  ))
  expect_equal(result$merged_from, merged$merged_from)

  own$own[1] <- "article"
  expect_error(apply_values(merged, own), "article")
})

test_that("the text of creators can be read back", {
  creators <- tibble::tibble(
    role = c("author", "author", "editor"), family = c("Doe", NA, "Roe"),
    given = c("J", NA, NA), literal = c(NA, "Tower, Inc.", NA)
  )
  shown <- show_values(complete_refs(tibble::tibble(creators = list(creators))))
  expect_equal(parse_creators(shown$creators), creators)
})

test_that("own values are saved in the app and can be cleared", {
  skip_if_not_installed("shiny")
  file <- withr::local_tempfile(fileext = ".csv")
  use <- \(session, ...) session$setInputs(action = list(type = "use", picks = list(), own = list(...)))

  shiny::testServer(review_values(merged, file), {
    use(session, item_type = "thesis", volume = " 7 ")
    expect_equal(state$group, 2)
    session$setInputs(action = list(type = "jump", group = "1"))
    expect_equal(article()$own, c(item_type = "thesis", volume = "7"))
  })
  result <- apply_values(merged, file)
  expect_equal(result$item_type[1], "thesis")
  expect_equal(result$volume, c("7", NA, NA))

  # Another run of the app.
  shiny::testServer(review_values(merged, file), {
    expect_equal(state$group, 2)
    session$setInputs(action = list(type = "jump", group = "1"))
    use(session, item_type = "")
  })
  saved <- read_values(file)
  expect_equal(saved$field, "item_type")
  expect_equal(saved$decision, "wos:2")
  expect_equal(apply_values(merged, file)$item_type, merged$item_type)
})

test_that("types have names from Zotero and .bib", {
  expect_equal(
    type_label(c("journalArticle", "webpage", "tvBroadcast", "note", NA)),
    c(
      "Journal article (journalArticle, @article)", "Webpage (webpage, @misc / @online)",
      "TV broadcast (tvBroadcast, @misc / @video)", "Note (note)", NA
    )
  )
  expect_length(citable_types(), 37)
})

test_that("every field can be chosen and has its own label", {
  expect_setequal(value_fields(), c("item_type", "creators", field_names))
  expect_equal(anyDuplicated(names(c(value_fields(), other_fields))), 0)

  refs <- merged
  refs$merged_from[[1]]$url <- c("https://a.org", "https://b.org")
  values <- conflicting_values(refs, "url")
  values$decision <- "wos:2"
  expect_equal(apply_values(refs, values)$url, c("https://b.org", NA, NA))
})

test_that("the app knows which types have a field", {
  has_type <- \(field, type) type %in% str_split_1(types_with(field), " ")
  expect_true(has_type("conference_name", "conferencePaper"))
  expect_false(has_type("conference_name", "journalArticle"))
  # Fields with different names in Zotero share one column.
  expect_true(has_type("publication_title", "bookSection"))
  expect_true(has_type("publisher", "thesis"))
  # These belong to every type.
  expect_null(types_with("creators"))
  expect_null(types_with("item_type"))
  expect_null(types_with("tags"))
})

test_that("a value can be removed completely", {
  refs <- dplyr::mutate(merged, volume = "7")
  removed <- tibble::tibble(
    field = c("volume", "creators", "date", "doi", "pages", "language"), own = "<remove>",
    title = "One", values = "", decision = NA, ids = "scopus:1 | wos:2"
  )
  result <- apply_values(refs, removed)
  expect_equal(result$volume, c(NA, "7", "7"))
  expect_equal(nrow(result$creators[[1]]), 0)
  expect_true(all(is.na(unlist(result[1, c("date", "doi", "pages", "language")]))))
  # Other articles and the original records stay.
  expect_equal(result$date[-1], refs$date[-1])
  expect_equal(result$merged_from, refs$merged_from)

  # Every record has a type.
  removed$field[1] <- "item_type"
  expect_error(apply_values(refs, removed), "<remove>")
})

test_that("the app remembers a removed value", {
  skip_if_not_installed("shiny")
  file <- withr::local_tempfile(fileext = ".csv")
  shiny::testServer(review_values(merged, file), {
    session$setInputs(action = list(
      type = "use", picks = list(), own = list(title = "<remove>")
    ))
  })
  expect_equal(apply_values(merged, file)$title, c(NA, merged$title[-1]))
  shiny::testServer(review_values(merged, file), {
    session$setInputs(action = list(type = "jump", group = "1"))
    expect_match(output$review$html, "name=\"title\"[^>]*data-removed")
    expect_no_match(output$review$html, "&lt;remove&gt;", fixed = TRUE)
  })
})

test_that("creators can be written on separate lines", {
  own <- tibble::tibble(
    title = "One", field = "creators", values = "", decision = NA,
    own = "Doe, Jane\n Roe, R. (editor)\n\nWHO\n", ids = "scopus:1 | wos:2"
  )
  creators <- apply_values(merged, own)$creators[[1]]
  expect_equal(creators$family, c("Doe", "Roe", NA))
  expect_equal(creators$role, c("author", "editor", "author"))
  expect_equal(creators$literal, c(NA, NA, "WHO"))

  skip_if_not_installed("shiny")
  file <- withr::local_tempfile(fileext = ".csv")
  shiny::testServer(review_values(merged, file), {
    session$setInputs(action = list(
      type = "use", picks = list(), own = list(creators = "Doe, Jane\nWHO")
    ))
    session$setInputs(action = list(type = "jump", group = "1"))
    expect_match(output$review$html, "Doe, Jane\nWHO</textarea>", fixed = TRUE)
  })
  # One line of the file for one value.
  expect_equal(read_values(file)$own[read_values(file)$field == "creators"], "Doe, Jane; WHO")
})
