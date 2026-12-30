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
  expect_error(conflicting_values(merged, "extra"), "extra")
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
