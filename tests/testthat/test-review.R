refs <- match_refs(tibble::tibble(
  title = c("Towers", "Towers", "Towers", "Hanoi", "Hanoi"),
  date = c("2018", "2019", "2020", "2001", "2002"),
  archive_location = as.character(1:5), tags = list("src:wos")
))
decisions <- uncertain_refs(refs)

test_that("a group can be decided at once or by parts", {
  decide <- \(...) decide_group(decisions, 1, ...)$decision[1:3]

  expect_equal(decide("same"), c("a", "a", "a"))
  expect_equal(decide("different"), c("a", "b", "c"))
  expect_equal(decide("unknown"), rep("?", 3))
  # The third article is left alone, so it is different.
  expect_equal(decide("same", c(1, 2)), c("a", "a", "b"))
})

test_that("a larger group is decided step by step", {
  large <- tibble::tibble(group = 1L, decision = NA_character_, ids = letters[1:5])
  first <- decide_group(large, 1, "same", c(1, 3))
  expect_equal(first$decision, c("a", NA, "a", NA, NA))
  expect_equal(decide_group(first, 1, "different")$decision, c("a", "b", "a", "c", "d"))
  expect_equal(decide_group(first, 1, "same", 4:5)$decision, c("a", "c", "a", "b", "b"))
})

test_that("one ticked article is not saved as different", {
  expect_false(is_enough(decisions, 1, 2))
  expect_true(is_enough(decisions, 1, c(1, 2)))
  expect_true(is_enough(decisions, 1, integer()))
  # Only one is left without a decision, so it is not clear what it is the same as.
  partly <- dplyr::mutate(decisions[1:3, ], decision = c("a", "b", NA))
  expect_false(is_enough(partly, 1, integer()))

  skip_if_not_installed("shiny")
  file <- withr::local_tempfile(fileext = ".csv")
  shiny::testServer(review_refs(refs, file), {
    session$setInputs(action = list(type = "same", rows = list("2")))
    expect_equal(state$group, 1)
    expect_true(all(is.na(read_decisions(file)$decision)))
    session$setInputs(action = list(type = "same", rows = list("2", "3")))
    expect_equal(read_decisions(file)$decision[1:3], c("b", "a", "a"))
  })
})

test_that("an article can be added to those that are already the same", {
  partly <- tibble::tibble(group = 1L, decision = c("a", "a", "b", NA, NA), ids = letters[1:5])
  decide <- \(ticked) decide_group(partly, 1, "same", ticked)$decision
  expect_equal(decide(c(1, 4)), c("a", "a", "b", "a", "c"))
  # Both ticked articles bring those that are the same as them.
  expect_equal(decide(c(2, 3)), c("a", "a", "a", NA, NA))
  expect_equal(decide(4:5), c("a", "a", "b", "c", "c"))
})

test_that("decisions are described in words", {
  expect_equal(describe_decision(c(NA, NA)), "")
  expect_equal(describe_decision(c("a", "a")), "Saved: all are the same")
  expect_equal(describe_decision(c("a", "b", "c")), "Saved: all are different")
  expect_equal(describe_decision(c("?", "?")), "Saved: don't know")
  expect_equal(
    describe_decision(c("b", "a", "b", "c", "?", NA)),
    "Saved: 1 and 3 are the same; 2 and 4 are different; 5 is unknown; 6 is not decided yet"
  )
  expect_equal(
    describe_decision(c("a", "b", "b", "a")), "Saved: 1 and 4 are the same; 2 and 3 are the same"
  )
  expect_equal(
    describe_articles(c("a", "a", "a", "b", "?", NA)),
    c("same as 2 and 3", "same as 1 and 3", "same as 1 and 2", "different", "don't know", NA)
  )

  groups <- tibble::tibble(
    group = rep(1:6, each = 2), decision = c("a", "a", "a", "b", "?", "?", NA, NA, "a", "?", "a", NA)
  )
  expect_equal(summarise_decisions(groups), c("same", "different", "don't know", "", "mixed", ""))
})

test_that("the saved decision is shown when the group is opened again", {
  skip_if_not_installed("shiny")
  file <- withr::local_tempfile(fileext = ".csv")
  shiny::testServer(review_refs(refs, file), {
    expect_equal(output$decision, "")
    session$setInputs(action = list(type = "same", rows = list("1", "3")))
    expect_equal(output$decision, "")
    session$setInputs(action = list(type = "jump", group = "1"))
    expect_equal(output$decision, "Saved: 1 and 3 are the same; 2 is different")
    expect_match(output$review$html, "same as 3", fixed = TRUE)
  })
})

test_that("a decided group starts again", {
  done <- decide_group(decisions, 1, "different")
  expect_equal(decide_group(done, 1, "same")$decision[1:3], rep("a", 3))
})

test_that("the next undecided group is found", {
  first <- decide_group(decisions, 1, "same")
  second <- decide_group(decisions, 2, "same")
  expect_equal(next_group(first, 1), 2)
  expect_equal(next_group(second, 2), 1)
  expect_equal(next_group(decide_group(first, 2, "same"), 2), NA_integer_)
})

test_that("decisions from another search stay in the file", {
  previous <- tibble::tibble(
    group = c(1L, 5L, 5L), decision = "a", ids = c("wos:1", "wos:98", "wos:99")
  )
  expect_equal(unused_decisions(decisions, previous)$ids, c("wos:98", "wos:99"))
  expect_equal(unused_decisions(decisions, previous)$group, c(3, 3))
})

test_that("a file that cannot be saved does not stop the app", {
  skip_if_not_installed("shiny")
  folder <- withr::local_tempfile()
  dir.create(folder)
  app <- review_refs(refs, file.path(folder, "decisions.csv"))
  unlink(folder, recursive = TRUE)

  shiny::testServer(app, {
    session$setInputs(action = list(type = "same", rows = list()))
    expect_equal(state$group, 2)
    expect_match(output$progress, "1 decided")
  })
})

test_that("the app saves every decision and continues where it ended", {
  skip_if_not_installed("shiny")
  file <- withr::local_tempfile(fileext = ".csv")
  act <- \(session, type, rows = list()) session$setInputs(action = list(type = type, rows = rows))

  shiny::testServer(review_refs(refs, file), {
    expect_equal(state$group, 1)
    act(session, "same", list("1", "2"))
    expect_equal(read_decisions(file)$decision[1:3], c("a", "a", "b"))
    expect_equal(state$group, 2)
    act(session, "back")
    expect_equal(state$group, 1)
    session$setInputs(action = list(type = "jump", group = "2"))
    expect_equal(state$group, 2)
    session$setInputs(action = list(type = "jump", group = "1"))
    act(session, "different")
    expect_equal(state$group, 2)
  })
  shiny::testServer(review_refs(refs, file), {
    expect_equal(state$group, 2)
    act(session, "same")
    expect_true(is.na(state$group))
  })

  expect_equal(nrow(merge_refs(refs, file)), 4)
})

test_that("the file exists even when the app is closed without a decision", {
  skip_if_not_installed("shiny")
  file <- withr::local_tempfile(fileext = ".csv")
  shiny::testServer(review_refs(refs, file), expect_equal(state$group, 1))

  expect_equal(read_decisions(file), decisions)
  expect_true(all(is.na(read_decisions(file)$decision)))
  expect_equal(nrow(merge_refs(refs, file)), nrow(refs))
  # A folder that does not exist is reported before the work starts.
  expect_error(review_refs(refs, file.path(file, "decisions.csv")), "folder")
})

test_that("opening the app does not change an existing file", {
  skip_if_not_installed("shiny")
  file <- withr::local_tempfile(fileext = ".csv")
  # Decided only partly, with a note and an article from another search.
  previous <- dplyr::bind_rows(
    dplyr::mutate(decisions[1:4, ], decision = c("a", "a", "b", NA), note = "mine"),
    tibble::tibble(group = 9L, decision = c("a", "a"), ids = c("wos:98", "wos:99"))
  )
  write_decisions(previous, file)
  before <- readBin(file, "raw", 1e5)

  shiny::testServer(review_refs(refs, file), expect_equal(state$group, 2))
  expect_equal(readBin(file, "raw", 1e5), before)
  expect_message(review_refs(refs[4, ], file), "no uncertain")
  expect_equal(readBin(file, "raw", 1e5), before)
  expect_equal(nrow(merge_refs(refs, file)), 4)
})

test_that("no uncertain duplicates give a message and an empty table", {
  skip_if_not_installed("shiny")
  file <- withr::local_tempfile(fileext = ".csv")
  expect_message(result <- review_refs(refs[4, ], file), "no uncertain")

  expect_equal(nrow(result), 0)
  expect_equal(read_decisions(file), decisions[0, ])
  expect_equal(merge_refs(refs[4, ], file), merge_refs(refs[4, ]))
  # The same file can be used later, when some appear.
  shiny::testServer(review_refs(refs, file), {
    session$setInputs(action = list(type = "same", rows = list()))
  })
  expect_equal(read_decisions(file)$decision, c("a", "a", "a", NA, NA))
})

test_that("decisions stay when the page is reloaded", {
  skip_if_not_installed("shiny")
  file <- withr::local_tempfile(fileext = ".csv")
  app <- review_refs(refs, file)
  same <- list(type = "same", rows = list())

  shiny::testServer(app, session$setInputs(action = same))
  shiny::testServer(app, {
    expect_equal(state$group, 2)
    session$setInputs(action = same)
  })
  expect_false(anyNA(read_decisions(file)$decision))
})

test_that("all metadata of an article are shown, joined from its records", {
  refs <- tibble::tibble(
    title = "Towers", date = c("2018", "2018", "2020"), doi = c("10.1000/1", "10.1000/1", "10.1000/2"),
    url = c(NA, "https://example.org", NA), abstract_note = c("x", NA, NA),
    archive_location = as.character(1:3), tags = list("src:wos", c("src:asu", "towers"), "src:wos"),
    other = list(tibble::tibble(field = "C1", value = "note"), NULL, NULL)
  ) |>
    match_refs()
  decisions <- uncertain_refs(refs)
  details <- article_details(refs, decisions)

  expect_equal(details$date, decisions$date)
  expect_equal(details$url, c("https://example.org", NA))
  expect_equal(details$tags[1], "src:wos; src:asu; towers")
  expect_equal(details$other, c("C1: note", NA))

  skip_if_not_installed("shiny")
  html <- as.character(show_group(decisions, details))
  expect_match(html, "https://example.org", fixed = TRUE)
  # Fields without any value are left out.
  expect_no_match(html, "data-field=\"volume\"", fixed = TRUE)
})
