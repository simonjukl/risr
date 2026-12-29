formats <- c("ris", "nbib", "bibtex", "biblatex")

test_that("every Zotero type and field is covered in every format", {
  types <- tidyr::expand_grid(format = formats, item_type = item_types$item_type)
  fields <- tidyr::expand_grid(format = formats, field = field_names)

  expect_equal(nrow(dplyr::anti_join(types, type_map, by = c("format", "item_type"))), 0)
  expect_equal(nrow(dplyr::anti_join(fields, field_map, by = c("format", "field"))), 0)
})

test_that("rows without a counterpart have a note and are never used", {
  no_type <- dplyr::filter(type_map, is.na(type))
  no_tag <- dplyr::filter(field_map, is.na(tag))

  expect_false(anyNA(c(no_type$note, no_tag$note)))
  expect_false(any(no_type$read, no_type$write, no_tag$read, no_tag$write))
})

test_that("a foreign type is read as one Zotero type", {
  readable <- dplyr::filter(type_map, read)
  expect_equal(anyDuplicated(readable[c("format", "type")]), 0)
})

test_that("every reference type can be written to RIS and .bib", {
  references <- setdiff(item_types$item_type, c("annotation", "attachment", "note"))

  purrr::walk(c("ris", "bibtex", "biblatex"), \(format) {
    writable <- type_map$item_type[type_map$format == format & type_map$write]
    expect_setequal(writable, references)
  })
})

test_that("the schema has the documented size", {
  expect_equal(nrow(item_types), 40)
  expect_length(field_names, 65)
})
