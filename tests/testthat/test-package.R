test_that("the package depends only on the agreed packages", {
  imports <- utils::packageDescription("risr")$Imports
  imports <- stringr::str_split_1(imports, ",\\s*")

  expect_setequal(
    stringr::str_squish(stringr::str_remove(imports, "\\(.*\\)")),
    c("dplyr", "purrr", "rlang", "stringi", "stringr", "tibble", "tidyr")
  )
})
