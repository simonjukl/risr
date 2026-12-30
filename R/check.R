#' Check the quality of records
#'
#' Lists records with missing or suspicious data, which are worth correcting
#' before the screening.
#'
#' | problem | meaning |
#' | --- | --- |
#' | `no_doi`, `no_abstract`, `no_year` | the value is missing |
#' | `pages_reversed` | the last page is lower than the first one |
#' | `pages_from_one` | an article on pages such as 1-10, often pages of the PDF |
#' | `chapter_as_book` | a book with pages inside or a title of another publication |
#'
#' @param refs Table of records, see [read_refs()].
#'
#' @return A tibble with one row per problem: `record` (number of the row),
#'   `problem`, `value` and `title`. One record can have more problems.
#' @export
#' @examples
#' refs <- tibble::tibble(
#'   title = c("Planning", "Towers"), date = c("2020", NA),
#'   pages = c("21-10", "5-9"), doi = c("10.1000/1", NA)
#' )
#' refs |> check_refs()
#' refs |> check_refs() |> dplyr::count(problem)
check_refs <- function(refs) {
  complete <- complete_refs(refs)
  pages <- str_match(complete$pages, "^(\\d+)-(\\d+)$")
  first <- as.numeric(pages[, 2])
  last <- as.numeric(pages[, 3])
  is_book <- complete$item_type %in% "book"

  problems <- list(
    no_doi = is.na(complete$doi),
    no_abstract = is.na(complete$abstract_note),
    no_year = !str_detect(coalesce(complete$date, ""), "\\d{4}"),
    pages_reversed = last < first,
    pages_from_one = complete$item_type %in% "journalArticle" & first == 1 & last > 1,
    chapter_as_book = is_book & (first > 1 | is_other_title(complete))
  )
  values <- list(
    no_year = complete$date, pages_reversed = complete$pages, pages_from_one = complete$pages,
    chapter_as_book = coalesce(complete$publication_title, complete$pages)
  )

  names(problems) |>
    map(\(problem) {
      rows <- which(problems[[problem]])
      value <- values[[problem]] %||% rep(NA_character_, nrow(complete))
      tibble(
        record = rows, problem = problem, value = value[rows], title = complete$title[rows]
      )
    }) |>
    list_rbind() |>
    arrange(.data$record)
}

is_other_title <- function(refs) {
  clean_text(refs$title) != clean_text(refs$publication_title)
}
