#' Show the overlap of databases
#'
#' `plot_overlap()` draws and `table_overlap()` returns a table with a row and a
#' column for every database:
#'
#' * on the diagonal is the number of articles that the database found,
#' * below it the number of articles that both databases found,
#' * above it the share of these articles in all that at least one of the two found.
#'
#' In the plot, a darker cell means a larger share, the scale always goes from 0 to
#' 100 %. The databases are recognised as in [count_sources()] and those with more
#' articles go first. To show other names, rename the tags `src:` by [rename_tags()].
#'
#' @param refs Table from [merge_refs()] with one row per article. Duplicates must be
#'   merged first, because only a merged record knows all databases that found it.
#'
#' @return `plot_overlap()` returns a ggplot, which can be changed further and saved
#'   by `ggplot2::ggsave()`. `table_overlap()` returns a tibble with the column
#'   `source` and one column for every database. All of them are text, so the table can
#'   be passed to `knitr::kable()` and similar functions.
#' @export
#' @examplesIf rlang::is_installed("ggplot2")
#' refs <- tibble::tibble(tags = list(
#'   c("src:wos", "src:scopus"), c("src:wos", "src:scopus"), "src:wos", "src:pubmed"
#' ))
#' plot_overlap(refs)
#' table_overlap(refs)
plot_overlap <- function(refs) {
  rlang::check_installed("ggplot2", reason = "to plot the overlap of databases.")
  cells <- overlap_cells(refs)
  sources <- levels(cells$column)

  ggplot2::ggplot(cells, ggplot2::aes(.data$column, .data$row)) +
    # The gaps between cells are lines in the colour of the background.
    ggplot2::geom_tile(ggplot2::aes(fill = .data$fill), colour = "white", linewidth = 1) +
    ggplot2::geom_text(ggplot2::aes(
      label = .data$label,
      fontface = if_else(.data$part == "total", "bold", "plain")
    ), colour = "#191919") +
    ggplot2::scale_x_discrete(position = "top") +
    ggplot2::scale_y_discrete(limits = rev(sources)) +
    # Light enough for dark text to be readable in every cell.
    ggplot2::scale_fill_gradientn(
      colours = c("#e8f2fe", "#9dc8f7", "#338ced"),
      limits = c(0, 1), na.value = "#ebebeb", guide = "none"
    ) +
    ggplot2::coord_equal() +
    ggplot2::labs(x = NULL, y = NULL, caption = str_c(
      "Diagonal: articles in the database. Below: articles in both databases.\n",
      "Above: their share of all articles in at least one of the two."
    )) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      panel.grid = ggplot2::element_blank(),
      axis.text = ggplot2::element_text(colour = "#191919"),
      plot.caption = ggplot2::element_text(colour = "#666666", hjust = 0),
      plot.caption.position = "plot"
    )
}

#' @rdname plot_overlap
#' @export
table_overlap <- function(refs) {
  overlap_cells(refs) |>
    mutate(source = as.character(.data$row)) |>
    select("source", "column", "label") |>
    tidyr::pivot_wider(names_from = "column", values_from = "label")
}

# One row for every cell. `n` are the articles in both databases, `share` is their
# part of the articles in at least one of them.
overlap_cells <- function(refs) {
  found <- article_sources(refs)
  if (nrow(found) == 0) {
    abort("No article in `refs` has a known database.")
  }
  totals <- count(found, .data$source, sort = TRUE)
  size <- set_names(totals$n, totals$source)

  shared <- inner_join(
    select(found, "record", row = "source"), select(found, "record", column = "source"),
    join_by("record"), relationship = "many-to-many"
  ) |>
    count(.data$row, .data$column)

  tidyr::expand_grid(row = totals$source, column = totals$source) |>
    left_join(shared, join_by("row", "column")) |>
    mutate(
      n = replace_na(.data$n, 0L),
      share = .data$n / unname(size[.data$row] + size[.data$column] - .data$n),
      across(c("row", "column"), \(x) factor(x, totals$source)),
      part = case_when(
        as.integer(.data$row) == as.integer(.data$column) ~ "total",
        as.integer(.data$row) > as.integer(.data$column) ~ "count",
        .default = "share"
      ),
      fill = if_else(.data$part == "total", NA, .data$share),
      label = if_else(
        .data$part == "share", format_share(.data$share),
        format(.data$n, big.mark = " ", trim = TRUE)
      )
    )
}

# A small overlap must not look like none, and a large one like a complete one.
format_share <- function(share) {
  case_when(
    share > 0 & share < 0.01 ~ "< 1 %",
    share > 0.99 & share < 1 ~ "> 99 %",
    .default = str_c(round(100 * share), " %")
  )
}
