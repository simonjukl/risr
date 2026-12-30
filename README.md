# risr

A small tidy R package for citation data: read, convert, deduplicate, write. It is made for systematic reviews (PubMed, PsycInfo and Academic Search Ultimate from EBSCO, Scopus, Web of Science) and for exchange with Zotero.

All formats are converted through one table, where each row is a record and the columns are the fields of Zotero. No metadata are lost without a warning.

| format | read | write |
| --- | --- | --- |
| RIS | yes | yes |
| PubMed (`.nbib`) | yes | no |
| BibTeX, BibLaTeX (`.bib`) | yes | yes |

## Installation

Download the repository and run this in its folder:

```r
# install.packages("devtools")
devtools::install()
```

## From exports to Zotero

Say that you searched three databases and saved the exports as `pubmed.nbib`, `scopus.ris` and `wos.ris`.

```r
library(risr)
library(dplyr)
library(purrr)

# Replace the keywords from databases by your own tags: the database and the search.
prepare <- function(file, source) {
  read_refs(file) |>
    remove_tags() |>
    add_tags(c(paste0("src:", source), "q:A"))
}

refs <- list(pubmed = "pubmed.nbib", scopus = "scopus.ris", wos = "wos.ris") |>
  imap(prepare) |>
  list_rbind()

# Find duplicates. Records with the same number in `article` are one article.
matched <- match_refs(refs)

# Check them before merging.
matched |>
  filter(n() > 1, .by = article) |>
  arrange(article) |>
  select(article, title, date, pages, doi, source_file)

# Decide about articles with the same title that may not be the same. The app
# needs the package shiny and saves every decision to the file at once.
review_refs(matched, "decisions.csv")

unique_refs <- merge_refs(matched, "decisions.csv")

# The databases can disagree, for example about a conference paper and an article.
# Choose the right values of single fields or a whole record, write your own, or remove them.
review_values(unique_refs, "values.csv")
unique_refs <- apply_values(unique_refs, "values.csv")

# Mark what does not need screening. Nothing is removed.
unique_refs <- mark_excluded(unique_refs, languages = c("en", "cs"))

# Counts for the PRISMA diagram and the contribution of each database.
prisma_counts(unique_refs)
count_sources(unique_refs)

# Missing and suspicious values.
check_refs(unique_refs)

# The table keeps everything, including the original records in `merged_from`.
saveRDS(unique_refs, "unique_refs.rds")

# The file for Zotero, without the excluded records.
to_screen <- filter(unique_refs, is.na(excluded))
write_refs(to_screen, "to_screen.ris")
```

What a format does not know is written as a note `N1  - field: value` in RIS, or as a custom field in `.bib`. `read_refs()` puts it back. In Zotero these notes are attached to the item. If you do not want them, remove them before writing with `mutate(other = list(NULL))`.

## Check that nothing was lost

```r
compare_refs(to_screen, read_refs("to_screen.ris"))
```

The result lists lost, added and changed values. It is empty when both tables are the same.

Both apps show the records in columns. Use the button Rows, or `layout = "rows"`, to turn the table around.

## Repeat the search later

```r
new_refs(refs, known = readRDS("unique_refs.rds"))
```

Only the records of articles that were not found before stay.

## Convert a file

```r
read_refs("pubmed.nbib") |> write_refs("pubmed.ris")
read_refs("library.ris") |> write_refs("library.bib", dialect = "bibtex")
```

## License

MIT
