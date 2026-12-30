# risr

A small tidy R package for citation data: read, convert, deduplicate, write. It is made for systematic reviews (PubMed, PsycInfo and Academic Search Ultimate from EBSCO, Scopus, Web of Science) and for exchange with Zotero.

All formats are converted through one table, where each row is a record and the columns are the fields of Zotero. No metadata are lost without a warning.

| format | read | write |
| --- | --- | --- |
| RIS | yes | yes |
| PubMed (`.nbib`) | yes | no |
| BibTeX, BibLaTeX (`.bib`) | yes | yes |

## Installation

Install the package from GitHub:

```r
# install.packages("remotes")
remotes::install_github("simonjukl/risr")
```

Or in a project that uses renv:

```r
renv::install("simonjukl/risr")
```

Both install the newest version. Add a tag to install a specific one, for example to repeat an analysis later. The versions are described in [NEWS.md](NEWS.md):

```r
remotes::install_github("simonjukl/risr@v0.1.0")
```

The two apps, `review_refs()` and `review_values()`, also need the package shiny, and `plot_overlap()` needs ggplot2:

```r
install.packages(c("shiny", "ggplot2"))
```

## Functions

| function | what it does |
| --- | --- |
| **Read and write** | |
| `read_refs()` | reads RIS, `.nbib` and `.bib` files into one table |
| `write_refs()` | writes the table to a RIS or `.bib` file |
| `compare_refs()` | lists lost, added and changed values between two tables |
| **Tags** | |
| `add_tags()` | adds your own tags to all records |
| `remove_tags()` | removes all tags, or those that match a pattern |
| `rename_tags()` | renames tags and joins their variants |
| `has_tag()` | finds records with a tag, for use in `filter()` |
| `count_tags()` | counts how many records have each tag |
| `tags_to_column()` | turns tags with a prefix, such as `src:`, into a column |
| `update_tags()` | adds tags from another copy of the records, such as an export from Zotero |
| **Duplicates** | |
| `match_refs()` | finds records of the same article and numbers the articles |
| `uncertain_refs()` | lists articles that have the same title but may be different |
| `review_refs()` | opens an app where you decide whether they are the same article |
| `read_decisions()`, `write_decisions()` | read and write the file with these decisions |
| `merge_refs()` | joins the records of each article into one |
| **Different values** | |
| `conflicting_values()` | lists merged articles whose databases differ, for example in the type |
| `review_values()` | opens an app where you choose, rewrite or remove their values |
| `apply_values()` | puts the chosen values into the table |
| **Screening and reporting** | |
| `new_refs()` | keeps only articles that an earlier search did not find |
| `mark_excluded()` | marks records that meet your conditions and removes nothing |
| `has_language()` | finds records in the given languages, for use in `mark_excluded()` and `filter()` |
| `check_refs()` | lists missing and suspicious values |
| `prisma_counts()` | counts records for the PRISMA diagram |
| `table_prisma()` | shows the counts in every phase for every database |
| `count_sources()` | counts the articles of each database, and those that only it has |
| `count_overlap()` | counts articles by the databases that found them |
| `plot_overlap()` | draws how many articles each two databases share |
| `table_overlap()` | returns the same as a table |

## From exports to Zotero

### Read the exports

Say that you searched three databases and saved the exports as `pubmed.nbib`, `scopus.ris` and `wos.ris`. Databases add many keywords, which would flood the tags in Zotero. This function reads one file and replaces the keywords by two tags of your own, the database and the search:

```r
library(risr)
library(dplyr)
library(purrr)
library(readr)

prepare <- function(file, source) {
  read_refs(file) |>
    remove_tags() |>
    add_tags(c(paste0("src:", source), "q:A"))
}
```

Use it on all files and join them into one table:

```r
refs <- list(pubmed = "pubmed.nbib", scopus = "scopus.ris", wos = "wos.ris") |>
  imap(prepare) |>
  list_rbind()
```

### Find and merge duplicates

`match_refs()` only adds the column `article` with a number. If three databases found the same article, its three records get the same number. Nothing is merged yet, so you can look at the result:

```r
matched <- match_refs(refs)

matched |>
  filter(n() > 1, .by = article) |>
  arrange(article) |>
  select(article, title, date, pages, doi, source_file)
```

Some records have the same title but may be different articles, for example an editorial or a conference abstract and a later paper. `review_refs()` opens an app with these uncertain ones only, the clear duplicates are not in it. Every decision is saved to the file at once, so you can stop and continue later. The file is there even when you decide nothing, those articles then stay apart:

```r
matched |> review_refs("decisions.csv")
```

Then merge each article into one record. Missing values are filled in from the other databases and the original records stay in the column `merged_from`. A published article goes before its preprint:

```r
unique_refs <- matched |> merge_refs("decisions.csv")
```

### Choose the right values

The databases can disagree about a merged article. One has it as a conference paper, another one as a journal article. `review_values()` opens a second app, where you choose the right value of each field, write your own, or remove it. The app only saves the choices to a file, `apply_values()` then puts them into the table:

```r
unique_refs |> review_values("values.csv")
unique_refs <- unique_refs |> apply_values("values.csv")
```

The first app asks whether several records are one article, the second one asks which values that article should have. In both, the button Rows, or `layout = "rows"`, turns the table around.

### Exclude and count

Mark what does not need screening. The conditions work as in `filter()`, but they say what to exclude. Their names are up to you and are written in the column `excluded` as the reason. Nothing is removed, the column `is_excluded` says which records are out:

```r
unique_refs <- unique_refs |>
  mark_excluded(
    language = !has_language(c("en", "cs")),
    type = item_type %in% c("book", "thesis"),
    old = date < "2000"
  )
```

A condition can use any column. A record with a missing value stays. `has_language()` looks at all databases that found the article, one of them is enough.

Count the records for the PRISMA diagram. Rows without a `detail` are totals:

```r
prisma_counts(unique_refs)
#>   step       detail       n
#> 1 identified <NA>        17
#> 2 identified pubmed       4
#> 3 identified scopus       8
#> 4 identified wos          5
#> 5 duplicates <NA>         7
#> 6 excluded   <NA>         2
#> 7 excluded   language     2
#> 8 to screen  <NA>         8
```

See how many articles each database found, and how many of them no other database has:

```r
count_sources(unique_refs)
#>   source     n only_here
#> 1 scopus     8         4
#> 2 wos        5         1
#> 3 pubmed     4         0
```

Plot how much the databases overlap. The numbers of articles in each database are on the diagonal, the shared articles are below it and their share of all articles in the two databases above it:

```r
plot_overlap(unique_refs)
```

Or get the same as a table, which can be passed to `knitr::kable()` and similar functions:

```r
table_overlap(unique_refs)
```

Both need merged records. Before merging, every record comes from one database only and nothing seems to overlap.

List missing and suspicious values:

```r
check_refs(unique_refs)
```

### Save and export

Save the table for further work in R. It keeps everything, including the original records:

```r
unique_refs |> write_rds("unique_refs.rds")
```

Write the articles that were not excluded to a file for Zotero:

```r
to_screen <- unique_refs |> filter_out(is_excluded)
to_screen |> write_refs("to_screen.ris")
```

RIS does not know every field. The rest is written as lines `M2  - field: value`, which Zotero imports into the field Extra. In `.bib` it is written as custom fields. `read_refs()` puts it all back.

Most of these lines come from the column `other`, which has what Zotero does not know, such as addresses of authors or notes from the databases. If you do not want them in Extra, empty the column before writing with `mutate(other = list(NULL))`.

## Check that nothing was lost

The result lists lost, added and changed values. It is empty when both tables are the same.

```r
to_screen |> compare_refs(read_refs("to_screen.ris"))
```

## Count the articles after the screening

Give the articles that you exclude in Zotero a tag with the reason, such as `ex:abstract` or `ex:fulltext`, and export all screened articles to RIS. The export has the tags, but it does not know the duplicates and the articles excluded earlier, so add the tags to the original table:

```r
unique_refs <- unique_refs |>
  update_tags(read_refs("screened.ris")) |>
  mark_excluded(
    abstract = has_tag(tags, "ex:abstract"),
    fulltext = has_tag(tags, "ex:fulltext")
  )
```

Then count the articles in every phase. Articles found by more databases are counted in each of them, but only once in `total`:

```r
unique_refs |> table_prisma(screening = c("abstract", "fulltext"))
```

Without `screening` the table ends with the articles to screen.

## Repeat the search later

Only the records of articles that were not found before stay:

```r
refs |> new_refs(known = read_rds("unique_refs.rds"))
```

## Convert a file

```r
read_refs("pubmed.nbib") |> write_refs("pubmed.ris")
read_refs("library.ris") |> write_refs("library.bib", dialect = "bibtex")
```

## License

MIT
