# risr 0.4.0

* `table_prisma()` counts articles in every phase of the search and screening, in total and for every database.
* `update_tags()` adds tags from another copy of the records, such as an export from Zotero after the screening.

# risr 0.3.0

* `table_overlap()` returns the overlap of databases as a table for `knitr::kable()` and similar functions.
* `count_sources()`, `count_overlap()`, `plot_overlap()` and `table_overlap()` warn when duplicates have not been merged yet.

# risr 0.2.0

* `plot_overlap()` draws the overlap of databases as a table with numbers and percentages. It needs the package ggplot2.

# risr 0.1.0

First version.

* `read_refs()` reads RIS, PubMed (`.nbib`) and `.bib` files into one table with the fields of Zotero. `write_refs()` writes RIS and `.bib`, and `compare_refs()` checks that nothing was lost.
* `add_tags()`, `remove_tags()`, `rename_tags()`, `has_tag()`, `count_tags()` and `tags_to_column()` work with tags.
* `match_refs()` and `merge_refs()` find and merge duplicates. The uncertain ones can be decided in the app `review_refs()`.
* `conflicting_values()`, `review_values()` and `apply_values()` choose between values that differ in the databases.
* `new_refs()`, `mark_excluded()`, `has_language()` and `check_refs()` prepare records for screening.
* `prisma_counts()`, `count_sources()` and `count_overlap()` describe the search.
