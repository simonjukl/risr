# risr 0.4.3

* `review_refs()` shows in words what was decided: in the list of groups, above the table and next to the number of every article. Both apps explain the yellow colour.

# risr 0.4.2

* PubMed records with both types `Journal Article` and `Dataset` are read as journal articles. Preprints stay preprints.
* `merge_refs()` always uses the published article instead of its preprint. The DOI, date, publication and other data of the preprint are not mixed into it.
* `review_refs()` does not save Same when only one article is ticked, before it was saved as different. An article can be added to those that already have a decision by ticking both.

# risr 0.4.1

* `review_refs()` and `review_values()` create their file before the app starts, so `merge_refs()` and `apply_values()` can use it even when nothing was decided. An existing file is not changed.
* When there is nothing to review, both give a message and an empty table instead of an error.
* `conflicting_values()` no longer fails when no records were merged.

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
