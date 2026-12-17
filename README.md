# EA-Library

Catalog for the EA Library: one CSV database, spine labels, and a searchable
web page of every book.

Live inventory: <https://marclos.github.io/EA-Library/>

## Files
- `data/items.csv`: one row per book (call number, title, author, shelf, status notes).
- `data/shelves.csv`: one row per shelf, with `walk_order`, bookcase, LC range, and subjects.
- `index.Rmd`: knits to `index.html`, the GitHub Pages site (served from `main`, root).
- `R/ea_library.R`: functions to add and edit books, print spine labels, and make pick lists.
- `R/tidy_items.R`: one-time cleanup of `data/items.csv` (repeated lookup notes, accented letters).

## Update the web page
After editing `data/items.csv` (in Excel or with `R/ea_library.R`), knit `index.Rmd`
in RStudio, or run:

```r
rmarkdown::render("index.Rmd")
```

Then commit `data/items.csv` and `index.html` and push to `main`. Pages picks up the
new `index.html` within a minute or two. Needs the `rmarkdown` and `DT` packages.

## Labels and edits
From the repository folder:

```r
options(ea.dir = "data")
source("R/ea_library.R")
lib <- lib_load()
lib_status(lib)
```

See the comments at the top of `R/ea_library.R` for `add_item()`, `edit_item()`,
`make_labels()`, and `mark_printed()`. Label and pick-list PDFs are written to
`data/` and are not committed.
