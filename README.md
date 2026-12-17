# EA-Library

Catalog for the EA Library: one CSV database, spine labels, and a searchable
web page of every book.

Live inventory: <https://marclos.github.io/EA-Library/>

## Files
- `data/items.csv`: one row per book (call number, title, author, shelf, status notes).
- `data/shelves.csv`: one row per shelf, with `walk_order`, bookcase, LC range, and subjects.
- `index.Rmd`: knits to `index.html`, the GitHub Pages site (served from `main`, root).
- `R/ea_library.R`: functions to add and edit books, print spine labels, and make pick lists.
- `labels.Rmd`: knits straight to `labels.docx`, the Word label sheets (call numbers centered on 1 1/2" x 1" stickers) for every book still without a label, plus `data/picklist_<date>.pdf`.
- `R/print_remaining_labels.R`: step-by-step script to record which labels are already on the books and print the rest.
- `data/batches/`: a copy of every label batch (which book is on which sheet, row, and column).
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

## Labels already printed, and the rest
Open `R/print_remaining_labels.R` and run it step by step:

1. `label_progress(lib)` shows labels printed, still to print, and not ready, by LC class.
2. Record what is already on the books, either by whole sheets of the
   2026-12-16 batch (`mark_sheets_printed(1:6, batch = "data/batches/batch_2026-12-16.csv")`)
   or book by book with `make_label_check()` and `import_label_check()`.
3. `make_labels(lib)` prints only the books not yet marked printed.
4. `mark_printed()` (or `mark_sheets_printed()` for part of a batch) once they are on.

### Or knit `labels.Rmd`
Knit with Parameters in RStudio (or
`rmarkdown::render("labels.Rmd", params = list(printed_sheets = "1:6", start_at = 1))`).
Set `printed_sheets` to the sheets of the 2026-12-16 batch already on the books.
Knitting marks those printed and knits `labels.docx`: the label sheets for the rest.
Print it from Word at 100%. The pick list is `data/picklist_<date>.pdf`. Run `mark_printed()` once the new labels are on.
