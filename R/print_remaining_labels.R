# print_remaining_labels.R
# Record which spine labels are already on the books, then print the rest.
# Run from the repository folder (open EA-Library.Rproj in RStudio), one
# step at a time. Every change to data/items.csv is backed up first in
# data/backup/.

options(ea.dir = "data")
# options(ea.offset_x = 0, ea.offset_y = 0)   # your printer nudge, if you use one
source("R/ea_library.R")
lib <- lib_load()

# ---- 1. Where things stand --------------------------------------------------
lib_status(lib)
label_progress(lib)               # by LC class; label_progress(lib, "shelf") by shelf

# ---- 2. Record the labels you already printed (pick A or B) -----------------
# The 2026-12-16 batch (705 labels, 15 sheets, call-number order: sheet 1
# starts at B53 .R68) is saved as data/batches/batch_2026-12-16.csv. It matches
# labels_2026-12-16_v9.docx.

# A. You printed and stuck on whole sheets, e.g. the first 6:
# lib <- mark_sheets_printed(1:6, batch = "data/batches/batch_2026-12-16.csv")
#    a sticker that was spoiled or not used:
# lib <- mark_sheets_printed(1:6, batch = "data/batches/batch_2026-12-16.csv",
#                            except = c("EA0123"))

# B. Not sure which sheets: check the shelves book by book.
# make_label_check(lib, batch = "data/batches/batch_2026-12-16.csv")
#    Carry data/label_check.pdf along the shelves and tick books that have a
#    label. Then open data/label_check.csv in Excel, type 1 in has_label for
#    those (0 for books you confirmed have none), save as CSV, and run:
# lib <- import_label_check(date = "2026-12-16")

label_progress(lib)               # check the counts look right

# ---- 3. Print the labels that are left --------------------------------------
# make_label_test()               # plain-paper alignment check, if needed
# make_labels(lib)                # data/labels_<date>.docx + picklist_<date>.pdf
#    on a partly used sheet, skip the stickers already gone:
# make_labels(lib, start_at = 22)
#    or shelf by shelf, in walking order:
# make_labels(lib, order = "shelf")

# ---- 4. After the new labels are on the books -------------------------------
# mark_printed()                  # whole batch
# lib <- mark_sheets_printed(1:3) # only some sheets of the new batch
