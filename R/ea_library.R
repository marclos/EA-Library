# ea_library.R
# EA Library: catalog database, spine labels, and walk-order pick lists.
#
# The "database" is two plain CSV files you can open in Excel or R:
#   items.csv    one row per book (call number, title, location, printed flag)
#   shelves.csv  one row per shelf, with walk_order = the order you visit shelves
#
# Typical session:
#   source("ea_library.R")
#   lib <- lib_load()
#   lib_status(lib)                  # what still needs labels
#   make_labels(lib)                 # writes labels_<date>.pdf + picklist_<date>.pdf
#   ... print, stick the labels on ...
#   mark_printed()                   # flags that batch as printed so it never reprints
#
# Label sheet calibration (see make_label_test()):
#   options(ea.offset_x = 0, ea.offset_y = 0)   # inches; + moves right / down

# ---- settings ---------------------------------------------------------------
ea_dir <- function() getOption("ea.dir", ".")
ea_file <- function(f) file.path(ea_dir(), f)

# Default sheet: Demco 1 1/2" x 1" spine labels, 7 x 7, printed landscape
# (left margin 1/4", top 3/8", row pitch 1.125", no column gap).
label_geometry <- function() {
  list(
    page_w   = getOption("ea.page_w", 11),
    page_h   = getOption("ea.page_h", 8.5),
    ncol     = getOption("ea.ncol", 7),
    nrow     = getOption("ea.nrow", 7),
    label_w  = getOption("ea.label_w", 1.5),
    label_h  = getOption("ea.label_h", 1.0),
    left     = getOption("ea.left", 0.25),   # page edge to first label column
    top      = getOption("ea.top", 0.375),   # page edge to first label row (3/8")
    col_gap  = getOption("ea.col_gap", 0),   # space between columns
    row_gap  = getOption("ea.row_gap", 0.125), # space between rows (Demco pitch 1.125")
    offset_x = getOption("ea.offset_x", 0),  # printer nudge, + = right
    offset_y = getOption("ea.offset_y", 0),  # printer nudge, + = down
    font_pt  = getOption("ea.font_pt", 11)
  )
}

# ---- load / save ------------------------------------------------------------
item_cols <- c("item_id", "call_number", "title", "author", "shelf_id",
               "shelf_pos", "stack", "stack_item", "call_number_source",
               "needs_check", "printed", "printed_on", "note")

lib_load <- function() {
  items <- utils::read.csv(ea_file("items.csv"), colClasses = "character",
                           na.strings = character(0), encoding = "UTF-8")
  shelves <- utils::read.csv(ea_file("shelves.csv"), colClasses = "character",
                             na.strings = character(0), encoding = "UTF-8")
  missing <- setdiff(item_cols, names(items))
  for (m in missing) items[[m]] <- ""
  items$printed[items$printed == ""] <- "0"
  list(items = items, shelves = shelves)
}

lib_save <- function(lib) {
  bak <- ea_file(file.path("backup", format(Sys.time(), "items_%Y%m%d_%H%M%S.csv")))
  dir.create(dirname(bak), showWarnings = FALSE)
  file.copy(ea_file("items.csv"), bak)
  utils::write.csv(lib$items, ea_file("items.csv"), row.names = FALSE,
                   fileEncoding = "UTF-8", na = "")
  utils::write.csv(lib$shelves, ea_file("shelves.csv"), row.names = FALSE,
                   fileEncoding = "UTF-8", na = "")
  invisible(lib)
}

# ---- adding and editing -----------------------------------------------------
next_id <- function(items) {
  n <- suppressWarnings(as.integer(sub("^EA", "", items$item_id)))
  sprintf("EA%04d", max(c(0, n), na.rm = TRUE) + 1)
}

# Add one book. Give either shelf_id + shelf_pos, or stack + stack_item.
# Example:
#   lib <- add_item(lib, "Silent Spring", "Carson", "QH545.P4 C37 1962",
#                   shelf_id = "QH-1", shelf_pos = 4.5)
# A decimal position (4.5) slots a book between positions 4 and 5.
add_item <- function(lib, title, author = "", call_number = "",
                     shelf_id = "", shelf_pos = "", stack = "", stack_item = "",
                     note = "", save = TRUE) {
  if (shelf_id != "" && !shelf_id %in% lib$shelves$shelf_id)
    stop("Unknown shelf_id '", shelf_id, "'. Add it to shelves.csv first, or use add_shelf().")
  row <- as.list(stats::setNames(rep("", length(item_cols)), item_cols))
  row$item_id <- next_id(lib$items)
  row$title <- title; row$author <- author; row$call_number <- call_number
  row$shelf_id <- shelf_id; row$shelf_pos <- as.character(shelf_pos)
  row$stack <- as.character(stack); row$stack_item <- as.character(stack_item)
  row$call_number_source <- if (call_number != "") "entered" else ""
  row$printed <- "0"; row$note <- note
  lib$items <- rbind(lib$items, as.data.frame(row, stringsAsFactors = FALSE))
  message("Added ", row$item_id, ": ", title)
  if (save) lib_save(lib)
  invisible(lib)
}

add_shelf <- function(lib, shelf_id, walk_order, bookcase = "", lc_range = "",
                      description = "", save = TRUE) {
  row <- data.frame(shelf_id = shelf_id, walk_order = as.character(walk_order),
                    bookcase = bookcase, lc_range = lc_range, photo = "",
                    description = description, stringsAsFactors = FALSE)
  lib$shelves <- rbind(lib$shelves, row[, names(lib$shelves)])
  if (save) lib_save(lib)
  invisible(lib)
}

# Change any fields of one item, e.g. after checking the book in hand:
#   lib <- edit_item(lib, "EA0123", call_number = "QH541 .O4 1971", needs_check = "")
edit_item <- function(lib, item_id, ..., save = TRUE) {
  i <- match(item_id, lib$items$item_id)
  if (is.na(i)) stop("No item ", item_id)
  ch <- list(...)
  for (f in names(ch)) {
    if (!f %in% names(lib$items)) stop("Unknown field ", f)
    lib$items[i, f] <- as.character(ch[[f]])
  }
  if ("call_number" %in% names(ch) && !"call_number_source" %in% names(ch))
    lib$items$call_number_source[i] <- "entered"
  if (save) lib_save(lib)
  invisible(lib)
}

find_item <- function(lib, pattern) {
  it <- lib$items
  hit <- grepl(pattern, it$title, ignore.case = TRUE) |
         grepl(pattern, it$author, ignore.case = TRUE) |
         grepl(pattern, it$call_number, ignore.case = TRUE)
  it[hit, c("item_id", "call_number", "title", "author", "shelf_id",
            "shelf_pos", "printed")]
}

# ---- walk order -------------------------------------------------------------
# Rough LC call-number sort key (class letters, class number, rest).
lc_key <- function(cn) {
  cn <- toupper(trimws(cn))
  m <- regmatches(cn, regexec("^([A-Z]{1,3})\\s*([0-9]+(\\.[0-9]+)?)\\s*(.*)$", cn))
  vapply(m, function(x) {
    if (length(x) == 0) return("ZZZ")
    sprintf("%-3s%012.4f %s", x[2], as.numeric(x[3]), x[5])
  }, character(1))
}

# Order: shelves by walk_order then position; then floor stacks; then
# books with no recorded location, in call-number order.
walk_order <- function(lib, items = lib$items) {
  wo <- suppressWarnings(as.numeric(lib$shelves$walk_order[
    match(items$shelf_id, lib$shelves$shelf_id)]))
  grp <- ifelse(items$shelf_id != "", 1, ifelse(items$stack != "", 2, 3))
  o <- order(grp, wo,
             suppressWarnings(as.numeric(items$shelf_pos)),
             suppressWarnings(as.numeric(items$stack)),
             suppressWarnings(as.numeric(items$stack_item)),
             lc_key(items$call_number))
  items[o, ]
}

location_text <- function(lib, items) {
  ifelse(items$shelf_id != "",
         paste0("Shelf ", items$shelf_id, " #", items$shelf_pos),
         ifelse(items$stack != "",
                paste0("Stack ", items$stack, " #", items$stack_item),
                "Location unknown"))
}

# ---- status -----------------------------------------------------------------
lib_status <- function(lib) {
  it <- lib$items
  has_cn <- it$call_number != ""
  cat(sprintf("Items: %d\n", nrow(it)))
  cat(sprintf("  with call number:        %d\n", sum(has_cn)))
  cat(sprintf("  labels already printed:  %d\n", sum(it$printed == "1")))
  cat(sprintf("  ready to print now:      %d\n", sum(has_cn & it$printed != "1" & it$needs_check == "")))
  cat(sprintf("  call number to confirm:  %d\n", sum(has_cn & it$printed != "1" & it$needs_check != "")))
  cat(sprintf("  no call number yet:      %d\n", sum(!has_cn)))
  if (file.exists(ea_file("pending_batch.csv")))
    cat("\nA printed batch is waiting: run mark_printed() once the labels are on the books.\n")
  invisible(NULL)
}

# ---- LaTeX helpers ----------------------------------------------------------
tex_escape <- function(x) {
  x <- gsub("\\\\", "\\\\textbackslash{}", x)
  x <- gsub("([&%$#_{}])", "\\\\\\1", x)
  x <- gsub("~", "\\\\textasciitilde{}", x)
  x <- gsub("\\^", "\\\\textasciicircum{}", x)
  x
}

# "QH541.15 .S72 O74 2010" -> c("QH", "541.15", ".S72", "O74", "2010")
spine_lines <- function(cn) {
  cn <- trimws(cn)
  m <- regmatches(cn, regexec("^([A-Z]{1,3})\\s*([0-9]+(\\.[0-9]+)?)\\s*(.*)$", cn))[[1]]
  if (length(m) == 0) return(strsplit(cn, "\\s+")[[1]])
  rest <- trimws(m[5])
  rest <- gsub("([^ ])\\.([A-Z])", "\\1 .\\2", rest)    # split joined cutters
  parts <- if (nzchar(rest)) strsplit(rest, "\\s+")[[1]] else character(0)
  # keep "vol. 1", "v. 2", "no. 3", "c. 2", "pt. 1" together on one line
  k <- 1
  while (k < length(parts)) {
    if (grepl("^(vol|v|no|c|pt|ed)\\.?$", parts[k], ignore.case = TRUE)) {
      parts[k] <- paste(parts[k], parts[k + 1]); parts <- parts[-(k + 1)]
    }
    k <- k + 1
  }
  c(m[2], m[3], parts)
}

tex_preamble <- function(g) {
  c("\\documentclass{article}",
    sprintf("\\usepackage[paperwidth=%sin,paperheight=%sin,margin=0in]{geometry}", g$page_w, g$page_h),
    "\\usepackage[T1]{fontenc}",
    "\\usepackage[scaled]{helvet}",
    "\\renewcommand{\\familydefault}{\\sfdefault}",
    "\\usepackage{tikz}",
    "\\pagestyle{empty}",
    "\\begin{document}")
}

# One page of labels. `cells` is a list of character vectors (spine lines),
# NULL for a blank (skipped) position.
tex_label_page <- function(cells, g, outline = FALSE) {
  out <- c("\\noindent\\begin{tikzpicture}[x=1in,y=1in]",
           sprintf("\\useasboundingbox (0,0) rectangle (%s,%s);", g$page_w, g$page_h))
  for (k in seq_along(cells)) {
    r <- (k - 1) %/% g$ncol; cc <- (k - 1) %% g$ncol
    x0 <- g$left + cc * (g$label_w + g$col_gap) + g$offset_x
    ytop <- g$page_h - (g$top + r * (g$label_h + g$row_gap)) - g$offset_y
    cx <- x0 + g$label_w / 2; cy <- ytop - g$label_h / 2
    if (outline)
      out <- c(out, sprintf("\\draw[gray!60, line width=0.3pt] (%.4f,%.4f) rectangle (%.4f,%.4f);",
                            x0, ytop - g$label_h, x0 + g$label_w, ytop))
    ln <- cells[[k]]
    if (is.null(ln)) next
    n <- length(ln)
    # shrink to fit the label height (about 1.2 x font size per line)
    pt <- min(g$font_pt, floor((g$label_h * 72 * 0.92) / (1.2 * n)))
    body <- paste(tex_escape(ln), collapse = "\\\\")
    out <- c(out, sprintf(
      "\\node[align=center, inner sep=0pt, font=\\fontsize{%d}{%d}\\selectfont\\bfseries] at (%.4f,%.4f) {%s};",
      pt, round(pt * 1.2), cx, cy, body))
  }
  c(out, "\\end{tikzpicture}", "\\newpage")
}

compile_tex <- function(lines, pdf_path) {
  tex <- sub("\\.pdf$", ".tex", pdf_path)
  writeLines(lines, tex, useBytes = TRUE)
  old <- setwd(dirname(normalizePath(tex)))
  on.exit(setwd(old))
  tools::texi2pdf(basename(tex), clean = TRUE)
  junk <- paste0(sub("\\.tex$", "", basename(tex)), c(".aux", ".log", ".out"))
  unlink(junk[file.exists(junk)])
  invisible(pdf_path)
}

# ---- calibration page -------------------------------------------------------
# Prints sample labels with outlines. Print it on PLAIN paper at 100% scale
# ("Actual size", not "Fit to page"), hold it over a label sheet against a
# window, and measure how far the outlines miss the stickers. Then set e.g.
#   options(ea.offset_x = 0.05, ea.offset_y = -0.08)
# and print the test again until the outlines sit on the stickers.
make_label_test <- function(file = ea_file("label_test.pdf")) {
  g <- label_geometry()
  n <- g$ncol * g$nrow
  cells <- rep(list(spine_lines("QH541.15 .S72 O74 2010")), n)
  lines <- c(tex_preamble(g), tex_label_page(cells, g, outline = TRUE),
             "\\end{document}")
  compile_tex(lines, file)
  message("Wrote ", file, "  (offset_x = ", g$offset_x, ", offset_y = ", g$offset_y, ")")
  invisible(file)
}

# ---- Word (.docx) labels ----------------------------------------------------
# Writes the same label sheets as a Word file laid out like the original
# "Spine Labels" document (landscape letter, 7 x 7 table, 1" rows with 0.13"
# spacer rows, 3/8" top margin), but with every call number centered both
# ways. Word prints at true size, so use this if a PDF viewer shrinks the page.
# Needs one way to make a zip file: the 'zip' package (install.packages("zip")),
# a zip program, or Windows 10/11's built-in tar.
xml_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}

docx_cell <- function(ln, width_tw, font_pt) {
  tc <- sprintf('<w:tc><w:tcPr><w:tcW w:w="%d" w:type="dxa"/><w:vAlign w:val="center"/></w:tcPr>', width_tw)
  if (is.null(ln) || length(ln) == 0)
    return(paste0(tc, '<w:p><w:pPr><w:spacing w:before="0" w:after="0" w:line="240" w:lineRule="auto"/><w:jc w:val="center"/></w:pPr></w:p></w:tc>'))
  n <- length(ln)
  pt <- min(font_pt, floor((1440 / 20 * 0.92) / (1.15 * n)))   # shrink long call numbers
  line_tw <- round(pt * 20 * 1.15)
  rpr <- sprintf('<w:rPr><w:rFonts w:ascii="Arial" w:hAnsi="Arial" w:cs="Arial"/><w:b/><w:bCs/><w:sz w:val="%d"/><w:szCs w:val="%d"/></w:rPr>', 2 * pt, 2 * pt)
  txt <- paste(sprintf('<w:t xml:space="preserve">%s</w:t>', xml_escape(ln)), collapse = "<w:br/>")
  paste0(tc, sprintf('<w:p><w:pPr><w:spacing w:before="0" w:after="0" w:line="%d" w:lineRule="exact"/><w:jc w:val="center"/></w:pPr>', line_tw),
         '<w:r>', rpr, txt, '</w:r></w:p></w:tc>')
}

docx_zip <- function(src_dir, file,
                     parts = c("[Content_Types].xml", "_rels/.rels", "word/document.xml")) {
  file <- file.path(normalizePath(dirname(file)), basename(file))
  if (file.exists(file)) unlink(file)
  old <- setwd(src_dir); on.exit(setwd(old))
  if (requireNamespace("zip", quietly = TRUE)) {
    zip::zip(file, parts, mode = "mirror")
  } else if (nzchar(Sys.which("zip"))) {
    utils::zip(file, parts, flags = "-X9q", zip = Sys.which("zip"))
  } else if (.Platform$OS.type == "windows" && nzchar(Sys.which("tar"))) {
    tmpzip <- tempfile(fileext = ".zip")
    system2(Sys.which("tar"), c("-a", "-c", "-f", shQuote(tmpzip), shQuote(parts)))
    file.copy(tmpzip, file, overwrite = TRUE)
  } else stop('Cannot make the .docx: run install.packages("zip") once, then try again.')
  if (!file.exists(file)) stop("Writing ", file, " failed.")
  invisible(file)
}

# The label tables as WordprocessingML (one 7 x 7 table per sheet, page
# breaks between). Used by write_labels_docx() and by labels.Rmd, which
# passes it to pandoc as a raw openxml block.
labels_docx_body <- function(pages, g = label_geometry()) {
  col_tw <- round(g$label_w * 1440); row_tw <- round(g$label_h * 1440)
  gap_tw <- round(g$row_gap * 1440)
  grid <- paste(rep(sprintf('<w:gridCol w:w="%d"/>', col_tw), g$ncol), collapse = "")
  spacer <- paste0(sprintf('<w:tr><w:trPr><w:trHeight w:val="%d" w:hRule="exact"/></w:trPr>', gap_tw),
                   paste(rep(sprintf('<w:tc><w:tcPr><w:tcW w:w="%d" w:type="dxa"/></w:tcPr><w:p><w:pPr><w:spacing w:before="0" w:after="0" w:line="20" w:lineRule="exact"/><w:rPr><w:sz w:val="2"/></w:rPr></w:pPr></w:p></w:tc>', col_tw), g$ncol), collapse = ""),
                   '</w:tr>')
  per <- g$ncol * g$nrow
  body <- character(0)
  for (pi in seq_along(pages)) {
    p <- pages[[pi]]; p <- c(p, rep(list(NULL), per - length(p)))
    rows <- character(0)
    for (r in seq_len(g$nrow)) {
      cells <- vapply(seq_len(g$ncol), function(cc) docx_cell(p[[(r - 1) * g$ncol + cc]], col_tw, g$font_pt), "")
      rows <- c(rows, if (r > 1) spacer,
                paste0(sprintf('<w:tr><w:trPr><w:cantSplit/><w:trHeight w:val="%d" w:hRule="exact"/><w:jc w:val="center"/></w:trPr>', row_tw),
                       paste(cells, collapse = ""), '</w:tr>'))
    }
    tbl <- paste0('<w:tbl><w:tblPr><w:tblW w:w="', col_tw * g$ncol, '" w:type="dxa"/><w:jc w:val="center"/>',
                  '<w:tblLayout w:type="fixed"/><w:tblCellMar><w:top w:w="0" w:type="dxa"/><w:left w:w="0" w:type="dxa"/>',
                  '<w:bottom w:w="0" w:type="dxa"/><w:right w:w="0" w:type="dxa"/></w:tblCellMar></w:tblPr>',
                  '<w:tblGrid>', grid, '</w:tblGrid>', paste(rows, collapse = ""), '</w:tbl>')
    brk <- if (pi < length(pages))
      '<w:p><w:pPr><w:spacing w:before="0" w:after="0" w:line="20" w:lineRule="exact"/><w:rPr><w:sz w:val="2"/></w:rPr></w:pPr><w:r><w:rPr><w:sz w:val="2"/></w:rPr><w:br w:type="page"/></w:r></w:p>' else ""
    body <- c(body, tbl, brk)
  }
  paste0(paste(body, collapse = ""),
         '<w:p><w:pPr><w:spacing w:before="0" w:after="0" w:line="20" w:lineRule="exact"/><w:rPr><w:sz w:val="2"/></w:rPr></w:pPr></w:p>')
}

# Page setup: landscape letter, margins that put the table on the stickers.
labels_docx_sectpr <- function(g = label_geometry()) {
  # Word positions the table from the margins; nudges go into the margins
  top_tw <- max(0, round((g$top + g$offset_y) * 1440))
  lr_tw  <- round((g$page_w - g$ncol * g$label_w) / 2 * 1440)
  left_tw <- max(0, lr_tw + round(g$offset_x * 1440)); right_tw <- max(0, lr_tw - round(g$offset_x * 1440))
  sect <- sprintf(paste0('<w:sectPr><w:pgSz w:w="%d" w:h="%d" w:orient="landscape"/>',
                         '<w:pgMar w:top="%d" w:right="%d" w:bottom="0" w:left="%d" w:header="0" w:footer="0" w:gutter="0"/></w:sectPr>'),
                  round(g$page_w * 1440), round(g$page_h * 1440), top_tw, right_tw, left_tw)
  sect
}

write_labels_docx <- function(pages, g, file) {
  body <- labels_docx_body(pages, g)
  sect <- labels_docx_sectpr(g)
  doc <- paste0('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>',
                '<w:document xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"><w:body>',
                body, sect, '</w:body></w:document>')
  d <- tempfile("docx"); dir.create(file.path(d, "_rels"), recursive = TRUE); dir.create(file.path(d, "word"))
  writeLines('<?xml version="1.0" encoding="UTF-8" standalone="yes"?><Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/><Default Extension="xml" ContentType="application/xml"/><Override PartName="/word/document.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"/></Types>',
             file.path(d, "[Content_Types].xml"), useBytes = TRUE)
  writeLines('<?xml version="1.0" encoding="UTF-8" standalone="yes"?><Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships"><Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="word/document.xml"/></Relationships>',
             file.path(d, "_rels", ".rels"), useBytes = TRUE)
  con <- file(file.path(d, "word", "document.xml"), open = "w", encoding = "UTF-8")
  writeLines(doc, con); close(con)
  docx_zip(d, file)
  unlink(d, recursive = TRUE)
  invisible(file)
}

# Reference document for knitting labels.Rmd: pandoc's default Word styles
# with the label sheet's page size and margins (and your offsets).
make_labels_reference <- function(file, g = label_geometry()) {
  d <- tempfile("refdocx"); dir.create(d)
  ref <- file.path(d, "default.docx")
  system2(rmarkdown::pandoc_exec(), c("-o", shQuote(ref), "--print-default-data-file", "reference.docx"))
  x <- file.path(d, "x"); utils::unzip(ref, exdir = x)
  docf <- file.path(x, "word", "document.xml")
  doc <- paste(readLines(docf, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  sect <- labels_docx_sectpr(g)
  doc <- if (grepl("<w:sectPr", doc, fixed = TRUE))
    sub("<w:sectPr[^>]*/>|<w:sectPr[ >].*</w:sectPr>", sect, doc) else
    sub("</w:body>", paste0(sect, "</w:body>"), doc, fixed = TRUE)
  con <- file(docf, open = "w", encoding = "UTF-8"); writeLines(doc, con); close(con)
  parts <- list.files(x, recursive = TRUE, all.files = TRUE)
  docx_zip(x, file, parts = parts)
  unlink(d, recursive = TRUE)
  invisible(file)
}

# ---- labels + pick list -----------------------------------------------------
# Builds labels for every item that has a call number, is not yet printed,
# and has no open "needs_check" note (set include_unchecked = TRUE to include).
#   start_at:  first free position on a partly used sheet (1 = top left,
#              counting across rows)
#   shelves:   only these shelf_ids (NULL = all)
#   max_labels: cap the batch size
#   order:     "call_number" (default) sorts every label by LC call number;
#              "shelf" follows shelves.csv walk_order and each book's position
make_labels <- function(lib = lib_load(), start_at = 1, shelves = NULL,
                        include_unchecked = FALSE, max_labels = Inf,
                        order = c("call_number", "shelf"),
                        outline = FALSE, stamp = format(Sys.Date()),
                        pdf = TRUE) {
  order <- match.arg(order)
  if (file.exists(ea_file("pending_batch.csv")))
    message("Replacing the earlier unprinted batch (nothing from it was marked printed). ",
            "If you DID stick those labels on, stop and run mark_printed() first.")
  g <- label_geometry()
  it <- lib$items
  ok <- it$call_number != "" & it$printed != "1"
  if (!include_unchecked) ok <- ok & it$needs_check == ""
  if (!is.null(shelves)) ok <- ok & it$shelf_id %in% shelves
  it <- it[ok, ]
  it <- if (order == "shelf") walk_order(lib, it) else it[order(lc_key(it$call_number)), ]
  if (nrow(it) == 0) { message("Nothing to print."); return(invisible(NULL)) }
  if (is.finite(max_labels)) it <- utils::head(it, max_labels)

  per <- g$ncol * g$nrow
  slots <- c(rep(list(NULL), start_at - 1), lapply(it$call_number, spine_lines))
  pos <- (start_at - 1) + seq_len(nrow(it))
  it$label_sheet <- (pos - 1) %/% per + 1
  it$label_row <- ((pos - 1) %% per) %/% g$ncol + 1
  it$label_col <- (pos - 1) %% g$ncol + 1

  pages <- split(slots, ceiling(seq_along(slots) / per))
  # Word labels first: they need no LaTeX
  lab_docx <- ea_file(sprintf("labels_%s.docx", stamp))
  docx_ok <- tryCatch({ write_labels_docx(pages, g, lab_docx); TRUE },
                      error = function(e) { message("Word labels not written: ", conditionMessage(e)); FALSE })

  attr(it, "ea_order") <- order
  # PDF labels + pick list need LaTeX with TikZ; skipped with a note if missing
  # (TinyTeX: tinytex::tlmgr_install(c("pgf", "helvetic", "psnfss")))
  lab_pdf <- ea_file(sprintf("labels_%s.pdf", stamp))
  pick_pdf <- ea_file(sprintf("picklist_%s.pdf", stamp))
  pdf_ok <- pdf && tryCatch({
    lines <- tex_preamble(g)
    for (p in pages) lines <- c(lines, tex_label_page(p, g, outline))
    compile_tex(c(lines, "\\end{document}"), lab_pdf)
    make_picklist(lib, it, pick_pdf)
    TRUE
  }, error = function(e) {
    message("PDF labels and pick list skipped (LaTeX problem: ", conditionMessage(e),
            "). The Word labels are fine.")
    FALSE
  })

  batch <- it[, c("item_id", "call_number", "title", "label_sheet",
                  "label_row", "label_col")]
  utils::write.csv(batch, ea_file("pending_batch.csv"), row.names = FALSE,
                   fileEncoding = "UTF-8")
  # keep a copy, so you can later say "sheets 1 to 6 of that batch are on"
  dir.create(ea_file("batches"), showWarnings = FALSE)
  utils::write.csv(batch, ea_file(file.path("batches", sprintf("batch_%s.csv", stamp))),
                   row.names = FALSE, fileEncoding = "UTF-8")
  message(sprintf("%d labels on %d sheet(s).\n", nrow(it), length(pages)),
          if (docx_ok) sprintf("  Labels (Word, print this one): %s\n", lab_docx) else "",
          if (pdf_ok) sprintf("  Labels (PDF): %s\n  Pick list: %s\n", lab_pdf, pick_pdf) else "",
          "Print the Word labels from Word (true size). After they are on the books, run mark_printed().")
  invisible(batch)
}

make_picklist <- function(lib, it, pdf) {
  loc <- location_text(lib, it)
  hdr <- c("\\documentclass[10pt]{article}",
           "\\usepackage[letterpaper,margin=0.5in]{geometry}",
           "\\usepackage[T1]{fontenc}\\usepackage[utf8]{inputenc}",
           "\\usepackage[scaled]{helvet}\\renewcommand{\\familydefault}{\\sfdefault}",
           "\\usepackage{longtable,array,amssymb}",
           "\\pagestyle{empty}\\begin{document}",
           sprintf("{\\large\\bfseries EA Library pick list, %s}\\\\[2pt]", tex_escape(format(Sys.Date()))),
           "Same order as the labels. Sheet/Row/Col tells you which sticker goes on the book.\\\\[4pt]",
           "\\newcolumntype{L}[1]{>{\\raggedright\\arraybackslash}p{#1}}",
           "\\begin{longtable}{@{}L{0.25in}L{1.25in}L{0.55in}L{1.45in}L{3.35in}@{}}",
           "\\hline $\\square$ & Location & S/R/C & Call number & Title \\\\ \\hline\\endhead")
  rows <- sprintf("$\\square$ & %s & %d/%d/%d & %s & %s \\\\",
                  tex_escape(loc), it$label_sheet, it$label_row, it$label_col,
                  tex_escape(it$call_number),
                  tex_escape(substr(paste0(it$title,
                    ifelse(it$author != "", paste0(" (", it$author, ")"), "")), 1, 90)))
  # rule between groups to make the list easier to follow
  grp <- if (identical(attr(it, "ea_order"), "shelf")) sub(" #.*$", "", loc) else
    sub("^([A-Z]+).*$", "\\1", it$call_number)
  brk <- c(FALSE, grp[-1] != grp[-length(grp)])
  rows <- ifelse(brk, paste0("\\hline ", rows), rows)
  compile_tex(c(hdr, rows, "\\hline\\end{longtable}\\end{document}"), pdf)
}

# ---- printed flag -----------------------------------------------------------
# Marks the last batch as printed (today's date). Pass item_ids to mark only
# some, e.g. if a sheet jammed: mark_printed(except = c("EA0012", "EA0013"))
mark_printed <- function(lib = lib_load(), except = character(0)) {
  f <- ea_file("pending_batch.csv")
  if (!file.exists(f)) stop("No pending batch.")
  b <- utils::read.csv(f, colClasses = "character")
  ids <- setdiff(b$item_id, except)
  i <- match(ids, lib$items$item_id)
  lib$items$printed[i] <- "1"
  lib$items$printed_on[i] <- format(Sys.Date())
  lib_save(lib)
  file.rename(f, ea_file(file.path("backup", format(Sys.time(), "batch_%Y%m%d_%H%M%S.csv"))))
  message(length(ids), " items marked printed.",
          if (length(except)) paste0(" ", length(except), " left unprinted.") else "")
  invisible(lib)
}

cancel_batch <- function() {
  f <- ea_file("pending_batch.csv")
  if (file.exists(f)) file.remove(f)
  message("Batch discarded; nothing was marked printed.")
}

# Reprint a damaged label: unmark it, then make_labels() picks it up again.
unmark_printed <- function(lib = lib_load(), item_ids) {
  i <- match(item_ids, lib$items$item_id)
  lib$items$printed[i] <- "0"; lib$items$printed_on[i] <- ""
  lib_save(lib)
}

# ---- to-do list for books that still need a call number ---------------------
make_todo <- function(lib = lib_load(), file = ea_file("todo_call_numbers.csv")) {
  it <- walk_order(lib)
  todo <- it[it$call_number == "" | it$needs_check != "",
             c("item_id", "shelf_id", "shelf_pos", "stack", "stack_item",
               "title", "author", "call_number", "needs_check")]
  utils::write.csv(todo, file, row.names = FALSE, fileEncoding = "UTF-8")
  message(nrow(todo), " items written to ", file)
  invisible(todo)
}

# ---- which labels are on, which are left ------------------------------------
# Labels printed before the "printed" flag was kept up to date can be recorded
# two ways:
#   1. By whole sheets of a saved batch (data/batches/batch_<date>.csv):
#        mark_sheets_printed(1:6)                      # latest batch
#        mark_sheets_printed(1:6, except = "EA0123")   # one sticker not used
#   2. Book by book: make_label_check() writes label_check.csv (and a PDF to
#      carry along the shelves) in shelf order. Put 1 in has_label for each
#      book that has its label (0 = no label, blank = leave as is), then run
#      import_label_check().
# Then label_progress() shows what is done, and make_labels() prints the rest.

latest_batch <- function() {
  if (file.exists(ea_file("pending_batch.csv"))) return(ea_file("pending_batch.csv"))
  f <- sort(list.files(ea_file("batches"), "^batch_.*\\.csv$", full.names = TRUE))
  if (!length(f)) stop("No saved batch in ", ea_file("batches"))
  f[length(f)]
}

batch_date <- function(batch) {
  d <- regmatches(basename(batch), regexpr("[0-9]{4}-[0-9]{2}-[0-9]{2}", basename(batch)))
  if (length(d)) d else format(Sys.Date())
}

# Flag any items as printed (or not printed, with printed = FALSE).
mark_items_printed <- function(item_ids, date = format(Sys.Date()),
                               printed = TRUE, lib = lib_load()) {
  i <- match(item_ids, lib$items$item_id)
  if (anyNA(i)) warning("Unknown item_id: ", paste(item_ids[is.na(i)], collapse = ", "))
  i <- i[!is.na(i)]
  lib$items$printed[i] <- if (printed) "1" else "0"
  lib$items$printed_on[i] <- if (printed) as.character(date) else ""
  lib_save(lib)
  message(length(i), " items marked ", if (printed) "printed" else "not printed", ".")
  invisible(lib)
}

# Whole sheets of a batch are on the books. `sheets` are the page numbers of
# the label file (1 = first page). Uses the batch's date as printed_on.
mark_sheets_printed <- function(sheets, batch = latest_batch(),
                                except = character(0), date = batch_date(batch),
                                lib = lib_load()) {
  b <- utils::read.csv(batch, colClasses = "character")
  ids <- setdiff(b$item_id[as.integer(b$label_sheet) %in% sheets], except)
  if (!length(ids)) stop("No labels on sheet(s) ", paste(sheets, collapse = ", "),
                         " of ", basename(batch), " (it has ",
                         max(as.integer(b$label_sheet)), " sheets).")
  message("Batch ", basename(batch), ", sheet(s) ", paste(sheets, collapse = ", "), ":")
  lib <- mark_items_printed(ids, date = date, lib = lib)
  # a pending batch that is now fully on the books is finished
  if (basename(batch) == "pending_batch.csv" &&
      all(lib$items$printed[match(b$item_id, lib$items$item_id)] == "1")) {
    file.rename(batch, ea_file(file.path("backup", format(Sys.time(), "batch_%Y%m%d_%H%M%S.csv"))))
    message("Every label in the pending batch is now marked printed.")
  }
  invisible(lib)
}

# Checklist of every book that can get a label, in shelf (walking) order.
# has_label is filled with 1 for books already marked printed.
make_label_check <- function(lib = lib_load(), file = ea_file("label_check.csv"),
                             batch = tryCatch(latest_batch(), error = function(e) NULL),
                             pdf = TRUE) {
  it <- lib$items
  it <- walk_order(lib, it[it$call_number != "" & it$needs_check == "", ])
  chk <- data.frame(has_label = ifelse(it$printed == "1", "1", ""),
                    item_id = it$item_id, location = location_text(lib, it),
                    call_number = it$call_number, title = it$title,
                    author = it$author, stringsAsFactors = FALSE)
  chk$sheet_row_col <- ""
  if (!is.null(batch)) {
    b <- utils::read.csv(batch, colClasses = "character")
    j <- match(chk$item_id, b$item_id)
    chk$sheet_row_col <- ifelse(is.na(j), "",
                                paste(b$label_sheet[j], b$label_row[j], b$label_col[j], sep = "/"))
  }
  utils::write.csv(chk, file, row.names = FALSE, fileEncoding = "UTF-8")
  message(nrow(chk), " books written to ", file,
          "\nPut 1 in has_label for each book with a label (0 = none), save, then run import_label_check().")
  if (pdf) {
    pdf_file <- sub("\\.csv$", ".pdf", file)
    hdr <- c("\\documentclass[10pt]{article}",
             "\\usepackage[letterpaper,margin=0.5in]{geometry}",
             "\\usepackage[T1]{fontenc}\\usepackage[utf8]{inputenc}",
             "\\usepackage[scaled]{helvet}\\renewcommand{\\familydefault}{\\sfdefault}",
             "\\usepackage{longtable,array,amssymb}",
             "\\pagestyle{empty}\\begin{document}",
             sprintf("{\\large\\bfseries EA Library label check, %s}\\\\[2pt]", format(Sys.Date())),
             "Tick each book that already has its spine label, then type a 1 in has\\_label in label\\_check.csv. $\\blacksquare$ = already marked printed. S/R/C = sticker position in the last batch.\\\\[4pt]",
             "\\newcolumntype{L}[1]{>{\\raggedright\\arraybackslash}p{#1}}",
             "\\begin{longtable}{@{}L{0.25in}L{1.25in}L{0.55in}L{1.45in}L{3.35in}@{}}",
             "\\hline & Location & S/R/C & Call number & Title \\\\ \\hline\\endhead")
    rows <- sprintf("%s & %s & %s & %s & %s \\\\",
                    ifelse(chk$has_label == "1", "$\\blacksquare$", "$\\square$"),
                    tex_escape(chk$location), chk$sheet_row_col,
                    tex_escape(chk$call_number),
                    tex_escape(substr(paste0(chk$title, ifelse(chk$author != "",
                      paste0(" (", chk$author, ")"), "")), 1, 90)))
    grp <- sub(" #.*$", "", chk$location)
    rows <- ifelse(c(FALSE, grp[-1] != grp[-length(grp)]), paste0("\\hline ", rows), rows)
    compile_tex(c(hdr, rows, "\\hline\\end{longtable}\\end{document}"), pdf_file)
    message("Printable copy: ", pdf_file)
  }
  invisible(chk)
}

# Read label_check.csv back. 1/y/yes/x = has a label, 0/n/no = no label,
# blank = unchanged.
import_label_check <- function(file = ea_file("label_check.csv"),
                               date = format(Sys.Date()), lib = lib_load()) {
  chk <- utils::read.csv(file, colClasses = "character", na.strings = character(0))
  v <- tolower(trimws(chk$has_label))
  yes <- chk$item_id[v %in% c("1", "y", "yes", "x", "true")]
  no  <- chk$item_id[v %in% c("0", "n", "no", "false")]
  # keep the original date for books that were already marked
  new_yes <- yes[lib$items$printed[match(yes, lib$items$item_id)] != "1"]
  i <- match(new_yes, lib$items$item_id)
  lib$items$printed[i] <- "1"; lib$items$printed_on[i] <- as.character(date)
  j <- match(no, lib$items$item_id)
  lib$items$printed[j] <- "0"; lib$items$printed_on[j] <- ""
  lib_save(lib)
  message(length(new_yes), " newly marked printed, ", length(no), " marked as needing a label.")
  invisible(lib)
}

# Counts by LC class (or by = "shelf"): labels on, labels still to print, and
# books not ready (no call number yet, or call number to confirm).
label_progress <- function(lib = lib_load(), by = c("class", "shelf")) {
  by <- match.arg(by)
  it <- lib$items
  grp <- if (by == "class") {
    ifelse(it$call_number == "", "(none)", sub("^([A-Z]+).*$", "\\1", toupper(trimws(it$call_number))))
  } else ifelse(it$shelf_id != "", it$shelf_id, ifelse(it$stack != "", "stacks", "(unknown)"))
  state <- ifelse(it$printed == "1", "printed",
           ifelse(it$call_number != "" & it$needs_check == "", "to_print", "not_ready"))
  tab <- table(grp, factor(state, c("printed", "to_print", "not_ready")))
  tab <- cbind(tab, total = rowSums(tab))
  tab <- rbind(tab, TOTAL = colSums(tab))
  print(tab)
  invisible(tab)
}
