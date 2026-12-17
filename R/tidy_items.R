# tidy_items.R
# One-time cleanup of data/items.csv: removes repeated notes in needs_check
# (the lookup step appended the same "LOOKUP: possible match ..." text several
# times) and trims stray whitespace. Safe to rerun.
items <- utils::read.csv("data/items.csv", colClasses = "character",
                         na.strings = character(0), encoding = "UTF-8")
dedupe <- function(x) {
  vapply(strsplit(x, ";\\s*"), function(p) {
    p <- unique(trimws(p))
    paste(p[p != ""], collapse = "; ")
  }, character(1))
}
items$needs_check <- dedupe(items$needs_check)
items[] <- lapply(items, trimws)
utils::write.csv(items, "data/items.csv", row.names = FALSE,
                 fileEncoding = "UTF-8", na = "")

# Fix accented letters that an earlier save wrote out as "<U+00F8>" text.
fix_u <- function(x) {
  m <- gregexpr("<U\\+[0-9A-Fa-f]{4,6}>", x)
  regmatches(x, m) <- lapply(regmatches(x, m), function(codes) {
    vapply(codes, function(cd) intToUtf8(strtoi(gsub("[<>U+]", "", cd), 16L)),
           character(1))
  })
  x
}
items <- utils::read.csv("data/items.csv", colClasses = "character",
                         na.strings = character(0), encoding = "UTF-8")
items[] <- lapply(items, fix_u)
utils::write.csv(items, "data/items.csv", row.names = FALSE,
                 fileEncoding = "UTF-8", na = "")
