# Create a table with the oldest R version in DESCRIPTION
#
# The tests need packages that do not support this version, so this script only uses base R
# and r2rtf. It must run with R 3.5: do not use `|>` or other recent functions.

library(r2rtf)

tbl <- data.frame(
  group = rep(c("Group \u2265 1", "Group 2"), each = 30),
  name = "a \\alpha b_1 >= {^c}",
  value = 1:60
)
tbl <- rtf_page(tbl, orientation = "landscape", border_color_first = "red")
tbl <- rtf_page_header(tbl)
tbl <- rtf_title(tbl, c("Title", "\\beta"), "Subtitle")
tbl <- rtf_colheader(tbl, "Name | Value", col_rel_width = c(2, 1))
tbl <- rtf_body(tbl, page_by = "group", col_rel_width = c(1, 2, 1), text_color = "blue")
tbl <- rtf_footnote(tbl, "Footnote")
tbl <- rtf_source(tbl, "Source")

file <- tempfile(fileext = ".rtf")
write_rtf(rtf_encode(tbl), file)
rtf <- paste(readLines(file), collapse = "\n")

count <- function(text) sum(gregexpr(text, rtf, fixed = TRUE)[[1]] > 0)
stopifnot(
  # Text is converted, also if the default of `stringsAsFactors` is TRUE
  count("a \\uc1\\u945* b\\sub 1 \\uc1\\u8805* {\\super c}") == 60,
  count("Group \\uc1\\u8805* 1") >= 1,
  count("\\uc1\\u946*") >= 1,
  count(" 60}\\cell") == 1,
  count("{\\f0 Footnote}") == 1,
  count("Source") == 1,
  # The braces are balanced
  nchar(gsub("[^{]", "", rtf)) == nchar(gsub("[^}]", "", rtf))
)

# Assemble files, and create a table without page_by and a list of tables
assembled <- tempfile(fileext = ".rtf")
assemble_rtf(c(file, file), assembled)
stopifnot(file.size(assembled) > file.size(file))
stopifnot(nchar(rtf_encode(rtf_body(iris, group_by = "Species"))$body) > 1000)
stopifnot(length(rtf_encode(list(rtf_body(iris[1:3, ]), rtf_body(iris[4:6, ])))) > 1)

cat("r2rtf works with", R.version.string, "\n")
