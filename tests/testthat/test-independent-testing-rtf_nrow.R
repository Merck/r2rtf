# create testing example

font <- 2:3
format <- matrix(c("", "i", "b", "ib"), nrow = 4, ncol = 2, byrow = FALSE)
size <- matrix(9:9, nrow = 4, ncol = 2, byrow = FALSE)
indent_first <- matrix(c(0, 80), nrow = 4, ncol = 2, byrow = FALSE)
indent_left <- matrix(c(0, 300), nrow = 4, ncol = 2, byrow = FALSE)

tbl1 <- matrix("RStudio is an integrated development environment for R, a programming language for statistical computing and graphics.", nrow = 2, ncol = 2)
tbl2 <- matrix("RStudio", nrow = 2, ncol = 2)
tbl <- rbind(tbl1, tbl2)

tbl <- data.frame(tbl) |>
  rtf_page(orientation = "portrait") |>
  rtf_title(title = c(
    "title here",
    "title 2 here",
    "here is a very very very very very long title 3 that should be broken to two lines if calculated correctly"
  )) |>
  rtf_subline(text = c(
    "subline 1",
    "this is a very long subline that should be broken to 2 lines if calculated correctly by rtf_nrow function"
  )) |>
  rtf_colheader(
    colheader = "a long column 1 header to test line break|col2",
    col_rel_width = c(1, 5)
  ) |>
  rtf_footnote(footnote = c(
    "footer1",
    "this is a very very very very very very very long footer2 that should be broken to 2 lines if calculated correctly by rtf_nrow function"
  )) |>
  rtf_source(source = c("source here", "source 2")) |>
  rtf_body(
    text_justification = "l",
    col_rel_width = c(1, 5),
    text_font = font,
    text_font_size = size,
    text_format = format,
    text_indent_first = indent_first,
    text_indent_left = indent_left
  )
# tbl |> rtf_encode() |> write_rtf("tmp.rtf")


# rtf_nrow
tbl1 <- rtf_nrow(tbl)
bodys <- attr(tbl1, "rtf_nrow")
titles <- attr(tbl1, "rtf_nrow_meta")$title
sublines <- attr(tbl1, "rtf_nrow_meta")$subline
headers <- attr(tbl1, "rtf_nrow_meta")$col_header
footers <- attr(tbl1, "rtf_nrow_meta")$footnote
sources <- attr(tbl1, "rtf_nrow_meta")$source


# nrow_paragraph
nrowpara_title <- nrow_paragraph(attr(tbl, "rtf_title"), size = 6.25, padding = 0)
nrowpara_subline <- nrow_paragraph(attr(tbl, "rtf_subline"), size = 6.25, padding = 0)
nrowpara_footer <- nrow_paragraph(attr(tbl, "rtf_footnote"), size = 6.25, padding = 0)
nrowpara_source <- nrow_paragraph(attr(tbl, "rtf_source"), size = 6.25, padding = 0)


# nrow_table
nrowtable <- nrow_table(tbl, size = 6.25)
nrowtablefooter <- nrow_table(attr(tbl, "rtf_footnote"), size = 6.25)
nrowtablesource <- nrow_table(attr(tbl, "rtf_source"), size = 6.25)


# rnow_table cell size calculation
pad <- (attr(tbl, "text_indent_left") + attr(tbl, "text_indent_right")) / 1440 + 0.2
rel_width <- attr(tbl, "col_rel_width")
width <- 6.25 * rel_width / sum(rel_width)
cellsize <- matrix(width, nrow = nrow(tbl), ncol = ncol(tbl), byrow = TRUE) - pad


# rtf_nline_vector example
nline_vector <- rtf_nline_vector(
  text = c("title 1", "this is a sentence for title 2", NA),
  strwidth = c(
    r2rtf:::with_graphics_device(graphics::strwidth("title 1", units = "inches")),
    r2rtf:::with_graphics_device(graphics::strwidth("this is a sentence for title 2", units = "inches"))
  ),
  size = 0.5
)


# rtf_nline_matrix example
mtx <- matrix("this is a sentence for title 2", nrow = 2, ncol = 2)
mtxstrwidth <- matrix(2, nrow = 2, ncol = 2)
mtxsize <- matrix(5:8 / 10, nrow = 2)
nline_matrix <- rtf_nline_matrix(text = mtx, strwidth = mtxstrwidth, size = mtxsize)


# pageby example

iris[1:2, 1] <- "a long string to test line breaks"

irs <- iris[1:55, ] |>
  rtf_title(title = "pageby example") |>
  rtf_body(page_by = "Species", new_page = TRUE)
# irs |> rtf_encode() |> write_rtf("tmp.rtf")

irs1 <- rtf_nrow(irs)
irsbodys <- attr(irs1, "rtf_nrow")
irspagebybodys <- attr(attr(irs1, "rtf_pageby_table"), "rtf_nrow")
irspagebyrows <- attr(attr(irs1, "rtf_pageby_row")$Species, "rtf_nrow")


test_that("test if rtf_nline_vector() return to correct numbers", {
  # line for first vector
  expect_equal(nline_vector[1], 1)

  # lines for second vector
  expect_equal(nline_vector[2], 6)
})

test_that("test if rtf_nline_matrix() return to correct numbers", {
  # maximum lines for first row
  expect_equal(nline_matrix[1], 6)

  # maximum lines for second row
  expect_equal(nline_matrix[2], 5)
})


test_that("test if nrow_paragraph() return to correct number of titles when there are 3 title lines", {
  # title lines through rtf_nrow
  expect_equal(titles, 4)

  # subline lines through nrow_paragraph
  expect_equal(sum(nrowpara_title), 4)
})


test_that("test if nrow_paragraph() return to correct number of sublines", {
  # subline lines through rtf_nrow
  expect_equal(sublines, 3)

  # subline lines through nrow_paragraph
  expect_equal(sum(nrowpara_subline), 3)
})


test_that("test for nrow_table() when as_table attr is FALSE", {
  expect_equal(sum(nrowpara_source), sources)
})


test_that("test for nrow_table() when as_table attr is TRUE", {
  expect_equal(sum(nrowtablefooter), footers)
})


test_that("test for nrow_table() if actual column size are calculated correctly", {
  # first cell size calculated within nrow_table
  expect_equal(round(cellsize[1, 1], 5), round(6.25 * 1 / 6 - 0.2, 5))

  # first cell returned lines through nrow_table
  expect_true(nrowtable[1] >= 10)

  # first cell returned lines through rtf_nrow
  expect_true(bodys[1] >= 10)
})


test_that("test for rtf-nrow() if 'rtf-nrow' attributes are added correctly for pageby table", {
  expect_equal(irspagebybodys[1], 2)
})


test_that("test for rtf-nrow() if 'rtf-nrow' attributes are added correctly for pageby_row table", {
  expect_equal(irspagebyrows[1], 1)
})

test_that("the lines of a cell do not depend on the locale", {
  plan <- function(text) {
    tbl <- data.frame(x = text, stringsAsFactors = FALSE) |>
      rtf_page(col_width = 1.5) |>
      rtf_body()
    rtf_encode(tbl, verbose = TRUE)$info$nrow
  }

  symbol <- "Patients aged \u2265 65 years with \u2265 1 dose"
  greek <- paste(rep("\u03b1\u03b2\u03b3", 8), collapse = " ")
  text <- c(symbol, greek)
  expected <- plan(gsub("[^ -~]", "n", text))
  expect_equal(plan(text), expected)

  # A combining character is one of the characters of a line, but strwrap() gives it no width
  accent <- paste(rep("re\u0301sume\u0301", 4), collapse = " ")
  expect_equal(plan(accent), plan(gsub("[^ -~]", "n", accent)))

  # In these locales, nchar(type = "width") is 2 for some symbols
  locale <- Sys.getlocale("LC_CTYPE")
  on.exit(Sys.setlocale("LC_CTYPE", locale))
  for (x in c("zh_CN.UTF-8", "ja_JP.UTF-8", "ko_KR.UTF-8")) {
    if (nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", x)))) expect_equal(plan(text), expected)
  }
})

test_that("lines of cells with line breaks, wide characters, and formats", {
  plan <- function(text, width = 2.5, ...) {
    tbl <- data.frame(x = text, stringsAsFactors = FALSE) |>
      rtf_page(col_width = width) |>
      rtf_body(text_justification = "l", ...)
    rtf_encode(tbl, verbose = TRUE)$info$nrow
  }

  # Three lines in each font
  cell <- "aaa bbb ccc\naaa bbb ccc\naaa bbb ccc"
  for (font in c(1, 4, 9)) expect_equal(plan(cell, 1.5, text_font = font), 3)

  greek <- paste(rep("\u03b1\u03b2\u03b3\u03b4\u03b5", 12), collapse = " ")
  expect_equal(plan(greek), 2)

  # 36 Chinese characters are 4.5 inches wide. A line can end after each of them
  chinese <- strrep("\u4e2d\u6587", 18)
  expect_equal(plan(chinese), 2)
  expect_equal(plan(chinese, 1.7), 3)
  expect_equal(plan(paste0(chinese, "\n\u4e2d\nabc")), 4)

  expect_equal(vapply(c(13, 14, 26, 27), function(n) plan(strrep("\u4e2d", n), 1.9), 1), c(1, 2, 2, 3))

  # The won sign is part of a number
  text <- paste("Reimbursement of hospitalization expenses", c("\u20a9", "$"), "100000")
  expect_equal(plan(text, 1.9), c(3, 3))

  # Words between Chinese characters are not divided
  expect_equal(plan("abcd abcd abcd abcd abcd \u4e2d", 0.8, text_font = 9), 5)
  expect_equal(plan("\u4e2d\u6587abcd\u4e2d abcd", 0.8, text_font = 9), 3)

  # LaTeX commands count as one character
  text <- "\\alpha\\beta \\geq 5 \\pm 3 \\dagger"
  expect_equal(plan(c(text, rtf_rich_text(paste0("{.emph ", text, "}"))), 1.1), c(1, 1))
  text <- paste(rep("\\alpha\\beta\\gamma\\delta", 8), collapse = " ")
  expect_equal(plan(text, 1), plan(paste(rep("\u03b1\u03b2\u03b3\u03b4", 8), collapse = " "), 1))

  text <- rtf_rich_text("{.strong ALT} {.emph 3.2 x ULN}")
  expect_equal(plan(text, 1.1), 1)

  # Each value is measured once, in the order of the rows
  expect_equal(plan(c("a", cell, NA, "a", cell), 1.5), c(1, 3, 1, 1, 3))
})

test_that("each line of a text with line breaks is counted with its own width", {
  line <- function(text, width = 1, ...) {
    tbl <- rtf_body(rtf_page(data.frame(x = text, stringsAsFactors = FALSE), col_width = width + 0.2), ...)
    rtf_encode(tbl, verbose = TRUE)$info$nrow
  }
  paragraph <- function(text, ...) nrow_paragraph(attr(rtf_title(iris, text, ...), "rtf_title"), 1.2)

  part <- c(
    paste(rep("i", 60), collapse = " "), paste(rep("W", 30), collapse = " "), "", "a", strrep("\u4e2d", 44),
    "The quick brown fox jumps over the lazy dog, and runs through the forest until the night comes"
  )
  for (i in list(1:2, 2:1, c(1, 3, 2), c(3, 1), c(2, 3), 5:6, 6:4)) {
    text <- paste(part[i], collapse = "\n")
    expect_equal(line(text), sum(line(part[i])))
    expect_equal(line(text, text_font = 4, text_format = "b"), sum(line(part[i], text_font = 4, text_format = "b")))
    expect_equal(paragraph(text), sum(vapply(part[i], paragraph, numeric(1))))
  }

  # Values with other fonts and with the same width in the longest line are different
  expect_equal(line(c("a", "b\nc", "b"), text_font_size = c(9, 9, 30)[1]), c(1, 2, 1))
  x <- data.frame(a = "aa bb\ncc", b = "aa bb\ncc", stringsAsFactors = FALSE)
  width <- rtf_strwidth(rtf_body(x, text_font = c(1, 9)), by_line = TRUE)
  expect_equal(lengths(width), c(2, 2))
  expect_equal(width[[2]], c(5, 2) * 0.6 * 9 / 72)
  expect_equal(vapply(width, max, numeric(1)), as.vector(rtf_strwidth(rtf_body(x, text_font = c(1, 9)))))

  # Rich text, empty lines, and an indentation of the first line
  text <- c("{\\b aa\nbb} c", "\na\n\n", "no break", "\n")
  width <- rtf_strwidth(rtf_body(data.frame(text, stringsAsFactors = FALSE), text_indent_first = 144), by_line = TRUE)
  expect_equal(lengths(width), c(2, 2, 0, 1))
  expect_equal(width[[2]][1], 0.1)

  # Only the first line has the indentation, as in LibreOffice
  part <- c("a", rep(paste(rep("word", 14), collapse = " "), 2))
  indent <- function(first, left) {
    x <- data.frame(x = paste(part, collapse = "\n"), stringsAsFactors = FALSE)
    x <- rtf_body(rtf_page(x, col_width = 4.3025), text_indent_first = first, text_indent_left = left)
    title <- attr(rtf_title(x, x[[1]], text_font_size = 9, text_indent_first = first), "rtf_title")
    c(rtf_encode(x, verbose = TRUE)$info$nrow, nrow_paragraph(title, 4.3025 - left / 1440))
  }
  expect_equal(indent(-360, 360), c(5, 5))
  expect_equal(indent(360, 0), c(3, 3))
  x <- data.frame(x = c("aa\nbbbb", "aaaa\nbb", "{\\b aaaa}\nbb", "aaaa"), stringsAsFactors = FALSE)
  width <- as.vector(rtf_strwidth(rtf_body(x, text_font = 9, text_indent_first = 1440)))
  expect_equal(width, c(1 + 2 * 0.075, 1.3, 1.3, 1.3))

  # A backslash after a line break
  expect_equal(rtf_nline_vector(c("a\\line\\\\b", "a\\line b"), 0.1, 1), c(2, 2))
  # A backslash after the number of a control word
  font <- function(text) grepl("SimSun", rtf_encode(rtf_body(data.frame(x = text)))$start)
  expect_true(font("{\\f10\\\\server}"))
  color <- function(text) grepl("colortbl", rtf_encode(rtf_body(data.frame(x = text)))$start)
  expect_false(color("\\cf\\\\5"))
})

test_that("a word that is longer than a line has several lines", {
  line <- function(text, size = 1) {
    x <- rtf_body(data.frame(x = text, stringsAsFactors = FALSE), text_font = 9)
    rtf_nline_vector(text, as.vector(rtf_strwidth(x)), size)
  }
  # A line of 1 inch has 13 characters of Courier New in 9 point, and a word with 14 characters
  # fits between the cell margins
  expect_equal(line(strrep("a", c(13, 14, 15, 28, 29))), c(1, 1, 2, 2, 3))
  # The next word continues on the last line. A long word starts on a new line
  long <- strrep("a", 30)
  expect_equal(line(paste(long, strrep("b", c(9, 10, 14)))), c(3, 4, 4))
  expect_equal(line(paste("b", long)), 4)
  expect_equal(line(paste(long, long, "b")), 6)
  expect_equal(line(paste0(long, "\n", "b b\\line ", long)), 7)
  # Also in a text with East Asian characters, which count as two characters
  expect_equal(line(paste0("\u4e2d", long)), 4)
  # A cell that is narrower than a character
  expect_equal(line(c("abc", "\u4e2d\u6587"), 0.01), c(3, 2))

  # The words of other texts are divided as in strwrap()
  text <- c("one two three four five six", "a  b", "Sentence.  Next one is here", strrep("ab ", 20))
  expect_equal(line(text), lengths(strwrap(text, 13, simplify = FALSE)))
})

test_that("a number that fits in its cell is one line", {
  # The cell is 0.17 inch wider than the number, and its margins are 0.15 inch
  tbl <- as.data.frame(stats::setNames(rep(list(rep("12.5", 60)), 16), paste0("v", 1:16)))
  info <- rtf_encode(rtf_body(tbl), verbose = TRUE)$info
  expect_equal(as.vector(table(info$page)), c(39, 21))
})

test_that("cell_height is the space of a cell without text", {
  # In 9 point Courier New, a line with 14 characters has 1.05 inch. A cell has 1.4 inch
  text <- "aaaa bbbb cccc"
  tbl <- data.frame(x = rep(text, 6), y = "", stringsAsFactors = FALSE)
  tbl <- rtf_page(tbl, col_width = 2.8)
  body <- function(tbl, ...) nrow_table(rtf_body(tbl, text_font = 9, ...), size = 2.8)

  expect_equal(body(tbl), rep(1, 6))
  # Values up to the default of 0.15 have the same number of lines
  expect_equal(body(tbl, cell_height = c(0.05, 0.15, 0.2, 0.3, 0.35, 0.8)), c(1, 1, 1, 1, 2, 3))
  expect_equal(body(tbl, cell_height = 0.35), rep(2, 6))
  expect_equal(body(tbl, cell_height = 0.35, cell_nrow = 1), rep(1, 6))
  # The indentation is additional space
  expect_equal(body(tbl, cell_height = 0.2, text_indent_left = 144), rep(1, 6))
  expect_equal(body(tbl, cell_height = 0.2, text_indent_left = matrix(c(144, 288), 6, 2)), rep(1:2, 3))
  # A word that fits between the cell margins is one line
  tbl$x <- strrep("a", 14)
  expect_equal(body(tbl, cell_height = rep(c(0.35, 0.4), 3)), rep(1:2, 3))
  # A cell that is not wider than cell_height has the lines of the default value
  tbl$x <- paste(text, text)
  expect_equal(body(tbl, cell_height = c(0.15, 0.35, 1.3, 1.35, 1.4, 2)), c(2, 3, 24, 24, 2, 2))

  # Column header, page by rows, footnote, and source
  meta <- function(tbl) attr(rtf_nrow(tbl), "rtf_nrow_meta")
  tbl$x <- text
  add <- function(f, ...) f(tbl, ..., text_font = 9)
  for (value in list(c(0.15, 1), c(0.35, 2))) {
    header <- rtf_body(add(rtf_colheader, paste("|", text), cell_height = value[1]))
    expect_equal(meta(header)$col_header, value[2])
  }
  tbl <- rtf_body(rtf_page(tbl, col_width = 1.4))
  for (f in c(rtf_footnote, rtf_source)) {
    name <- if (identical(f, rtf_footnote)) "footnote" else "source"
    for (value in list(c(0.15, 1), c(0.35, 2))) {
      expect_equal(meta(add(f, text, cell_height = value[1], as_table = TRUE))[[name]], value[2])
    }
    lines <- meta(add(f, rep(text, 2), cell_height = c(0.15, 0.35), as_table = TRUE))[[name]]
    expect_equal(lines, 3)
    # Text that is not in a table
    expect_equal(meta(add(f, text, cell_height = 1, as_table = FALSE))[[name]], 1)
  }
  label <- data.frame(g = rep(c(text, "b"), each = 2), x = 1:4, stringsAsFactors = FALSE)
  label <- rtf_body(rtf_page(label, col_width = 1.4), page_by = "g", text_font = 9, cell_height = c(0.35, 0.15, 0.15, 0.15))
  expect_equal(attr(attr(rtf_nrow(label), "rtf_pageby_row")$g, "rtf_nrow"), c(2, 1))
})

test_that("pages have fewer rows if a column has long words", {
  tbl <- data.frame(id = sprintf("CDISCPILOT01-01-701-%04d", 1001:1080), term = "HEADACHE")
  info <- (tbl |> rtf_page(col_width = 2.4) |> rtf_body() |> rtf_encode(verbose = TRUE))$info
  expect_equal(unique(info$nrow), 2)
  expect_equal(as.vector(table(info$page)), c(19, 19, 19, 19, 4))
})
