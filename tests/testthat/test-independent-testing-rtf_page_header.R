test_that("case when page footer equals to default", {
  x <- iris |>
    rtf_page() |>
    rtf_body() |>
    rtf_page_header()
  expect_equal(attr(x, "rtf_page_header")[1], "Page \\pagenumber of \\pagefield")
})

test_that("case when page footer equals to NULL", {
  x <- iris |>
    rtf_page() |>
    rtf_body() |>
    rtf_page_header(text = "")
  expect_equal(attr(x, "rtf_page_header")[1], "")
})

test_that("page header justification right and identation first 1, left 2", {
  x <- iris |>
    rtf_page() |>
    rtf_body() |>
    rtf_page_header(text = "testing", text_indent_first = 1, text_indent_left = 2, text_justification = "r")
  expect_equal(attr(attr(x, "rtf_page_header"), "text_indent_first"), 1)
  expect_equal(attr(attr(x, "rtf_page_header"), "text_indent_left"), 2)
  expect_equal(attr(attr(x, "rtf_page_header"), "text_justification"), "r")
})

test_that("page header justification left and identation left 2, right 3", {
  x <- iris |>
    rtf_page() |>
    rtf_body() |>
    rtf_page_header(text = "testing", text_indent_left = 2, text_indent_right = 3, text_justification = "l")
  expect_equal(attr(attr(x, "rtf_page_header"), "text_indent_left"), 2)
  expect_equal(attr(attr(x, "rtf_page_header"), "text_indent_right"), 3)
  expect_equal(attr(attr(x, "rtf_page_header"), "text_justification"), "l")
})


test_that("page header font=2, formats=bold", {
  x <- iris |>
    rtf_page() |>
    rtf_body() |>
    rtf_page_header(text = "testing", text_font = 2, text_format = "b")
  expect_equal(attr(attr(x, "rtf_page_header"), "text_font"), 2)
  expect_equal(attr(attr(x, "rtf_page_header"), "text_format"), "b")
})

test_that("footnote text color red", {
  x <- iris |>
    rtf_page() |>
    rtf_body() |>
    rtf_page_header(text = "testing", text_color = "red")
  expect_equal(attr(attr(x, "rtf_page_header"), "text_color"), "red")
})

# RTF encoding of the page header
encode_header <- function(...) as_rtf_page(rtf_page_header(head(iris, 2), ...))

# Paragraph or cell encoding of each text element
header_text <- function(rtf) {
  grep("^\\{?\\\\pard.*\\\\fs[0-9]+\\{", strsplit(rtf, "\n")[[1]], value = TRUE)
}

# Justification of each text element
header_justification <- function(...) {
  sub(".*\\\\(q[lcrj]).*", "\\1", header_text(encode_header(...)))
}

# Right position of each cell
header_cellx <- function(rtf) {
  as.numeric(regmatches(rtf, gregexpr("(?<=cellx)[0-9]+", rtf, perl = TRUE))[[1]])
}

test_that("page header without | has one paragraph for each element", {
  # Output of r2rtf 1.3.1
  expect_equal(
    encode_header(text = c("a", "b"), text_format = c("b", "i"), text_space_before = c(10, 20)),
    paste0(
      "{\\header\n",
      "{\\pard\\sb10\\sa15\\fi0\\li0\\ri0\\qr\\fs24{\\f0\\b a}\\par}\n",
      "{\\pard\\sb20\\sa15\\fi0\\li0\\ri0\\qr\\fs24{\\f0\\i b}\\par}\n",
      "}\n\\paperw12240\\paperh15840\n"
    )
  )
})

test_that("page header with | is a table without borders", {
  expect_equal(
    encode_header(text = "left | Page \\pagenumber", col_rel_width = c(2, 1)),
    paste0(
      "{\\header\n",
      "\\trowd\\trgaph0\\trleft0\\trqc\n",
      "\\clbrdrl\\brdrw15\\clbrdrt\\brdrw15\\clbrdrb\\brdrw15\\clvertalt\\cellx6000\n",
      "\\clbrdrl\\brdrw15\\clbrdrt\\brdrw15\\clbrdrr\\brdrw15\\clbrdrb\\brdrw15\\clvertalt\\cellx9000\n",
      "\\pard\\hyphpar0\\sb15\\sa15\\fi0\\li0\\ri0\\ql\\fs24{\\f0 left}\\cell\n",
      "\\pard\\hyphpar0\\sb15\\sa15\\fi0\\li0\\ri0\\qr\\fs24{\\f0 Page \\chpgn }\\cell\n",
      "\\intbl\\row\\pard\n",
      "{\\pard\\fs2\\par}\n",
      "}\n\\paperw12240\\paperh15840\n"
    )
  )
})

test_that("page header text is separated by | into cells", {
  expect_equal(
    split_page_text(c(" a  |b ", "a |", "| a", "a | | b", "", " a ", "a \\'7c b")),
    list(c("a", "b"), c("a", ""), c("", "a"), c("a", "", "b"), "", " a ", "a \\'7c b")
  )

  # The double vertical bar symbol is not a separator
  expect_equal(split_page_text(c("a \\| b", "a \\| b | c")), list("a \\| b", c("a \\| b", "c")))
})

test_that("page header lines can have a different number of columns", {
  text <- c("a | b", "c | d | e", "f")

  expect_equal(header_cellx(encode_header(text = text)), c(4500, 9000, 3000, 6000, 9000, 9000))
  expect_equal(header_justification(text = text), c("ql", "qr", "ql", "qc", "qr", "qr"))
  expect_equal(header_justification(text = text, text_justification = "c"), rep("qc", 6))

  # The column width does not apply to a line with one column
  expect_equal(
    header_cellx(encode_header(text = c("a | b", "c"), col_rel_width = c(2, 1))),
    c(6000, 9000, 9000)
  )
})

test_that("text_* arguments of page header accept one value for each column or cell", {
  is_bold <- function(x) {
    rtf <- encode_header(text = c("a | b", "c | d"), text_format = x)
    grepl("\\b ", header_text(rtf), fixed = TRUE)
  }
  expect_equal(is_bold("b"), c(TRUE, TRUE, TRUE, TRUE))
  expect_equal(is_bold(c("b", "")), c(TRUE, FALSE, TRUE, FALSE))
  expect_equal(is_bold(c("b", "", "", "b")), c(TRUE, FALSE, FALSE, TRUE))
  expect_equal(is_bold(matrix(c("b", "b", "", ""), 2)), c(TRUE, FALSE, TRUE, FALSE))

  # All arguments are used
  rtf <- encode_header(
    text = "a_b | c", text_font = 4, text_format = "b", text_font_size = 8,
    text_color = "red", text_background_color = "blue", text_justification = "c",
    text_indent_first = 1, text_indent_left = 2, text_indent_right = 3,
    text_space = 2, text_space_before = 4, text_space_after = 5, text_convert = FALSE
  )
  expect_match(rtf, "\\sl480\\slmult1\\sb4\\sa5\\fi1\\li2\\ri3\\qc\\fs16{\\f3\\b\\cf552", fixed = TRUE)
  expect_match(rtf, "\\cb26 a_b}\\cell", fixed = TRUE)
})

test_that("page header is aligned with the page margins or the table", {
  encode <- function(text, ...) {
    x <- head(iris, 2) |>
      rtf_page_header(text = text, text_indent_left = 10, text_indent_right = 20, ...) |>
      # The page attributes defined after the page header are used
      rtf_page(orientation = "landscape", margin = c(0.5, 1, 2, 1.25, 1.25, 1.25), col_width = 8)
    as_rtf_page(x)
  }

  # 11 inches of page width and 1.5 inches of margins
  expect_equal(header_cellx(encode("a | b")), c(4.75, 9.5) * 1440)
  expect_match(encode("a"), "\\li10\\ri20\\qr", fixed = TRUE)

  # 8 inches of table width, and 0.75 inch between the table and the page margin
  expect_equal(header_cellx(encode("a | b", text_indent_reference = "table")), c(4, 8) * 1440)
  rtf <- encode(c("a", "b", "c"), text_justification = c("l", "c", "r"), text_indent_reference = "table")
  expect_match(rtf, "\\li1090\\ri20\\ql", fixed = TRUE)
  expect_match(rtf, "\\li10\\ri20\\qc", fixed = TRUE)
  expect_match(rtf, "\\li10\\ri1100\\qr", fixed = TRUE)
})

test_that("page header registers color use of any cell", {
  use_color <- function(...) attr(rtf_page_header(head(iris, 2), text = "a | b", ...), "page")$use_color

  expect_true(use_color(text_color = c("black", "red")))
  expect_false(use_color())
})

test_that("page header rejects invalid input", {
  expect_error(encode_header(text = "a | b", col_rel_width = c(1, 0)), "col_rel_width > 0")
  expect_error(encode_header(text = "a | b", col_rel_width = c(1, Inf)), "is.finite")
  for (x in list(numeric(0), 1, c(1, 1, 1))) {
    expect_error(encode_header(text = "a | b", col_rel_width = x), "length of `col_rel_width`")
  }
  expect_error(encode_header(text = c("a | b", "c"), text_format = c("b", "i")), "`text_format` must be 1 or 3")
  expect_error(encode_header(text = "a", text_indent_reference = "margin"), "page_margin")
})

test_that("page number in page header columns is replaced in each page", {
  encode <- iris[1:100, ] |>
    rtf_page_header(text = "left | Page \\pagenumber_hardcoding of \\totalpage") |>
    rtf_body() |>
    rtf_encode()

  expect_match(encode$body, "{\\f0 Page 1 of 3}\\cell", fixed = TRUE)
  expect_match(encode$body, "{\\f0 Page 3 of 3}\\cell", fixed = TRUE)
})
