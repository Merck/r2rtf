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

# Paragraph or cell encoding of each text element in the page header
header_text <- function(rtf) {
  grep("^\\{?\\\\pard.*\\\\fs[0-9]+\\{", strsplit(rtf, "\n")[[1]], value = TRUE)
}

# Justification of each text element in the page header
header_justification <- function(...) {
  sub(".*\\\\(q[lcrj]).*", "\\1", header_text(encode_header(...)))
}

# Right position of each cell in the page header
header_cellx <- function(rtf) {
  as.numeric(regmatches(rtf, gregexpr("(?<=cellx)[0-9]+", rtf, perl = TRUE))[[1]])
}

test_that("page header without | is displayed with one paragraph for each element", {
  # Output of r2rtf 1.3.1
  expect_equal(
    encode_header(text = "right"),
    paste0(
      "{\\header\n",
      "{\\pard\\sb15\\sa15\\fi0\\li0\\ri0\\qr\\fs24{\\f0 right}\\par}\n",
      "}\n\\paperw12240\\paperh15840\n"
    )
  )
  expect_equal(
    encode_header(text = c("a", "b")),
    paste0(
      "{\\header\n",
      "{\\pard\\sb15\\sa15\\fi0\\li0\\ri0\\qr\\fs24{\\f0 a}\\par}\n",
      "{\\pard\\sb15\\sa15\\fi0\\li0\\ri0\\qr\\fs24{\\f0 b}\\par}\n",
      "}\n\\paperw12240\\paperh15840\n"
    )
  )
  expect_equal(
    encode_header(
      text = c("a", "b"), text_justification = c("l", "r"), text_format = c("b", "i"),
      text_space_before = c(10, 20)
    ),
    paste0(
      "{\\header\n",
      "{\\pard\\sb10\\sa15\\fi0\\li0\\ri0\\ql\\fs24{\\f0\\b a}\\par}\n",
      "{\\pard\\sb20\\sa15\\fi0\\li0\\ri0\\qr\\fs24{\\f0\\i b}\\par}\n",
      "}\n\\paperw12240\\paperh15840\n"
    )
  )
})

test_that("page header with | is displayed in columns of a borderless table", {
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

test_that("page header lines can have a different number of columns", {
  rtf <- encode_header(text = c("a | b", "c | d | e", "f"))

  expect_equal(lengths(regmatches(rtf, gregexpr("\\row\\", rtf, fixed = TRUE))), 3)
  expect_equal(header_cellx(rtf), c(4500, 9000, 3000, 6000, 9000, 9000))
  expect_equal(sub(".*\\{\\\\f0 (.)\\}.*", "\\1", header_text(rtf)), letters[1:6])
})

test_that("page header text is separated by | into cells", {
  # Blanks around a cell are removed
  expect_equal(split_page_text(c("a|b", " a  |  b ")), list(c("a", "b"), c("a", "b")))

  # Empty cells are kept in any position
  expect_equal(split_page_text(c("a |", "| a", "a | | b", "|")), list(
    c("a", ""), c("", "a"), c("a", "", "b"), c("", "")
  ))

  # A line without | is not changed
  expect_equal(split_page_text(c("", " a ")), list("", " a "))

  # The LaTeX command of the double vertical bar symbol is not a separator
  expect_equal(split_page_text(c("a \\| b", "a \\| b | c")), list("a \\| b", c("a \\| b", "c")))
  expect_match(encode_header(text = "a \\| b"), "{\\f0 a \\uc1\\u8214* b}\\par}", fixed = TRUE)
  expect_match(encode_header(text = "a \\| b | c"), "{\\f0 a \\uc1\\u8214* b}\\cell", fixed = TRUE)

  # The RTF code of the vertical bar is not a separator
  expect_match(encode_header(text = "a \\'7c b"), "{\\f0 a \\'7c b}\\par}", fixed = TRUE)
})

test_that("page header columns are aligned by position by default", {
  expect_equal(header_justification(text = "a | b"), c("ql", "qr"))
  expect_equal(header_justification(text = "a | b | c"), c("ql", "qc", "qr"))
  expect_equal(header_justification(text = "a | b | c | d"), c("ql", "qc", "qc", "qr"))

  # Each line is aligned by its own number of columns
  expect_equal(
    header_justification(text = c("a | b", "c | d | e", "f")),
    c("ql", "qr", "ql", "qc", "qr", "qr")
  )

  # The provided value is always used
  expect_equal(header_justification(text = "a | b", text_justification = "r"), c("qr", "qr"))
  expect_equal(header_justification(text = "a | b", text_justification = c("c", "l")), c("qc", "ql"))

  # NULL is the same as the default value
  expect_equal(header_justification(text = "a", text_justification = NULL), "qr")
  expect_equal(header_justification(text = "a | b", text_justification = NULL), c("ql", "qr"))
})

test_that("page header text is displayed between page margins by default", {
  encode <- function(text, ...) {
    x <- head(iris, 2) |>
      rtf_page_header(text = text, text_justification = "l", ...) |>
      # The page attributes defined after the page header are used
      rtf_page(orientation = "landscape", margin = c(0.5, 1, 2, 1.25, 1.25, 1.25), col_width = 8)
    as_rtf_page(x)
  }

  # 11 inches of page width and 1.5 inches of margins
  expect_equal(header_cellx(encode("a | b")), c(4.75, 9.5) * 1440)
  expect_match(encode("a"), "\\li0\\ri0\\ql", fixed = TRUE)

  # 8 inches of table width, and 0.75 inch between the table and the page margin
  expect_equal(header_cellx(encode("a | b", text_indent_reference = "table")), c(4, 8) * 1440)
  expect_match(encode("a", text_indent_reference = "table"), "\\li1080\\ri0\\ql", fixed = TRUE)
})

test_that("page header indent follows the table by justification", {
  x <- head(iris, 2) |>
    rtf_page(orientation = "landscape") |>
    rtf_page_header(
      text = c("a", "b", "c"), text_justification = c("l", "c", "r"),
      text_indent_left = 10, text_indent_right = 20, text_indent_reference = "table"
    )
  rtf <- header_text(as_rtf_page(x))

  # 0.25 inch between the table and the page margin
  expect_match(rtf[1], "\\li370\\ri20\\ql", fixed = TRUE)
  expect_match(rtf[2], "\\li10\\ri20\\qc", fixed = TRUE)
  expect_match(rtf[3], "\\li10\\ri380\\qr", fixed = TRUE)
})

test_that("col_rel_width controls the column width of page header", {
  expect_equal(header_cellx(encode_header(text = "a | b")), c(4500, 9000))
  expect_equal(header_cellx(encode_header(text = "a | b", col_rel_width = c(2, 1))), c(6000, 9000))

  # Same width for all lines, except for a line with one column
  expect_equal(
    header_cellx(encode_header(text = c("a | b", "c", "d | e"), col_rel_width = c(2, 1))),
    c(6000, 9000, 9000, 6000, 9000)
  )

  # Text with one column has the same output with or without col_rel_width
  expect_equal(encode_header(text = c("a", "b"), col_rel_width = 1), encode_header(text = c("a", "b")))
})

test_that("all text_* arguments are vectorized in page header", {
  # Two different values and their RTF code for each argument
  args <- list(
    text_font = list(c(1, 4), c("\\f0 ", "\\f3 ")),
    text_format = list(c("b", "i"), c("\\b ", "\\i ")),
    text_font_size = list(c(8, 14), c("\\fs16{", "\\fs28{")),
    text_color = list(c("red", "blue"), c("\\cf552 ", "\\cf26 ")),
    text_background_color = list(c("red", "blue"), c("\\cb552 ", "\\cb26 ")),
    text_justification = list(c("l", "r"), c("\\ql", "\\qr")),
    text_indent_first = list(c(10, 20), c("\\fi10\\", "\\fi20\\")),
    text_indent_left = list(c(10, 20), c("\\li10\\", "\\li20\\")),
    text_indent_right = list(c(10, 20), c("\\ri10\\", "\\ri20\\")),
    text_space = list(c(1.5, 2), c("\\sl360\\", "\\sl480\\")),
    text_space_before = list(c(10, 20), c("\\sb10\\", "\\sb20\\")),
    text_space_after = list(c(10, 20), c("\\sa10\\", "\\sa20\\")),
    text_convert = list(c(TRUE, FALSE), c("a\\sub b", "a_b"))
  )
  # Ensure that all arguments are tested
  expect_setequal(
    c(names(args), "text_indent_reference"),
    grep("^text_", names(formals(rtf_page_header)), value = TRUE)
  )

  # Match each encoded element with the expected RTF code
  expect_code <- function(name, value, text, code) {
    arg <- list(text = text)
    arg[[name]] <- value
    rtf <- header_text(do.call(encode_header, arg))
    expect_equal(length(rtf), length(code), label = name)
    expect_true(all(mapply(grepl, code, rtf, fixed = TRUE)), label = name)
  }

  cells <- "a_b | a_b"
  for (name in names(args)) {
    value <- args[[name]][[1]]
    code <- args[[name]][[2]]
    index <- c(1, 2, 2, 2)

    # One value for each line without columns
    expect_code(name, value, c("a_b", "a_b"), code)
    # One value for all cells
    expect_code(name, value[1], c(cells, cells), code[c(1, 1, 1, 1)])
    # One value for each column, repeated in each line
    expect_code(name, value, c(cells, cells), code[c(1, 2, 1, 2)])
    # One value for each cell by line
    expect_code(name, value[index], c(cells, cells), code[index])
    expect_code(name, matrix(value[index], 2, byrow = TRUE), c(cells, cells), code[index])
    # One value for each cell with a different number of columns
    expect_code(name, value[c(1, 2, 2)], c(cells, "a_b"), code[c(1, 2, 2)])
  }
})

test_that("page header registers color use of any cell", {
  use_color <- function(...) attr(rtf_page_header(head(iris, 2), ...), "page")$use_color

  expect_true(use_color(text = c("a | b", "c"), text_color = c("black", "red", "black")))
  expect_true(use_color(text = "a | b", text_background_color = c("white", "red")))
  expect_false(use_color(text = "a | b"))
})

test_that("page header rejects invalid input", {
  expect_error(encode_header(text = "a | b", col_rel_width = numeric(0)), "positive and finite")
  expect_error(encode_header(text = "a | b", col_rel_width = c(1, 0)), "positive and finite")
  expect_error(encode_header(text = "a | b", col_rel_width = c(1, Inf)), "positive and finite")
  expect_error(encode_header(text = "a | b", col_rel_width = c(1, NA)), "positive and finite")
  expect_error(encode_header(text = "a | b", col_rel_width = c("1", "1")), "argument type")

  # The width must match the number of columns
  expect_error(encode_header(text = c("a", "b"), col_rel_width = c(1, 1)), "Use \"|\" to separate", fixed = TRUE)
  expect_error(encode_header(text = "a | b", col_rel_width = c(1, 1, 1)), "number of columns in `text` (2)", fixed = TRUE)
  expect_error(encode_header(text = "a | b", col_rel_width = 1), "number of columns in `text` (2)", fixed = TRUE)
  expect_error(
    encode_header(text = c("a | b", "c | d | e"), col_rel_width = c(1, 1)),
    "number of columns in `text` (2, 3)",
    fixed = TRUE
  )

  # The name of the argument is displayed
  expect_error(
    encode_header(text = c("a | b", "c | d"), text_space_before = c(1, 2, 3)),
    "length of `text_space_before` must be 1 or 2 or 4"
  )
  expect_error(
    encode_header(text = c("a | b", "c"), text_format = c("b", "i")),
    "length of `text_format` must be 1 or 3"
  )

  expect_error(encode_header(text = "a", text_indent_reference = "margin"), "page_margin")
  expect_error(encode_header(text = 1), "argument type")
})

test_that("page number in page header columns is available in all document types", {
  x <- iris[1:100, ] |>
    rtf_page() |>
    rtf_page_header(text = "left | Page \\pagenumber_hardcoding of \\totalpage") |>
    rtf_body()

  encode <- rtf_encode(x)$body
  expect_match(encode, "{\\f0 Page 1 of 3}\\cell", fixed = TRUE)
  expect_match(encode, "{\\f0 Page 3 of 3}\\cell", fixed = TRUE)

  expect_match(rtf_encode(list(x, x))$body, "{\\f0 left}\\cell", fixed = TRUE)
})
