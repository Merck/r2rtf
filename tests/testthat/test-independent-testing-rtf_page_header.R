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

# Paragraph or cell encoding of each text element in the page header
header_text <- function(tbl) {
  grep("^\\{?\\\\pard.*\\\\fs[0-9]+\\{", strsplit(as_rtf_page(tbl), "\n")[[1]], value = TRUE)
}

test_that("page header with a single text is displayed as a paragraph by default", {
  x <- head(iris, 2) |> rtf_page_header(text = "right")

  expect_null(attr(attr(x, "rtf_page_header"), "col_rel_width"))
  expect_equal(
    as_rtf_page(x),
    paste0(
      "{\\header\n",
      "{\\pard\\sb15\\sa15\\fi0\\li0\\ri0\\qr\\fs24{\\f0 right}\\par}\n",
      "}\n\\paperw12240\\paperh15840\n"
    )
  )
})

test_that("page header with a vector of text has cells with equal width by default", {
  encode <- function(...) as_rtf_page(rtf_page_header(head(iris, 2), ...))

  # Only text is provided
  expect_equal(
    encode(text = c("left", "right")),
    encode(text = c("left", "right"), col_rel_width = c(1, 1))
  )
  expect_equal(
    encode(text = c("left", "middle", "right"), text_justification = c("l", "c", "r")),
    encode(
      text = c("left", "middle", "right"), text_justification = c("l", "c", "r"),
      col_rel_width = c(1, 1, 1)
    )
  )

  # Total width is 9000 twips
  cellx <- function(rtf) regmatches(rtf, gregexpr("(?<=cellx)[0-9]+", rtf, perl = TRUE))[[1]]
  expect_equal(cellx(encode(text = c("left", "right"))), c("4500", "9000"))
  expect_equal(cellx(encode(text = c("left", "middle", "right"))), c("3000", "6000", "9000"))
})

test_that("page header cells are aligned by position if text_justification is not provided", {
  justification <- function(...) {
    rtf <- header_text(rtf_page_header(head(iris, 2), ...))
    sub(".*\\\\(q[lcrj]).*", "\\1", rtf)
  }

  expect_equal(justification(text = c("left", "right")), c("ql", "qr"))
  expect_equal(justification(text = c("left", "middle", "right")), c("ql", "qc", "qr"))
  expect_equal(justification(text = letters[1:4]), c("ql", "qc", "qc", "qr"))

  # Position is defined by cells, not by the content of text
  expect_equal(justification(text = c("right", "left")), c("ql", "qr"))

  # Repeated in each row, for any relative width
  expect_equal(justification(text = letters[1:4], col_rel_width = c(2, 1)), c("ql", "qr", "ql", "qr"))

  # The default value is used if there is one column
  expect_equal(justification(text = "a"), "qr")
  expect_equal(justification(text = c("a", "b"), col_rel_width = 1), c("qr", "qr"))

  # The provided value is always used, even if it is the same as the default value
  expect_equal(justification(text = c("a", "b"), text_justification = "r"), c("qr", "qr"))
  expect_equal(justification(text = c("a", "b"), text_justification = c("c", "l")), c("qc", "ql"))
})

test_that("page header cells are displayed in the order of text", {
  x <- head(iris, 2) |>
    rtf_page_header(text = c("right", "left"), text_justification = c("r", "l"))

  rtf <- header_text(x)
  expect_length(rtf, 2)
  expect_match(rtf[1], "\\qr\\fs24{\\f0 right}\\cell", fixed = TRUE)
  expect_match(rtf[2], "\\ql\\fs24{\\f0 left}\\cell", fixed = TRUE)
})

test_that("page header text is displayed on separate lines with col_rel_width = 1", {
  x <- head(iris, 2) |>
    rtf_page_header(text = c("a", "b"), text_justification = c("l", "r"), col_rel_width = 1)

  rtf <- as_rtf_page(x)
  expect_equal(lengths(regmatches(rtf, gregexpr("\\row\\", rtf, fixed = TRUE))), 2)
  expect_equal(lengths(regmatches(rtf, gregexpr("\\cellx9000", rtf, fixed = TRUE))), 2)
  expect_match(rtf, "\\ql\\fs24{\\f0 a}\\cell", fixed = TRUE)
  expect_match(rtf, "\\qr\\fs24{\\f0 b}\\cell", fixed = TRUE)
})

test_that("page header text is displayed side by side in cells with col_rel_width", {
  x <- head(iris, 2) |>
    rtf_page_header(
      text = c("left", "Page \\pagenumber"),
      text_justification = c("l", "r"),
      col_rel_width = c(2, 1)
    )

  # Total width is col_width: 6.25 inches or 9000 twips
  expect_equal(
    as_rtf_page(x),
    paste0(
      "{\\header\n",
      "\\trowd\\trgaph108\\trleft0\\trqc\n",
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

test_that("page header cells follow col_width when rtf_page() is called afterwards", {
  x <- head(iris, 2) |>
    rtf_page_header(text = c("left", "right"), col_rel_width = c(1, 1)) |>
    rtf_page(orientation = "landscape", col_width = 9)

  expect_match(as_rtf_page(x), "\\cellx6480\n", fixed = TRUE)
  expect_match(as_rtf_page(x), "\\cellx12960\n", fixed = TRUE)
})

test_that("page header text fills cells by row", {
  x <- head(iris, 2) |>
    rtf_page_header(text = c("a", "b", "c", ""), col_rel_width = c(1, 1))

  expect_equal(
    matrix(attr(x, "rtf_page_header"), ncol = 2),
    matrix(c("a", "b", "c", ""), ncol = 2, byrow = TRUE)
  )
  expect_equal(lengths(regmatches(as_rtf_page(x), gregexpr("\\row\\", as_rtf_page(x), fixed = TRUE))), 2)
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
    names(args),
    grep("^text_", names(formals(rtf_page_header)), value = TRUE)
  )

  encode <- function(name, value, n_text, ...) {
    arg <- list(tbl = head(iris, 2), text = rep("a_b", n_text), ...)
    arg[[name]] <- value
    header_text(do.call(rtf_page_header, arg))
  }

  # Match each encoded element with the expected RTF code
  expect_code <- function(rtf, code, label) {
    expect_equal(length(rtf), length(code), label = label)
    expect_true(all(mapply(grepl, code, rtf, fixed = TRUE)), label = label)
  }

  for (name in names(args)) {
    value <- args[[name]][[1]]
    code <- args[[name]][[2]]

    # One value for each cell with the default width
    expect_code(encode(name, value, 2), code, name)
    # One value for all cells
    expect_code(encode(name, value[1], 4, col_rel_width = c(1, 1)), code[c(1, 1, 1, 1)], name)
    # One value for each column, repeated in each row
    expect_code(encode(name, value, 4, col_rel_width = c(1, 1)), code[c(1, 2, 1, 2)], name)
    # One value for each cell, by row
    index <- c(1, 2, 2, 2)
    expect_code(encode(name, value[index], 4, col_rel_width = c(1, 1)), code[index], name)
    # Matrix with the same dimension as the cells
    expect_code(
      encode(name, matrix(value[index], 2, byrow = TRUE), 4, col_rel_width = c(1, 1)),
      code[index], name
    )
  }
})

test_that("page header registers color use of any cell", {
  x <- head(iris, 2) |>
    rtf_page_header(text = c("a", "b"), text_color = c("black", "red"), col_rel_width = c(1, 1))
  expect_true(attr(x, "page")$use_color)
})

test_that("page header cells reject invalid input", {
  expect_error(
    rtf_page_header(iris, text = c("a", "b", "c"), col_rel_width = c(1, 1)),
    "length of `text` \\(3\\) must be a multiple of the length of `col_rel_width` \\(2\\)"
  )
  expect_error(rtf_page_header(iris, text = character(0), col_rel_width = c(1, 1)), "must be a multiple")
  expect_error(rtf_page_header(iris, text = c("a", "b"), col_rel_width = c(1, 0)))
  expect_error(rtf_page_header(iris, text = c("a", "b"), col_rel_width = c("1", "1")), "argument type")
  expect_error(rtf_page_header(iris, text = matrix(c("a", "b"), 1), col_rel_width = c(1, 1)), "character vector")
  expect_error(
    rtf_page_header(iris,
      text = c("a", "b", "c", "d"), text_space_before = c(1, 2, 3), col_rel_width = c(1, 1)
    ),
    "length of `text_space_before` must be 1 or 2 or 4"
  )
})

test_that("page number in page header cells is available in all document types", {
  add_header <- function(x) {
    rtf_page_header(x,
      text = c("left", "Page \\pagenumber_hardcoding of \\totalpage"), col_rel_width = c(1, 1)
    )
  }

  x <- iris[1:100, ] |>
    rtf_page() |>
    add_header() |>
    rtf_body()

  encode <- rtf_encode(x)$body
  expect_match(encode, "{\\f0 Page 1 of 3}\\cell", fixed = TRUE)
  expect_match(encode, "{\\f0 Page 3 of 3}\\cell", fixed = TRUE)

  expect_match(rtf_encode(list(x, x))$body, "{\\f0 left}\\cell", fixed = TRUE)
})
