test_that("case when page footer equals to NULL", {
  x <- iris |>
    rtf_page() |>
    rtf_body() |>
    rtf_page_footer(text = "")
  expect_equal(attr(x, "rtf_page_footer")[1], "")
})

test_that("page footer justification right and identation first 1, left 2", {
  x <- iris |>
    rtf_page() |>
    rtf_body() |>
    rtf_page_footer(text = "testing", text_indent_first = 1, text_indent_left = 2, text_justification = "r")
  expect_equal(attr(attr(x, "rtf_page_footer"), "text_indent_first"), 1)
  expect_equal(attr(attr(x, "rtf_page_footer"), "text_indent_left"), 2)
  expect_equal(attr(attr(x, "rtf_page_footer"), "text_justification"), "r")
})

test_that("page footer justification left and identation left 2, right 3", {
  x <- iris |>
    rtf_page() |>
    rtf_body() |>
    rtf_page_footer(text = "testing", text_indent_left = 2, text_indent_right = 3, text_justification = "l")
  expect_equal(attr(attr(x, "rtf_page_footer"), "text_indent_left"), 2)
  expect_equal(attr(attr(x, "rtf_page_footer"), "text_indent_right"), 3)
  expect_equal(attr(attr(x, "rtf_page_footer"), "text_justification"), "l")
})


test_that("page footer font=2, formats=bold", {
  x <- iris |>
    rtf_page() |>
    rtf_body() |>
    rtf_page_footer(text = "testing", text_font = 2, text_format = "b")
  expect_equal(attr(attr(x, "rtf_page_footer"), "text_font"), 2)
  expect_equal(attr(attr(x, "rtf_page_footer"), "text_format"), "b")
})

test_that("footnote text color red", {
  x <- iris |>
    rtf_page() |>
    rtf_body() |>
    rtf_page_footer(text = "testing", text_color = "red")
  expect_equal(attr(attr(x, "rtf_page_footer"), "text_color"), "red")
})

test_that("page footer without | is displayed with one paragraph for each element", {
  # Output of r2rtf 1.3.1
  expect_equal(
    as_rtf_page(rtf_page_footer(head(iris, 2), text = c("a", "b"))),
    paste0(
      "{\\footer\n",
      "{\\pard\\sb15\\sa15\\fi0\\li0\\ri0\\qc\\fs24{\\f0 a}\\par}\n",
      "{\\pard\\sb15\\sa15\\fi0\\li0\\ri0\\qc\\fs24{\\f0 b}\\par}\n",
      "}\n\\paperw12240\\paperh15840\n"
    )
  )
})

test_that("page footer with | is displayed in columns of a borderless table", {
  x <- head(iris, 2) |>
    rtf_page_footer(
      text = c("left | center | right", "one"),
      text_space_before = c(10, 20, 30, 40)
    )

  rtf <- as_rtf_page(x)
  expect_match(rtf, "^\\{\\\\footer\n\\\\trowd")
  expect_match(rtf, "\\\\cellx3000\n.*\\\\cellx6000\n.*\\\\cellx9000\n.*\\\\cellx9000\n")
  expect_match(rtf, "\\sb10\\sa15\\fi0\\li0\\ri0\\ql\\fs24{\\f0 left}\\cell", fixed = TRUE)
  expect_match(rtf, "\\sb20\\sa15\\fi0\\li0\\ri0\\qc\\fs24{\\f0 center}\\cell", fixed = TRUE)
  expect_match(rtf, "\\sb30\\sa15\\fi0\\li0\\ri0\\qr\\fs24{\\f0 right}\\cell", fixed = TRUE)
  # A line with one column has the default justification of page footer
  expect_match(rtf, "\\sb40\\sa15\\fi0\\li0\\ri0\\qc\\fs24{\\f0 one}\\cell", fixed = TRUE)
  expect_match(rtf, "\\intbl\\row\\pard\n{\\pard\\fs2\\par}\n}", fixed = TRUE)
})

test_that("page footer has the same arguments as page header", {
  expect_equal(names(formals(rtf_page_footer)), names(formals(rtf_page_header)))
  expect_equal(formals(rtf_page_footer)[-(1:2)], formals(rtf_page_header)[-(1:2)])
})

test_that("page footer text can be displayed between table borders", {
  encode <- function(text) {
    x <- head(iris, 2) |>
      rtf_page(orientation = "landscape") |>
      rtf_page_footer(text = text, text_justification = "l", text_indent_reference = "table")
    as_rtf_page(x)
  }

  # 8.5 inches of table width, and 0.25 inch between the table and the page margin
  expect_match(encode("a | b"), "\\cellx12240\n", fixed = TRUE)
  expect_match(encode("a"), "\\li360\\ri0\\ql", fixed = TRUE)
})
