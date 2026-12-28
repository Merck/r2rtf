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

test_that("page footer text is displayed side by side in cells with col_rel_width", {
  x <- head(iris, 2) |>
    rtf_page_footer(
      text = c("left", "center", "right"),
      text_justification = c("l", "c", "r"),
      text_space_before = c(10, 20, 30),
      col_rel_width = c(1, 1, 1)
    )

  rtf <- as_rtf_page(x)
  expect_match(rtf, "^\\{\\\\footer\n\\\\trowd")
  expect_match(rtf, "\\\\cellx3000\n.*\\\\cellx6000\n.*\\\\cellx9000\n")
  expect_match(rtf, "\\sb10\\sa15\\fi0\\li0\\ri0\\ql\\fs24{\\f0 left}\\cell", fixed = TRUE)
  expect_match(rtf, "\\sb20\\sa15\\fi0\\li0\\ri0\\qc\\fs24{\\f0 center}\\cell", fixed = TRUE)
  expect_match(rtf, "\\sb30\\sa15\\fi0\\li0\\ri0\\qr\\fs24{\\f0 right}\\cell", fixed = TRUE)
  expect_match(rtf, "\\intbl\\row\\pard\n{\\pard\\fs2\\par}\n}", fixed = TRUE)
})

test_that("page footer has the same text and cell arguments as page header", {
  expect_equal(names(formals(rtf_page_footer)), names(formals(rtf_page_header)))
})

test_that("page footer with a vector of text has cells with equal width by default", {
  encode <- function(...) as_rtf_page(rtf_page_footer(head(iris, 2), ...))
  text <- c("left", "middle", "right")

  expect_equal(encode(text = text), encode(text = text, col_rel_width = c(1, 1, 1)))
  expect_equal(encode(text = text), encode(text = text, text_justification = c("l", "c", "r")))
  expect_match(encode(text = text, text_justification = "c"), "\\qc\\fs24{\\f0 left}\\cell", fixed = TRUE)
  expect_match(encode(text = "center"), "\\qc\\fs24{\\f0 center}\\par}", fixed = TRUE)
})
