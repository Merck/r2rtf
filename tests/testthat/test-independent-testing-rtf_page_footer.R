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

test_that("page footer is separated by | into columns", {
  rtf <- as_rtf_page(rtf_page_footer(head(iris, 2), text = c("a | b | c", "d")))

  expect_match(rtf, "^\\{\\\\footer\n\\\\trowd")
  expect_match(rtf, "\\ql\\fs24{\\f0 a}\\cell", fixed = TRUE)
  expect_match(rtf, "\\qc\\fs24{\\f0 b}\\cell", fixed = TRUE)
  expect_match(rtf, "\\qr\\fs24{\\f0 c}\\cell", fixed = TRUE)
  expect_match(rtf, "\\qc\\fs24{\\f0 d}\\cell", fixed = TRUE)

  # Output of r2rtf 1.3.1 without |
  rtf <- as_rtf_page(rtf_page_footer(head(iris, 2), text = "a"))
  expect_match(rtf, "{\\pard\\sb15\\sa15\\fi0\\li0\\ri0\\qc\\fs24{\\f0 a}\\par}\n}", fixed = TRUE)
})

test_that("page footer has the same arguments as page header", {
  expect_equal(formals(rtf_page_footer)[-(1:2)], formals(rtf_page_header)[-(1:2)])
})
