test_that("multiplication works", {
  x <- c(
    "Greek: \\alpha\\beta\\gamma",
    "Symbole: \\dagger\\ddagger",
    "superscript: LS Mean^\\dagger",
    "superscript: LS Mean ^{\\dagger\\dagger}",
    "subscript:, HAMD_{17}",
    "superscript and subscript:, x_2^5"
  )

  x_utf8 <- c(
    "Greek: \\uc1\\u945*\\uc1\\u946*\\uc1\\u947*",
    "Symbole: \\uc1\\u8224*\\uc1\\u8225*",
    "superscript: LS Mean\\super \\uc1\\u8224*",
    "superscript: LS Mean \\super {\\uc1\\u8224*\\uc1\\u8224*}",
    "subscript:, HAMD\\sub {17}",
    "superscript and subscript:, x\\sub 2\\super 5"
  )

  expect_equal(convert(x), x_utf8)
  expect_equal(convert(x, load_stringi = TRUE), x_utf8)
  expect_equal(convert(x, load_stringi = FALSE), x_utf8)
})

test_that("escaped underscore and caret are displayed literally", {
  x <- c(
    "SITE\\_0011",
    "x\\^2",
    "SITE\\_0011{^a}, >= 1",
    "x_{a\\_b}",
    "\\pagenumber\\_hardcoding",
    # `\\` is a literal backslash in RTF, so it does not escape `_` or `^`
    "a\\\\_b",
    "a\\\\\\^b",
    # `\\uc1` of the underscore does not change `\\uc0` for the next character
    "\\uc0\\u945\\_\\u946Z"
  )
  expected <- c(
    "SITE{\\uc1\\u95?}0011",
    "x{\\uc1\\u94?}2",
    "SITE{\\uc1\\u95?}0011{\\super a}, \\uc1\\u8805*  1",
    "x\\sub {a{\\uc1\\u95?}b}",
    "\\chpgn {\\uc1\\u95?}hardcoding",
    "a\\\\\\sub b",
    "a\\\\{\\uc1\\u94?}b",
    "\\uc0\\u945{\\uc1\\u95?}\\u946Z"
  )

  expect_equal(convert(x, load_stringi = TRUE), expected)
  expect_equal(convert(x, load_stringi = FALSE), expected)
})

test_that("the backslash of an escaped underscore or caret has no string width", {
  width <- function(x, ...) attr(rtf_body(data.frame(x = x), ...), "strwidth")

  expect_equal(width(c("a\\_b\\_c", "a\\^b")), width(c("a_b_c", "a^b")))
  expect_equal(width("a\\_b"), width("a_b"))
  expect_gt(width("a\\_b", text_convert = FALSE), width("a_b", text_convert = FALSE))
})
