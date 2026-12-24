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

test_that("escaped underscore and caret are printed literally", {
  x <- c(
    "SITE\\_0011",
    "x\\^2",
    "SITE\\_0011{^a}, >= 1",
    "HAMD_{17}",
    "a\\_b_c"
  )

  expected <- c(
    "SITE_0011",
    "x^2",
    "SITE_0011{\\super a}, \\uc1\\u8805* 1",
    "HAMD\\sub {17}",
    "a_b\\sub c"
  )

  expect_equal(convert(x), expected)
  expect_equal(convert(x, load_stringi = TRUE), expected)
  expect_equal(convert(x, load_stringi = FALSE), expected)

  encoded <- data.frame(x = "SITE\\_0011") |>
    rtf_body() |>
    rtf_encode()
  body_text <- paste(encoded$body, collapse = "\n")
  expect_match(body_text, "SITE_0011", fixed = TRUE)
  expect_no_match(body_text, "\\sub", fixed = TRUE)
})

test_that("escaped backslash before underscore or caret keeps its meaning", {
  # `\\` is a literal backslash in RTF, so the `_` or `^` after it still converts
  x <- c("a\\\\_b", "a\\\\^b", "a\\\\\\_b", "a\\\\\\^b")
  expected <- c("a\\\\\\sub b", "a\\\\\\super b", "a\\\\_b", "a\\\\^b")

  expect_equal(convert(x, load_stringi = TRUE), expected)
  expect_equal(convert(x, load_stringi = FALSE), expected)
})

test_that("escaped underscore and caret work with other conversions", {
  x <- c("\\_\\_", "\\^\\^", "\\_\\^", "\\pagenumber_hardcoding", "\\pagenumber\\_hardcoding")
  expected <- c("__", "^^", "_^", "\\pgnhardcoding", "\\chpgn _hardcoding")
  expect_equal(convert(x, load_stringi = TRUE), expected)
  expect_equal(convert(x, load_stringi = FALSE), expected)

  # Non-ASCII characters
  expect_equal(convert(c("caf\u00e9\\_1", "caf\u00e9\\^1"), use_i18n = TRUE), c("caf\\uc1\\u233*_1", "caf\\uc1\\u233*^1"))

  # With text_convert = FALSE, `\_` is an RTF control word (a hyphen without line break).
  # `\^` has no meaning in RTF, so it is displayed as typed
  expect_match(rtf_text("a\\_b\\^c", text_convert = FALSE), "a\\_b\\\\^c", fixed = TRUE)
})
