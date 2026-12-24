is_balanced <- function(x) {
  token <- regmatches(x, gregexpr("\\\\[\\\\{}]|[{}]", x))[[1]]
  depth <- cumsum(c("{" = 1, "}" = -1)[token[token %in% c("{", "}")]])
  length(depth) == 0 || (all(depth >= 0) && depth[length(depth)] == 0)
}

is_ascii <- function(x) !grepl("[^\\x01-\\x7F]", x, perl = TRUE, useBytes = TRUE)

test_that("characters that are not ASCII are escaped", {
  text <- c("25\u00b0C", "caf\u00e9", "\u00b1", "\u2265", "\uff1e", "\U0001f600", "\U0001d6fc")
  expected <- c(
    "25\\uc1\\u176?C", "caf\\uc1\\u233?", "\\uc1\\u177?", "\\uc1\\u8805?", "\\uc1\\u-226?",
    "\\uc1\\u-10179?\\uc1\\u-8704?", "\\uc1\\u-10187?\\uc1\\u-8452?"
  )
  expect_equal(encode_text(text), expected)
  expect_equal(encode_text(text, FALSE), expected)
})

test_that("utf8Tortf() writes signed 16-bit values", {
  expect_equal(utf8Tortf("\u7fff"), "\\uc1\\u32767?")
  expect_equal(utf8Tortf("\u8000"), "\\uc1\\u-32768?")
  expect_equal(utf8Tortf("\uffff"), "\\uc1\\u-1?")
  expect_equal(utf8Tortf("\U00010000"), "\\uc1\\u-10240?\\uc1\\u-9216?")
  expect_equal(utf8Tortf("\U0001f600"), "\\uc1\\u-10179?\\uc1\\u-8704?")
  expect_equal(utf8Tortf("abc"), "abc")
})

test_that("backslashes and braces that are not markup are escaped", {
  text <- c(
    "BMI }25" = "BMI \\}25",
    "set {1,2" = "set \\{1,2",
    "set {1, 2}" = "set \\{1, 2\\}",
    "path C:\\data\\adam" = "path C:\\\\data\\\\adam",
    "C:\\users\\file1" = "C:\\\\users\\\\file1",
    "\\1 \\" = "\\\\1 \\\\",
    "\\Line \\lines \\fs" = "\\\\Line \\\\lines \\\\fs",
    "} {" = "\\} \\{",
    "{a {b}" = "\\{a \\{b\\}",
    "{\\b a} {b" = "{\\b a} \\{b"
  )
  expect_equal(encode_text(names(text)), unname(text))
  expect_equal(encode_text(names(text), FALSE), unname(text))
})

test_that("characters that are not ASCII do not change the meaning of braces", {
  text <- c("{25\u00b0C}", "{1, \u00e9}", "25\u00b0{a}", "\u4e2d{1, 2}", "\u00e9{\\b a}")
  expected <- c(
    "\\{25\\uc1\\u176?C\\}", "\\{1, \\uc1\\u233?\\}", "25\\uc1\\u176?\\{a\\}",
    "\\uc1\\u20013?\\{1, 2\\}", "\\uc1\\u233?{\\b a}"
  )
  expect_equal(encode_text(text), expected)
  expect_equal(encode_text(text, FALSE), expected)
})

test_that("\\\\* is only kept at the start of a group", {
  text <- c(
    "{\\*\\unknown a}" = "\\{\\\\*\\\\unknown a\\}",
    "{\\*\\b" = "\\{\\\\*\\b",
    "\\{\\*\\b a\\}" = "\\{\\\\*\\b a\\}",
    "a\\*\\b b" = "a\\\\*\\b b",
    "{\\*\\b a}" = "{\\*\\b a}"
  )
  expect_equal(encode_text(names(text)), unname(text))
})

test_that("factors are converted to text", {
  expect_equal(encode_text(factor(c("a_1", "b"))), c("a\\sub 1", "b"))
})

test_that("RTF markup is kept", {
  text <- c(
    "a\\line b",
    "Page \\chpgn of {\\field{\\*\\fldinst NUMPAGES }}",
    "\\{1, 2\\} a\\\\b",
    "\\'e9\\~\\u945* \\uc1\\u-226*",
    "{\\b a}{\\fs18\\cf1 b} {a \\b b}",
    "\\b{a}\\b0 b",
    "\\super {2}",
    "{\\caps abc}", "{\\intbl abc}", "{\\lang1033 abc}",
    "\\tqdec\\tx720\\tab 1.5"
  )
  expect_equal(encode_text(text), text)
  expect_equal(encode_text(text, FALSE), text)
})

test_that("shortcuts are converted", {
  text <- c(
    "x^2" = "x\\super 2",
    "x{^2}" = "x{\\super 2}",
    "x_{max}" = "x\\sub {max}",
    "a\\_b\\^c" = "a_b^c",
    "{\\_a}" = "\\{_a\\}",
    "a\nb" = "a\\line b",
    "{\\alpha}" = "{\\uc1\\u945*}",
    "{1, \\alpha}" = "\\{1, \\uc1\\u945*\\}",
    "N>=65 p<=0.05" = "N\\uc1\\u8805*65 p\\uc1\\u8804*0.05",
    "\\pagenumber of \\pagefield" = "\\chpgn  of {\\field{\\*\\fldinst NUMPAGES }} ",
    "\\pagenumber_hardcoding/\\totalpage" = "\\pgnhardcoding/\\totalpage",
    "\\\\alpha" = "\\\\alpha",
    "\\dagger{a}" = "\\uc1\\u8224*{a}"
  )
  expect_equal(encode_text(names(text)), unname(text))
  expect_equal(encode_text("\\alpha {^a} x_1 >= 2", FALSE), "\\\\alpha \\{^a\\} x_1 >= 2")
})

test_that("the table of LaTeX commands is valid", {
  expect_type(unicode_latex$latex, "character")
  expect_match(unicode_latex$latex, "^\\\\([A-Za-z]+|[|:])(\\{[^{}]+\\}|\\[[^][]+\\])?$")
  expect_match(unicode_latex$unicode, "^[0-9A-F]{5}$")
  expect_equal(strtoi(unicode_latex$unicode, base = 16), unicode_latex$int)

  # The rows are in the order of the characters, and each character is used once
  expect_true(all(diff(unicode_latex$int) > 0))
  expect_equal(anyDuplicated(unicode_latex$latex), 0)
})

test_that("every LaTeX command is converted to its own character", {
  expected <- vapply(unicode_latex$int, unicode_to_rtf, character(1))
  expect_equal(encode_text(unicode_latex$latex), expected)
})

test_that("LaTeX commands can be followed by other text", {
  expect_equal(encode_text("5 \\mug/mL"), "5 \\uc1\\u956*g/mL")
  expect_equal(encode_text("\\daggerText"), "\\uc1\\u8224*Text")
  expect_equal(encode_text("\\langle x \\rangle"), "\\uc1\\u10216* x \\uc1\\u10217*")
  expect_equal(encode_text("2 \\times 3 \\div 4"), "2 \\uc1\\u215* 3 \\uc1\\u247* 4")
})

test_that("dimension, missing values, and different text_convert are kept", {
  x <- matrix(c("a_1", NA, "a_1", "b"), nrow = 2)
  expect_equal(
    encode_text(x, matrix(c(TRUE, TRUE, FALSE, FALSE), nrow = 2)),
    matrix(c("a\\sub 1", NA, "a_1", "b"), nrow = 2)
  )
})

test_that("encoded text is ASCII, balanced, and not changed if it is encoded again", {
  parts <- c(
    strsplit("{}\\^_ a1*\n", "")[[1]],
    "\\{", "\\}", "\\b ", "\\alpha", "\\u8", "{^", ">=", "\u00e9"
  )
  set.seed(1)
  text <- replicate(1000, paste(sample(parts, sample(12, 1), replace = TRUE), collapse = ""))
  for (convert in c(TRUE, FALSE)) {
    x <- encode_text(text, convert)
    expect_true(all(is_ascii(x)))
    expect_true(all(vapply(x, is_balanced, NA)))
    expect_equal(encode_text(x, FALSE), x)
  }
})

test_that("special characters are encoded in every component", {
  text <- "\u00b5g \u4e2d }25 C:\\data"
  df <- data.frame(a = paste("by", text), b = text)

  for (i18n in c(TRUE, FALSE)) {
    for (convert in c(TRUE, FALSE)) {
      for (by in c("page_by", "subline_by")) {
        args <- c(list(text_convert = convert), stats::setNames(list("a"), by))
        x <- df |>
          rtf_page_header(text, text_convert = convert) |>
          rtf_page_footer(text, text_convert = convert) |>
          rtf_title(text, text_convert = convert) |>
          rtf_subline(text, text_convert = convert) |>
          rtf_colheader(text, text_convert = convert) |>
          rtf_footnote(text, text_convert = convert) |>
          rtf_source(text, text_convert = convert) |>
          rtf_page(use_i18n = i18n)
        x <- do.call(rtf_body, c(list(x), args)) |> rtf_encode()
        x <- paste(unlist(x), collapse = "\n")

        expect_true(is_ascii(x))
        expect_true(is_balanced(x))
        # 7 components, the cell, and the label
        expect_equal(lengths(gregexpr(encode_text(text), x, fixed = TRUE)), 9)
      }
    }
  }
})

test_that("font families are valid RTF", {
  family <- c("\\fnil", "\\froman", "\\fswiss", "\\fmodern", "\\fscript", "\\fdecor", "\\ftech", "\\fbidi")
  expect_true(all(font_type()$style %in% family))
})

test_that("the width of characters that the device does not have is measured", {
  x <- rtf_strwidth(rtf_title(data.frame(a = 1), "\u4e2d\u6587") |> attr("rtf_title"))
  expect_gt(x, 0)
  expect_silent(rtf_body(data.frame(a = "\u4e2d\u6587")))
})

test_that("bytes with an unknown encoding are displayed", {
  # The bytes of data from a file, in UTF-8 and in Windows-1252
  text <- c("caf\xc3\xa9", "caf\xe9", "\x85", "abc", NA)
  expect_equal(Encoding(text[1:3]), rep("unknown", 3))
  expect_equal(as_utf8(text), c("caf\u00e9", "caf\u00e9", "\u2026", "abc", NA))
  expect_equal(encode_text(text[1:2]), rep(encode_text("caf\u00e9"), 2))

  latin1 <- "caf\xe9"
  Encoding(latin1) <- "latin1"
  expect_equal(as_utf8(latin1), "caf\u00e9")
})
