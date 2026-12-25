is_balanced <- function(x) {
  token <- regmatches(x, gregexpr("\\\\[\\\\{}]|[{}]", x))[[1]]
  depth <- cumsum(c("{" = 1, "}" = -1)[token[token %in% c("{", "}")]])
  length(depth) == 0 || (all(depth >= 0) && depth[length(depth)] == 0)
}

is_ascii <- function(x) !grepl("[^\\x01-\\x7F]", x, perl = TRUE, useBytes = TRUE)

test_that("characters that are not ASCII are escaped", {
  text <- c("25\u00b0C", "caf\u00e9", "\u00b1", "\u2265", "\uff1e", "\U0001f600", "\U0001d6fc")
  expected <- c(
    "25\\uc1\\u176*C", "caf\\uc1\\u233*", "\\uc1\\u177*", "\\uc1\\u8805*", "\\uc1\\u-226*",
    "\\uc1\\u-10179*\\uc1\\u-8704*", "\\uc1\\u-10187*\\uc1\\u-8452*"
  )
  expect_equal(encode_text(text), expected)
  expect_equal(encode_text(text, FALSE), expected)
})

test_that("utf8Tortf() writes signed 16-bit values", {
  expect_equal(utf8Tortf("\u7fff"), "\\uc1\\u32767*")
  expect_equal(utf8Tortf("\u8000"), "\\uc1\\u-32768*")
  expect_equal(utf8Tortf("\uffff"), "\\uc1\\u-1*")
  expect_equal(utf8Tortf("\U00010000"), "\\uc1\\u-10240*\\uc1\\u-9216*")
  expect_equal(utf8Tortf("\U0001f600"), "\\uc1\\u-10179*\\uc1\\u-8704*")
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
    "\\{25\\uc1\\u176*C\\}", "\\{1, \\uc1\\u233*\\}", "25\\uc1\\u176*\\{a\\}",
    "\\uc1\\u20013*\\{1, 2\\}", "\\uc1\\u233*{\\b a}"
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
    "20.0{<=}23.0 {>=}" = "20.0{\\uc1\\u8804*}23.0 {\\uc1\\u8805*}",
    "{<=5} {a>=} \\{<=\\}" = "\\{\\uc1\\u8804*5\\} \\{a\\uc1\\u8805*\\} \\{\\uc1\\u8804*\\}",
    "\\pagenumber of \\pagefield" = "\\chpgn  of {\\field{\\*\\fldinst NUMPAGES }} ",
    "\\pagenumber_hardcoding/\\totalpage" = "\\pgnhardcoding/\\totalpage",
    "\\\\alpha" = "\\\\alpha",
    "\\dagger{a}" = "\\uc1\\u8224*{a}"
  )
  expect_equal(encode_text(names(text)), unname(text))
  expect_equal(encode_text("\\alpha {^a} x_1 >= 2", FALSE), "\\\\alpha \\{^a\\} x_1 >= 2")
})

test_that("a number after a control word without a parameter is text", {
  text <- c(
    "LS mean\\line-0.53" = "LS mean\\line -0.53",
    "Drug A\\line10 mg" = "Drug A\\line 10 mg",
    "18\\endash64 years" = "18\\endash 64 years",
    "10\\super9/L" = "10\\super 9/L",
    "a\\sub0.5\\sub05\\super-0" = "a\\sub 0.5\\sub 05\\super -0",
    "Week\\tab12" = "Week\\tab 12",
    # Programs read a hyphen as the start of a number
    "LS mean\\line-.53" = "LS mean\\line -.53",
    "\\tab-NA \\b--1 {\\b-0.5}" = "\\tab -NA \\b --1 {\\b -0.5}",
    # These are not changed
    "10\\super 9\\super0 .5 H{\\sub0}" = "10\\super 9\\super0 .5 H{\\sub0}",
    "m\\super 2\\super0. A" = "m\\super 2\\super0. A",
    "\\totalpage- \\u8805-1 \\fs18-1" = "\\totalpage- \\u8805-1 \\fs18-1",
    "\\line 10 \\line -1" = "\\line 10 \\line -1",
    "\\\\line10" = "\\\\line10",
    "\\b1 a\\b0 b\\ul0  c" = "\\b1 a\\b0 b\\ul0  c",
    "\\fs18\\u945*\\hyphpar0 a" = "\\fs18\\u945*\\hyphpar0 a"
  )
  expect_equal(encode_text(names(text)), unname(text))
  expect_equal(encode_text(names(text), FALSE), unname(text))

  # The number of a page can be before or after the text
  pages <- insert_page_numbers(rep(encode_text("\\line1\\totalpage\\line\\totalpage1"), 3))
  expect_equal(pages[1], "\\line 13\\line 31")
})

test_that("only words that can be switched off have a number", {
  word <- setdiff(rtf_control_words, c("pgnhardcoding", "totalpage"))
  has_space <- endsWith(encode_text(paste0("\\", word, "0")), " 0")
  # The control words of RTF 1.9.1 with the value 0 for off, and two that only some programs switch off
  expect_setequal(word[!has_space], c(
    "super", "sub",
    "b", "i", "ul", "uld", "uldb", "ulw", "ulth", "uldash", "uldashd", "uldashdd", "ulwave",
    "strike", "striked", "caps", "scaps", "outl", "shad", "embo", "impr", "hyphpar"
  ))
})

test_that("a line break is a space without conversion", {
  text <- c(
    "Placebo\n(N=86)" = "Placebo (N=86)",
    "a\r\nb\n\nc" = "a b c",
    "a\n{\\b b}\nc" = "a {\\b b} c",
    "C:\\pictures\\\nb" = "C:\\\\pictures\\\\ b",
    # The space ends the control word, like the line end
    "\\b\na\\b0\nb" = "\\b a\\b0 b",
    "\\b\n{a}" = "\\b \\{a\\}",
    # There is no word at the start and end of a group
    "10{\n\\super 9\n}" = "10{\n\\super 9\n}",
    "{\\b a}\n\\{\nb\n\\}" = "{\\b a} \\{ b \\}"
  )
  expect_equal(encode_text(names(text), FALSE), unname(text))

  expect_equal(encode_text("\u00e9\n\u00e9", FALSE), "\\uc1\\u233* \\uc1\\u233*")

  # Line ends that do not join two words, and those in the code of a picture
  text <- c("\na \nb\n c\t\nd\n", "{\\pict\\pngblip\\picw9 89\n50\r\n4e}")
  expect_equal(encode_text(text, FALSE), text)
})

test_that("a carriage return between two words is a line break", {
  text <- c(
    "Headache\rNausea", "a\r\rb", "\u00e9\r\u00e9", "1\r-1", "{1}\r{2}", "\\{\ra\r\\}",
    # Commands, paths, page numbers, and characters are text
    "\\alpha\r\\beta", "C:\\data\r\\\\line\rb", "\\totalpage\r\\pagenumber\rb", "\\line10\rmg",
    "\\uc1\\u8805*\r\\uc1\\u8805*", "a\r\\bullet b", "a\r\\ldblquote b",
    # Groups with a format
    "{^a}\rb\r{_c}", rtf_rich_text("{.strong a}\r{.emph b}\rc"), "{\\field{\\*\\fldinst PAGE}}\rb",
    "{\\b a }\rb",
    # Formats without a group
    "a\r\\i b\\i0", "10\r\\super 9\\nosupersub /L", "a\r\\b0\\fs18 b",
    # Braces that are displayed
    "{ a }\rb", "a\r{ b }", "\\{ a \\}\r\\{ b \\}"
  )
  # Several carriage returns are one line end, for example "\r\r\n"
  expected <- encode_text(gsub("\r+", "\n", text))
  expect_equal(encode_text(text), expected)
  expect_equal(encode_text(text[1:2]), c("Headache\\line Nausea", "a\\line b"))

  expected <- encode_text(gsub("\r+", "\n", text), FALSE)
  expect_equal(encode_text(text, FALSE), expected)
  expect_equal(encode_text(text[1:2], FALSE), c("Headache Nausea", "a b"))
})

test_that("carriage returns that do not join two words are not changed", {
  text <- c(
    "", "\r", "a\r", "\ra", "a\r b", "a \rb", "a\t\r\rb",
    # Directly after a control word, which they end, and before one
    "x\\line\ry", "x\r\\line y", "\\b\ra", "\\fs18\ra\\u945\rb",
    # Before a format without text
    "\\b a\r\\b0", "{\\b a\r\\b0}", "a\r\\b  b",
    # At the start and end of a group
    "10{\r\\super 9\r}", "a\r{\\b  b}",
    # RTF code of paragraphs, fields, and pictures
    "\\pard\\ql\r{\\b a}\\par\r{\\pard\\qc b\\par}\r{\\pard c\r\\par\r}\r",
    "{\\field\r{\\*\\fldinst\r{\\b PAGE\r1}\r}\r{\\fldrslt\r1}\r}\r",
    "{\\field{\\fldinst HYPERLINK\r\"a\"}\r{\\fldrslt b}}",
    "a\r{\\pict\\pngblip\\picw9\r89\r50}\rb", "{\\*\\shppict\r{\\pict\\pngblip 89\r50}}\r"
  )
  expect_equal(encode_text(text), text)
  expect_equal(encode_text(text, FALSE), text)

  # A carriage return next to a line feed is part of the same line end
  text <- c("a\r\nb", "a\r\r\nb", "a\n\rb")
  expect_equal(encode_text(text), gsub("\n", "\\\\line ", text))
  expect_equal(encode_text(text, FALSE), rep("a b", 3))
})

test_that("a carriage return is a line break in all components", {
  encode <- function(line_end, convert) {
    text <- paste0("first", line_end, "second")
    tbl <- data.frame(g = text, s = text, a = rep(text, 30))
    names(tbl)[3] <- text
    tbl <- tbl |>
      rtf_page(nrow = 24) |>
      rtf_page_header(text, text_convert = convert) |>
      rtf_page_footer(text, text_convert = convert) |>
      rtf_title(text, text, text_convert = convert) |>
      rtf_subline(text, text_convert = convert) |>
      rtf_colheader(text, text_convert = convert) |>
      rtf_body(page_by = "g", subline_by = "s", text_convert = convert) |>
      rtf_footnote(c(text, text), text_convert = convert) |>
      rtf_source(text, text_convert = convert)
    # The header with the names of the columns
    header <- data.frame(a = 1) |>
      stats::setNames(text) |>
      rtf_colheader(text_convert = convert) |>
      rtf_body()
    list(rtf_encode(tbl, page_footnote = "all", page_source = "all"), rtf_encode(header))
  }

  for (convert in c(TRUE, FALSE)) {
    output <- encode("\r", convert)
    expect_equal(output, encode("\n", convert))
    expect_no_match(unlist(output), "\r")
  }

  # The value of each cell
  tbl <- data.frame(a = "a\rb", b = "a\rb")
  attr(tbl, "text_convert") <- matrix(c(TRUE, FALSE), nrow = 1)
  expect_equal(as.vector(displayed_text(tbl)), c("a\nb", "a b"))
  expect_equal(displayed_text(data.frame(a = factor(c("a\rb", "b\r"))))$a, factor(c("a\nb", "b\r")))
})

test_that("a LaTeX accent is on its argument", {
  text <- c(
    "Mean \\bar{x}" = "Mean {x\\uc1\\u772*}",
    "\\hat{p}_1" = "{p\\uc1\\u770*}\\sub 1",
    "\\hat{\\beta}{1}" = "{\\uc1\\u946*\\uc1\\u770*}\\{1\\}",
    "\\not{=}" = "{=\\uc1\\u824*}",
    "{^\\bar{x}}" = "{\\super {x\\uc1\\u772*}}",
    # These are not changed
    "x\\bar y\\bar{}" = "x\\uc1\\u772* y\\uc1\\u772*{}",
    "\\bar{ab}" = "\\uc1\\u772*{ab}",
    "\\bar{ }" = "\\uc1\\u772*{ }",
    "\\bar{^}" = "\\uc1\\u772*{\\super }",
    "\\bar{\\unknown}" = "\\uc1\\u772*{\\\\unknown}",
    "\\bar{x" = "\\uc1\\u772*\\{x",
    "\\mu{g} \\sqrt{x}" = "\\uc1\\u956*{g} \\uc1\\u8730*{x}"
  )
  expect_equal(encode_text(names(text)), unname(text))
  expect_equal(encode_text("\\bar{x}", FALSE), "\\\\bar\\{x\\}")
  expect_equal(encode_text("\\hat{\u03b2}"), encode_text("\\hat{\\beta}"))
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
  expect_equal(encode_text("{\\dagger}Text"), "{\\uc1\\u8224*}Text")
  expect_equal(encode_text("\\langle x \\rangle"), "\\uc1\\u10216* x \\uc1\\u10217*")
  expect_equal(encode_text("2 \\times 3 \\div 4"), "2 \\uc1\\u215* 3 \\uc1\\u247* 4")
})

test_that("only complete names of LaTeX commands are converted", {
  # Names such as \in, \sum, \int, \not, and \pi are the start of names in a path
  text <- c(
    "C:\\study\\summary\\tables\\input.sas",
    "D:\\projects\\interim\\notes",
    "H:\\stats\\tools\\pilot\\topline.sas",
    "\\daggerText"
  )
  expect_equal(encode_text(text), gsub("\\", "\\\\", text, fixed = TRUE))

  # Units after the micro sign
  mu <- "\\uc1\\u956*"
  unit <- c("g", "l", "L", "m", "mol", "s", "U", "IU", "Pa", "kat", "Eq", "eq", "Osm", "g/mL", "g2", "")
  expect_equal(encode_text(paste0("5 \\mu", unit)), paste0("5 ", mu, unit))
  expect_equal(encode_text(c("\\museum", "\\mugs", "\\muX")), c("\\\\museum", "\\\\mugs", "\\\\muX"))
})

test_that("a character is written in the same way for all sources", {
  expect_equal(
    encode_text(c("\u2265 65", "\\geq 65", ">= 65")),
    rep("\\uc1\\u8805* 65", 3)
  )
})

test_that("page numbers are only inserted for control words", {
  text <- c(
    "Page \\pagenumber_hardcoding of \\totalpage" = "Page 2 of 3",
    "macro \\\\totalpage" = "macro \\\\totalpage",
    "dir C:\\totalpages" = "dir C:\\\\totalpages",
    "\\\\pgnhardcoding" = "\\\\pgnhardcoding",
    "a\\\\\\totalpage" = "a\\\\3",
    "\\totalpage\\totalpage" = "33",
    # A number directly after a control word is not a part of it
    "\\tab\\pagenumber_hardcoding" = "\\tab 2",
    "{\\b\\totalpage}" = "{\\b 3}",
    "\\fs18\\totalpage\\totalpage" = "\\fs18 33",
    "\\tab \\totalpage" = "\\tab 3",
    "\\\\tab\\totalpage" = "\\\\tab3",
    "\\alpha\\totalpage" = "\\uc1\\u945*3"
  )
  pages <- insert_page_numbers(rep(paste(encode_text(names(text)), collapse = "|"), 3))
  expect_equal(pages[2], paste(text, collapse = "|"))

  # Tables, a list of tables, and figures
  title <- "\\pagenumber_hardcoding/\\totalpage \\\\totalpage C:\\totalpages"
  expected <- paste0(1:2, "/2 \\\\totalpage C:\\\\totalpages")
  titles <- function(x, ...) {
    x <- rtf_encode(x, ...)$body
    regmatches(x, gregexpr("[^ ]*/[^ ]* [^ ]*totalpage [^}]*", x))[[1]]
  }
  table <- function(n) {
    data.frame(a = seq_len(n)) |>
      rtf_title(title) |>
      rtf_body()
  }
  expect_equal(titles(table(50)), expected)
  expect_equal(titles(list(table(30), table(30))), expected)

  file <- tempfile(fileext = ".png")
  writeBin(as.raw(1:9), file)
  figure <- rtf_read_figure(c(file, file)) |>
    rtf_title(title) |>
    rtf_figure()
  expect_equal(titles(figure, doc_type = "figure"), expected)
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
    "\\{", "\\}", "\\b ", "\\alpha", "\\u8", "{^", ">=", "\u00e9", "\\line", "-1", "\\bar", "{x}"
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

test_that("many values have the same result as each value alone", {
  # All text values in the tests of this file
  code <- parse(test_path("test-independent-testing-text_encoding.R"), keep.source = TRUE)
  code <- utils::getParseData(code)
  code <- code$text[code$token == "STR_CONST"]
  text <- vapply(code, function(x) eval(parse(text = x)), character(1))
  expect_true(all(c("5 \\mug/mL", "x_{max}", "caf\u00e9") %in% text))

  # Generated values
  parts <- c(
    strsplit("{}\\^_<>= agX15*-'[]|\n\r\u00e9\u4e2d", "")[[1]], names(text_shortcuts),
    "\\\\", "\\{", "\\_", "\\'e9", "\\alpha", "\\mathbb{R}", "\\sqrt[3]", "\\mu", "\\mug", "\\lang", "\\line",
    "\\fs18", "\\uc1\\u8805*", "{\\cf2 a\nb}", "{\\*\\bkmkstart a}", "{^a}", "_hardcoding",
    "\\super9", "\\super0", "\\tab-1", ".", "\\bar{x}", "\\hat{\\beta}"
  )
  set.seed(1)
  generated <- replicate(2000, paste(sample(parts, sample(8, 1), replace = TRUE), collapse = ""))

  text <- as_utf8(unname(c(text, generated)))
  for (convert in c(TRUE, FALSE)) {
    value <- replace_carriage_return(text)
    expected <- vapply(value, encode_text_value, character(1), convert = convert, USE.NAMES = FALSE)
    if (!convert) expected <- gsub(line_end, " ", expected, perl = TRUE)
    expect_equal(encode_text(text, convert), expected)
  }
})

test_that("the parts of many values are replaced", {
  text <- c("a1b22", "", "c", "333")
  double <- function(part) as.character(2 * as.numeric(part))
  expect_equal(replace_parts(text, "[0-9]+", double), c("a2b44", "", "c", "666"))
  expect_equal(replace_parts(character(), "[0-9]+", double), character())

  text <- c("a", "\u00e9b\u00e9", "", "\U0001f600")
  expected <- c("a", "\\uc1\\u233*b\\uc1\\u233*", "", "\\uc1\\u-10179*\\uc1\\u-8704*")
  expect_equal(escape_unicode(text), expected)
  expect_equal(decode_unicode(expected), text)
  expect_equal(decode_unicode(c("\\alpha \\beta", "\\\\alpha", "b")), c("\u03b1 \u03b2", "\\\\alpha", "b"))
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

test_that("text without a declared encoding is UTF-8 or Windows-1252 in every locale", {
  text <- c("caf\xc3\xa9 \xe2\x89\xa5 5", "caf\xe9 \xb15 \x93a\x94", "a", NA)
  Encoding(text) <- "unknown"
  expected <- c("caf\u00e9 \u2265 5", "caf\u00e9 \u00b15 \u201ca\u201d", "a", NA)
  latin1 <- "caf\xe9"
  Encoding(latin1) <- "latin1"

  # A table with the text in every component
  encode <- function(text) {
    df <- data.frame(paste("subline", text), paste("by", text), text, factor(text), 1:2, stringsAsFactors = FALSE)
    names(df) <- paste0(text, 1:5)
    df |>
      rtf_page_header(text) |>
      rtf_page_footer(text) |>
      rtf_title(text, text) |>
      rtf_subline(text) |>
      rtf_colheader(paste(text, "| b | c")) |>
      rtf_body(subline_by = names(df)[1], page_by = names(df)[2], group_by = names(df)[3]) |>
      rtf_footnote(text) |>
      rtf_source(text) |>
      rtf_encode() |>
      unlist()
  }
  document <- lapply(expected[1:2], encode)

  locale <- Sys.getlocale("LC_CTYPE")
  on.exit(Sys.setlocale("LC_CTYPE", locale))
  for (x in c(locale, "C")) {
    Sys.setlocale("LC_CTYPE", x)

    expect_equal(as_utf8(text), expected)
    expect_equal(as_utf8(latin1), "caf\u00e9")
    expect_equal(as_utf8(factor(text, levels = text[1:3])), factor(expected, levels = expected[1:3]))
    expect_equal(as_utf8(data.frame(a = text, b = 1:4)), data.frame(a = expected, b = 1:4))
    expect_equal(encode_text(text), encode_text(expected))
    expect_equal(utf8Tortf(text[2]), utf8Tortf(expected[2]))
    expect_equal(rtf_rich_text(paste0("{.emph ", text[2], "}")), paste0("{\\i ", expected[2], "}"))

    expect_equal(lapply(text[1:2], encode), document)
  }
})

test_that("text without a declared encoding is Windows-1252 in a Latin-1 session", {
  locale <- Sys.getlocale("LC_CTYPE")
  on.exit(Sys.setlocale("LC_CTYPE", locale))
  # The name of the locale in Linux and macOS
  for (x in c("en_US.ISO-8859-1", "en_US.ISO8859-1")) suppressWarnings(Sys.setlocale("LC_CTYPE", x))
  skip_if_not(l10n_info()$`Latin-1`)

  # These bytes are control characters in Latin-1
  text <- c("\x93a\x94 \x80 \x96", "caf\xe9")
  Encoding(text) <- "unknown"
  expect_equal(as_utf8(text), c("\u201ca\u201d \u20ac \u2013", "caf\u00e9"))
})

test_that("values of a group can have different encodings", {
  text <- c("caf\xe9", "caf\xc3\xa9", "caf\u00e9")
  Encoding(text[1:2]) <- "unknown"
  x <- rtf_body(data.frame(a = text, b = 1:3, stringsAsFactors = FALSE), page_by = "a")
  expect_equal(nrow(attr(x, "rtf_pageby_row")[[1]]), 1)

  # The names of the columns are read from a file, but not the arguments
  for (by in c("page_by", "subline_by", "group_by")) {
    df <- data.frame(c("x", "x"), 1:2)
    names(df) <- c(text[2], "b")
    args <- stats::setNames(list(df, text[3]), c("tbl", by))
    expect_error(do.call(rtf_body, args), NA)
  }
})

test_that("a hyphen before a page number is not a part of the control word", {
  number <- function(text) insert_page_numbers(rep(text, 9))[1]
  expect_equal(number("\\tab-\\totalpage"), "\\tab -9")
  expect_equal(number("\\fs18-\\totalpage"), "\\fs18 -9")
  expect_equal(number("a-\\totalpage"), "a-9")
  expect_equal(number("\\tab -\\totalpage"), "\\tab -9")
  expect_equal(number("\\\\tab-\\totalpage"), "\\\\tab-9")
  expect_equal(number("\\totalpage-\\totalpage"), "9-9")
})

test_that("a text with more than 1,000,000 characters is complete", {
  text <- paste0("\\alpha ", strrep("a", 1.1e6), "{END}")
  x <- convert(text, load_stringi = FALSE)
  expect_equal(nchar(x), nchar(convert("\\alpha {END}", load_stringi = FALSE)) + 1.1e6)
  expect_true(endsWith(x, convert("a{END}", load_stringi = FALSE)))
})

test_that("RTF code of table rows can be used in text", {
  text <- paste0(
    "\\trowd\\trgaph108\\trleft0\\trqc\\clbrdrb\\brdrs\\brdrw15\\clvertalt\\cellx5000\\cellx9000 ",
    "\\pard\\intbl\\ql{Left \\cell}\\pard\\intbl\\qr{Page \\chpgn \\cell}{\\row}"
  )
  for (convert in c(TRUE, FALSE)) expect_equal(encode_text(text, convert), text)
  # Each type of border, and merged cells
  border <- c(border_type()$rtf_code, vertical_justification()$rtf_code)
  for (code in unique(border[nzchar(border)])) expect_equal(encode_text(code, FALSE), code)

  # A line end after a cell is not a space at the start of the next one
  text <- "{\\pard{a \\cell}\r\n\\pard{b \\cell}\n{\\row}}"
  expect_equal(encode_text(text, FALSE), text)
  expect_equal(encode_text("{\\b a}\nb {\\b \\\\cell}\nb", FALSE), "{\\b a} b {\\b \\\\cell} b")

  # Other words, and words without their number, are displayed
  expect_equal(encode_text("\\cellx \\cells \\row", FALSE), "\\\\cellx \\\\cells \\row")
})
