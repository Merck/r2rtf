# create testing example

df <- data.frame(
  x = rep("This is a long sentence", 5),
  y = "short",
  z = "third"
)

tbl <- df |>
  rtf_body(
    text_font = c(1, 9, 1),
    text_font_size = 8,
    text_format = c("i", "b", "b")
  )

strw <- round(r2rtf:::rtf_strwidth(tbl), 5)

size8italic <- round(r2rtf:::with_graphics_device(graphics::strwidth(
  "This is a long sentence",
  units = "inches",
  cex = 2 / 3,
  font = 3,
  family = "Times"
)), 5)

bold <- round(r2rtf:::with_graphics_device(graphics::strwidth(
  "third",
  units = "inches",
  cex = 2 / 3,
  font = 2,
  family = "Times"
)), 5)


test_that("test if width are calculated correctly for case when font size is 8", {
  font_type()

  expect_equal(strw[1, 1], size8italic)
})


test_that("test if width are calculated correctly for case when font format is bold", {
  expect_equal(strw[1, 3], bold)
})


test_that("test if width are calculated correctly for case when font format is italic", {
  expect_equal(strw[1, 1], size8italic)
})


test_that("test if width are calculated correctly for case when 'Courier New' is used", {
  expect_equal(strw[1, 2], round(5 * 8 * 0.6 / 72, 5))
})

test_that("the width of each font is close to its real width", {
  text <- strrep("abcdefgh ", 10)
  width <- function(font) attr(obj_rtf_text(text, text_font = font), "strwidth")

  # Every character of Courier New has a width of 0.6 of the font size
  expect_equal(width(9), 90 * 0.6 * 9 / 72)

  # Georgia and Symbol are proportional fonts
  expect_equal(width(7), width(4))
  expect_equal(width(10), width(1))
  expect_lt(width(7), width(9))
})

test_that("rows with Courier New are planned with the correct number of lines", {
  x <- data.frame(x = rep(strrep("abcdefgh ", 10), 60)) |>
    rtf_body(text_font = 9, text_justification = "l") |>
    rtf_encode(verbose = TRUE)
  expect_equal(unique(x$info$nrow), 2)
})

test_that("the width of text does not depend on the characters of the graphics device", {
  width <- function(text, ...) as.vector(attr(obj_rtf_text(text, ...), "strwidth")) * 72 / 9

  # Letters that are not in Latin-1 are as wide as "n", Chinese characters as the font size
  expect_equal(width("\u03b1\u03b2 \u2265"), width("nn n"))
  expect_equal(width("\u4e2d\u6587"), 2)
  expect_equal(width("a\u4e2d\n\u6587"), width("a") + 1)
  expect_equal(width("\uff76\uff80"), 1)
  expect_equal(width("\U0001f600"), 1)
  # Combining marks, and characters that are not displayed
  expect_equal(width("e\u0301\u200b\u2060\ufeff"), width("e"))
  expect_equal(width("caf\u00e9", text_font = 9), 4 * 0.6)
  expect_equal(width("\u4e2d", text_font = 9), 1)
  expect_equal(width("\u2014"), 1)

  expect_equal(width("\u2014", text_font = 9), 0.6)
  expect_equal(width(c("", NA, "\t", "a")), c(0, 0, 0, width("a")))
  expect_equal(width(c("\t", "a\tb"), text_font = 9), c(0, 1.2))
})

test_that("the width of text is the sum of the widths of its characters", {
  width <- function(text, ...) as.vector(attr(obj_rtf_text(text, ...), "strwidth")) * 72 / 9

  # The widths of Times New Roman and Arial, for example 0.333 for a hyphen
  expect_equal(width("2020-01-31"), 8 * 0.5 + 2 * 0.333)
  expect_equal(width("2020-01-31", text_font = 4), 8 * 0.556 + 2 * 0.333)
  # There is no kerning
  expect_equal(width("AVAT"), sum(width(c("A", "V", "A", "T"))))

  # Font sizes are not rounded
  strwidth <- function(size) as.vector(attr(obj_rtf_text("abc", text_font_size = size), "strwidth"))
  expect_equal(strwidth(7.5), strwidth(15) / 2)
})

test_that("the width of text with line breaks is the width of the widest line", {
  width <- function(text, font = 1) as.vector(attr(obj_rtf_text(text, text_font = font), "strwidth"))

  cell <- "aaa bbb ccc\naaa bbb ccc\naaa bbb"
  for (font in c(1, 4, 9)) {
    expect_equal(width(cell, font), width("aaa bbb ccc", font))
    expect_equal(width("aaa bbb ccc\\line aaa", font), width("aaa bbb ccc", font))
  }
  expect_equal(width(cell, 9), 0.825)
  expect_equal(as.vector(rtf_strwidth(obj_rtf_text("aa\nbb", text_convert = FALSE))), width("aa bb"))
})

test_that("control words of formats have no width", {
  width <- function(text, ...) as.vector(attr(obj_rtf_text(text, ...), "strwidth"))

  theme <- list(.alert = list(color = "red", format = "b"), .hl = list(background_color = "yellow"))
  text <- rtf_rich_text("{.hl ALT} {.alert 3.2 {.hl x} ULN}", theme = theme)
  expect_equal(width(text), width("ALT ") + width("3.2 x ULN", text_format = "b"))

  expect_equal(strip_format("a{\\super 1} {\\b b^{2} \\{c\\}}"), "a1 b^{2} \\{c\\}")
  expect_equal(strip_format(c(x = "{\\i a}", y = "b")), c(x = "a", y = "b"))
  expect_equal(strip_format(factor(c("{\\i a}", "b"))), c("a", "b"))
  expect_equal(strip_format("a\\\\{\\b b}{\\uc1 c}"), "a\\\\bc")
  # A group can end directly after a line break
  expect_equal(strip_format("{\\b a\\line}b"), "a\nb")
  expect_equal(width("{\\b aaa\\line}b"), width("aaa", text_format = "b"))
  expect_equal(strip_format("{\\b a\\\\line}b"), "a\\\\lineb")
  # Other groups and control words are not removed
  text <- c("{\\alpha} {\\bfoo a}", "{\\b a", "\\{\\b a\\}", NA)
  expect_equal(strip_format(text), text)
})

test_that("control words for characters are measured as the character", {
  width <- function(text) as.vector(attr(obj_rtf_text(text), "strwidth"))

  text <- "a \u2265 \u4e2d\u6587 \U0001f600 \u00e9"
  expect_equal(decode_unicode(encode_text(text)), text)
  expect_equal(width(rtf_rich_text("{.strong \u4e2d\u6587}")), width("\u4e2d\u6587"))
  expect_equal(as.character(decode_unicode(factor(c("\\uc1\\u233?", "b")))), c("\u00e9", "b"))

  text <- c("\\uc1 a", "\\u8805", NA)
  expect_equal(decode_unicode(text), text)
})

test_that("text in a group is measured with the formats of the group", {
  width <- function(text, ...) as.vector(attr(obj_rtf_text(text, ...), "strwidth"))
  theme <- list(
    .strong = list(format = "b"), .big = list(font_size = 12), .code = list(font = 9),
    .all = list(format = "bi", font = 4, font_size = 6)
  )
  rich <- function(text, ...) width(rtf_rich_text(text, theme = theme), ...)

  text <- "assessment"
  expect_gt(width(text, text_format = "b"), width(text))
  expect_equal(rich("{.strong assessment}"), width(text, text_format = "b"))
  expect_equal(rich("{.big assessment}"), width(text, text_font_size = 12))
  expect_equal(rich("{.code assessment}"), width(text, text_font = 9))
  expect_equal(rich("{.all assessment}"), width(text, text_format = "bi", text_font = 4, text_font_size = 6))

  # A font number that r2rtf does not have
  expect_equal(width("{\\f11 assessment}", text_font = 9), width(text, text_font = 9))

  # Groups add their formats to those of the cell and of the group around them
  expect_equal(rich("{.big assessment}", text_format = "i"), width(text, text_format = "i", text_font_size = 12))
  expect_equal(
    rich("a {.strong b {.code c} d} e"),
    width("a ") + width("b ", text_format = "b") + width("c", text_font = 9) + width(" d", text_format = "b") + width(" e")
  )

  # The width of the widest line, for cells with different fonts
  x <- "{\\b one\nassessment} two"
  expect_equal(width(x), width(text, text_format = "b") + width(" two"))
  cells <- c("plain", x, "{\\b one}", x)
  size <- c(9, 9, 10, 12)
  expect_equal(width(cells, text_font_size = size), mapply(width, cells, text_font_size = size, USE.NAMES = FALSE))

  # The number of lines of a cell
  line <- function(...) rtf_encode(rtf_body(rtf_page(data.frame(x = rich_text), col_width = 2), ...), verbose = TRUE)$info$nrow
  rich_text <- rtf_rich_text("{.strong Yes drug study baseline Type grade}", theme = theme)
  expect_equal(line(), 2)
  rich_text <- "Yes drug study baseline Type grade"
  expect_equal(line(text_format = "b"), 2)
  expect_equal(line(), 1)
})

test_that("bytes that are not UTF-8, and Unicode control words without a character are accepted", {
  line <- function(text, ...) rtf_encode(rtf_body(data.frame(x = text, stringsAsFactors = FALSE), ...), verbose = TRUE)$info$nrow

  expect_equal(line("caf\xe9\nb\nc"), 3)
  expect_equal(line("caf\xe9\nb\nc", text_convert = FALSE), 1)
  expect_equal(line(paste(rep("caf\xe9", 40), collapse = " ")), line(paste(rep("caf\u00e9", 40), collapse = " ")))
  expect_equal(line("{\\b caf\xe9} b"), 1)

  expect_equal(decode_unicode("a \\uc1\\u0* b"), "a  b")
  expect_silent(decode_unicode("\\uc1\\u99999999999*"))
})

test_that("LaTeX commands are measured as their character", {
  width <- function(text, ...) as.vector(attr(obj_rtf_text(text, ...), "strwidth"))

  text <- c(
    "\\alpha" = "\u03b1",
    "x \\geq 5" = "x \u2265 5",
    "\\alpha\\beta_1" = "\u03b1\u03b2_1",
    "\\mathbb{R} \\sqrt[3]" = "\u211d \u221b",
    "5 \\mug/mL" = "5 \u03bcg/mL",
    "\\\\\\alpha" = "\\\\\u03b1"
  )
  expect_equal(decode_unicode(names(text)), unname(text))
  expect_equal(width(names(text)), width(unname(text)))
  expect_equal(
    width(rtf_rich_text("{.strong \\alpha x}")),
    width(rtf_rich_text("{.strong \u03b1 x}"))
  )

  # Text that is not converted
  text <- c("\\\\alpha", "C:\\summary\\input.sas", "\\daggerText", "\\lang1033 a", "\\museum", "\\{a", NA)
  expect_equal(decode_unicode(text), text)
  expect_equal(displayed_text(obj_rtf_text("\\alpha", text_convert = FALSE))[1], "\\alpha")
  x <- obj_rtf_text(data.frame(a = "\\alpha", b = "\\alpha"), text_convert = c(TRUE, FALSE))
  expect_equal(as.vector(displayed_text(x)), c("\u03b1", "\\alpha"))

  # The same commands are converted as in the document
  parts <- c(
    unicode_latex$latex, rep(c("\\", "\\\\", "\\mu", "g", "a", " ", "1", "\\lang", "\\u8", "\\b "), each = 70)
  )
  set.seed(1)
  text <- replicate(500, paste(sample(parts, 4), collapse = ""))
  encode <- function(x) gsub("\\\\?[{}]", "", encode_text(x))
  expect_equal(encode(decode_unicode(text)), encode(text))
})

test_that("the width of each ASCII character is the width in the font", {
  # Names of the characters. The device replaces a hyphen and two quotes
  name <- readLines(system.file("enc", "ISOLatin1.enc", package = "grDevices"))
  name <- sub("/", "", unlist(regmatches(name, gregexpr("/[.A-Za-z]+", sub("%.*", "", name)))))[-1]
  name[c(0x27, 0x2D, 0x60) + 1] <- c("quotesingle", "hyphen", "grave")
  code <- 0x20:0x7E

  font <- list(
    Times = paste0("Times-", c("Roman", "Bold", "Italic", "BoldItalic")),
    ArialMT = paste0("ArialMT", c("", "-Bold", "-Italic", "-BoldItalic"))
  )
  for (family in names(font)) {
    for (face in 1:4) {
      file <- system.file("afm", paste0(font[[family]][face], ".afm.gz"), package = "grDevices")
      metric <- grep("^C ", readLines(file, encoding = "latin1"), value = TRUE)
      width <- as.numeric(sub(".*WX +([0-9]+).*", "\\1", metric))
      names(width) <- sub(".* N +([A-Za-z]+) .*", "\\1", metric)
      expect_equal(character_width(family, face)[code], unname(width[name[code + 1]]) / 1000)
    }
  }
})

test_that("the width of symbols is the width in the fonts of Word", {
  # U+00B1, U+00B5, and U+00B7
  code <- c(0xB1, 0xB5, 0xB7)
  expect_equal(character_width("Times", 1)[code], c(0.549, 0.576, 0.333))
  expect_equal(character_width("Times", 4)[code], c(0.549, 0.576, 0.250))
  expect_equal(character_width("ArialMT", 2)[code], c(0.548, 0.576, 0.333))
})

test_that("a text with an apostrophe has the width of the displayed text", {
  tbl <- data.frame(term = rep("Barrett's oesophagus", 10), n = "1") |>
    rtf_page(nrow = 9, col_width = 2.5) |>
    rtf_body(as_colheader = FALSE)
  expect_lt(rtf_strwidth(tbl)[1], 1.05)
  expect_equal(as.vector(table(rtf_encode(tbl, verbose = TRUE)$info$page)), c(9, 1))
})
