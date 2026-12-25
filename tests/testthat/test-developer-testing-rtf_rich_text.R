test_that("rtf_rich_text fundamentally works.", {
  output <- rtf_rich_text(
    text = "This is {.emph important}. This is {.blah relevant}.",
    theme = list(
      .emph = list(color = "blue", `format` = "b"),
      .blah = list(color = "red")
    )
  )

  # Only the attributes of the theme are written
  expectation <- "This is {\\b\\cf26 important}. This is {\\cf552 relevant}."

  expect_equal(output, expectation)
})

test_that("rtf_rich_text works with example from check_args.", {
  output <- r2rtf:::rtf_paragraph(
    encode_text(rtf_rich_text(
      text = "3.5{^\\dagger}\n{.red red} {.hl highlight}",
      theme = list(
        .red = list(color = "red"),
        .hl = list(background_color = "yellow")
      )
    ))
  )

  expectation <- r2rtf:::rtf_paragraph(
    paste0(
      "3.5{\\super \\uc1\\u8224*}\\line ",
      "{\\cf552 red} ",
      "{\\chshdng0\\chcbpat652\\cb652 highlight}"
    )
  )

  expect_equal(output, expectation)
})

test_that("rtf_rich_text works for text without tags and for vectors", {
  # A text without a tag is not changed
  text <- c("plain text", "a {b} c", "{unpaired", "BMI }25", "{.5 mg}", "\\{.emph a}", "\\alpha{^a} >= x_1", "{. a}")
  expect_equal(rtf_rich_text(text), text)
  expect_equal(
    rtf_rich_text(c("a {.emph x}", "b", NA, "b {.strong y}")),
    c("a {\\i x}", "b", NA, "b {\\b y}")
  )
  expect_equal(rtf_rich_text(character()), character())
  expect_equal(rtf_rich_text(NA), NA_character_)
  expect_equal(rtf_rich_text(factor(c("{.emph x}", "b"))), c("{\\i x}", "b"))
})

test_that("rtf_rich_text works for nested tags and escaped braces", {
  expect_equal(rtf_rich_text("{.strong bold {.emph both}} no"), "{\\b bold {\\i both}} no")
  expect_equal(rtf_rich_text("{.emph a \\} b {^2}}"), "{\\i a \\} b {^2}}")
  expect_equal(rtf_rich_text("a\\\\{.emph b}"), "a\\\\{\\i b}")
  expect_equal(rtf_rich_text(c("{.emph }", "{.emph\ta}", "{.emph\na}")), c("{\\i }", "{\\i a}", "{\\i a}"))
})

test_that("rtf_rich_text writes a group for a style without attributes", {
  # Without a group, the text is a part of the name of the command before it
  theme <- list(.none = list(), .empty = list(format = ""), .b = list(format = "b"))
  text <- rtf_rich_text(c("\\alpha{.none a {.b b}} c", "{.empty a}"), theme)
  expect_equal(text, c("\\alpha{\\uc1 a {\\b b}} c", "{\\uc1 a}"))
  expect_equal(encode_text(text[1]), "\\uc1\\u945*{\\uc1 a {\\b b}} c")
  expect_equal(displayed_text(text[2]), "a")
})

test_that("the theme of rtf_rich_text is added to the default tags", {
  theme <- list(.big = list(font_size = 12), .strong = list(color = "red"))
  expect_equal(
    rtf_rich_text("{.big a} {.strong b} {.emph c}", theme),
    "{\\fs24 a} {\\cf552 b} {\\i c}"
  )
})

test_that("rtf_rich_text writes attributes in the same order as rtflite", {
  theme <- list(.a = list(
    background_color = "yellow", color = "red", format = "_^suibi", font_size = 7.5, font = 4
  ))
  expect_equal(
    rtf_rich_text("{.a x}", theme),
    "{\\f3\\fs15\\b\\i\\ul\\strike\\super\\sub\\cf552\\chshdng0\\chcbpat652\\cb652 x}"
  )
})

test_that("rtf_rich_text reports wrong tags and braces", {
  expect_error(rtf_rich_text("{.blah a}"), "not available in the theme \\(.blah\\)")
  expect_error(rtf_rich_text("{.emph a"), "must match")
  expect_error(rtf_rich_text("a", list(.a = list(size = 1))), "not supported")
  expect_error(rtf_rich_text("a", list(.a = list(text_convert = FALSE))), "not supported")
  expect_error(rtf_rich_text("a", list(.a = list(font_size = NA_real_))), "theme$.a$font_size", fixed = TRUE)
  expect_error(rtf_rich_text("a", list(.a = list(font_size = 0.2))), "theme$.a$font_size", fixed = TRUE)
  expect_error(rtf_rich_text("a", list(.a = list(font = 12))), "theme$.a$font", fixed = TRUE)
  expect_error(rtf_rich_text("a", list(.a = list(format = "bx"))), "theme$.a$format", fixed = TRUE)
  expect_error(rtf_rich_text("a", list(.a = list(format = "bold"))), "got \"bold\"", fixed = TRUE)
  expect_error(rtf_rich_text("a", list(.a = list(color = "blu"))), "theme$.a$color", fixed = TRUE)
  expect_error(rtf_rich_text("a", list(.a = list(background_color = 1))), "theme$.a$background_color", fixed = TRUE)

  # A style has a name for each value, so values are not used by position
  for (style in list(10, "b", list("b"), list(format = "b", 3), list(format = "b", format = "i"))) {
    expect_error(rtf_rich_text("a", list(.a = style)), "`theme$.a` must be a list with a different name", fixed = TRUE)
  }
  expect_error(rtf_rich_text("a", list(.emph = list(), .a = list(size = 1))), "`theme$.a` has attributes", fixed = TRUE)
  expect_equal(rtf_rich_text("{.a x} {.b y}", list(.a = c(format = "b"), .b = NULL)), "{\\b x} {\\uc1 y}")

  # Names of the theme
  expect_error(rtf_rich_text("a", list(a = list(format = "b"))), "`theme` must have names .* got \"a\"")
  expect_error(rtf_rich_text("a", list(list(format = "b"))), "`theme` must have names")
  expect_error(rtf_rich_text("a", c(.a = "b")), "`theme`")

  # A tag must be followed by a space
  expect_error(rtf_rich_text(c("{.emph a}", "x {.emph} y")), "followed by a space; got \"x \\{.emph\\} y\"")
  expect_error(rtf_rich_text("{.strong, a}"), "followed by a space")

  # All braces of a text with a tag have a pair
  expect_error(rtf_rich_text("{.emph a} }"), "must match")
  expect_error(rtf_rich_text("} {.emph a} {"), "must match")
  expect_error(rtf_rich_text("{.emph a} {b"), "must match")

  expect_error(rtf_rich_text(5), "`text`")
  expect_error(rtf_rich_text(TRUE), "`text`")
  expect_error(rtf_rich_text(list("a")), "`text`")
})

test_that("rtf_rich_text has the font size of the table cell", {
  x <- data.frame(a = rtf_rich_text("5 mg {.emph bid}")) |>
    rtf_body(as_colheader = FALSE) |>
    rtf_encode()
  expect_match(x$body, "\\fs18{\\f0 5 mg {\\i bid}}\\cell", fixed = TRUE)
})

test_that("text of rtf_rich_text is encoded once", {
  cell <- function(text, ...) {
    x <- rtf_encode(rtf_body(data.frame(a = text), as_colheader = FALSE, ...))$body
    sub(".*\\{\\\\f0 (.*)\\}\\\\cell.*", "\\1", x)
  }
  expect_equal(cell(rtf_rich_text("{.emph SITE\\_01}")), "{\\i SITE_01}")
  expect_equal(cell(rtf_rich_text("{.emph x\\^2} {1}")), "{\\i x^2} \\{1\\}")
  expect_equal(cell(rtf_rich_text("{.emph x_1 \u2265 \\alpha}")), "{\\i x\\sub 1 \\uc1\\u8805* \\uc1\\u945*}")
  # The table defines if other markup is converted
  expect_equal(cell(rtf_rich_text("{.emph x_1}"), text_convert = FALSE), "{\\i x_1}")
})

test_that("colors and fonts of rtf_rich_text are defined in the document", {
  theme <- list(
    .red = list(color = "red"), .hl = list(background_color = "yellow"), .cn = list(font = 11)
  )
  start <- function(cell = "a", title = "a", header = "a", footnote = "a", footer = "a") {
    x <- data.frame(a = c("a", cell), stringsAsFactors = FALSE) |>
      rtf_page_footer(footer) |>
      rtf_title(title) |>
      rtf_colheader(header) |>
      rtf_body() |>
      rtf_footnote(footnote)
    rtf_encode(x)$start
  }

  for (name in names(formals(start))) {
    for (tag in c("red", "hl")) {
      text <- rtf_rich_text(sprintf("{.%s b}", tag), theme)
      expect_match(do.call(start, stats::setNames(list(text), name)), "\\colortbl", fixed = TRUE)
    }
    text <- rtf_rich_text("{.cn b}", theme)
    expect_match(do.call(start, stats::setNames(list(text), name)), "{\\f10\\fnil\\fcharset134\\fprq2 SimSun", fixed = TRUE)
  }

  # Control words of the user
  for (word in c("\\cf2", "\\cb2", "\\chcbpat2", "\\chcfpat2", "\\highlight2")) {
    expect_match(start(sprintf("{%s a}", word)), "\\colortbl", fixed = TRUE)
  }

  # Text without a color, and control words that are displayed
  text <- start(rtf_rich_text("{.emph a} \\cf0 b \\\\cf2 \\\\f10 \\f1 a"))
  expect_no_match(text, "\\colortbl", fixed = TRUE)
  expect_no_match(text, "SimSun", fixed = TRUE)

  # The first table of a list has the color table and font table
  x <- lapply(c("a", rtf_rich_text("{.red {.cn a}}", theme)), function(x) rtf_body(data.frame(a = x)))
  x <- rtf_encode(x)$start
  expect_match(x, "\\colortbl", fixed = TRUE)
  expect_match(x, "SimSun", fixed = TRUE)
})
