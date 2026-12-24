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
    r2rtf:::rtf_rich_text(
      text = "3.5{^\\dagger}\n{.red red} {.hl highlight}",
      theme = list(
        .red = list(color = "red"),
        .hl = list(background_color = "yellow")
      )
    )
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
  expect_equal(rtf_rich_text("plain text"), "plain text")
  expect_equal(rtf_rich_text("a {b} c"), as.vector(convert("a {b} c")))
  expect_equal(rtf_rich_text("{unpaired"), as.vector(convert("{unpaired")))
  expect_equal(
    rtf_rich_text(c("a {.emph x}", "b", NA, "b {.strong y}")),
    c("a {\\i x}", "b", NA, "b {\\b y}")
  )
  expect_equal(rtf_rich_text(character()), character())
})

test_that("rtf_rich_text works for nested tags and escaped braces", {
  expect_equal(rtf_rich_text("{.strong bold {.emph both}} no"), "{\\b bold {\\i both}} no")
  expect_equal(rtf_rich_text("{.emph a \\} b {^2}}"), "{\\i a \\} b {\\super 2}}")
  expect_equal(rtf_rich_text("{.none a {.b b}} c", list(.none = list(), .b = list(format = "b"))), "a {\\b b} c")
})

test_that("rtf_rich_text reports wrong tags and braces", {
  expect_error(rtf_rich_text("{.blah a}"), "not available in the theme \\(.blah\\)")
  expect_error(rtf_rich_text("{.emph a"), "must match")
  expect_error(rtf_rich_text("a", list(.a = list(size = 1))), "not supported")
  expect_error(rtf_rich_text("a", list(.a = list(text_convert = FALSE))), "not supported")
  expect_error(rtf_rich_text("a", list(.a = list(font_size = NA_real_))))
})

test_that("rtf_rich_text has the font size of the table cell", {
  x <- data.frame(a = rtf_rich_text("5 mg {.emph bid}")) |>
    rtf_body(as_colheader = FALSE) |>
    rtf_encode()
  expect_match(x$body, "\\fs18{\\f0 5 mg {\\i bid}}\\cell", fixed = TRUE)
})
