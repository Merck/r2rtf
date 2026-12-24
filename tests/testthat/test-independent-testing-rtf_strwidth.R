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
