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
  expect_equal(strw[1, 2], round(5 * 8 * 0.52 / 72, 5))
})


test_that("widths equal one strwidth() call per cell when styles are mixed and text repeats (#308)", {
  words <- c("Adverse event", "x", NA, "", "12 (34.5)", "Adverse event")
  tbl <- data.frame(
    a = rep(words, 3),
    b = rep(rev(words), 3),
    c = rep(words, each = 3),
    d = "Adverse event"
  ) |>
    rtf_body(
      text_font = c(1, 4, 9, 1),
      text_font_size = c(8, 10, 9, 9),
      text_format = c("", "bi", "b", "i"),
      text_indent_first = c(0, 180, 0, 90)
    )

  # font size, graphics font face, and family of each column
  size <- c(8, 10, 9, 9)
  face <- c(1, 4, 2, 3)
  family <- c("Times", "ArialMT", "Courier", "Times")
  indent <- c(0, 180, 0, 90) / 1440
  ps <- r2rtf:::with_graphics_device(graphics::par("ps"))

  expected <- matrix(0, nrow = nrow(tbl), ncol = ncol(tbl))
  for (i in seq_len(nrow(tbl))) {
    for (j in seq_len(ncol(tbl))) {
      cell <- as.character(tbl[i, j])
      if (j == 3) {
        # Courier New is a fixed-width font
        w <- nchar(cell) * size[j] * 0.52 / 72
      } else {
        w <- r2rtf:::with_graphics_device(graphics::strwidth(
          cell,
          units = "inches", cex = size[j] / ps, font = face[j], family = family[j]
        ))
      }
      expected[i, j] <- if (is.na(w)) 0 else w + indent[j]
    }
  }

  expect_equal(r2rtf:::rtf_strwidth(tbl), expected)
})


test_that("empty table or text is an error", {
  expect_error(suppressWarnings(rtf_body(iris[0, ])), "must not be empty")
  expect_error(rtf_title(iris, character(0)), "must not be empty")
})


test_that("no graphics device is opened when all fonts are fixed-width", {
  tbl <- rtf_body(data.frame(x = c("a", "abc")), text_font = 9, text_font_size = 9)

  local_mocked_bindings(
    with_graphics_device = function(expr) stop("graphics device is used"),
    .package = "r2rtf"
  )

  expect_equal(r2rtf:::rtf_strwidth(tbl), matrix(c(1, 3) * 9 * 0.52 / 72))
})
