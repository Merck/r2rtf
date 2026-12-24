test_that("cell size inch to twip conversion", {
  expect_equal(inch_to_twip(1), 1440)
  expect_equal(inch_to_twip(1.72), round(1.72 * 1440))

  a <- c(20, 50, 40)
  expect_equal(cell_size(a, 20), round(inch_to_twip(20) / sum(a) * a))
})

test_that("UTF-8 to RTF encode conversion", {
  expect_error(utf8Tortf(8))
  expect_equal(utf8Tortf("\u8001\u4eba\u005a"), "\\uc1\\u-32767*\\uc1\\u20154*Z")
})

test_that("numbers in RTF code are integers without an exponent", {
  expect_equal(rtf_number(c(15, 15.6, -0.3, -20.5, 0)), c("15", "16", "0", "-20", "0"))
  expect_equal(rtf_number(c(1e5, 100000L, -1e5, 1e15)), c("100000", "100000", "-100000", "1000000000000000"))
  expect_equal(rtf_number(numeric()), character())
  expect_equal(rtf_number(matrix(1:2)), c("1", "2"))
  # The options of R are not used
  old <- options(scipen = -5)
  on.exit(options(old))
  expect_equal(rtf_number(c(15, 100L)), c("15", "100"))
  encode <- function() {
    tbl <- data.frame(a = "x") |>
      rtf_title("T", text_font = 4) |>
      rtf_body(text_color = "red", border_color_left = "blue", text_font_size = 10)
    paste(unlist(rtf_encode(tbl)), collapse = "\n")
  }
  x <- encode()
  options(old)
  expect_equal(x, encode())
})
