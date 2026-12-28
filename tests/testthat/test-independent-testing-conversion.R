test_that("cell size inch to twip conversion", {
  expect_equal(inch_to_twip(1), 1440)
  expect_equal(inch_to_twip(1.72), round(1.72 * 1440))

  a <- c(20, 50, 40)
  expect_equal(cell_size(a, 20), round(inch_to_twip(20) / sum(a) * a))
})

test_that("UTF-8 to RTF encode conversion", {
  expect_error(utf8_to_rtf(8))
  expect_equal(utf8_to_rtf("\u8001\u4eba\u005a"), "\\uc1\\u-32767?\\uc1\\u20154?Z")
})

test_that("utf8Tortf() is deprecated and returns the same result as utf8_to_rtf()", {
  text <- "\u8001\u4eba\u005a"

  expect_warning(out <- utf8Tortf(text), "utf8_to_rtf", class = "deprecatedWarning")
  expect_equal(out, utf8_to_rtf(text))
})

test_that("converting text with use_i18n = TRUE does not give a deprecation warning", {
  text <- "\u8001\u4eba\u005a"

  expect_no_warning(expect_equal(convert(text, use_i18n = TRUE), utf8_to_rtf(text)))
  expect_no_warning(expect_equal(apply_utf8_conversion(text, use_i18n = TRUE), utf8_to_rtf(text)))
})
