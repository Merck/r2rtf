# The right boundary of each cell, one string for each row
cellx <- function(tbl) {
  rows <- strsplit(rtf_encode(tbl)$body, "\\\\trowd")[[1]][-1]
  vapply(rows, function(x) {
    paste(regmatches(x, gregexpr("(?<=cellx)-?[0-9]+", x, perl = TRUE))[[1]], collapse = " ")
  }, "", USE.NAMES = FALSE)
}
df <- data.frame(a = 1:2, b = 3:4, c = 5:6)

test_that("col_rel_width is validated", {
  expect_error(rtf_body(df, col_rel_width = c(1, 2)), "`col_rel_width` must have one value for each column \\(3\\); got 2")
  expect_error(rtf_body(df[1:2], col_rel_width = 1:4), "`col_rel_width`")
  expect_error(rtf_body(df, col_rel_width = c(1, -3, 1)), "`col_rel_width` must be positive")
  expect_error(rtf_body(df, col_rel_width = c(1, NA, 1)), "`col_rel_width` must be positive")
  expect_error(rtf_colheader(df, "a | b | c", col_rel_width = 1:2), "`col_rel_width`")
})

test_that("the default is an equal width, and errors show the values as given", {
  expect_equal(cellx(rtf_body(df, col_rel_width = NULL)), rep("3000 6000 9000", 3))
  x <- data.frame(a = 1, b = 2)
  expect_error(rtf_body(x, page_by = "a", col_rel_width = -5), "must be positive; got -5")
  expect_error(rtf_body(x, page_by = c("a", "b"), col_rel_width = numeric()), "got 0 values")
})

test_that("one value is used for all columns", {
  expect_equal(cellx(rtf_body(df, col_rel_width = 2)), rep("3000 6000 9000", 3))
})

test_that("the default column header has the widths of the body", {
  expect_equal(cellx(rtf_body(df, col_rel_width = c(3, 1, 1))), rep("5400 7200 9000", 3))

  x <- cellx(rtf_body(df[c(1, 1), ], col_rel_width = c(5, 3, 1), page_by = "a"))
  expect_equal(x[c(1, 3)], rep("6750 9000", 2))
})

test_that("the width of labels is not required", {
  for (by in c("page_by", "subline_by")) {
    encode <- function(width) {
      args <- c(list(df[c(1, 1), ], col_rel_width = width), setNames(list("a"), by))
      rtf_encode(do.call(rtf_body, args))
    }
    expect_identical(encode(c(3, 1)), encode(c(1, 3, 1)))
  }
})

test_that("a column name can have a vertical bar", {
  x <- setNames(data.frame(1, 2), c("n|%", "total")) |> rtf_body()
  expect_equal(cellx(x), rep("4500 9000", 2))
  expect_match(rtf_encode(x)$body, "{\\f0 n|%}", fixed = TRUE)
})

test_that("the last column ends at the width of the table", {
  x <- cellx(rtf_body(as.data.frame(matrix(1, 1, 7))))
  expect_equal(x, rep("1286 2571 3857 5143 6429 7714 9000", 2))
})
