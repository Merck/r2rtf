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

test_that("a column header without widths has the widths of the body", {
  width <- c(3, 1, 1)
  same <- rep("5400 7200 9000", 3)
  expect_equal(cellx(df |> rtf_colheader("A | B | C") |> rtf_body(col_rel_width = width)), same)
  expect_equal(cellx(df |> rtf_body(col_rel_width = width) |> rtf_colheader("A | B | C")), same)

  # Widths of the header are used, also a single value
  x <- df |>
    rtf_colheader("A | B | C", col_rel_width = 1) |>
    rtf_body(col_rel_width = width)
  expect_equal(cellx(x)[1], "3000 6000 9000")
  # A header with another number of cells has equal widths
  x <- df |>
    rtf_colheader("A | B") |>
    rtf_colheader("A | B | C") |>
    rtf_body(col_rel_width = width)
  expect_equal(cellx(x), c("4500 9000", same))

  # Each table of a list has its own widths
  x <- list(
    df |> rtf_colheader("A | B | C") |> rtf_body(col_rel_width = width),
    df |> rtf_body(col_rel_width = rev(width)) |> rtf_colheader("A | B | C")
  )
  expect_equal(cellx(x), rep(c("5400 7200 9000", "1800 3600 9000"), each = 3))
})

test_that("a column header has the widths of the columns that are displayed", {
  for (by in c("page_by", "subline_by")) {
    x <- df[c(1, 1), ] |> rtf_colheader("B | C")
    x <- do.call(rtf_body, c(list(x, col_rel_width = c(5, 3, 1)), setNames(list("a"), by)))
    expect_equal(setdiff(cellx(x), "9000"), "6750 9000")
    x <- df[c(1, 1), ] |> rtf_colheader("A | B | C")
    x <- do.call(rtf_body, c(list(x, col_rel_width = c(5, 3, 1)), setNames(list("a"), by)))
    expect_equal(setdiff(cellx(x), "9000"), c("3000 6000 9000", "6750 9000"))
  }
})

test_that("the default column header is replaced by a header of rtf_colheader()", {
  header <- function(tbl) {
    x <- rtf_encode(tbl)$body
    text <- regmatches(x, gregexpr("(?<=\\{\\\\f0 )[^}]*", x, perl = TRUE))[[1]]
    paste(text[grepl("[a-z]", text, ignore.case = TRUE)], collapse = "")
  }
  tbl <- rtf_body(df)
  expect_equal(header(tbl), "abc")
  expect_equal(header(rtf_colheader(tbl, "A | B | C")), "ABC")
  expect_equal(header(tbl |> rtf_colheader("D | E") |> rtf_colheader("A | B | C")), "DEABC")
  expect_equal(header(list(tbl, rtf_colheader(tbl, "A | B | C"))), "abcABC")
  # The last call of rtf_body() defines the default column header
  expect_equal(header(rtf_body(rtf_colheader(tbl, "A | B | C"))), "ABC")
  expect_equal(header(rtf_body(tbl, page_by = "a")), "bc")
  expect_equal(header(rtf_body(tbl, as_colheader = FALSE)), "")
  expect_equal(cellx(rtf_body(tbl, col_rel_width = c(3, 1, 1))), rep("5400 7200 9000", 3))
})

test_that("the rows of a page_by column with the width 0 are not displayed", {
  x <- data.frame(page = rep(c("P1", "P2"), each = 3), a = letters[1:6], b = 1:6)
  encode <- function(..., x = NULL, nrow = 10) rtf_encode(rtf_body(rtf_page(x, nrow = nrow), ...), verbose = TRUE)
  width <- c(0, 2, 1)

  # The table is the same as with the label "-----", which has a line in each page
  x0 <- replace(x, "page", "-----")
  one_page <- encode(x = x, page_by = "page", col_rel_width = width)
  expect_equal(one_page$body, encode(x = x0, page_by = "page", col_rel_width = c(1, 2, 1))$body)
  expect_no_match(one_page$body, "P1|P2|NaN")

  # Each value starts a page. No line is reserved for the rows
  for (nrow in c(4, 10)) {
    pages <- encode(x = x, page_by = "page", new_page = TRUE, col_rel_width = width, nrow = nrow)
    expect_equal(as.vector(table(pages$info$page)), c(3, 3))
    expect_false(any(pages$info$pageby))
    expect_no_match(pages$body, "P1|P2|NaN")
  }

  # The other column is displayed
  x$group <- "G"
  two <- encode(x = x, page_by = c("group", "page"), col_rel_width = c(0, 2, 1, 1))
  expect_match(two$body, "G", fixed = TRUE)
  expect_no_match(two$body, "P1|P2")

  # Values that are changed after `rtf_body()`
  changed <- rtf_body(rtf_page(x[1:3]), page_by = "page", col_rel_width = width)
  changed$a <- LETTERS[1:6]
  expect_no_match(rtf_encode(changed)$body, "P1|P2|NaN")
})

test_that("the width 0 has no effect on other labels, and is an error for columns", {
  x <- data.frame(group = rep(c("G1", "G2"), each = 3), a = letters[1:6], b = 1:6)
  for (args in list(list(subline_by = "group"), list(page_by = "group", pageby_row = "first_row"))) {
    encode <- function(width) rtf_encode(do.call(rtf_body, c(list(x, col_rel_width = width), args)))
    expect_equal(encode(c(0, 2, 1)), encode(c(1, 2, 1)))
  }
  expect_error(rtf_body(x, page_by = "group", col_rel_width = c(1, 0, 1)), "must be positive; got 1, 0, 1")
  expect_error(rtf_body(x, page_by = "group", col_rel_width = c(0, 1)), "Only `page_by` and `subline_by` columns can")
  expect_error(rtf_body(x, page_by = "group", col_rel_width = 0), "must be positive; got 0")
  expect_error(rtf_colheader(x, "a | b", col_rel_width = 0:1), "must be positive; got 0, 1")
})
