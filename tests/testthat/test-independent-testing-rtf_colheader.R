test_that("case when colheader equals to NULL", {
  x <- r2rtf_tbl1 |> rtf_colheader(colheader = NULL)
  expect_true("data.frame" %in% class(x))

  y <- rtf_colheader(r2rtf_tbl1, colheader = NULL)
  expect_equal(attributes(y)$colheader, NULL)

  z <- r2rtf_tbl1 |> rtf_colheader(colheader = NULL, border_color_left = "green")
  expect_equal(attributes(z)$colheader, NULL)
  expect_equal(attributes(z)$border_color_left, NULL)

  u <- r2rtf_tbl1 |> rtf_colheader(colheader = " | | ")
  expect_equal(data.frame(attributes(u)$rtf_colheader[[1]]), data.frame(data.frame(X1 = "", X2 = "", X3 = "")))
})

test_that("multiple colheaders separated by |", {
  x <- rtf_colheader(r2rtf_tbl1, "a | b | c")
  expect_equal(data.frame(attributes(x)$rtf_colheader[[1]]), data.frame(X1 = "a", X2 = "b", X3 = "c"))
})

test_that("border color", {
  x <- r2rtf_tbl1 |>
    rtf_body() |>
    rtf_colheader(colheader = " a | b | c ", border_color_left = "green")
  xx <- r2rtf_tbl1 |>
    rtf_body() |>
    rtf_colheader(colheader = " a | b | c ", border_color_left = c("red", "green", "blue"))
  y <- r2rtf_tbl1 |>
    rtf_body() |>
    rtf_colheader(colheader = "  | b |   ", border_color_right = c("red", "green", "blue"))
  z <- r2rtf_tbl1 |>
    rtf_body() |>
    rtf_colheader(colheader = " a |   |c  ", border_color_top = c("blue", "green", "blue"))
  u <- r2rtf_tbl1 |>
    rtf_body() |>
    rtf_colheader(colheader = " a | b | c ", border_color_bottom = "yellow")

  expect_equal(attr(attr(x, "rtf_colheader")[[2]], "border_color_left")[1, ], c("green", "green", "green"))
  expect_equal(attr(attr(xx, "rtf_colheader")[[2]], "border_color_left")[1, ], c("red", "green", "blue"))
  expect_equal(attr(attr(y, "rtf_colheader")[[2]], "border_color_right")[1, ], c("red", "green", "blue"))
  expect_equal(attr(attr(z, "rtf_colheader")[[2]], "border_color_top")[1, ], c("blue", "green", "blue"))
  expect_equal(attr(attr(u, "rtf_colheader")[[2]], "border_color_bottom")[1, ], c("yellow", "yellow", "yellow"))
})

test_that("border type", {
  x <- r2rtf_tbl1 |>
    rtf_body() |>
    rtf_colheader(colheader = " a | b | c ", border_left = c("double", "single", "dot dot"))
  expect_equal(attr(attr(x, "rtf_colheader")[[2]], "border_left")[1, ], c("double", "single", "dot dot"))
})

test_that("text hyphenation parameter", {
  # Test default value (FALSE)
  x <- r2rtf_tbl1 |> rtf_colheader(colheader = "Column 1 | Column 2 | Column 3")
  expect_equal(attr(attr(x, "rtf_colheader")[[1]], "text_hyphenation"), FALSE)

  # Test explicitly setting to FALSE
  x <- r2rtf_tbl1 |> rtf_colheader(colheader = "Column 1 | Column 2 | Column 3", text_hyphenation = FALSE)
  expect_equal(attr(attr(x, "rtf_colheader")[[1]], "text_hyphenation"), FALSE)

  # Test explicitly setting to TRUE
  x <- r2rtf_tbl1 |> rtf_colheader(colheader = "Column 1 | Column 2 | Column 3", text_hyphenation = TRUE)
  expect_equal(attr(attr(x, "rtf_colheader")[[1]], "text_hyphenation"), TRUE)
})


test_that("cell text formats", {
  x <- r2rtf_tbl1 |>
    rtf_body() |>
    rtf_colheader(colheader = " a | b | c ", text_format = c("u", "i", "s"))

  expect_error(rtf_colheader(r2rtf_tbl1, colheader = " a | b | c ", text_format = c("$20.", "$5.", "$20.")))
  expect_error(rtf_colheader(r2rtf_tbl1, colheader = " a | b | c ", text_format = "%m/%d/%Y"))
  expect_error(rtf_colheader(r2rtf_tbl1, colheader = " a | b | c ", text_format = c("a", "b", "c")))
  expect_equal(attr(attr(x, "rtf_colheader")[[2]], "text_format")[1, ], c("u", "i", "s"))
})

test_that("a call without text defines the header with the names of the columns", {
  tbl <- data.frame(a = "x", b = "y", g = "z")
  header <- function(tbl) attr(tbl, "rtf_colheader")

  for (text in list(NULL, "")) {
    x <- tbl |>
      rtf_colheader(text, text_format = c("b", "i"), text_color = "red", col_rel_width = c(1, 3)) |>
      rtf_body(page_by = "g")
    expect_length(header(x), 1)
    expect_equal(unlist(header(x)[[1]], use.names = FALSE), c("a", "b"))
    expect_equal(attr(header(x)[[1]], "text_format")[1, ], c("b", "i"))
    expect_equal(attr(header(x)[[1]], "col_rel_width"), c(1, 3))
    expect_true(attr(x, "page")$use_color)
  }

  # The widths of the body are the default. The function can also be called after rtf_body()
  before <- tbl |>
    rtf_colheader(border_top = "double") |>
    rtf_body(col_rel_width = c(1, 2, 3))
  after <- tbl |>
    rtf_body(col_rel_width = c(1, 2, 3)) |>
    rtf_colheader(border_top = "double")
  expect_equal(attr(header(before)[[1]], "col_rel_width"), c(1, 2, 3))
  expect_equal(rtf_encode(after), rtf_encode(before))

  # The arguments of the last call are used
  last <- tbl |>
    rtf_body(col_rel_width = c(1, 2, 3)) |>
    rtf_colheader(col_rel_width = c(3, 2, 1), text_format = "b") |>
    rtf_colheader(border_top = "double")
  expect_equal(rtf_encode(last), rtf_encode(before))

  # Without other arguments, with another header, and without a header, nothing changes
  expect_equal(rtf_colheader(rtf_page(tbl)), rtf_page(tbl))
  other <- tbl |> rtf_colheader("A | B | C")
  expect_equal(
    rtf_encode(rtf_body(rtf_colheader(other, text_format = "b"))),
    rtf_encode(rtf_body(other))
  )
  other <- rtf_body(tbl) |> rtf_colheader("A | B | C")
  expect_equal(rtf_encode(rtf_colheader(other, text_format = "b")), rtf_encode(other))
  expect_null(header(rtf_body(rtf_colheader(tbl, text_format = "b"), as_colheader = FALSE)))

  # An argument can have one value for each column of the data
  x <- rtf_colheader(tbl, text_format = c("b", "i", "u"), col_rel_width = c(1, 2, 3))
  x <- rtf_body(x, page_by = "g", col_rel_width = c(2, 1, 3))
  expect_equal(attr(header(x)[[1]], "text_format")[1, ], c("b", "i"))
  expect_equal(attr(header(x)[[1]], "col_rel_width"), c(1, 2))
  x <- rtf_colheader(rtf_body(tbl, page_by = "g"), text_format = c("b", "i", "u"))
  expect_equal(attr(header(x)[[1]], "text_format")[1, ], c("b", "i"))

  # but not if it has one value for the header
  x <- rtf_colheader(tbl, cell_height = 0.3, cell_justification = "l", cell_nrow = 2, text_space = 2)
  x <- rtf_body(x, page_by = "g")
  expect_equal(attr(header(x)[[1]], "cell_height"), 0.3)
  for (arg in c("cell_height", "cell_nrow", "text_space")) {
    x <- do.call(rtf_colheader, c(list(tbl), stats::setNames(list(1:3), arg)))
    expect_error(rtf_body(x, page_by = "g"), arg)
  }

  # The message has the name of the function, because rtf_body() has the same arguments
  expect_error(
    rtf_body(rtf_colheader(tbl, text_format = c("b", "i")), text_format = c("b", "", "i")),
    "`rtf_colheader()` without text: `text_format`",
    fixed = TRUE
  )
})
