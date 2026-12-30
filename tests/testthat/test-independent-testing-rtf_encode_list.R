test_that("Test case when footnote and source display in all pages", {
  m1 <- iris[1:2, ] |>
    rtf_body(as_colheader = TRUE, border_color_left = "red") |>
    rtf_title("title") |>
    rtf_source("source")
  m2 <- iris[3:4, ] |>
    rtf_body(as_colheader = TRUE)
  m3 <- iris[5:6, ] |>
    rtf_body(as_colheader = TRUE)
  m <- list(m1, m2, m3)

  attr(m1, "page")$page_title <- "all"
  attr(m1, "page")$page_footnote <- "all"
  attr(m1, "page")$page_source <- "all"

  attr(m2, "page")$page_title <- "all"
  attr(m2, "page")$page_footnote <- "all"
  attr(m2, "page")$page_source <- "all"

  attr(m3, "page")$page_title <- "all"
  attr(m3, "page")$page_footnote <- "all"
  attr(m3, "page")$page_source <- "all"

  m_out <- m |>
    rtf_encode_list()

  expect_snapshot_output(m_out)
})

test_that("Test case when page width, height, or orientation are not consistent", {
  m1 <- iris[1:2, ] |>
    rtf_body()

  m2 <- iris[3:4, ] |>
    rtf_page(width = 9) |>
    rtf_body()

  m3 <- iris[3:4, ] |>
    rtf_page(height = 10) |>
    rtf_body()

  m4 <- iris[3:4, ] |>
    rtf_page(orientation = "landscape") |>
    rtf_body()

  width_diff <- list(m1, m2)
  height_diff <- list(m1, m3)
  orientation_diff <- list(m1, m4)

  expect_error(rtf_encode_list(width_diff))
  expect_error(rtf_encode_list(height_diff))
  expect_error(rtf_encode_list(orientation_diff))
})


test_that("Test case when footnote location or source location are not consistent, page_footnote or page_source != 'last', length of list == 1", {
  m1 <- iris[1:2, ] |>
    rtf_footnote("footer 1") |>
    rtf_body()

  attr(m1, "page")$page_footnote <- "all"

  m2 <- iris[3:4, ] |>
    rtf_body()

  m3 <- iris[3:4, ] |>
    rtf_source("source") |>
    rtf_body()

  attr(m3, "page")$page_source <- "all"

  m4 <- iris[3:4, ] |>
    rtf_body()

  attr(m4, "page")$page_footnote <- "all"

  m5 <- iris[3:4, ] |>
    rtf_source("source") |>
    rtf_body()

  attr(m5, "page")$page_source <- "all"

  footnote_diff <- list(m1, m2)
  source_diff <- list(m2, m3)
  footnote_all <- list(m1, m4)
  source_all <- list(m3, m5)
  onelist <- list(m2)

  expect_error(rtf_encode_list(footnote_diff))
  expect_error(rtf_encode_list(source_diff))
  expect_error(rtf_encode_list(footnote_all))
  expect_error(rtf_encode_list(source_all))
  expect_error(rtf_encode_list(onelist))
})


test_that("Test case when having multiple footnotes or sources", {
  m1 <- iris[1:2, ] |>
    rtf_footnote("footer 1") |>
    rtf_source("source 1") |>
    rtf_body()

  m2 <- iris[3:4, ] |>
    rtf_footnote("footer 2") |>
    rtf_body()

  m3 <- iris[3:4, ] |>
    rtf_source("source 2") |>
    rtf_body()

  footnote_multi <- list(m1, m2)
  source_multi <- list(m1, m3)

  expect_message(rtf_encode_list(footnote_multi), "Only rtf_footnote in first item is used")
  expect_message(rtf_encode_list(source_multi), "Only rtf_source in first item is used")
})


test_that("Test nrow is consistent with first list", {
  m1 <- iris |>
    rtf_body()

  m2 <- iris |>
    rtf_page(
      nrow = 10,
      border_color_first = "red",
      border_color_last = "red"
    ) |>
    rtf_body()

  m3 <- iris |>
    rtf_body()

  tbl <- list(m1, m2, m3)

  n <- length(tbl)

  tbl[2:n] <- lapply(tbl[2:n], function(x) {
    attr(x, "page")$nrow <- attr(tbl[[1]], "page")$nrow
    x
  })

  attr(tbl[[2]], "page")$border_color_first

  expect_equal(attr(tbl[[2]], "page")$nrow, 40)

  m1 <- iris |>
    rtf_body()

  m2 <- iris |>
    rtf_page(
      nrow = 10,
      border_color_first = "red",
      border_color_last = "red"
    ) |>
    rtf_body()

  m3 <- iris |>
    rtf_body()

  tbl <- list(m1, m2, m3)

  n <- length(tbl)

  tbl[2:(n - 1)] <- lapply(tbl[2:(n - 1)], function(x) {
    attr(x, "page")$border_first <- NULL
    attr(x, "page")$border_last <- NULL
    attr(x, "page")$border_color_first <- NULL
    attr(x, "page")$border_color_last <- NULL
    x
  })

  expect_equal(attr(tbl[[2]], "page")$border_first, NULL)
  expect_equal(attr(tbl[[2]], "page")$border_last, NULL)
  expect_equal(attr(tbl[[2]], "page")$border_color_first, NULL)
  expect_equal(attr(tbl[[2]], "page")$border_color_last, NULL)
})


test_that("Test border_color_first, border_color_last, border_first, and nrow", {
  m1 <- iris[1:15, ] |>
    rtf_page(
      nrow = 5,
      border_color_first = "red"
    ) |>
    rtf_body()

  m2 <- iris[31:50, ] |>
    rtf_page(
      border_first = "double",
      border_last = "double"
    ) |>
    rtf_body()

  m3 <- iris[51:60, ] |>
    rtf_page(border_color_last = "red") |>
    rtf_body()

  tbl <- list(m1, m2, m3)

  tbl_out <- tbl |>
    rtf_encode_list()

  expect_snapshot_output(tbl_out)
})

test_that("Test when orientation are different in the list", {
  m1 <- iris[1:15, ] |>
    rtf_page(
      nrow = 5,
      border_color_first = "red", orientation = "landscape"
    ) |>
    rtf_body()

  m2 <- iris[31:50, ] |>
    rtf_page(
      border_first = "double",
      border_last = "double"
    ) |>
    rtf_body()

  m3 <- iris[51:60, ] |>
    rtf_page(border_color_last = "red") |>
    rtf_body()

  tbl <- list(m1, m2, m3)

  expect_error(tbl_out <- tbl |> rtf_encode_list())
})

test_that("Test case to split page", {
  m1 <- iris[1:31, ] |>
    rtf_page(
      nrow = 4,
    ) |>
    rtf_body()

  m2 <- iris[40:50, ] |>
    rtf_body()

  tbl <- list(m1, m2)

  tbl |>
    rtf_encode_list() |>
    expect_snapshot_output()
})

# Encode a list of tables with a unique value in each row, such as "a-01" for the first table
encode_id <- function(size, fun = function(tbl, i) tbl, nrow = 24) {
  tbl <- lapply(seq_along(size), function(i) {
    data.frame(id = sprintf("%s-%02d", letters[i], seq_len(size[i])), x = "x") |>
      rtf_page(nrow = nrow) |>
      fun(i) |>
      rtf_body()
  })
  rtf_encode(tbl)$body
}

extract_id <- function(x) regmatches(x, gregexpr("[a-z]-[0-9]{2}", x))[[1]]

expect_id <- function(body, size) {
  id <- lapply(seq_along(size), function(i) sprintf("%s-%02d", letters[i], seq_len(size[i])))
  expect_identical(extract_id(body), unlist(id))
}

test_that("Test each row is displayed once in a list of four or more tables", {
  # Used to stop with an error
  expect_id(encode_id(rep(20, 4)), rep(20, 4))

  # Used to lose the last table
  expect_id(encode_id(rep(30, 5)), rep(30, 5))

  # Used to repeat a table
  expect_id(encode_id(rep(6, 6), nrow = 10), rep(6, 6))
})

test_that("Test each row is displayed once if tables have different number of lines in title and header", {
  # The first table has more room in each page than the second table
  second_title <- function(tbl, i) {
    if (i == 2) rtf_title(tbl, c("Title 1", "Title 2", "Title 3")) else tbl
  }
  size <- c(30, 20, 10)
  body <- encode_id(size, second_title, nrow = 12)
  expect_id(body, size)

  page <- strsplit(body, as_rtf_new_page(), fixed = TRUE)[[1]]
  expect_true(all(lengths(lapply(page, extract_id)) <= 12))
})

test_that("Test title is displayed in each page if the first table is split", {
  title <- function(tbl, i) {
    if (i == 1) tbl <- rtf_title(tbl, "First title")
    if (i == 2) tbl <- rtf_colheader(tbl, "a | b") |> rtf_colheader("c | d")
    tbl
  }
  body <- encode_id(c(30, 5), title, nrow = 12)
  expect_id(body, c(30, 5))

  page <- strsplit(body, as_rtf_new_page(), fixed = TRUE)[[1]]
  first_table <- grepl("a-[0-9]{2}", page)
  expect_gt(sum(first_table), 1)
  expect_true(all(grepl("First title", page[first_table], fixed = TRUE)))
})

test_that("Test error message if a table with page_by needs to be split", {
  tbl <- data.frame(g = rep(c("A", "B"), each = 10), x = "x", y = "y")
  encode <- function(nrow, ...) {
    x <- tbl |>
      rtf_page(nrow = nrow) |>
      rtf_body(...)
    rtf_encode(list(x, x, x))
  }

  expect_error(encode(nrow = 30, page_by = "g"), "can not be split into two pages")

  # Tables that do not need to be split are not affected
  expect_error(encode(nrow = 80, page_by = "g"), NA)
  expect_error(encode(nrow = 30, subline_by = "g"), NA)
})
