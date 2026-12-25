long <- "The quick brown fox jumps over the lazy dog and keeps running through the forest until night"

# Lines of the table body in each page
body_line <- function(tbl, ...) {
  info <- rtf_encode(tbl, verbose = TRUE, ...)$info
  as.vector(tapply(info$nrow, info$page, sum))
}

test_that("pages with rows of more than one line are not higher than nrow", {
  tbl <- rtf_colheader(data.frame(id = 1:60, x = long), "ID | X")
  expect_equal(body_line(rtf_body(tbl)), c(38, 38, 38, 6))

  # Line breaks
  tbl$x <- "line1\nline2\nline3"
  expect_equal(body_line(rtf_body(tbl)), c(39, 39, 39, 39, 24))
  expect_equal(rtf_nline_vector(c("a\nb", "a\\line b", "a\\line\n", "a\\linebold", "", NA), 0.1, 1), c(2, 2, 3, 1, 1, 1))
  expect_equal(body_line(rtf_body(tbl[1:2, ], text_convert = FALSE)), 2)

  # The text \\line is displayed after an escaped backslash, as in encode_text()
  text <- c("a\\\\line b", "a\\\\\\line b", "\\\\\n")
  expect_equal(rtf_nline_vector(text, 0.1, 1), c(1, 2, 2))
  expect_equal(grepl("(?<!\\\\)(\\\\\\\\)*\\\\line ", encode_text(text), perl = TRUE), c(FALSE, TRUE, TRUE))

  # A part of the text is wrapped
  text <- c(long, paste0("a\n", long), paste0(long, "\n", long))
  width <- rtf_strwidth(rtf_body(data.frame(text)))
  expect_equal(rtf_nline_vector(text, width, max(width) * 0.7), c(2, 3, 4))
})

test_that("the lines of titles, footnotes, and sources are only used in their pages", {
  create <- function(n) {
    data.frame(id = seq_len(n), x = "a") |>
      rtf_title(c("T1", "T2", "T3")) |>
      rtf_body() |>
      rtf_footnote(c("f1", "f2", "f3")) |>
      rtf_source("src")
  }
  tbl <- create(90)

  expect_equal(body_line(tbl, page_title = "first", page_footnote = "first", page_source = "first"), c(32, 39, 19))
  expect_equal(body_line(tbl, page_title = "last", page_footnote = "last", page_source = "last"), c(39, 39, 12))
  expect_equal(body_line(tbl, page_title = "all", page_footnote = "all", page_source = "all"), c(32, 32, 26))

  # The default location of footnotes and sources is the last page
  expect_equal(body_line(create(32)), 32)
  expect_equal(body_line(create(35)), c(32, 3))

  short <- function(n) {
    tbl <- rtf_footnote(rtf_body(rtf_page(data.frame(id = seq_len(n)), nrow = 10)), c("f1", "f2", "f3"))
    body_line(tbl, page_footnote = "last")
  }
  expect_equal(lapply(5:9, short), list(5, 6, c(4, 3), c(5, 3), c(6, 3)))
})

test_that("the paragraph of subline_by is a line of the page", {
  tbl <- data.frame(s = "Site", t = "Trial", id = 1:60)
  expect_equal(body_line(rtf_body(tbl, subline_by = "s")), c(38, 22))
  expect_equal(body_line(rtf_body(tbl, subline_by = c("s", "t"))), c(37, 23))
})

test_that("pages are not higher than nrow", {
  skip_on_cran() # Many combinations, which need several seconds

  text <- c("a", "a", "line 1\nline 2", long)
  set.seed(1)
  for (k in 1:60) {
    n <- sample(2:40, 1)
    group <- function(p) paste("Group", cumsum(c(1, stats::runif(n - 1) < p)))
    tbl <- data.frame(s = group(0.03), a = sample(c("", long), 1), x = sample(text, n, TRUE), y = 1)
    tbl$a <- paste(tbl$s, group(0.2), tbl$a)
    location <- sample(c("first", "last", "all"), 3, TRUE)
    page_by <- if (k %% 3 > 0) "a"
    nrow <- sample(18:30, 1)

    x <- tbl |>
      rtf_page(nrow = nrow) |>
      rtf_title(c("Title 1", "Title 2")) |>
      rtf_body(
        page_by = page_by, subline_by = if (k %% 2 == 0) "s", new_page = k %% 3 == 1,
        pageby_header = k %% 5 > 0
      ) |>
      rtf_footnote(c("Footnote 1", "Footnote 2")) |>
      rtf_source("Source")
    line <- body_line(x, page_title = location[1], page_footnote = location[2], page_source = location[3])

    fixed <- list(2, 2, 1)
    line <- line + 1 + (k %% 2 == 0)
    for (i in 1:3) {
      page <- switch(location[i],
        first = 1,
        last = length(line),
        all = seq_along(line)
      )
      line[page] <- line[page] + fixed[[i]]
    }
    expect_lte(max(line), nrow)
  }
})

test_that("an error is given if a page has no line for the table body", {
  tbl <- rtf_title(rtf_page(data.frame(g = "G", id = 1:5), nrow = 2), "T")
  message <- "`nrow` is 2, but at least %d lines are required for one row of the table and title \\(1\\), "
  expect_error(rtf_encode(rtf_body(tbl)), paste0("Increase nrow in rtf_page.*", sprintf(message, 3), "column header \\(1\\)"))
  expect_error(rtf_encode(rtf_body(tbl, page_by = "g")), paste0(sprintf(message, 4), "column header \\(1\\), page_by header \\(1\\)"))
})

test_that("the last row of the table has the border border_last", {
  last_border <- function(n, footnote, source = FALSE) {
    tbl <- rtf_footnote(rtf_body(data.frame(id = seq_len(n))), "f")
    if (source) tbl <- rtf_source(tbl, "s", as_table = TRUE)
    body <- rtf_encode(tbl, page_footnote = footnote, page_source = footnote)$body
    row <- regmatches(body, gregexpr("clbrdrb(\\\\brdr[a-z]+)", body))[[1]]
    list(utils::tail(row, 1), sum(row == "clbrdrb\\brdrdb"))
  }

  for (n in c(5, 60)) {
    for (footnote in c("first", "last", "all")) {
      expect_equal(last_border(n, footnote), list("clbrdrb\\brdrdb", 1))
      expect_equal(last_border(n, footnote, source = TRUE), list("clbrdrb\\brdrdb", 1))
    }
  }
})

test_that("the warning of rows_per_page uses all lines of a page", {
  message <- "Page 1 defined by rows_per_page has more lines than nrow"

  # A page_by row with more than one line
  tbl <- rtf_page(data.frame(g = paste(rep("section", 100), collapse = " "), x = 1:2), nrow = 4)
  expect_warning(rtf_encode(rtf_body(tbl, page_by = "g", rows_per_page = 2)), message)

  # The paragraph of subline_by
  tbl <- data.frame(site = "A", x = 1:3)
  subline <- function(nrow) rtf_encode(rtf_body(rtf_page(tbl, nrow = nrow), subline_by = "site", rows_per_page = 3))
  expect_warning(subline(4), message)
  expect_silent(subline(5))
})

test_that("a table with one row uses the space of a page that is first and last", {
  tbl <- rtf_source(rtf_footnote(rtf_body(rtf_title(rtf_page(data.frame(id = 1), nrow = 5), "Title")), "Footnote"), "Source")
  encode <- function(x, nrow, n = 1) {
    attr(x, "page")$nrow <- nrow
    body_line(x, page_title = "first", page_footnote = "last", page_source = "last")
  }
  expect_equal(encode(tbl, 5), 1)
  expect_error(encode(tbl, 4), "at least 5 lines are required")

  # A table with two rows can have the title and the footnote in different pages
  tbl <- rtf_source(rtf_footnote(rtf_body(rtf_title(rtf_page(data.frame(id = 1:2), nrow = 5), "Title")), "Footnote"), "Source")
  expect_equal(encode(tbl, 4), c(1, 1))
})

test_that("an empty line of a title is a line of the page", {
  tbl <- rtf_body(data.frame(id = 1:60))
  expect_equal(body_line(rtf_title(tbl, c("Title", "", "Subtitle"))), c(36, 24))
  expect_equal(body_line(rtf_title(tbl, c("Title", "Second", "Subtitle"))), c(36, 24))
})

test_that("cell_nrow is the number of lines of a footnote, source, and column header", {
  tbl <- rtf_page(data.frame(id = 1:30), nrow = 12)
  body <- rtf_body(tbl)
  line <- function(x) attr(rtf_nrow(x), "rtf_nrow_meta")

  for (as_table in c(TRUE, FALSE)) {
    expect_equal(line(rtf_footnote(body, "Footnote", as_table = as_table))$footnote, 1)
    expect_equal(line(rtf_footnote(body, "Footnote", as_table = as_table, cell_nrow = 3))$footnote, 3)
    expect_equal(line(rtf_source(body, "Source", as_table = as_table, cell_nrow = 2))$source, 2)
  }
  expect_equal(line(rtf_body(rtf_colheader(tbl, "ID", cell_nrow = 4)))$col_header, 4)

  # The lines are used for the page breaks
  expect_equal(
    body_line(rtf_footnote(body, "Footnote", cell_nrow = 3), page_footnote = "all"),
    c(8, 8, 8, 6)
  )
  expect_equal(body_line(rtf_body(rtf_colheader(tbl, "ID", cell_nrow = 4))), c(8, 8, 8, 6))

  for (value in list(-3, 0, 1.5, NA_real_, Inf)) {
    expect_error(rtf_footnote(body, "Footnote", cell_nrow = value), "`cell_nrow` must be a positive whole number")
    expect_error(rtf_source(body, "Source", cell_nrow = value), "`cell_nrow` must be a positive whole number")
    expect_error(rtf_body(tbl, cell_nrow = value), "`cell_nrow` must be a positive whole number")
    expect_error(rtf_colheader(tbl, "ID", cell_nrow = value), "`cell_nrow` must be a positive whole number")
  }
  expect_error(rtf_footnote(body, "Footnote", cell_nrow = "2"), "`cell_nrow`: The argument type did not match")
  expect_error(rtf_body(tbl, cell_nrow = 1:2), "`cell_nrow` must have length 1 or 30 (one value for each row); got length 2", fixed = TRUE)
  expect_error(rtf_source(body, "Source", cell_nrow = 1:2), "`cell_nrow` must have length 1; got length 2", fixed = TRUE)

  # The RTF code does not have the number of lines
  rtf <- function(...) rtf_encode(rtf_footnote(rtf_body(data.frame(id = 1)), "Footnote", ...))
  expect_equal(rtf(cell_nrow = 2), rtf())
})
