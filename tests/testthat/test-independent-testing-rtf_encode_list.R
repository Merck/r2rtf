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

  expect_snapshot_rtf(m_out)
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

  expect_error(rtf_encode_list(footnote_diff))
  expect_error(rtf_encode_list(source_diff))
  expect_error(rtf_encode_list(footnote_all))
  expect_error(rtf_encode_list(source_all))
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

  expect_snapshot_rtf(tbl_out)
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
    expect_snapshot_rtf()
})

# Text of the pages, without RTF code: the rows of a table are "r1x01", and so on
list_pages <- function(tbl) {
  body <- paste(rtf_encode(tbl)$body, collapse = "\n")
  strsplit(body, "\\page{", fixed = TRUE)[[1]]
}
list_rows <- function(page) regmatches(page, gregexpr("r[0-9]x[0-9]{2}", page))
list_line <- function(page) lengths(regmatches(page, gregexpr("\\intbl\\row", page, fixed = TRUE)))
list_table <- function(i, n, nrow = 10, ...) {
  tbl <- data.frame(g = "Group", id = sprintf("r%dx%02d", i, seq_len(n)))
  rtf_body(rtf_page(tbl, nrow = nrow), ...)
}

test_that("all rows of a list of tables are displayed once", {
  skip_on_cran() # Many combinations, which need several seconds

  set.seed(1)
  for (k in 1:60) {
    nrow <- sample(8:15, 1)
    n <- sample(1:30, sample(2:4, 1), replace = TRUE)
    tbl <- lapply(seq_along(n), function(i) {
      list_table(i, n[i], nrow, page_by = if (stats::runif(1) < 0.4) "g")
    })
    if (k %% 2 == 0) tbl[[1]] <- rtf_footnote(tbl[[1]], "Footnote")

    page <- list_pages(tbl)
    rows <- unlist(lapply(seq_along(n), function(i) sprintf("r%dx%02d", i, seq_len(n[i]))))
    expect_equal(unlist(list_rows(page)), rows)
    expect_lte(max(list_line(page)), nrow)
  }
})

test_that("a table of a list starts below the table before it", {
  # A column header, and at least one row
  layout <- function(...) lengths(list_rows(list_pages(list(...))))
  expect_equal(layout(list_table(1, 4), list_table(2, 4)), 8)
  expect_equal(layout(list_table(1, 7), list_table(2, 9)), c(8, 8))
  expect_equal(layout(list_table(1, 8), list_table(2, 9)), c(8, 9))
  expect_equal(layout(list_table(1, 2), list_table(2, 25), list_table(3, 3)), c(8, 9, 9, 4))

  # The footnote is below the last table
  expect_equal(layout(rtf_footnote(list_table(1, 4), "Footnote"), list_table(2, 4)), c(5, 3))

  # The footnote and source of a table between two tables are lines of its page
  two <- rtf_source(rtf_footnote(list_table(2, 2), "Footnote"), "Source")
  expect_equal(suppressMessages(layout(list_table(1, 2), two, list_table(3, 8))), c(5, 7))

  # A section of new_page and subline_by starts a new page
  expect_equal(layout(list_table(1, 2), list_table(2, 2, page_by = "g", new_page = TRUE), list_table(3, 2)), c(2, 4))
  expect_equal(layout(list_table(1, 2), list_table(2, 2, subline_by = "g"), list_table(3, 2)), c(2, 4))
})

test_that("the titles of a list of tables are displayed", {
  title <- function(...) {
    page <- list_pages(list(...))
    unname(regmatches(page, gregexpr("Title [0-9]", page)))
  }
  one <- rtf_title(list_table(1, 3), "Title 1")

  # The same title is not repeated below the first table if the second table continues
  expect_equal(title(one, rtf_title(list_table(2, 12), "Title 1")), list("Title 1", "Title 1"))
  expect_equal(title(one, rtf_title(list_table(2, 11), "Title 2")), list(c("Title 1", "Title 2"), "Title 2"))
  # A table without title has the title of the table before it
  expect_equal(title(one, list_table(2, 12)), list("Title 1", "Title 1"))

  # The title above the third table is that of the second table, if it has one
  two <- rtf_title(list_table(2, 1), "Title 2")
  three <- rtf_title(list_table(3, 9), "Title 2")
  expect_equal(title(one, two, three), list(c("Title 1", "Title 2"), "Title 2"))
  three <- rtf_title(list_table(3, 9), "Title 1")
  expect_equal(title(one, list_table(2, 1), three), list("Title 1", "Title 1"))

  # There is only space for the column header and first row without the title
  one <- rtf_title(list_table(1, 6), "Title 1")
  page <- list_pages(list(one, rtf_title(list_table(2, 9), "Title 1")))
  expect_equal(lengths(list_rows(page)), c(7, 8))
  expect_equal(title(one, rtf_title(list_table(2, 9), "Title 1")), list("Title 1", "Title 1"))
})

test_that("page numbers of a list of tables are those of the document", {
  tbl <- list(
    rtf_title(list_table(1, 10), "Page \\pagenumber_hardcoding of \\totalpage"),
    rtf_title(list_table(2, 10), "Page \\pagenumber_hardcoding of \\totalpage")
  )
  page <- list_pages(tbl)
  number <- regmatches(page, regexpr("Page [0-9]+ of [0-9]+", page))
  expect_equal(number, paste("Page", seq_along(page), "of", length(page)))
})

test_that("titles and sublines of a list of tables are lines of each page", {
  skip_on_cran() # Many combinations, which need several seconds

  table <- function(i, n, title = NULL, subline = NULL) {
    tbl <- list_table(i, n)
    if (!is.null(title)) tbl <- rtf_title(tbl, title)
    if (!is.null(subline)) tbl <- rtf_subline(tbl, subline)
    tbl
  }
  # Table rows, titles, and sublines in each page
  page_line <- function(...) {
    page <- list_pages(list(...))
    list_line(page) + lengths(regmatches(page, gregexpr("Title|Subline", page)))
  }
  layout <- function(...) lengths(list_rows(list_pages(list(...))))

  # The title and subline of the first table are in all pages
  expect_equal(layout(table(1, 3, "Title", "Subline"), table(2, 12)), c(6, 7, 2))
  expect_equal(page_line(table(1, 3, "Title", "Subline"), table(2, 12)), c(10, 10, 5))

  # The second table has its own title
  expect_equal(page_line(table(1, 3, "Title A"), table(2, 12, "Title B")), c(10, 10, 3))

  set.seed(2)
  for (k in 1:40) {
    tbl <- lapply(1:3, function(i) {
      table(i, sample(12, 1), if (stats::runif(1) < 0.6) sample(c("Title A", "Title B"), 1), if (stats::runif(1) < 0.3) "Subline")
    })
    expect_lte(max(do.call(page_line, tbl)), 10)
  }
})

test_that("the same title of a list of tables is displayed once in a page", {
  title <- function(...) {
    page <- list_pages(list(...))
    lengths(regmatches(page, gregexpr("Title", page)))
  }
  tbl <- data.frame(id = 1:2)

  one <- rtf_body(rtf_title(rtf_page(tbl, col_width = 6), "Title"))
  expect_equal(title(one, one), 1)
  # The attributes that create the title are different, but not its RTF code
  expect_equal(title(one, rtf_body(rtf_title(rtf_page(tbl, col_width = 5), "Title"))), 1)
  expect_equal(title(one, rtf_page(rtf_body(rtf_title(tbl, "Title", text_font_size = 12L)), col_width = 6)), 1)
  expect_equal(title(one, rtf_body(rtf_title(tbl, "Title", text_font_size = 10))), 2)

  # The same title can have more lines in a table with other margins
  text <- paste(rep("Title", 25), collapse = " ")
  create <- function(margin) {
    rtf_body(rtf_title(rtf_page(data.frame(id = 1), margin = c(margin, margin, 1, 1, 1, 1), col_width = 6), text), as_colheader = FALSE)
  }
  line <- function(tbl) attr(rtf_nrow(tbl), "rtf_nrow_meta")$title
  tbl <- list(create(0.5), create(3.2))
  expect_equal(vapply(tbl, line, numeric(1)), c(2, 5))
  expect_length(list_pages(tbl), 1)
})

test_that("a list with one table is the same as the table", {
  tbl <- rtf_footnote(rtf_title(list_table(1, 12), "Title"), "Footnote")
  expect_equal(rtf_encode(list(tbl), page_title = "first"), rtf_encode(tbl, page_title = "first"))
})

test_that("a list can have tables without rows", {
  empty <- function(i, ...) {
    tbl <- list_table(i, 1, ...)
    names <- names(tbl)
    page <- attr(tbl, "page")
    rtf_body(rtf_page(as.data.frame(tbl)[0, ], nrow = page$nrow), ...)
  }
  line <- function(...) list_line(list_pages(list(...)))

  expect_equal(line(list_table(1, 3), empty(2), list_table(3, 2)), 4 + 1 + 3)
  # The column header does not fit in the first page
  expect_equal(line(list_table(1, 8), empty(2)), 10)
  expect_equal(line(list_table(1, 9), empty(2)), c(10, 1))

  # A table without rows and column header is not displayed, but its title and footnote
  first <- rtf_footnote(rtf_title(empty(1, as_colheader = FALSE), "Title 1"), "Footnote")
  last <- empty(3, as_colheader = FALSE)
  expect_equal(
    rtf_encode(list(first, list_table(2, 12), last)),
    rtf_encode(rtf_footnote(rtf_title(list_table(2, 12), "Title 1"), "Footnote"))
  )
  expect_equal(rtf_encode(list(last, last)), rtf_encode(last))

  # A subline without rows is no line
  data <- data.frame(g = "G", x = 1:20)
  x <- rtf_body(rtf_page(data[0, ], nrow = 10), subline_by = "g")
  expect_equal(expect_silent(line(x, rtf_body(rtf_page(data, nrow = 10)))), c(10, 10, 4))
  expect_equal(line(rtf_body(rtf_page(data[1:2, ], nrow = 10)), x, rtf_body(rtf_page(data, nrow = 10)))[1], 3)

  # The next table keeps the components that the table without rows does not have
  one <- data.frame(id = 1:2) |>
    rtf_page(col_width = 4, border_last = "single", use_i18n = TRUE) |>
    rtf_page_header("Header") |>
    rtf_page_footer("Footer") |>
    rtf_title("Title") |>
    rtf_body() |>
    rtf_footnote("Footnote") |>
    rtf_source("Source")
  empty_table <- rtf_body(data[0, ], as_colheader = FALSE)
  expect_equal(rtf_encode(list(empty_table, one)), rtf_encode(one))
  expect_match(rtf_encode(list(rtf_footnote(empty_table, "First"), one))$body, "First", fixed = TRUE)

  # The document has a color table for the border color of the first table
  border <- rtf_body(rtf_page(data[0, ], border_color_first = "red"), as_colheader = FALSE)
  x <- rtf_encode(list(border, empty_table, list_table(1, 2)))
  expect_match(x$start, "\\colortbl", fixed = TRUE)
  expect_match(x$body, paste0("\\brdrcf", which(colors() == "red")), fixed = TRUE)
  expect_false(grepl("colortbl", rtf_encode(list(empty_table, list_table(1, 2)))$start, fixed = TRUE))

  # A table without rtf_body() is an error at each position
  message <- function(i) paste0("`tbl[[", i, "]]` has no table body; call `rtf_body()` before `rtf_encode()`")
  expect_error(rtf_encode(list(one, data[0, ])), message(2), fixed = TRUE)
  expect_error(rtf_encode(list(data[0, ], one)), message(1), fixed = TRUE)
  expect_error(rtf_encode(list(empty_table, one, data)), message(3), fixed = TRUE)
})

test_that("a list of tables has one page header and one page footer", {
  one <- list_table(1, 20)
  two <- list_table(2, 20)
  count <- function(text, x) lengths(regmatches(x, gregexpr(text, x, fixed = TRUE)))

  header <- "Page \\pagenumber_hardcoding of \\totalpage"
  for (tbl in list(
    list(rtf_page_header(one, header), two),
    list(one, rtf_page_header(two, header)),
    list(rtf_page_header(one, header), rtf_page_header(two, header))
  )) {
    x <- rtf_encode(tbl)$body
    expect_equal(count("{\\header", x), 1)
    expect_true(startsWith(x, "{\\header"))
    expect_equal(count(paste("Page \\chpgn  of", count("\\page{", x) + 1), x), 1)
    expect_equal(count("\\pgnrestart", x), 1)
  }

  expect_error(rtf_encode(list(rtf_page_header(one, "A"), rtf_page_header(two, "B"))), "Page header must have the same text")
  expect_error(rtf_encode(list(rtf_page_footer(one, "A"), rtf_page_footer(two, "B"))), "Page footer must have the same text")

  # Also for a table that is not displayed
  empty <- rtf_body(data.frame(a = character()), as_colheader = FALSE)
  expect_error(rtf_encode(list(rtf_page_header(empty, "A"), rtf_page_header(one, "B"), two)), "Page header must")
  for (tbl in list(list(one, rtf_page_header(empty, "A"), two), list(rtf_page_header(empty, "A"), one))) {
    expect_equal(count("{\\header", rtf_encode(tbl)$body), 1)
  }
})
