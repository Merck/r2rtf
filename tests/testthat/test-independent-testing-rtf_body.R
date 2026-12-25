# Build Temporary dataset for use in testing
testdat <- iris[1:100, ]

# Check Temporary dataset attributes
testdatatt <- attributes(testdat)


test_that("case when as_colheader equals to NULL", {
  # Check case when as_colheader equals to ""

  expect_error(
    rtf_body(
      tbl = testdat,
      as_colheader = ""
    ),
    "The argument type did not match: logical"
  )

  # Check case when as_colheader equals to NULL

  expect_error(
    rtf_body(
      tbl = testdat,
      as_colheader = NULL
    ),
    "`as_colheader` can not be NULL"
  )
})

test_that("Column relative width", {
  # Check case when col_rel_width equals to ""

  expect_error(
    rtf_body(
      tbl = testdat,
      col_rel_width = ""
    ),
    "The argument type did not match: integer/numeric"
  )

  # Check col_rel_width attributes

  testdat2 <- testdat |>
    rtf_body(col_rel_width = c(1, 2, 3, 4, 5))

  expect_identical(
    attributes(testdat2)$col_rel_width,
    c(1, 2, 3, 4, 5)
  )
})

test_that("border type and color", {
  # Check border type and color attributes defaults

  testdat2 <- testdat |>
    rtf_body()

  expect_identical(
    attributes(testdat2)$border_left[50, 1:5],
    rep(c("single"), 5)
  )

  expect_identical(
    attributes(testdat2)$border_right[35, 1:5],
    rep(c("single"), 5)
  )

  expect_identical(
    attributes(testdat2)$border_top[1, 1:5],
    rep(c(""), 5)
  )

  expect_identical(
    attributes(testdat2)$border_bottom[100, 1:5],
    rep(c(""), 5)
  )

  expect_identical(
    attributes(testdat2)$border_first[1, 1:5],
    rep(c("single"), 5)
  )

  expect_identical(
    attributes(testdat2)$border_last[100, 1:5],
    rep(c("single"), 5)
  )

  expect_identical(
    attributes(testdat2)$border_color_left[50, 1:5],
    rep(c(NULL), 5)
  )

  expect_identical(
    attributes(testdat2)$border_color_right[35, 1:5],
    rep(c(NULL), 5)
  )

  expect_identical(
    attributes(testdat2)$border_color_top[1, 1:5],
    rep(c(NULL), 5)
  )

  expect_identical(
    attributes(testdat2)$border_color_bottom[100, 1:5],
    rep(c(NULL), 5)
  )

  expect_identical(
    attributes(testdat2)$border_color_first[1, 1:5],
    rep(c(NULL), 5)
  )

  expect_identical(
    attributes(testdat2)$border_color_last[100, 1:5],
    rep(c(NULL), 5)
  )

  # Check commonly used border type and color attributes formats

  testdat2 <- testdat |>
    rtf_body(
      border_left = c(
        "",
        "single",
        "double",
        "double",
        "dash"
      ),
      border_right = c(
        "dot",
        "dot dash",
        "double",
        "dash",
        "double"
      ),
      border_color_left = c(
        "white",
        "red",
        "blue",
        "green",
        "yellow"
      ),
      border_color_right = c(
        "brown",
        "violet",
        "bisque",
        "black",
        "cyan"
      ),
      border_color_top = c(
        "cadetblue",
        "darkblue",
        "violetred",
        "yellowgreen",
        "skyblue"
      ),
      border_color_bottom = c(
        "salmon",
        "sienna",
        "pink",
        "plum",
        "purple"
      ),
      border_color_first = c(
        "orange",
        "navy",
        "mintcream",
        "orchid",
        "magenta"
      ),
      border_color_last = c(
        "linen",
        "ivory",
        "khaki",
        "lavender",
        "indianred"
      )
    )

  expect_identical(
    attributes(testdat2)$border_color_left[50, 1:5],
    c("white", "red", "blue", "green", "yellow")
  )

  expect_identical(
    attributes(testdat2)$border_color_right[35, 1:5],
    c("brown", "violet", "bisque", "black", "cyan")
  )

  expect_identical(
    attributes(testdat2)$border_color_top[1, 1:5],
    c("cadetblue", "darkblue", "violetred", "yellowgreen", "skyblue")
  )

  expect_identical(
    attributes(testdat2)$border_color_bottom[100, 1:5],
    c("salmon", "sienna", "pink", "plum", "purple")
  )

  expect_identical(
    attributes(testdat2)$border_color_first[1, 1:5],
    c("orange", "navy", "mintcream", "orchid", "magenta")
  )

  expect_identical(
    attributes(testdat2)$border_color_last[100, 1:5],
    c("linen", "ivory", "khaki", "lavender", "indianred")
  )
})

test_that("cell justification and height", {
  # Check cell justification and height attribute default

  testdat2 <- testdat |>
    rtf_body()

  expect_identical(attributes(testdat2)$cell_justification, "c")

  expect_identical(attributes(testdat2)$cell_height, 0.15)

  testdat2 <- testdat[1:2, ] |>
    rtf_body(
      cell_justification = "r",
      cell_height = 2
    )

  expect_identical(attributes(testdat2)$cell_justification, "r")

  expect_identical(attributes(testdat2)$cell_height, 2)
})

test_that("text type", {
  # Check text attributes default

  testdat2 <- testdat |>
    rtf_body()

  expect_identical(attributes(testdat2)$text_justification[35, 1:5], rep(c("c"), 5))

  expect_identical(attributes(testdat2)$text_font[50, 1:5], rep(c(1), 5))

  expect_identical(attributes(testdat2)$text_font_size[100, 1:5], rep(c(9), 5))

  expect_null(attributes(testdat2)$text_format)

  expect_null(attributes(testdat2)$text_color)

  expect_null(attributes(testdat2)$text_background_color)

  expect_identical(attributes(testdat2)$text_space_before, 15)

  expect_identical(attributes(testdat2)$text_space_after, 15)


  testdat2 <- testdat[1:2, ] |>
    rtf_body(
      text_justification = c("l", "c", "r", "d", "j", "l", "c", "r", "d", "j"),
      text_font = c(1, 2, 3, 3, 2, 1, 2, 1, 3, 1),
      text_font_size = c(1, 2, 5, 10, 20, 30, 40, 50, 60, 100),
      text_format = c("", "b", "i", "u", "s", "ub", "ib", "sb", "^", ""),
      text_color = c(
        "white", "red", "blue", "green", "yellow",
        "cadetblue", "darkblue", "violetred",
        "yellowgreen", "skyblue"
      ),
      text_background_color = c(
        "salmon", "sienna", "pink", "plum",
        "purple", "orange", "navy", "mintcream",
        "orchid", "magenta"
      ),
      text_space_before = c(1, 2, 3, 10, 1.56, 7.23, 4.5, 6.986, 100, 3.23),
      text_space_after = c(3.25, 1.235, 1.852, 187, 38, 1.45, 2, 8, 100, 0.12)
    )

  expect_identical(
    attributes(testdat2)$text_justification[1, 1:5],
    c("l", "c", "r", "d", "j")
  )

  expect_identical(
    attributes(testdat2)$text_font[2, 1:5],
    c(1, 2, 1, 3, 1)
  )

  expect_identical(
    attributes(testdat2)$text_font_size[1, 1:5],
    c(1, 2, 5, 10, 20)
  )

  expect_identical(
    attributes(testdat2)$text_format[2, 1:5],
    c("ub", "ib", "sb", "^", "")
  )

  expect_identical(
    attributes(testdat2)$text_color[1, 1:5],
    c("white", "red", "blue", "green", "yellow")
  )

  expect_identical(
    attributes(testdat2)$text_background_color[2, 1:5],
    c("orange", "navy", "mintcream", "orchid", "magenta")
  )

  expect_identical(
    attributes(testdat2)$text_space_before[1:5],
    c(1, 2, 3, 10, 1.56)
  )

  expect_identical(
    attributes(testdat2)$text_space_after[6:10],
    c(1.45, 2, 8, 100, 0.12)
  )
})


test_that("Case for subline_by", {
  tbl <- iris[c(1:2, 51:52), ] |>
    rtf_body(
      subline_by = c("Species")
    )

  expect_identical(
    data.frame(attributes(tbl)$rtf_by_subline_row),
    data.frame(x = unique(tbl$Species))
  )

  expect_identical(
    attr(attr(tbl, "rtf_by_subline_row"), "border_top"),
    matrix("", nrow = 2, ncol = 1)
  )

  expect_identical(
    attributes(attr(tbl, "rtf_by_subline_row"))$border_bottom,
    matrix("", nrow = 2, ncol = 1)
  )
})


test_that("Case for page_by", {
  tbl0 <- iris[c(1:2, 51:52), ] |>
    rtf_body(
      page_by = c("Species")
    )

  expect_identical(
    data.frame(attributes(tbl0)$rtf_pageby_row),
    data.frame(x = unique(tbl0$Species))
  )
})


test_that("Case for using subline_by and page_by together", {
  tbl1 <- iris[c(1:4, 51:54), 3:5] |>
    dplyr::mutate(s2 = paste0(Species, 1:2), s3 = s2) |>
    dplyr::arrange(Species, s2) |>
    rtf_body(
      subline_by = "Species",
      page_by = "s2"
    )

  expect_identical(
    data.frame(attributes(tbl1)$rtf_by_subline_row),
    data.frame(x = unique(tbl1$Species))
  )

  expect_identical(
    data.frame(attributes(tbl1)$rtf_pageby_row),
    data.frame(x = unique(tbl1$s2))
  )

  expect_identical(
    attr(attr(tbl1, "rtf_by_subline_row"), "border_top"),
    matrix("", nrow = 2, ncol = 1)
  )

  expect_identical(
    attributes(attr(tbl1, "rtf_by_subline_row"))$border_bottom,
    matrix("", nrow = 2, ncol = 1)
  )
})

test_that("Case for using subline_by and page_by with pageby_row = 'first_row'", {
  tbl2 <- iris[c(1:4, 51:54), 3:5] |>
    dplyr::mutate(s2 = paste0(Species, 1:2), s3 = s2) |>
    dplyr::arrange(Species, s2) |>
    rtf_body(
      subline_by = "Species",
      page_by = "s2",
      pageby_row = "first_row"
    )

  pageby_exp <- data.frame(tbl2[c(1, 3, 5, 7), c(1:2, 5)])
  colnames(pageby_exp) <- paste("s2", colnames(pageby_exp), sep = ".")

  expect_identical(
    data.frame(attributes(tbl2)$rtf_by_subline_row),
    data.frame(x = unique(tbl2$Species))
  )

  expect_identical(
    data.frame(attributes(tbl2)$rtf_pageby_row),
    pageby_exp
  )

  expect_identical(
    attr(attr(tbl2, "rtf_by_subline_row"), "border_top"),
    matrix("", nrow = 2, ncol = 1)
  )

  expect_identical(
    attributes(attr(tbl2, "rtf_by_subline_row"))$border_bottom,
    matrix("", nrow = 2, ncol = 1)
  )
})

# Rows in each page: "S" is a page_by (section) row and "d" is a data row
rows_layout <- function(tbl) {
  info <- rtf_encode(tbl, verbose = TRUE)$info
  pageby <- if (is.null(info$pageby)) rep(FALSE, nrow(info)) else info$pageby
  as.vector(tapply(ifelse(pageby, "S", "d"), info$page, paste, collapse = ""))
}

rows_data <- data.frame(
  site = rep(c("s1", "s2"), c(7, 4)),
  trt = rep(c("a", "b", "c"), c(3, 4, 4)),
  x = 1:11
)

test_that("rows_per_page defines number of rows in each page", {
  layout <- function(...) rows_layout(rtf_body(rows_data["x"], ...))

  expect_equal(layout(rows_per_page = c(5, 6)), c("ddddd", "dddddd"))

  # The last value is used for all remaining pages
  expect_equal(layout(rows_per_page = 4), c("dddd", "dddd", "ddd"))
  expect_equal(layout(rows_per_page = c(2, 4)), c("dd", "dddd", "dddd", "d"))

  # More rows than the table
  expect_equal(layout(rows_per_page = c(5, 20)), c("ddddd", "dddddd"))
  expect_equal(layout(rows_per_page = 100), "ddddddddddd")

  # Each row is in the expected page
  rtf <- rtf_encode(rtf_body(rows_data["x"], rows_per_page = c(5, 6)), verbose = TRUE)
  expect_length(rtf$body, 2)
  expect_match(rtf$body[[1]], "{\\f0 5}", fixed = TRUE)
  expect_no_match(rtf$body[[1]], "{\\f0 6}", fixed = TRUE)
  expect_match(rtf$body[[2]], "{\\f0 6}", fixed = TRUE)
})

test_that("rows_per_page works with page_by, subline_by and group_by", {
  # Section rows are not counted, and are repeated in the next page
  one <- rtf_body(rows_data[-1], page_by = "trt", rows_per_page = c(5, 6))
  expect_equal(rows_layout(one), c("SdddSdd", "SddSdddd"))

  two <- rtf_body(rows_data, page_by = c("site", "trt"), rows_per_page = c(5, 6))
  expect_equal(rows_layout(two), c("SSdddSdd", "SSddSSdddd"))

  # The first row of a section is displayed as the section row
  first_row <- rtf_body(rows_data[-1], page_by = "trt", pageby_row = "first_row", rows_per_page = c(5, 6))
  expect_equal(rows_layout(first_row), c("SddSddd", "Sddd"))

  # A page also ends at the end of a section
  new_page <- rtf_body(rows_data[-1], page_by = "trt", new_page = TRUE, rows_per_page = c(5, 2))
  expect_equal(rows_layout(new_page), c("Sddd", "Sdd", "Sdd", "Sdd", "Sdd"))

  subline <- rtf_body(rows_data[-2], subline_by = "site", rows_per_page = c(5, 6))
  expect_equal(rows_layout(subline), c("ddddd", "dd", "dddd"))

  subline <- rtf_body(rows_data, subline_by = "site", page_by = "trt", rows_per_page = c(5, 6))
  expect_equal(rows_layout(subline), c("SdddSdd", "Sdd", "Sdddd"))

  # Repeated records are displayed again in the first row of each page
  group <- rtf_encode(rtf_body(rows_data[-1], group_by = "trt", rows_per_page = c(5, 6)), verbose = TRUE)
  expect_equal(as.vector(lengths(regmatches(group$body, gregexpr("{\\f0 b}", group$body, fixed = TRUE)))), c(1, 1))
})

test_that("rows_per_page is not changed by nrow and footnotes", {
  layout <- function(nrow, footnote, ...) {
    rows_data[-1] |>
      rtf_page(nrow = nrow) |>
      rtf_body(rows_per_page = c(9, 2), ...) |>
      rtf_footnote(paste("Footnote", seq_len(footnote))) |>
      rows_layout()
  }

  # Page 1 has 1 column header and 9 rows. Page 2 has 1 column header, 2 rows and 3 footnotes
  expect_no_warning(page <- layout(nrow = 10, footnote = 3))
  expect_equal(page, c("ddddddddd", "dd"))

  expect_warning(page <- layout(nrow = 9, footnote = 3), "Page 1 defined by rows_per_page has more lines than nrow")
  expect_equal(page, c("ddddddddd", "dd"))

  expect_warning(page <- layout(nrow = 10, footnote = 8), "Page 2 defined by rows_per_page")
  expect_equal(page, c("ddddddddd", "dd"))

  expect_warning(page <- layout(nrow = 6, footnote = 3, page_by = "trt"), "Page 1, 2 defined by rows_per_page")
  expect_equal(page, c("SdddSddddSdd", "Sdd"))
})

test_that("rows_per_page input is checked", {
  for (x in list(0, -1, 1.5, NA_real_, Inf, numeric(0))) {
    expect_error(rtf_body(rows_data, rows_per_page = x), "rows_per_page must be positive whole numbers")
  }
  expect_error(rtf_body(rows_data, rows_per_page = "5"))

  tbl <- rtf_body(rows_data["x"])
  expect_error(
    rtf_encode(list(tbl, rtf_body(rows_data["x"], rows_per_page = 5))),
    "rows_per_page in rtf_body is not supported in list"
  )
})

test_that("rows_per_page does not count section rows with pageby_row = 'first_row'", {
  # The table body has 2, 3 and 3 rows after the first row of each section is moved to a section row
  first_row <- function(rows_per_page, ...) {
    rtf_body(rows_data[-1], page_by = "trt", pageby_row = "first_row", rows_per_page = rows_per_page, ...)
  }

  expect_equal(rows_layout(first_row(c(1, 5))), c("Sd", "SdSdddSd", "Sdd"))
  expect_equal(rows_layout(first_row(c(3, 1, 7))), c("SddSd", "Sd", "SdSddd"))
  expect_equal(rows_layout(first_row(c(4, 7))), c("SddSdd", "SdSddd"))
  expect_equal(rows_layout(first_row(1)), rep("Sd", 8))
  expect_equal(rows_layout(first_row(2, new_page = TRUE)), c("Sdd", "Sdd", "Sd", "Sdd", "Sd"))

  # Page numbers are contiguous
  for (x in list(1, c(1, 5), c(3, 1, 7), c(4, 7))) {
    page <- unique(rtf_encode(first_row(x), verbose = TRUE)$info$page)
    expect_equal(page, seq_along(page))
  }
})

test_that("rows_per_page does not stop if nrow is small", {
  layout <- function(...) {
    rows_data[-1] |>
      rtf_page(nrow = 5) |>
      rtf_body(rows_per_page = c(5, 6), ...) |>
      rtf_footnote(paste("Footnote", 1:4)) |>
      rows_layout()
  }

  expect_warning(page <- layout(), "Page 1, 2 defined by rows_per_page")
  expect_equal(page, c("ddddd", "dddddd"))
  expect_warning(page <- layout(page_by = "trt"), "Page 1, 2 defined by rows_per_page")
  expect_equal(page, c("SdddSdd", "SddSdddd"))
})

test_that("rows_per_page warning uses the lines displayed in each page", {
  # Check there is no warning if nrow is the number of lines in the longest page, and there is
  # a warning for that page if nrow is one line less
  expect_line <- function(data, line, page, ..., encode = list(), add = identity) {
    encode_nrow <- function(nrow) {
      tbl <- add(rtf_body(rtf_page(data, nrow = nrow), ...))
      do.call(rtf_encode, c(list(tbl), encode))
    }
    expect_no_warning(encode_nrow(line))
    expect_warning(encode_nrow(line - 1), paste0("^Page ", page, " defined by rows_per_page"))
  }

  # Lines in each page with 1 column header: 8, 9
  expect_line(rows_data[-1], 9, "2", page_by = "trt", rows_per_page = c(5, 6))

  # Page by header is not repeated: 9, 7
  expect_line(rows_data[-1], 9, "1", page_by = "trt", rows_per_page = c(6, 5), pageby_header = FALSE)

  # Each page starts with a section: 5, 6, 6
  expect_line(rows_data[-1], 6, "2, 3", page_by = "trt", new_page = TRUE, rows_per_page = 5)

  # Two page_by variables: 9, 11 and 6, 13
  expect_line(rows_data, 11, "2", page_by = c("site", "trt"), rows_per_page = c(5, 6))
  expect_line(rows_data, 13, "2", page_by = c("site", "trt"), rows_per_page = c(3, 8))

  # Three page_by variables, with two nested headers in page 2: 6, 16
  three <- data.frame(study = "x", rows_data)
  expect_line(three, 16, "2", page_by = c("study", "site", "trt"), rows_per_page = c(2, 9))

  # The section row "-----" is not displayed: 7, 9
  hidden <- rows_data[-1]
  hidden$trt[1:3] <- "-----"
  expect_line(hidden, 9, "2", page_by = "trt", rows_per_page = c(5, 6))

  # Title and footnote: 6 + 3 + 3, 7
  add <- function(tbl) rtf_footnote(rtf_title(tbl, paste("Title", 1:3)), paste("Footnote", 1:3))
  first <- list(page_title = "first", page_footnote = "first")
  expect_line(rows_data["x"], 12, "1", rows_per_page = c(5, 6), encode = first, add = add)

  # Title and footnote: 6 + 3, 7 + 3 + 3
  expect_line(rows_data["x"], 13, "2", rows_per_page = c(5, 6), add = add)
})

test_that("rows_per_page is removed if rtf_body is used again", {
  tbl <- rtf_body(rows_data["x"], rows_per_page = 2)
  expect_equal(rows_layout(rtf_body(tbl)), "ddddddddddd")
})

test_that("rows_per_page of an earlier call is not kept in the page_by tables", {
  df <- data.frame(trt = rep(c("A", "B"), each = 3), id = 1:6)
  x <- df |>
    rtf_body(page_by = "trt", rows_per_page = 2) |>
    rtf_body(page_by = "trt")
  expect_null(attr(x, "rtf_row_page"))
  expect_null(attr(attr(x, "rtf_pageby_table"), "rtf_row_page"))
  expect_null(attr(attr(x, "rtf_pageby_row")[[1]], "rtf_row_page"))
})

test_that("rows_per_page counts rows, and the warning counts lines", {
  body <- function(...) {
    data.frame(id = 1:5) |>
      rtf_page(nrow = 8) |>
      rtf_body(rows_per_page = 3, ...) |>
      rtf_encode(verbose = TRUE)
  }
  expect_silent(x <- body())
  expect_equal(as.vector(table(x$info$page)), c(3, 2))
  expect_warning(x <- body(cell_nrow = 3), "Page 1 defined by rows_per_page")
  expect_equal(as.vector(table(x$info$page)), c(3, 2))

  x <- data.frame(id = 1) |>
    rtf_body(rows_per_page = 2) |>
    rtf_encode(verbose = TRUE)
  expect_equal(x$info$page, 1)
})

test_that("border_first and border_last can be NULL, which keeps the borders of the row", {
  tbl <- data.frame(g = c("A", "A", "B", "B"), x = 1:4, y = 5:8)
  body <- function(...) {
    tbl |>
      rtf_page(nrow = 5, border_last = NULL) |>
      rtf_body(border_top = c("", "dot", "dash"), border_bottom = c("", "dash", "dot"), ...) |>
      rtf_encode()
  }
  for (header in c(TRUE, FALSE)) {
    expect_equal(
      body(border_first = NULL, border_last = NULL, as_colheader = header),
      body(border_first = c("", "dot", "dash"), border_last = c("", "dash", "dot"), as_colheader = header)
    )
  }
  for (row in c("column", "first_row")) {
    expect_equal(
      body(border_first = NULL, border_last = NULL, page_by = "g", pageby_row = row),
      body(border_first = c("", "dot", "dash"), border_last = c("", "dash", "dot"), page_by = "g", pageby_row = row)
    )
  }

  # Without borders of the row, and with a color
  expect_equal(rtf_encode(rtf_body(tbl, border_last = NULL)), rtf_encode(rtf_body(tbl, border_last = "")))
  expect_match(rtf_encode(rtf_body(tbl, border_last = NULL, border_color_last = "red"))$body, "brdrcf552", fixed = TRUE)

  # A table without rows keeps the border of the column header
  empty <- function(...) rtf_encode(rtf_footnote(rtf_body(rtf_colheader(tbl[0, 1:2], "A|B", border_bottom = "dash"), ...), "F"))$body
  expect_match(empty(border_last = NULL), "clbrdrb\\brdrdash", fixed = TRUE)
  expect_false(grepl("clbrdrb\\brdrdash", empty(border_last = ""), fixed = TRUE))
})

# The text of the cells in column x, without the column header
cell_text <- function(x, ...) {
  tbl <- data.frame(id = seq_along(x))
  tbl$x <- x
  rtf <- paste(unlist(rtf_encode(rtf_body(tbl, ...))), collapse = "\n")
  cell <- regmatches(rtf, gregexpr("(?<=\\{\\\\f0 )[^}]*(?=\\}\\\\cell)", rtf, perl = TRUE))[[1]]
  matrix(cell, ncol = 2, byrow = TRUE)[-1, 2]
}

test_that("a column that can not be displayed as text is an error with its name", {
  tbl <- data.frame(id = 1:2)
  invalid <- list(
    "a list" = list(c("a", "b"), 1:3),
    "a list" = list("a", "b"),
    "a list" = I(list("a", "b")),
    "a list" = tapply(1:4, c(1, 1, 2, 2), range),
    "a data frame" = data.frame(p = 1:2, q = 3:4),
    "a data frame" = data.frame(p = 1:2),
    "a matrix" = matrix(1:4, nrow = 2),
    "an array" = array(1:8, c(2, 2, 2))
  )
  for (i in seq_along(invalid)) {
    tbl$x <- invalid[[i]]
    message <- paste0(
      "Column `x` of `tbl` is ", names(invalid)[i], ", which can not be displayed. ",
      "Convert the column to text first"
    )
    expect_error(rtf_body(tbl), message, fixed = TRUE)
    # R does not keep the dimensions of an array with three dimensions
    if (length(dim(invalid[[i]])) < 3) expect_error(rtf_body(tbl[0, ]), "Column `x` of `tbl` is ")
    # Also if the column is a label
    expect_error(rtf_body(tbl, page_by = "x"), message, fixed = TRUE)
    # Other functions do not use the columns
    expect_error(rtf_body(rtf_title(tbl, "Title")), message, fixed = TRUE)
  }

  # The message has all columns
  tbl$y <- list(1, 2)
  expect_error(rtf_body(tbl), "Column `x` of .*\nColumn `y` of ")

  # A function with several values gives a matrix
  tbl <- stats::aggregate(Sepal.Length ~ Species, iris, function(x) c(mean = mean(x), sd = stats::sd(x)))
  expect_error(rtf_body(tbl), "Column `Sepal.Length` of `tbl` is a matrix", fixed = TRUE)
})

test_that("text with a class of the package vctrs is displayed", {
  # dplyr loads the packages with the methods of pillar::char(). The class of haven::labelled() has
  # the same behavior
  skip_if_not_installed("dplyr")
  loadNamespace("dplyr")
  char <- function(x) structure(x, class = c("pillar_char", "vctrs_vctr", "character"))
  expect_equal(cell_text(char(c("M", NA, "F"))), c("M", "", "F"))
  expect_equal(cell_text(char(c("\u2265 1", "F"))), cell_text(c("\u2265 1", "F")))
})

test_that("the text of a class with its own format is formatted once", {
  # Like the class of the package formattable
  registerS3method("[", "r2rtf_test_format", function(x, i) structure(unclass(x)[i], class = class(x)))
  registerS3method("as.character", "r2rtf_test_format", function(x, ...) paste0("(", unclass(x), ")"))
  text <- structure(c("< 65", "\u2265 65"), class = "r2rtf_test_format")
  expect_equal(cell_text(text), cell_text(c("(< 65)", "(\u2265 65)")))
})

test_that("columns of other types are displayed as text", {
  expect_equal(cell_text(c("a", NA, "c")), c("a", "", "c"))
  expect_equal(cell_text(factor(c("b", "a", NA))), c("b", "a", ""))
  expect_equal(cell_text(as.Date(c("2024-01-02", NA))), c("2024-01-02", ""))
  expect_equal(
    cell_text(as.POSIXct(c("2024-01-02 03:04:05", NA), tz = "America/New_York")),
    c("2024-01-02 03:04:05", "")
  )
  # A POSIXlt value is a list
  expect_equal(
    cell_text(as.POSIXlt(c("2024-01-02 03:04:05", "2024-01-03 03:04:05"), tz = "UTC")),
    c("2024-01-02 03:04:05", "2024-01-03 03:04:05")
  )
  expect_equal(cell_text(as.difftime(c(1, 2.5), units = "hours")), c("1", "2.5"))
  expect_equal(cell_text(c(TRUE, NA, FALSE)), c("TRUE", "", "FALSE"))
  expect_equal(cell_text(1:2), c("1", "2"))
  # The exponent of a number in the data is not changed
  expect_equal(cell_text(c(1.5, 1e5, NaN, Inf)), c("1.5", "1e+05", "NaN", "Inf"))
  expect_equal(cell_text(c(1 + 2i, NA)), c("1+2i", ""))
  expect_equal(cell_text(as.raw(1:2)), c("01", "02"))
  expect_equal(cell_text(I(c("a", "b"))), c("a", "b"))
  # Vectors with a class, such as those of the packages hms and haven
  expect_equal(cell_text(structure(c(3600, 60), units = "secs", class = c("hms", "difftime"))), c("3600", "60"))
  expect_equal(cell_text(structure(c(1, 2), labels = c(No = 1), class = "haven_labelled")), c("1", "2"))
  expect_equal(cell_text(numeric_version(c("1.2", "1.10"))), c("1.2", "1.10"))
  # A matrix with one column, and an array with one dimension
  expect_equal(cell_text(scale(c(1, 3), scale = FALSE)), c("-1", "1"))
  expect_equal(cell_text(table(c("a", "b", "b"))), c("1", "2"))
  expect_equal(cell_text(tapply(1:4, c(1, 1, 2, 2), mean)), c("1.5", "3.5"))
  # Dates of the package clock are lists, and survival times are a matrix. Both have a method for
  # as.character()
  expect_silent(check_column_type(list(
    x = structure(list(year = 1:2), class = c("clock_rcrd", "vctrs_rcrd")),
    y = structure(cbind(time = 1:2, status = 0:1), class = "Surv")
  )))
})
