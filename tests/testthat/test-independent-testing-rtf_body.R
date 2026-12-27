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
    "argument is of length zero"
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
      cell_justification = "j",
      cell_height = 2
    )

  expect_identical(attributes(testdat2)$cell_justification, "j")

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

rows_data <- data.frame(
  site = rep(c("s1", "s2"), c(7, 4)),
  trt = rep(c("a", "b", "c"), c(3, 4, 4)),
  x = 1:11
)

# Rows on each page: "S" is a section row of page_by and "d" is a data row
rows_layout <- function(tbl) {
  info <- rtf_encode(tbl, verbose = TRUE)$info
  type <- if (is.null(info$pageby)) rep("d", nrow(info)) else ifelse(info$pageby, "S", "d")
  as.vector(tapply(type, info$page, paste, collapse = ""))
}

test_that("rows_per_page defines the number of rows on each page", {
  layout <- function(...) rows_layout(rtf_body(rows_data["x"], ...))

  expect_equal(layout(rows_per_page = c(5, 6)), c("ddddd", "dddddd"))
  expect_equal(layout(rows_per_page = 4), c("dddd", "dddd", "ddd"))
  expect_equal(layout(rows_per_page = c(2, 5)), c("dd", "ddddd", "dddd"))
  expect_equal(layout(rows_per_page = 100), strrep("d", 11))

  # rows_per_page is removed if rtf_body() is used again
  tbl <- rtf_body(rows_data["x"], rows_per_page = 2)
  expect_equal(rows_layout(rtf_body(tbl)), strrep("d", 11))
})

test_that("rows_per_page works with page_by and subline_by", {
  layout <- function(data, ...) rows_layout(rtf_body(data, rows_per_page = c(5, 6), ...))

  expect_equal(layout(rows_data[-1], page_by = "trt"), c("SdddSdd", "SddSdddd"))
  expect_equal(layout(rows_data, page_by = c("site", "trt")), c("SSdddSdd", "SSddSSdddd"))
  expect_equal(layout(rows_data[-1], page_by = "trt", pageby_row = "first_row"), c("SddSddd", "Sddd"))

  # A section that starts on a new page ends the previous page
  expect_equal(layout(rows_data[-1], page_by = "trt", new_page = TRUE), c("Sddd", "Sdddd", "Sdddd"))
  expect_equal(layout(rows_data[-2], subline_by = "site"), c("ddddd", "dd", "dddd"))
  expect_equal(layout(rows_data, subline_by = "site", page_by = "trt"), c("SdddSdd", "Sdd", "Sdddd"))
})

test_that("rows_per_page warns if a page has more lines than nrow", {
  # One column header on each page, a title on each page, and two footnotes on the last page
  encode <- function(nrow, ...) {
    rows_data[-1] |>
      rtf_page(nrow = nrow) |>
      rtf_title("Title") |>
      rtf_body(rows_per_page = c(5, 6), ...) |>
      rtf_footnote(c("Footnote 1", "Footnote 2")) |>
      rows_layout()
  }

  expect_no_warning(encode(10))
  expect_warning(x <- encode(9), "on page 2$")
  expect_equal(x, c("ddddd", "dddddd"))
  expect_warning(encode(6), "on pages 1, 2$")

  # Two section rows on each page
  expect_no_warning(encode(12, page_by = "trt"))
  expect_warning(x <- encode(11, page_by = "trt"), "on page 2$")
  expect_warning(x <- encode(3, page_by = "trt"), "on pages 1, 2$")
  expect_equal(x, c("SdddSdd", "SddSdddd"))
})

test_that("rows_per_page warning counts the lines of subline_by", {
  encode <- function(nrow, data = rows_data, ...) {
    data |>
      rtf_page(nrow = nrow) |>
      rtf_body(rows_per_page = 4, ...) |>
      rows_layout()
  }

  # One column header, one line for each subline_by variable, and up to four rows
  expect_no_warning(encode(6, rows_data[-2], subline_by = "site"))
  expect_warning(encode(5, rows_data[-2], subline_by = "site"), "on pages 1, 3$")
  expect_no_warning(encode(7, subline_by = c("site", "trt")))
  expect_warning(encode(6, subline_by = c("site", "trt")), "on pages 2, 3$")

  # Section rows of page_by: two on page 1, one on page 2 and 3
  expect_no_warning(encode(8, subline_by = "site", page_by = "trt"))
  expect_warning(encode(7, subline_by = "site", page_by = "trt"), "on page 1$")

  # The subline_by row of s2 has more than one line
  data <- rows_data[-2]
  data$site[data$site == "s2"] <- strrep("word ", 40)
  expect_warning(encode(6, data, subline_by = "site"), "on page 3$")
})

test_that("rows_per_page input is checked", {
  for (x in list(0, -1, 1.5, NA_real_, Inf, numeric(0))) {
    expect_error(rtf_body(rows_data, rows_per_page = x), "must be a vector of positive whole numbers.", fixed = TRUE)
  }
  expect_error(rtf_body(rows_data, rows_per_page = "5"))

  tbl <- list(rtf_body(rows_data), rtf_body(rows_data, rows_per_page = 5))
  expect_error(rtf_encode(tbl), "not supported for a list of tables.", fixed = TRUE)
})
