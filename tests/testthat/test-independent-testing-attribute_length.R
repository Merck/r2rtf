df <- data.frame(a = c("1", "2"), b = c("3", "4"), c = c("5", "6"))

rtf <- function(tbl) rtf_encode(tbl)$body
# All codes of a pattern, in the order of the cells
code <- function(tbl, pattern) {
  x <- rtf(tbl)
  regmatches(x, gregexpr(pattern, x, perl = TRUE))[[1]]
}
body <- function(...) rtf_body(df, ..., as_colheader = FALSE)

value <- list(
  text_font = 2, text_format = "b", text_font_size = 9, text_color = "red",
  text_background_color = "red", text_justification = "l", text_indent_first = 1,
  text_indent_left = 1, text_indent_right = 1, text_space_before = 1, text_space_after = 1,
  text_convert = FALSE, border_left = "single", border_right = "single", border_top = "single",
  border_bottom = "single", border_first = "single", border_last = "single",
  border_color_left = "red", border_color_right = "red", border_color_top = "red",
  border_color_bottom = "red", border_color_first = "red", border_color_last = "red",
  border_width = 10, cell_vertical_justification = "top"
)

test_that("a wrong number of values in a table is an error that names the argument", {
  for (arg in names(value)) {
    x <- value[[arg]]
    call <- function(x) do.call(rtf_body, c(list(df), setNames(list(x), arg)))
    message <- paste0("`", arg, "` must have length 1 or 3 \\(one value for each column\\), or one value for each cell \\(2 x 3\\); got ")
    expect_error(call(rep(x, 2)), paste0(message, "length 2"))
    expect_error(call(rep(x, 4)), paste0(message, "length 4"))
    expect_error(call(rep(x, 12)), paste0(message, "length 12"))
    expect_error(call(matrix(x, 2, 2)), paste0(message, "a 2 x 2 matrix"))
    expect_error(call(matrix(x, 3, 3)), paste0(message, "a 3 x 3 matrix"))
    expect_error(call(matrix(x, 3, 1)), paste0(message, "a 3 x 1 matrix"))
    expect_error(call(x[0]), paste0(message, "length 0"))

    if (arg %in% c("border_first", "border_last", "border_color_first", "border_color_last")) next
    header <- function(x) do.call(rtf_colheader, c(list(df, "A | B | C"), setNames(list(x), arg)))
    expect_error(header(rep(x, 2)), paste0("`", arg, "` must have length 1 or 3 \\(one value for each column\\); got length 2"))
  }
})

test_that("one value, a vector for the columns, and a matrix give the same output", {
  skip_on_cran() # Many combinations, which need several seconds

  for (arg in names(value)) {
    x <- value[[arg]]
    call <- function(x) rtf(do.call(rtf_body, c(list(df), setNames(list(x), arg))))
    expected <- expect_silent(call(x))
    for (i in list(rep(x, 3), rep(x, 6), matrix(x, 1, 3), matrix(x, 2, 3), matrix(x, 1, 1))) {
      expect_identical(expect_silent(call(i)), expected, info = arg)
    }
  }
})

test_that("values of a vector or a matrix with one row are used for the columns", {
  expected <- rep(c("\\ql", "\\qc", "\\qr"), 2)
  for (x in list(c("l", "c", "r"), matrix(c("l", "c", "r"), 1), rep(c("l", "c", "r"), 2))) {
    expect_equal(code(body(text_justification = x), "\\\\q[lcr](?=\\\\fs)"), expected)
  }

  # These attributes are not stored as a matrix
  expect_equal(code(body(text_space_before = c(10, 20, 30)), "\\\\sb[1-3]0"), rep(c("\\sb10", "\\sb20", "\\sb30"), 2))
  expect_equal(code(body(text_space_after = 1:6), "\\\\sa[0-9]"), paste0("\\sa", 1:6))
  expect_equal(
    code(body(cell_vertical_justification = c("top", "middle", "bottom")), "\\\\clvertal[tcb]"),
    rep(c("\\clvertalt", "\\clvertalc", "\\clvertalb"), 2)
  )
  expect_equal(
    code(body(border_width = matrix(c(10, 20, 30), 1)), "(?<=\\\\brdrw)[0-9]+(?=\\\\clvertal)"),
    rep(c("10", "20", "30"), 2)
  )
})

test_that("values belong to the columns if page_by or subline_by is used", {
  for (by in c("page_by", "subline_by")) {
    x <- do.call(rtf_body, c(list(df,
      text_space_before = c(1, 20, 30), cell_vertical_justification = c("top", "middle", "bottom"),
      cell_height = c(0.1, 0.2), as_colheader = FALSE
    ), setNames(list("a"), by)))
    expect_equal(code(x, "\\\\sb[23]0"), rep(c("\\sb20", "\\sb30"), 2))
    expect_equal(code(x, "\\\\clvertal[cb]"), rep(c("\\clvertalc", "\\clvertalb"), 2))
    row <- strsplit(rtf(x), "\\trowd", fixed = TRUE)[[1]]
    expect_equal(regmatches(row, regexpr("(?<=trgaph)[0-9]+(?=.*\\n.*clvertalc)", row, perl = TRUE)), c("72", "144"))
    expect_error(
      do.call(rtf_body, c(list(df, text_justification = c("l", "c")), setNames(list("a"), by))),
      "`text_justification` must have length 1 or 3"
    )
  }
})

test_that("the height and justification of cells have one value for each row", {
  x <- body(cell_height = c(0.1, 0.2), cell_justification = c("l", "r"))
  expect_equal(code(x, "trgaph.*"), c("trgaph72\\trleft0\\trql", "trgaph144\\trleft0\\trqr"))
  for (x in list(list(cell_height = 1:3), list(cell_justification = c("l", "c", "r")))) {
    message <- paste0("`", names(x), "` must have length 1 or 2 \\(one value for each row\\); got length 3")
    expect_error(do.call(rtf_body, c(list(df), x)), message)
    expect_error(do.call(rtf_colheader, c(list(df, "A | B | C"), x)), paste0("`", names(x), "` must have length 1; got length 3"))
  }
})

test_that("a table with one column can have one value for each row", {
  x <- data.frame(a = 1:3)
  expect_equal(code(rtf_body(x, text_justification = c("l", "c", "r"), as_colheader = FALSE), "\\\\q[lcr](?=\\\\fs)"), c("\\ql", "\\qc", "\\qr"))
  expect_error(rtf_body(x, text_justification = c("l", "c")), "must have length 1, or one value for each cell \\(3 x 1\\); got length 2")
})

test_that("a wrong number of values for lines of text is an error that names the argument", {
  components <- list(
    rtf_title = c("T1", "T2", "T3"), rtf_subline = c("T1", "T2", "T3"), rtf_footnote = c("T1", "T2", "T3"),
    rtf_source = c("T1", "T2", "T3"), rtf_page_header = c("T1", "T2", "T3"), rtf_page_footer = c("T1", "T2", "T3")
  )
  line <- c(value[grep("^text", names(value))], list(text_space = 1))
  cell <- c(value[grep("^border(_color)?_(left|right|top|bottom|width)|^cell", names(value))], list(cell_height = 1, cell_justification = "l"))
  for (name in names(components)) {
    args <- c(
      line,
      if (name %in% c("rtf_title", "rtf_subline")) list(text_hyphenation = TRUE),
      if (name == "rtf_footnote") cell
    )
    for (arg in names(args)) {
      call <- function(x) do.call(name, c(list(df, components[[name]]), setNames(list(x), arg)))
      message <- paste0("`", arg, "` must have length 1 or 3 \\(one value for each line of text\\); got length ")
      expect_error(call(rep(args[[arg]], 2)), paste0(message, 2))
      expect_error(call(rep(args[[arg]], 4)), paste0(message, 4))
      expect_error(call(rep(args[[arg]], 3)), NA)
    }
  }

  # The number of lines of the title includes the subtitle
  expect_error(rtf_title(df, "T", "S", text_justification = c("l", "r")), NA)
  # The user wrote the justification, and not the indentation that is derived from it
  expect_error(rtf_title(df, "T", text_justification = c("l", "r")), "`text_justification` must have length 1; got length 2")
  # Text that is not displayed has no lines
  expect_identical(rtf_title(rtf_page(df), NULL, text_justification = c("l", "r")), rtf_page(df))
  expect_error(rtf_footnote(df, "", text_justification = c("l", "r")), NA)
})

test_that("the borders of a page have one value", {
  for (arg in c("border_first", "border_last", "border_color_first", "border_color_last")) {
    x <- if (grepl("color", arg)) c("red", "blue") else c("single", "double")
    expect_error(do.call(rtf_page, c(list(df), setNames(list(x), arg))), paste0("`", arg, "`: The argument length is not 1; got 2"))
  }
})

test_that("an empty text has the first value of each argument", {
  args <- list(text_space_before = c(100, 200), text_space = c(2, 1), text_format = c("b", "i"), text_justification = c("l", "r"))
  encode <- function(fun, args, ...) unlist(rtf_encode(do.call(fun, c(list(body(), ""), args, ...))))
  for (fun in list(rtf_title, rtf_subline, rtf_page_header)) {
    expect_equal(expect_silent(encode(fun, args)), encode(fun, lapply(args, `[`, 1)))
  }
  args <- c(args, list(border_left = c("dash", "dot"), border_width = 1:2, cell_height = 1:2, cell_justification = c("l", "r")))
  expect_equal(expect_silent(encode(rtf_source, args, as_table = TRUE)), encode(rtf_source, lapply(args, `[`, 1), as_table = TRUE))
})

test_that("arguments that are not used, and missing values, are checked", {
  expect_error(rtf_source(df, "S", border_left = "garbage"), "border_left")
  expect_error(rtf_source(df, "S", border_left = c("single", "single")), "`border_left` must have length 1; got length 2")
  expect_error(rtf_footnote(df, "S", border_color_top = "garbage", as_table = FALSE), "border_color_top")
  expect_error(rtf_title(df, NULL, text_indent_reference = "garbage"), "text_indent_reference")

  for (arg in c("text_space_before", "text_space_after", "text_indent_first", "text_indent_left", "text_indent_right")) {
    for (fun in list(rtf_title, rtf_footnote, rtf_page_header)) {
      expect_error(do.call(fun, c(list(df, "Text"), setNames(list(NA_real_), arg))), paste0("`", arg, "` has missing values"))
    }
    expect_error(do.call(rtf_body, c(list(df), setNames(list(c(1, NA, 1)), arg))), paste0("`", arg, "` has missing values"))
  }
  expect_error(rtf_page(df, use_color = NA), "`use_color` has missing values")
  expect_error(rtf_figure(list(1), fig_width = NULL, fig_format = "png"), "`fig_width` is required")
  expect_error(rtf_encode(list(body(), body()), doc_type = "figure"), "`tbl` is a table; use `doc_type = \"table\"`", fixed = TRUE)

  # NULL is the default line space of text
  expect_equal(rtf(rtf_title(body(), "T", text_space = NULL)), rtf(rtf_title(body(), "T")))
  expect_error(body(text_space = c(1, 1)), "`text_space` must have length 1; got length 2")
})

test_that("a missing value in a narrow column has one line", {
  x <- data.frame(a = c("x", "y"), b = c(NA, "z"))
  info <- rtf_encode(rtf_body(x, col_rel_width = c(20, 1), text_indent_first = 600), verbose = TRUE)$info
  expect_equal(info$nrow[1], 1)
})
