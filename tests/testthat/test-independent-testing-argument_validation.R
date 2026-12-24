df <- data.frame(a = 1:2, b = c("x", "y"))

body_rtf <- function(tbl, ...) rtf_encode(tbl, ...)$body

count <- function(x, pattern) {
  lengths(regmatches(x, gregexpr(pattern, x, fixed = TRUE)))
}

test_that("abbreviated values are an error that names the argument", {
  tbl <- df |>
    rtf_body() |>
    rtf_footnote("F")

  for (arg in c("page_title", "page_footnote", "page_source")) {
    expect_error(do.call(rtf_encode, c(list(tbl), setNames(list("l"), arg))), arg)
  }
  expect_error(rtf_encode(tbl, doc_type = "tab"), "`doc_type` must be one of")

  border <- c("border_left", "border_right", "border_top", "border_bottom", "border_first", "border_last")
  for (arg in border) {
    expect_error(
      do.call(rtf_body, c(list(df), setNames(list("sing"), arg))),
      paste0("`", arg, "` must be one of .*; got \"sing\"")
    )
  }

  color <- c(paste0("border_color_", c("left", "right", "top", "bottom")), "text_color", "text_background_color")
  for (arg in color) {
    expect_error(
      do.call(rtf_body, c(list(df), setNames(list("blac"), arg))),
      paste0("`", arg, "` must be a color name")
    )
  }
  for (arg in c("border_color_first", "border_color_last")) {
    expect_error(
      do.call(rtf_body, c(
        list(df, border_color_top = "black", border_color_bottom = "black"),
        setNames(list("blac"), arg)
      )),
      paste0("`", arg, "` must be a color name")
    )
  }

  expect_error(rtf_body(df, cell_vertical_justification = "mid"), "`cell_vertical_justification`")
  expect_error(rtf_body(df, page_by = "b", pageby_row = "first"), "`pageby_row`")
  expect_error(rtf_title(df, "T", text_justification = "l", text_indent_reference = "tab"), "`text_indent_reference`")

  expect_error(rtf_page(df, orientation = "port"), "`orientation`")
  expect_error(rtf_page(df, border_first = "thin"), "`border_first`")
  expect_error(rtf_page(df, border_last = "sing"), "`border_last`")
  expect_error(rtf_page(df, border_color_first = "notacolor"), "`border_color_first`")
  expect_error(rtf_page(df, border_color_last = "notacolor"), "`border_color_last`")
})

test_that("rtf_encode() does not return NULL for unsupported input", {
  expect_error(rtf_encode(1:3), "`tbl` must be a data frame")
})

test_that("messages for colors are short", {
  message <- tryCatch(rtf_body(df, text_color = "notacolor"), error = conditionMessage)
  expect_lt(nchar(message), 200)
  expect_match(message, "notacolor")
})

test_that("messages name the argument and show the value", {
  expect_error(rtf_body(df, col_rel_width = "a"), "`col_rel_width`.*integer/numeric; got character \"a\"")
  expect_error(rtf_body(df, text_format = "z"), "`text_format` must be one of .*; got \"z\"")
  expect_error(rtf_body(df, text_font = 12), "`text_font`.*; got 12")
  expect_error(rtf_page(df, width = 1:2), "`width`: The argument length is not 1; got 2")
  for (arg in c("page_by", "group_by", "subline_by")) {
    expect_error(
      do.call(rtf_body, c(list(df), setNames(list("zzz"), arg))),
      paste0("`", arg, "` must name columns of `tbl`; not found: zzz")
    )
  }
  expect_error(rtf_colheader(df, c("A | B", "C | D")), "`colheader` must be a single string")
})

test_that("text justification can be different for each line", {
  li <- function(x) unlist(regmatches(x, gregexpr("\\\\li[0-9]+\\\\ri[0-9]+\\\\q[lrc]", x)))

  tbl <- df |> rtf_page(orientation = "landscape")
  x <- tbl |>
    rtf_subline(c("S1", "S2"), text_justification = c("l", "r")) |>
    rtf_body(as_colheader = FALSE) |>
    rtf_footnote(c("F1", "F2"), text_justification = c("l", "r"), as_table = FALSE) |>
    rtf_source(c("D1", "D2"), text_justification = c("l", "r"), as_table = FALSE) |>
    body_rtf()

  indent <- c("\\li360\\ri0\\ql", "\\li0\\ri360\\qr")
  expect_equal(setdiff(li(x), "\\li0\\ri0\\qc"), indent)
  expect_equal(sum(li(x) %in% indent), 6)
})

test_that("empty text is ignored", {
  tbl <- df |> rtf_body()
  expect_identical(rtf_title(tbl), tbl)
  expect_identical(body_rtf(rtf_footnote(tbl, "")), body_rtf(tbl))
})

test_that("a title is written once if the spacing has several values", {
  x <- df |>
    rtf_title(c("T1", "T2"), text_space_before = c(100, 200)) |>
    rtf_body() |>
    body_rtf()
  expect_equal(count(x, "T1"), 1)
  expect_equal(count(x, "\\sb100"), 1)
  expect_equal(count(x, "\\sb200"), 1)
})

test_that("twips are integers", {
  x <- df |>
    rtf_title("T", text_space_before = 100.4, text_space_after = 50.4, text_indent_left = 10.2) |>
    rtf_body(border_width = 15.2, text_indent_first = 5.1) |>
    body_rtf()
  expect_false(grepl("\\\\[a-z]+-?[0-9]+\\.[0-9]", x))
  expect_match(x, "\\sb100\\sa50\\fi0\\li10", fixed = TRUE)
})

test_that("SimSun is defined if it is used", {
  start <- function(tbl) rtf_encode(tbl)$start
  expect_false(grepl("SimSun", start(rtf_body(df))))
  expect_true(grepl("SimSun", start(rtf_body(df, text_font = 11))))
  expect_true(grepl("SimSun", start(df |> rtf_body() |> rtf_footnote("F", text_font = 11))))
  expect_true(grepl("SimSun", start(df |> rtf_colheader("A | B", text_font = 11) |> rtf_body())))
})

test_that("names of rtflite give the same RTF", {
  alias <- r2rtf:::border_alias()
  for (i in names(alias)) {
    expect_identical(
      body_rtf(rtf_body(df, border_left = i, border_first = i)),
      body_rtf(rtf_body(df, border_left = alias[[i]], border_first = alias[[i]]))
    )
    expect_identical(
      body_rtf(df |> rtf_page(border_last = i) |> rtf_body()),
      body_rtf(df |> rtf_page(border_last = alias[[i]]) |> rtf_body())
    )
  }
  expect_identical(
    body_rtf(rtf_body(df, cell_vertical_justification = "center")),
    body_rtf(rtf_body(df, cell_vertical_justification = "middle"))
  )
})

test_that("cell_justification only accepts values with an RTF code", {
  expect_error(rtf_body(df, cell_justification = "j"), "`cell_justification`")
  expect_error(rtf_body(df, cell_justification = "d"), "`cell_justification`")
  expect_match(body_rtf(rtf_body(df, cell_justification = "r")), "\\trqr", fixed = TRUE)
})

test_that("missing values and empty input are reported", {
  for (f in list(rtf_title, rtf_subline)) {
    expect_error(f(df, "T", text_justification = NA_character_), "`text_justification` must be one of .*; got NA")
  }
  expect_error(rtf_colheader(df, NA_character_), "`colheader`")
  expect_identical(rtf_colheader(rtf_page(df), character()), rtf_page(df))
  expect_null(attr(rtf_title(df, character()), "rtf_title"))
  expect_error(rtf_encode(list()), "list of data frames")
  expect_error(rtf_encode(list(1, 2)), "list of data frames")
  expect_error(rtf_page(df, border_first = 1), "`border_first`: The argument type did not match: character; got numeric 1")
  expect_error(rtf_body(df, cell_vertical_justification = 1), "`cell_vertical_justification`: The argument type")
})

test_that("the type of all arguments is checked when a function is called", {
  text <- list(
    rtf_title = "T", rtf_subline = "T", rtf_colheader = "A | B", rtf_footnote = "T",
    rtf_source = "T", rtf_page_header = "T", rtf_page_footer = "T", rtf_body = NULL
  )
  for (name in names(text)) {
    call <- function(arg, x) do.call(name, c(list(df), if (!is.null(text[[name]])) text[[name]], setNames(list(x), arg)))
    expect_error(call("text_space", 3), "`text_space` must be one of 1, 2, 1.5; got 3")
    expect_error(call("text_space", "a"), "`text_space` must be one of 1, 2, 1.5; got a")
    for (arg in c("text_indent_first", "text_indent_left", "text_indent_right")) {
      expect_error(call(arg, "a"), paste0("`", arg, "`: The argument type did not match: integer/numeric; got character \"a\""))
    }
  }
  for (name in c("rtf_title", "rtf_subline", "rtf_footnote", "rtf_source")) {
    expect_error(do.call(name, list(df, "T", text_indent_reference = "garbage")), "`text_indent_reference` must be one of")
  }
  expect_error(rtf_source(df, "T", text_indent_reference = "garbage", as_table = TRUE), "`text_indent_reference` must be one of")
  expect_error(rtf_page(df, use_color = "yes"), "`use_color`: The argument type did not match: logical; got character \"yes\"")
})

test_that("a table without rtf_body() is an error", {
  message <- " has no table body; call `rtf_body\\(\\)` before `rtf_encode\\(\\)`"
  expect_error(rtf_encode(df), paste0("`tbl`", message))
  expect_error(df |> rtf_title("T") |> rtf_colheader("A | B") |> rtf_encode(), paste0("`tbl`", message))
  expect_error(rtf_encode(list(rtf_body(df), df)), paste0("`tbl\\[\\[2\\]\\]`", message))
})

test_that("border_color_first and border_color_last do not need another color", {
  color <- function(...) {
    x <- data.frame(a = 1:3) |>
      rtf_page(border_first = NULL, border_last = NULL) |>
      rtf_body(..., border_top = "single", border_bottom = "single", as_colheader = FALSE) |>
      body_rtf()
    row <- strsplit(x, "\\trowd", fixed = TRUE)[[1]][-1]
    lapply(row, function(x) regmatches(x, gregexpr("clbrdr[tb].brdrs.brdrw15.brdrcf[0-9]+", x))[[1]])
  }
  expect_equal(color(border_color_first = "red"), list("clbrdrt\\brdrs\\brdrw15\\brdrcf552", character(), character()))
  expect_equal(color(border_color_last = "red"), list(character(), character(), "clbrdrb\\brdrs\\brdrw15\\brdrcf552"))
})

test_that("a title is written once for each argument with several values", {
  for (args in list(list(text_space = c(1, 2)), list(text_hyphenation = c(TRUE, FALSE)))) {
    x <- do.call(rtf_title, c(list(df, c("T1", "T2")), args)) |>
      rtf_body() |>
      body_rtf()
    expect_equal(count(x, "T1"), 1)
  }
})

test_that("SimSun is defined if only a later table of a list uses it", {
  x <- rtf_encode(list(rtf_body(df), rtf_body(df, text_font = 11)))
  expect_match(x$start, "SimSun")
  x <- rtf_encode(list(rtf_body(df), rtf_body(df)))
  expect_no_match(x$start, "SimSun")
})

test_that("page_by and subline_by can not contain all columns", {
  x <- data.frame(a = c("x", "y"), b = c("1", "1"))
  message <- "`page_by` and `subline_by` contain all columns of `tbl`"
  expect_error(rtf_body(x, page_by = c("a", "b")), message)
  expect_error(rtf_body(x["a"], subline_by = "a"), message)
  expect_error(rtf_body(x, subline_by = "a", page_by = "b"), message)
  expect_error(rtf_body(x, group_by = c("a", "b")), NA)
})

test_that("NULL and missing values are an error with the name of the argument", {
  tbl <- data.frame(g = c("A", "A"), x = 1:2)
  body <- rtf_body(tbl)
  call <- function(f, arg, value) {
    arg <- stats::setNames(list(value), arg)
    input <- switch(f,
      rtf_body = list(tbl, page_by = "g"),
      rtf_page = list(tbl),
      rtf_colheader = list(tbl, "G | X"),
      rtf_footnote = ,
      rtf_source = list(body, "Text", as_table = names(arg) == "border_width"),
      list(tbl, "Text")
    )
    do.call(f, c(input, arg))
  }
  text <- c(
    "text_font", "text_font_size", "text_indent_first", "text_indent_left", "text_indent_right",
    "text_space_before", "text_space_after", "text_convert"
  )
  value <- list(
    rtf_body = c(text, "border_width", "as_colheader", "new_page", "pageby_header", "pageby_row"),
    rtf_colheader = c(text, "border_width"),
    rtf_title = c(text, "text_indent_reference"),
    rtf_subline = c(text, "text_indent_reference"),
    rtf_footnote = c(text, "text_indent_reference", "border_width"),
    rtf_source = c(text, "text_indent_reference", "border_width"),
    rtf_page_header = c(text, "text_indent_reference"),
    rtf_page_footer = c(text, "text_indent_reference"),
    rtf_page = c("orientation", "width", "height", "margin", "nrow", "col_width", "use_color")
  )
  for (f in names(value)) {
    for (arg in value[[f]]) {
      expect_error(call(f, arg, NULL), paste0("`", arg, "` can not be NULL"), fixed = TRUE)
      # A missing value has the type of the default value
      default <- formals(f)[[arg]]
      default <- eval(default, list(orientation = "portrait", width = 8.5, set_margin = set_margin))
      default[1] <- NA
      expect_error(call(f, arg, default), paste0("`", arg, "`"), fixed = TRUE)
    }
  }
  expect_error(rtf_page(tbl, use_i18n = NA), "`use_i18n` has missing values")

  # The text
  expect_error(rtf_footnote(body, NULL), "`footnote` can not be NULL")
  expect_error(rtf_source(body, NULL), "`source` can not be NULL")
  expect_error(rtf_subline(body, NULL), "`text` can not be NULL")
  expect_error(rtf_page_header(body, NULL), "`text` can not be NULL")
  expect_error(rtf_page_footer(body, NULL), "`text` can not be NULL")
})

test_that("NULL and values without length are accepted if the argument is not used", {
  tbl <- data.frame(g = c("A", "A"), x = 1:2)
  body <- rtf_body(tbl)

  for (value in list(NULL, character())) {
    expect_equal(rtf_encode(rtf_body(tbl, group_by = value, page_by = value, subline_by = value)), rtf_encode(body))
    expect_equal(rtf_encode(rtf_body(tbl, page_by = "g", group_by = value)), rtf_encode(rtf_body(tbl, page_by = "g")))
    expect_equal(rtf_encode(rtf_body(tbl, page_by = "g", subline_by = value)), rtf_encode(rtf_body(tbl, page_by = "g")))
    expect_equal(rtf_encode(rtf_body(tbl, group_by = "g", subline_by = value)), rtf_encode(rtf_body(tbl, group_by = "g")))
    expect_error(rtf_body(tbl, page_by = value, new_page = TRUE), "new_page must be FALSE if page_by is not specified")
    expect_equal(rtf_encode(rtf_body(tbl, page_by = value, pageby_header = FALSE)), rtf_encode(body))
  }
  expect_equal(rtf_encode(rtf_body(tbl, pageby_header = NULL)), rtf_encode(body))
  expect_equal(rtf_encode(rtf_source(body, "S", border_width = NULL)), rtf_encode(rtf_source(body, "S")))
  expect_equal(rtf_encode(rtf_footnote(body, "F", text_indent_reference = NULL)), rtf_encode(rtf_footnote(body, "F")))

  # A figure has no rows
  figure <- structure(list("00"), fig_format = "png")
  encode <- function(...) {
    rtf_page(figure, ...) |>
      rtf_figure() |>
      rtf_encode(doc_type = "figure")
  }
  expect_equal(encode(nrow = NULL), encode())
  expect_error(rtf_source(figure, "S", as_table = TRUE, border_width = NULL), "`border_width` can not be NULL")
})
