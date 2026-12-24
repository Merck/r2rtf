rtf <- function(tbl) paste(unlist(rtf_encode(tbl)), collapse = "\n")

test_that("the output does not depend on the order of the calls", {
  df <- data.frame(a = c("1", "2"), b = c("x", "y"))
  steps <- list(
    page = function(x) rtf_page(x, orientation = "landscape", nrow = 12),
    header = function(x) rtf_page_header(x),
    title = function(x) rtf_title(x, "T", text_justification = "l", text_indent_left = 10),
    subline = function(x) rtf_subline(x, "S", text_justification = "r"),
    colheader = function(x) rtf_colheader(x, "A | B", text_color = "blue"),
    body = function(x) rtf_body(x, text_color = "red"),
    footnote = function(x) rtf_footnote(x, "F", as_table = FALSE),
    source = function(x) rtf_source(x, "D", text_justification = "l")
  )
  build <- function(order) rtf(Reduce(function(x, f) f(x), steps[order], df))

  expected <- build(names(steps))
  expect_match(expected, "\\li370", fixed = TRUE)
  expect_match(expected, "\\colortbl", fixed = TRUE)

  components <- setdiff(names(steps), "page")
  # rtf_page() at every position
  for (i in seq_along(components)) {
    expect_identical(build(append(components, "page", after = i)), expected)
  }
  expect_identical(build(rev(components)[c(7, 6, 5, 4, 3, 2, 1)]), build(components))

  set.seed(1)
  for (i in 1:20) {
    order <- sample(names(steps))
    # The column header is created by rtf_body(), if there is none
    if (match("colheader", order) < match("body", order)) {
      expect_identical(build(order), expected)
    }
  }
})

test_that("the reference of the indentation is used", {
  df <- data.frame(a = "1")
  x <- df |>
    rtf_title("T", text_justification = "l", text_indent_reference = "page_margin") |>
    rtf_page(orientation = "landscape") |>
    rtf_body() |>
    rtf()
  expect_match(x, "\\li0\\ri0\\ql\\fs24{\\f0 T}", fixed = TRUE)
})

test_that("a footnote as a paragraph can be the first component", {
  df <- data.frame(a = "1")
  expect_identical(
    df |> rtf_footnote("F", as_table = FALSE) |> rtf_body() |> rtf(),
    df |> rtf_body() |> rtf_footnote("F", as_table = FALSE) |> rtf()
  )
})

test_that("documents with a color have a color table", {
  df <- data.frame(a = "1", b = "x")
  has_table <- function(x) grepl("\\colortbl", x, fixed = TRUE)
  color <- list(
    df |> rtf_title("T", text_color = "red") |> rtf_body(),
    df |> rtf_subline("T", text_background_color = "red") |> rtf_body(),
    df |> rtf_page_header(text_color = "red") |> rtf_body(),
    df |> rtf_page_footer("F", text_color = "red") |> rtf_body(),
    df |> rtf_colheader("A | B", border_color_left = "red") |> rtf_body(),
    df |> rtf_body(border_color_left = "red"),
    df |> rtf_body() |> rtf_footnote("F", border_color_top = "red"),
    df |> rtf_body() |> rtf_source("F", text_color = "red")
  )
  for (x in color) expect_true(has_table(rtf(rtf_page(x))))

  expect_false(has_table(df |> rtf_body(text_color = "black") |> rtf()))
  expect_true(has_table(df |> rtf_body() |> rtf_page(use_color = TRUE) |> rtf()))
  expect_true(has_table(rtf(color[c(6, 6)])))
})

test_that("scalar arguments have an effect", {
  df <- data.frame(a = c("1", "2"), b = c("x", "y"))
  base <- list(tbl = df |> rtf_page(use_color = TRUE))

  text <- list(
    text_font = 2, text_format = "b", text_font_size = 20, text_color = "red",
    text_background_color = "red", text_justification = "r", text_indent_first = 77,
    text_indent_left = 77, text_indent_right = 77, text_space = 2, text_space_before = 77,
    text_space_after = 77, text_convert = FALSE
  )
  border <- list(
    border_left = "dash", border_right = "dash", border_top = "dash", border_bottom = "dash",
    border_color_left = "red", border_color_right = "red", border_color_top = "red",
    border_color_bottom = "red", border_width = 77, cell_height = 0.5,
    cell_justification = "l", cell_vertical_justification = "middle"
  )
  functions <- list(
    rtf_title = list(list(title = "\\alpha"), c(text, list(text_hyphenation = FALSE))),
    rtf_subline = list(list(text = "\\alpha"), c(text, list(text_hyphenation = FALSE))),
    rtf_colheader = list(list(colheader = "\\alpha | b"), c(text, border, list(text_hyphenation = TRUE, col_rel_width = 1:2))),
    rtf_footnote = list(list(footnote = "\\alpha"), c(text, border, list(as_table = FALSE))),
    rtf_source = list(list(source = "\\alpha"), c(text, list(as_table = TRUE)))
  )
  # The border at the end of the table is set by rtf_page()
  no_effect <- c("rtf_footnote border_bottom", "rtf_footnote border_color_bottom", "rtf_colheader border_top")

  for (name in names(functions)) {
    encode <- function(args) {
      do.call(name, c(base, functions[[name]][[1]], args)) |>
        rtf_body() |>
        rtf()
    }
    default <- encode(list())
    changes <- functions[[name]][[2]]
    for (arg in names(changes)) {
      if (paste(name, arg) %in% no_effect) next
      expect_false(identical(encode(changes[arg]), default), info = paste(name, arg))
    }
  }

  df <- data.frame(a = c("\\alpha", "\\alpha"), b = c("x", "y"))
  body <- function(args) rtf(do.call(rtf_body, c(list(tbl = rtf_page(df, use_color = TRUE)), args)))
  changes <- c(text, border, list(col_rel_width = 1:2, as_colheader = FALSE, page_by = "a", group_by = "a", subline_by = "a"))
  for (arg in names(changes)) {
    expect_false(identical(body(changes[arg]), body(list())), info = arg)
  }
})

test_that("line space is used for the number of rows", {
  pages <- function(text_space) {
    x <- data.frame(a = 1:30) |>
      rtf_page(nrow = 20) |>
      rtf_body(text_space = text_space) |>
      rtf_encode(verbose = TRUE)
    length(x$body)
  }
  expect_equal(pages(1), 2)
  expect_equal(pages(2), 4)
  expect_error(rtf_body(data.frame(a = 1), text_space = 3), "`text_space` must be one of 1, 2, 1.5; got 3")
})

test_that("last_row is deprecated", {
  expect_warning(rtf_body(data.frame(a = 1), last_row = FALSE), "deprecated")
  expect_silent(rtf_body(data.frame(a = 1)))
})
