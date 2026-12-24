# Options with the names of the Python package rtflite

df <- data.frame(a = c("1", "2"), b = c("3", "4"))
code <- function(x, pattern) {
  x <- paste(unlist(x), collapse = "\n")
  regmatches(x, gregexpr(pattern, x, perl = TRUE))[[1]]
}
hyphenation <- function(x) code(rtf_encode(x), "\\\\hyphpar0?")

test_that("borders of rtflite are available", {
  rtf <- c(
    thick = "brdrth", triple = "brdrtriple", wavy = "brdrwavy", "double-wavy" = "brdrwavydb",
    striped = "brdrdashdotstr", embossed = "brdremboss", engraved = "brdrengrave", frame = "brdrframe"
  )
  for (border in names(rtf)) {
    x <- rtf_encode(rtf_body(df, border_left = border, as_colheader = FALSE))
    expect_equal(code(x, "(?<=clbrdrl\\\\)[a-z]+"), rep(unname(rtf[border]), 4))
    x <- rtf_encode(rtf_body(rtf_page(df, border_first = border)))
    expect_equal(code(x, "(?<=clbrdrt\\\\)[a-z]+")[1:2], rep(unname(rtf[border]), 2))
  }
})

test_that("text_hyphenation is available for all components", {
  body <- function(...) rtf_body(df, as_colheader = FALSE, ...)
  off <- "\\hyphpar0"
  on <- "\\hyphpar"

  expect_equal(hyphenation(body()), rep(off, 4))
  expect_equal(hyphenation(body(text_hyphenation = TRUE)), rep(on, 4))
  expect_equal(hyphenation(body(text_hyphenation = c(TRUE, FALSE))), rep(c(on, off), 2))
  expect_equal(hyphenation(body(text_hyphenation = c(TRUE, FALSE, FALSE, TRUE))), c(on, off, off, on))
  # The first column is the page by column
  expect_equal(hyphenation(body(page_by = "a", text_hyphenation = c(TRUE, FALSE))), rep(c(on, off), 2))
  # The subline is a paragraph
  expect_equal(hyphenation(body(subline_by = "a", text_hyphenation = FALSE))[1:2], c(on, off))

  last <- function(x) utils::tail(hyphenation(x), 1)
  for (fun in list(rtf_footnote, rtf_source)) {
    expect_equal(last(fun(body(), "Text", as_table = TRUE)), off)
    expect_equal(last(fun(body(), "Text", as_table = FALSE)), on)
    expect_equal(last(fun(body(), "Text", as_table = TRUE, text_hyphenation = TRUE)), on)
    expect_equal(last(fun(body(), "Text", as_table = FALSE, text_hyphenation = FALSE)), off)
  }

  for (fun in list(rtf_page_header, rtf_page_footer)) {
    expect_equal(hyphenation(fun(body(), "Text")), rep(off, 4))
    expect_equal(hyphenation(fun(body(), "Text", text_hyphenation = TRUE))[1], on)
    expect_error(fun(df, "Text", text_hyphenation = "yes"), "text_hyphenation")
  }
  expect_error(body(text_hyphenation = c(TRUE, FALSE, TRUE)), "`text_hyphenation` must have length 1 or 2")
})

test_that("the indentation of the page header and footer can start at the table", {
  tbl <- rtf_body(rtf_page(df, col_width = 4))
  # Half of the space beside the table: (6.25 - 4) / 2 inches
  expect_equal(code(rtf_encode(rtf_page_header(tbl, "Text")), "ri[0-9]+")[1], "ri0")
  expect_equal(code(rtf_encode(rtf_page_header(tbl, "Text", text_indent_reference = "table")), "ri[0-9]+")[1], "ri1620")
  footer <- rtf_page_footer(tbl, "Text", text_justification = "l", text_indent_reference = "table")
  expect_equal(code(rtf_encode(footer), "li[0-9]+")[1], "li1620")
  # The width of the table can be defined later
  late <- rtf_page(rtf_body(rtf_page_header(df, "Text", text_indent_reference = "table")), col_width = 4)
  expect_equal(code(rtf_encode(late), "ri[0-9]+")[1], "ri1620")
  expect_error(rtf_page_header(tbl, "Text", text_indent_reference = "garbage"), "text_indent_reference")
})

test_that("figures can be aligned", {
  align <- function(...) {
    x <- rtf_figure(list(as.raw(1), as.raw(2)), fig_format = "png", ...)
    code(rtf_encode(x, doc_type = "figure"), "\\\\q[lcr](?=\\\\fs[0-9]+\\{\\\\pict|\\{\\\\pict)")
  }
  expect_equal(align(), rep("\\qc", 2))
  expect_equal(align(fig_align = "left"), rep("\\ql", 2))
  expect_equal(align(fig_align = "right"), rep("\\qr", 2))
  expect_error(align(fig_align = "l"), "`fig_align` must be one of")
  expect_error(align(fig_align = c("left", "right")), "fig_align")
})

test_that("an empty string is no color", {
  body <- function(...) rtf_encode(rtf_body(df, as_colheader = FALSE, ...))
  color <- function(x) code(x$body, "(?<=\\{\\\\f0)[^ ]*")

  expect_equal(color(body(text_color = c("red", ""))), rep(c("\\cf552", ""), 2))
  x <- body(text_background_color = c("red", ""))
  expect_equal(color(x), rep(c("\\cf24\\chshdng0\\chcbpat552\\cb552", ""), 2))
  expect_equal(code(x, "(?<=brdrw15)(\\\\clcbpat[0-9]+)?\\\\clvertalt"), rep(c("\\clcbpat552\\clvertalt", "\\clvertalt"), 2))
  x <- body(text_color = c("", "red"), text_background_color = c("blue", ""))
  expect_equal(color(x), rep(c("\\cf24\\chshdng0\\chcbpat26\\cb26", "\\cf552"), 2))
  x <- body(border_color_left = c("red", ""))
  expect_equal(code(x, "(?<=\\\\clbrdrl\\\\brdrs\\\\brdrw15)(\\\\brdrcf[0-9]+)?"), rep(c("\\brdrcf552", ""), 2))

  # The same as without a color
  expect_equal(body(text_color = "", text_background_color = "", border_color_top = "")$body, body()$body)
  expect_false(grepl("colortbl", body(text_color = "")$start))
  expect_equal(rtf_title(df, "Title", text_color = "") |> rtf_body() |> rtf_encode(), rtf_title(df, "Title") |> rtf_body() |> rtf_encode())
  theme <- list(.a = list(color = "", format = "b"))
  expect_equal(rtf_rich_text("{.a text}", theme), "{\\b text}")
  expect_error(body(text_color = "garbage"), "or \"\" for no color; got \"garbage\"", fixed = TRUE)
})

test_that("the footnote of a figure is a paragraph with hyphenation", {
  figure <- rtf_figure(list(as.raw(1)), fig_format = "png")
  encode <- function(...) hyphenation_figure(rtf_footnote(figure, "Footnote", ...))
  hyphenation_figure <- function(x) utils::tail(code(rtf_encode(x, doc_type = "figure"), "\\\\hyphpar0?"), 1)
  expect_equal(encode(), "\\hyphpar")
  expect_equal(encode(as_table = TRUE), "\\hyphpar")
  expect_equal(encode(text_hyphenation = FALSE), "\\hyphpar0")
})

test_that("a cell without a first or last color has the color of its top or bottom border", {
  color <- function(x, side) {
    x <- rtf_encode(x)$body
    code(x, paste0("(?<=\\\\clbrdr", side, "\\\\brdrs\\\\brdrw15)(\\\\brdrcf[0-9]+)?"))
  }
  # The page color is above the column header, and not above the first row
  x <- rtf_body(rtf_colheader(rtf_page(df, border_color_first = "red", border_first = "double"), "A | B"), border_color_top = "gold")
  expect_equal(color(x, "t"), rep("\\brdrcf142", 2))
  x <- rtf_body(df, border_color_bottom = "red", border_color_last = c("", "blue"))
  expect_equal(color(rtf_footnote(x, "Footnote"), "b")[1:2], c("\\brdrcf552", "\\brdrcf26"))
  expect_equal(rtf_encode(rtf_body(rtf_page(df, border_color_first = "", border_color_last = ""))), rtf_encode(rtf_body(df)))
})

test_that("invalid values of the new arguments are errors", {
  expect_error(rtf_body(df, text_hyphenation = NA), "`text_hyphenation` has missing values")
  for (fun in list(rtf_footnote, rtf_source)) {
    expect_error(fun(df, "Text", as_table = c(TRUE, FALSE)), "`as_table`")
    expect_error(fun(df, "Text", as_table = NA), "`as_table` must be TRUE or FALSE")
    expect_error(fun(df, "Text", as_table = NULL), "`as_table` must be TRUE or FALSE")
  }
})

test_that("a source without text is not displayed", {
  expect_equal(rtf_encode(rtf_source(rtf_body(df), "")), rtf_encode(rtf_body(df)))
  expect_equal(rtf_encode(rtf_source(rtf_body(df), "", as_table = TRUE)), rtf_encode(rtf_body(df)))
})
