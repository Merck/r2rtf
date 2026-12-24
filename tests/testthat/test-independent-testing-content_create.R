test_that("RTF init", {
  expect_equal(
    as_rtf_init(),
    "{\\rtf1\\ansi\n\\deff0\\deflang1033"
  )
})

test_that("RTF font type encode", {
  expect_snapshot_output(as_rtf_font())
})

test_that("RTF font color encode with color not NULL", {
  x <- iris |>
    rtf_page(orientation = "portrait") |>
    rtf_body(text_color = "red")
  expect_snapshot_rtf(as_rtf_color(x))
})

test_that("RTF font color encode with color NULL", {
  x <- iris |> rtf_body()
  expect_equal(
    as_rtf_color(x),
    NULL
  )
})

test_that("RTF page width encode", {
  x <- iris |> rtf_page(orientation = "portrait", width = 8.5)
  expect_equal(as_rtf_page(x), "\\paperw12240\\paperh15840\n")
})

test_that("RTF page height encode - 11 inch", {
  x <- iris |> rtf_page(orientation = "portrait", height = 11)
  expect_equal(
    as_rtf_page(x),
    "\\paperw12240\\paperh15840\n"
  )
})


test_that("RTF page height encode - 10 inch", {
  x <- iris |> rtf_page(orientation = "portrait", height = 10)
  expect_equal(
    as_rtf_page(x),
    "\\paperw12240\\paperh14400\n"
  )
})

test_that("RTF page orientation encode - landscape", {
  x <- iris |> rtf_page(orientation = "landscape")
  expect_equal(
    as_rtf_page(x),
    "\\paperw15840\\paperh12240\\landscape\n"
  )
})

test_that("RTF page orientation encode - landscape + height 4 + width 6", {
  x <- iris |> rtf_page(orientation = "landscape", width = 6, height = 4)
  expect_equal(
    as_rtf_page(x),
    "\\paperw8640\\paperh5760\\landscape\n"
  )
})

test_that("RTF page margin encode", {
  x <- iris |> rtf_page(orientation = "portrait")
  expect_equal(
    as_rtf_margin(x),
    "\\margl1800\\margr1440\\margt2520\\margb1800\\headery2520\\footery1449\n"
  )
})

test_that("RTF page margin encode - landscape + height 4 + width 6", {
  x <- iris |> rtf_page(orientation = "landscape", width = 6, height = 4)
  expect_equal(
    as_rtf_margin(x),
    "\\margl1440\\margr1440\\margt2880\\margb1800\\headery1800\\footery1800\n"
  )
})

test_that("RTF title ", {
  x <- iris |> rtf_title(title = "title test")
  expect_snapshot_output(as_rtf_title(x))
})

test_that("RTF title when no attr assigned", {
  x <- iris
  expect_equal(as_rtf_title(x), NULL)
})


test_that("RTF colheader ", {
  x <- iris |> rtf_colheader()
  expect_equal(as_rtf_colheader(x), NULL)
})

test_that("RTF footnote font encode - font 2", {
  x <- iris |> rtf_footnote(footnote = "test", text_font = 2)
  expect_equal(as_rtf_footnote(x), "\\trowd\\trgaph108\\trleft0\\trqc\n\\clbrdrl\\brdrs\\brdrw15\\clbrdrt\\brdrw15\\clbrdrr\\brdrs\\brdrw15\\clbrdrb\\brdrs\\brdrw15\\clvertalt\\cellx9000\n\\pard\\hyphpar0\\sb15\\sa15\\fi0\\li0\\ri0\\ql\\fs18{\\f1 test}\\cell\n\\intbl\\row\\pard")
})

test_that("RTF footnote font encode - font 3", {
  x <- iris |> rtf_footnote(footnote = "test", text_font = 3)
  expect_equal(as_rtf_footnote(x), "\\trowd\\trgaph108\\trleft0\\trqc\n\\clbrdrl\\brdrs\\brdrw15\\clbrdrt\\brdrw15\\clbrdrr\\brdrs\\brdrw15\\clbrdrb\\brdrs\\brdrw15\\clvertalt\\cellx9000\n\\pard\\hyphpar0\\sb15\\sa15\\fi0\\li0\\ri0\\ql\\fs18{\\f2 test}\\cell\n\\intbl\\row\\pard")
})


test_that("RTF footnote format, size and color encode", {
  x <- iris |> rtf_footnote(footnote = "test", text_font_size = 8, text_format = "i", text_color = "red")
  expect_equal(as_rtf_footnote(x), "\\trowd\\trgaph108\\trleft0\\trqc\n\\clbrdrl\\brdrs\\brdrw15\\clbrdrt\\brdrw15\\clbrdrr\\brdrs\\brdrw15\\clbrdrb\\brdrs\\brdrw15\\clvertalt\\cellx9000\n\\pard\\hyphpar0\\sb15\\sa15\\fi0\\li0\\ri0\\ql\\fs16{\\f0\\i\\cf552 test}\\cell\n\\intbl\\row\\pard")
})

test_that("RTF footnote NULL", {
  x <- iris
  expect_equal(as_rtf_footnote(x), NULL)
})

test_that("RTF footnote when as_table = TRUE", {
  x <- iris |> rtf_footnote(footnote = "test", as_table = TRUE)
  expect_equal(as_rtf_footnote(x), "\\trowd\\trgaph108\\trleft0\\trqc\n\\clbrdrl\\brdrs\\brdrw15\\clbrdrt\\brdrw15\\clbrdrr\\brdrs\\brdrw15\\clbrdrb\\brdrs\\brdrw15\\clvertalt\\cellx9000\n\\pard\\hyphpar0\\sb15\\sa15\\fi0\\li0\\ri0\\ql\\fs18{\\f0 test}\\cell\n\\intbl\\row\\pard")
})

test_that("RTF footnote when as_table = FALSE", {
  x <- iris |>
    rtf_body() |>
    rtf_footnote(footnote = "test", as_table = FALSE)
  expect_snapshot_output(as_rtf_footnote(x))
})

test_that("RTF source font encode", {
  x <- iris |> rtf_source("data source: adae", text_font = 2)
  expect_snapshot_output(as_rtf_source(x))
})

test_that("RTF source format, size and color encode", {
  x <- iris |> rtf_source("data source: adae", text_font_size = 8, text_format = "b", text_color = "red")
  expect_snapshot_output(as_rtf_source(x))
})

test_that("RTF source NULL", {
  x <- iris
  expect_equal(as_rtf_source(x), NULL)
})

test_that("RTF source when as_table = TRUE", {
  x <- iris |> rtf_source(source = "test", as_table = TRUE)
  expect_snapshot_output(as_rtf_source(x))
})

test_that("RTF source when as_table = FALSE", {
  x <- iris |> rtf_source(source = "test", as_table = FALSE)
  expect_snapshot_output(as_rtf_source(x))
})

test_that("RTF new page", {
  expect_snapshot_output(as_rtf_new_page())
})

test_that("RTF end", {
  expect_equal(
    as_rtf_end(),
    "}"
  )
})


# tests not using as_rtf_source
test_that("RTF page width encode", {
  x <- iris |> rtf_page(orientation = "portrait", width = 8.5)
  expect_equal(attr(x, "page")$width, 8.5)
  expect_equal(attr(x, "page")$orientation, "portrait")
})


test_that("RTF page margin encode - landscape + height 4 + width 6", {
  x <- iris |> rtf_page(orientation = "landscape", width = 6, height = 4)
  expect_equal(attr(x, "page")$width, 6)
  expect_equal(attr(x, "page")$height, 4)
  expect_equal(attr(x, "page")$orientation, "landscape")
})

# add tests for new features
test_that("Test for function as_rtf_page() when page header exists", {
  x <- head(iris, 2) |>
    rtf_page_header(text = "header test text")

  expect_equal(as_rtf_page(x), "{\\header\n{\\pard\\sb15\\sa15\\fi0\\li0\\ri0\\qr\\fs24{\\f0 header test text}\\par}\n}\n\\paperw12240\\paperh15840\n")
})

test_that("Test for function as_rtf_page() when page footer exists", {
  ft <- head(iris, 2) |>
    rtf_page_footer(text = "footer test text")

  expect_equal(as_rtf_page(ft), "{\\footer\n{\\pard\\sb15\\sa15\\fi0\\li0\\ri0\\qc\\fs24{\\f0 footer test text}\\par}\n}\n\\paperw12240\\paperh15840\n")
})

test_that("Test for function as_rtf_subline() when subline exists", {
  sl <- head(iris, 2) |>
    rtf_subline(text = "subline test text")

  expect_equal(as_rtf_subline(sl), "{\\pard\\hyphpar\\sb180\\sa180\\fi0\\li0\\ri0\\ql\\fs24{\\f0 subline test text}\\par}")
})

# test_that("Test for function as_rtf_footnote() when there is no text conversion
# i.e. attr(text, 'text_convert') = NULL", {
#   fn1 <- head(iris, 2) |>
#     rtf_title(title = 'footnote example') |>
#     rtf_footnote(footnote = c("> = sign: {\\geq}", "superscript: {^a}"),
#                  text_convert=FALSE)
#
#   expect_true(grepl("\\geq", as_rtf_footnote(fn1), fixed = TRUE))
#   expect_true(grepl("^a", as_rtf_footnote(fn1), fixed = TRUE))
#
#   fn2 <- head(iris, 2) |>
#     rtf_title(title = 'footnote example') |>
#     rtf_footnote(footnote = c("> = sign: {\\geq}", "superscript: {^a}"))
#
#   expect_false(grepl("\\geq", as_rtf_footnote(fn2), fixed = TRUE))
#   expect_false(grepl("^a", as_rtf_footnote(fn2), fixed = TRUE))
# })
#
# test_that("Test for function as_rtf_source() when there is no text conversion
# i.e. attr(text, 'text_convert') = NULL", {
#   sc <- head(iris, 2) |>
#     rtf_source(source = c(">= sign: {\\geq}", "superscript: {^a}"),
#                text_convert = FALSE)
#
#   expect_true(grepl("\\geq", as_rtf_source(sc), fixed = TRUE))
#   expect_true(grepl("^a", as_rtf_source(sc), fixed = TRUE))
# })

# RTF code of the lines of a component
line_df <- data.frame(a = "1", b = "x")
component <- function(name, text, ...) {
  x <- do.call(name, list(line_df, text, ...))
  encode <- list(
    rtf_title = as_rtf_title, rtf_subline = as_rtf_subline,
    rtf_footnote = as_rtf_footnote, rtf_source = as_rtf_source
  )[[name]]
  encode(resolve_attributes(x))
}

test_that("lines of text are separate paragraphs if they have different paragraph attributes", {
  # The same output as in rtflite
  expect_equal(
    component("rtf_title", c("T1", "T2"), text_space_before = c(100, 200)),
    paste0(
      "{\\pard\\hyphpar\\sb100\\sa180\\fi0\\li0\\ri0\\qc\\fs24{\\f0 T1}\\par}",
      "{\\pard\\hyphpar\\sb200\\sa180\\fi0\\li0\\ri0\\qc\\fs24{\\f0 T2}\\par}"
    )
  )

  args <- list(
    text_justification = c("l", "r"), text_indent_first = 1:2, text_indent_left = 1:2,
    text_indent_right = 1:2, text_space = 1:2, text_space_before = 1:2, text_space_after = 1:2,
    text_hyphenation = c(TRUE, FALSE)
  )
  code <- c(
    text_justification = "\\\\q[lr]", text_indent_first = "\\\\fi[12]", text_indent_left = "\\\\li[12]",
    text_indent_right = "\\\\ri[12]", text_space = "\\\\sl480", text_space_before = "\\\\sb[12]\\\\",
    text_space_after = "\\\\sa[12]\\\\", text_hyphenation = "\\\\hyphpar0?\\\\"
  )
  for (name in c("rtf_title", "rtf_subline", "rtf_footnote", "rtf_source")) {
    as_paragraph <- if (name %in% c("rtf_footnote", "rtf_source")) list(as_table = FALSE)
    for (arg in names(args)) {
      if (arg == "text_hyphenation" && !is.null(as_paragraph)) next
      x <- do.call(component, c(list(name, c("T1", "T2")), args[arg], as_paragraph))
      expect_equal(lengths(regmatches(x, gregexpr("\\par}", x, fixed = TRUE))), 2, info = paste(name, arg))
      found <- regmatches(x, gregexpr(code[[arg]], x))[[1]]
      expect_length(unique(found), if (arg == "text_space") 1 else 2)
    }
    # The format of the text does not need a paragraph
    format <- list(text_format = c("b", "i"), text_font_size = 9:10)
    x <- do.call(component, c(list(name, c("T1", "T2")), format, as_paragraph))
    expect_match(x, "\\fs18{\\f0\\b T1}\\line\\fs20{\\f0\\i T2}\\par}", fixed = TRUE)
  }
})

test_that("lines of a footnote table are separate rows if they have different attributes", {
  row <- function(text, format, border = "") {
    paste0(
      "\\trowd\\trgaph108\\trleft0\\trqc\n",
      "\\clbrdrl\\brdrs\\brdrw15\\clbrdrt\\brdrw15\\clbrdrr\\brdrs\\brdrw15\\clbrdrb", border, "\\brdrw15\\clvertalt\\cellx9000\n",
      "\\pard\\hyphpar0\\sb15\\sa15\\fi0\\li0\\ri0", format, " ", text, "}\\cell\n\\intbl\\row\\pard"
    )
  }
  # The same output as in rtflite
  for (name in c("rtf_footnote", "rtf_source")) {
    expect_equal(
      component(name, c("F1", "F2"), text_justification = c("l", "r"), as_table = TRUE),
      paste(row("F1", "\\ql\\fs18{\\f0"), row("F2", "\\qr\\fs18{\\f0", "\\brdrs"), sep = "\n")
    )
  }
  expect_equal(
    component("rtf_footnote", c("F1", "F2"), text_format = c("b", "i")),
    paste(row("F1", "\\ql\\fs18{\\f0\\b"), row("F2", "\\ql\\fs18{\\f0\\i", "\\brdrs"), sep = "\n")
  )
  # Without different values, the lines are in one cell
  for (justification in list("l", c("l", "l"))) {
    expect_equal(
      component("rtf_footnote", c("F1", "F2"), text_justification = justification),
      row("F1\\line F2", "\\ql\\fs18{\\f0", "\\brdrs")
    )
  }

  args <- list(
    text_font = 1:2, text_font_size = 8:9, text_color = c("red", "blue"),
    text_background_color = c("red", "blue"), text_indent_first = 0:1, text_indent_left = 0:1,
    text_indent_right = 0:1, text_space = 1:2, text_space_before = 1:2, text_space_after = 1:2,
    text_convert = c(TRUE, FALSE), border_left = c("single", "dash"), border_right = c("single", "dash"),
    border_top = c("single", "dash"), border_bottom = c("single", "dash"), border_color_left = c("red", "blue"),
    border_color_right = c("red", "blue"), border_color_top = c("red", "blue"),
    border_color_bottom = c("red", "blue"), border_width = 1:2, cell_height = 1:2,
    cell_justification = c("l", "r"), cell_vertical_justification = c("top", "bottom")
  )
  for (arg in names(args)) {
    x <- do.call(component, c(list("rtf_footnote", c("F1", "F2")), args[arg]))
    y <- lapply(1:2, function(i) {
      do.call(component, c(list("rtf_footnote", c("F1", "F2")[i]), lapply(args[arg], `[`, i)))
    })
    # The bottom border is below the last line, if there is only one value
    if (arg != "border_bottom") y[[1]] <- sub("clbrdrb\\\\brdrs", "clbrdrb", y[[1]])
    expect_equal(x, paste(y, collapse = "\n"), info = arg)
  }
})

test_that("a format ends at the end of the line in a footnote table", {
  # The lines of the cell without the format of the cell
  cell <- function(name, text, ..., start = "\\fs18{\\f0 ") {
    x <- component(name, text, ..., as_table = TRUE)
    x <- regmatches(x, regexpr("\\\\fs[0-9]+\\{.*(?=\\}\\\\cell)", x, perl = TRUE))
    expect_true(startsWith(x, start))
    strsplit(substring(x, nchar(start) + 1), "\\line ", fixed = TRUE)[[1]]
  }
  for (name in c("rtf_footnote", "rtf_source")) {
    x <- cell(name, c("BSA (m^2)", "H_0: x", "\\b bold", "\\fs12 a \\ul b", "CI^a"))
    expect_equal(x, c(
      "BSA (m\\super 2)\\nosupersub", "H\\sub 0: x\\nosupersub", "\\b bold\\b0", "\\fs12 a \\ul b\\fs18\\ulnone",
      "CI\\super a"
    ))

    # Text without a format, and formats that end in the line
    text <- c(
      "a", "\\uc1\\u8805*", "{\\super a} \\\\b \\{\\b0 b\\}", "\\tab \\chpgn  \\endash a", "",
      "\\b a\\b0  b", "x\\super 2\\nosupersub  y", "\\uld a\\ulnone  b", "\\fs12 a\\fs18  b", "\\cf2 a\\cf0  b", "c"
    )
    expect_equal(cell(name, text, text_convert = FALSE), text)
  }

  # The formats are compared with those of the footnote
  text <- c("\\b a\\b0  b", "\\b0 a\\b  b", "\\sub a", "c")
  x <- cell("rtf_footnote", text, text_format = "b^", start = "\\fs18{\\f0\\b\\super ")
  expect_equal(x, c("\\b a\\b0  b\\b", "\\b0 a\\b  b", "\\sub a\\super", "c"))
  text <- c("\\cf2 a\\cf0  b", "\\f3 a\\f0  b", "\\fs12 a\\fs18  b", "c")
  x <- cell("rtf_footnote", text, text_color = "red", text_font = 4, start = "\\fs18{\\f3\\cf552 ")
  expect_equal(x, c("\\cf2 a\\cf0  b\\cf552", "\\f3 a\\f0  b\\f3", "\\fs12 a\\fs18  b", "c"))
})

test_that("a format of several lines is not changed in a footnote table", {
  # `end` has the control words after a line, with the index of the line as name
  expect_lines <- function(line, end = character(), start = "\\fs18{\\f0") {
    expected <- line
    i <- as.integer(names(end))
    expected[i] <- paste0(line[i], end)
    expect_equal(join_lines(line, start), paste(expected, collapse = "\\line "))
  }
  # The format is switched off in a line below
  expect_lines(c("\\i a", "b\\i0  c"))
  expect_lines(c("a\\super 2", "b", "c\\nosupersub  d"))
  expect_lines(c("\\ul a", "b\\ulnone  c"))
  expect_lines(c("\\b a", "b\\plain  c", "d"), end = c("2" = "\\fs18\\f0"))
  expect_lines(c("\\fs12 a", "b", "\\fs18 c"))
  expect_lines(c("\\b0 a", "b\\b c"), start = "\\b")
  # Other formats of these lines end
  expect_lines(c("\\b a\\super 2", "b\\b0  c", "d"), end = c("1" = "\\nosupersub"))
  expect_lines(c("\\i a", "b\\i0  c\\super 2", "d"), end = c("2" = "\\nosupersub"))
  # It is switched on first, or in a group
  expect_lines(c("a\\super 2", "b\\super 3\\nosupersub ", "c"), end = c("1" = "\\nosupersub"))
  expect_lines(c("\\b a", "{\\b0 b}", "c"), end = c("1" = "\\b0"))
  expect_lines(c("\\b a", "\\i0 b"), end = c("1" = "\\b0"))
  expect_lines(c("\\b0 a", "b\\b0 c"), end = c("1" = "\\b"), start = "\\b")
  # Not all programs switch it off
  expect_lines(c("a\\super 2\\super0  b", "c"), end = c("1" = "\\nosupersub"))
  expect_lines(c("\\charscalex80 a", "b"), end = c("1" = "\\charscalex100"))
  expect_lines("\\b a")
})

test_that("the pages have the same rows if the lines of a footnote are rows", {
  page <- function(...) {
    x <- data.frame(a = 1:30) |>
      rtf_page(nrow = 12) |>
      rtf_body() |>
      rtf_footnote(c("F1", "F2", "F3"), ...) |>
      rtf_encode(page_footnote = "all", verbose = TRUE)
    x$info$page
  }
  expect_equal(page(text_format = c("b", "", "")), page())
})

test_that("the border of the page is below the last line of a footnote", {
  border <- function(...) {
    x <- line_df |>
      rtf_page(border_last = "single", border_color_last = "red") |>
      rtf_body(as_colheader = FALSE) |>
      rtf_footnote(c("F1", "F2", "F3"), ...) |>
      rtf_encode(verbose = TRUE)
    regmatches(x$footnote, gregexpr("(?<=clbrdrb).*(?=.brdrw)", x$footnote, perl = TRUE))[[1]]
  }
  expect_equal(border(), "\\brdrs")
  expect_equal(border(border_bottom = "dash"), "\\brdrs")
  expect_equal(border(text_format = c("b", "", "")), c("", "", "\\brdrs"))
  expect_equal(border(border_bottom = c("dash", "single", "dash")), c("\\brdrdash", "\\brdrs", "\\brdrs"))
  # These lines are rows, also if the borders are the same with the border of the page
  expect_equal(border(border_bottom = c("single", "single", "double")), rep("\\brdrs", 3))
})

test_that("the last border color of the page is only below the last line of a footnote", {
  color <- function(...) {
    x <- data.frame(a = "1") |>
      rtf_page(border_color_last = "red") |>
      rtf_body() |>
      rtf_footnote(c("F1", "F2"), border_bottom = c("dash", "double"), ...) |>
      rtf_encode(verbose = TRUE)
    regmatches(x$footnote, gregexpr("(?<=clbrdrb).*(?=.clvertalt)", x$footnote, perl = TRUE))[[1]]
  }
  expect_equal(color(), c("\\brdrdash\\brdrw15", "\\brdrdb\\brdrw15\\brdrcf552"))
  expect_equal(color(border_color_bottom = "blue"), c("\\brdrdash\\brdrw15\\brdrcf26", "\\brdrdb\\brdrw15\\brdrcf552"))
})
