rtf <- function(tbl) paste(unlist(rtf_encode(tbl)), collapse = "\n")

test_that("the output does not depend on the order of the calls", {
  skip_on_cran() # Many combinations, which need several seconds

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
  # rtf_colheader() at every position
  for (i in 0:7) {
    expect_identical(build(append(setdiff(names(steps), "colheader"), "colheader", after = i)), expected)
  }
  expect_identical(build(rev(components)), build(components))

  set.seed(1)
  for (i in 1:20) {
    expect_identical(build(sample(names(steps))), expected)
  }
})

test_that("border colors and use_i18n of rtf_page() do not depend on the order", {
  df <- data.frame(g = c("A", "A", "B"), a = "\u00e9", b = c("x", "y", "z"))
  page <- list(
    list(border_color_first = "red"), list(border_color_last = "blue"),
    list(border_color_first = "red", border_color_last = "blue"), list(use_i18n = TRUE)
  )
  body <- list(
    list(), list(as_colheader = FALSE), list(page_by = "g"), list(subline_by = "g"),
    list(as_colheader = FALSE, border_color_top = "green", border_color_bottom = "green")
  )
  for (args in page) {
    set_page <- function(x) do.call(rtf_page, c(list(x), args))
    for (i in body) {
      build <- function(x) {
        x <- rtf_title(x, "\u00e9") |>
          rtf_subline("\u00e9") |>
          rtf_page_header("\u00e9") |>
          rtf_page_footer("\u00e9")
        if (is.null(i$as_colheader)) x <- rtf_colheader(x, paste(rep("\u00e9", 3 - ("page_by" %in% names(i) || "subline_by" %in% names(i))), collapse = " | "))
        do.call(rtf_body, c(list(x), i))
      }
      first <- suppressWarnings(rtf(build(set_page(df))))
      last <- suppressWarnings(rtf(set_page(build(df))))
      expect_identical(first, last)
      expect_no_match(first, "brdrcfNA")
      if (!is.null(args$use_i18n)) expect_no_match(first, "\u00e9")
    }
  }
  # The color is only used for the first and the last border
  x <- df |>
    rtf_body() |>
    rtf_page(border_color_first = "red", border_color_last = "blue") |>
    rtf()
  expect_equal(lengths(gregexpr("\\brdrdb\\brdrw15\\brdrcf552", x, fixed = TRUE)), 3)
  expect_equal(lengths(gregexpr("\\brdrdb\\brdrw15\\brdrcf26", x, fixed = TRUE)), 3)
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
  skip_on_cran() # Many combinations, which need several seconds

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
  expect_error(rtf_body(data.frame(a = 1), text_space = 1:2), "`text_space` must have length 1; got length 2")
  for (value in list("1", TRUE)) {
    expect_error(rtf_body(data.frame(a = 1), text_space = value), "`text_space` must be one of")
  }
  expect_error(rtf_body(data.frame(a = 1), text_space = 3), "`text_space` must be one of 1, 2, 1.5; got 3")
})

test_that("line space of titles, footnotes, and labels is used for the number of rows", {
  pages <- function(add) {
    x <- data.frame(s = "Site", a = 1:150) |>
      rtf_page(nrow = 30) |>
      add() |>
      rtf_encode(verbose = TRUE)
    length(x$body)
  }
  text <- rep("T", 4)
  for (space in c(1, 1.5, 2)) {
    # Rows on a page: 30 without the text and the column header, so there are 6, 7, or 8 pages
    expected <- ceiling(150 / (29 - 4 * space))
    expect_equal(pages(function(x) rtf_body(rtf_title(x, text, text_space = space))), expected)
    expect_equal(pages(function(x) rtf_body(rtf_title(x, text[1:2], text[1:2], text_space = space))), expected)
    expect_equal(pages(function(x) rtf_body(rtf_subline(x, text, text_space = space))), expected)
  }

  add <- function(space, as_table) {
    x <- rtf_body(rtf_page(data.frame(a = 1:3), nrow = 40), as_colheader = FALSE)
    x <- rtf_source(rtf_footnote(x, text, text_space = space, as_table = as_table), text, text_space = space)
    unlist(attr(rtf_nrow(x), "rtf_nrow_meta")[c("footnote", "source")])
  }
  for (as_table in c(TRUE, FALSE)) {
    expect_equal(add(1, as_table), c(footnote = 4, source = 4))
    expect_equal(add(1.5, as_table), c(footnote = 6, source = 6))
    expect_equal(add(2, as_table), c(footnote = 8, source = 8))
  }

  # The value of each line, and labels
  x <- rtf_title(data.frame(a = 1), c("T1", "T2", "T3"), text_space = c(1, 1.5, 2))
  expect_equal(attr(rtf_nrow(rtf_body(x)), "rtf_nrow_meta")$title, 5)
  # Two labels with four lines, and three rows with six lines
  x <- rtf_page(data.frame(s = "Site", r = "Region", a = 1:8), nrow = 10) |>
    rtf_body(subline_by = c("s", "r"), text_space = 2, as_colheader = FALSE) |>
    rtf_encode(verbose = TRUE)
  expect_equal(as.vector(table(x$info$page)), c(3, 3, 2))
})

test_that("hyphenation of the column header can be different for each column", {
  header <- function(value) {
    x <- data.frame(a = 1, b = 2) |>
      rtf_colheader("A | B", text_hyphenation = value) |>
      rtf_body() |>
      rtf()
    regmatches(x, gregexpr("hyphpar0?(?=\\\\)", x, perl = TRUE))[[1]][1:2]
  }
  expect_equal(header(c(TRUE, FALSE)), c("hyphpar", "hyphpar0"))
  expect_equal(header(TRUE), c("hyphpar", "hyphpar"))
  expect_error(header(c(TRUE, FALSE, TRUE)), "length")
})

test_that("last_row is deprecated", {
  expect_warning(rtf_body(data.frame(a = 1), last_row = FALSE), "deprecated")
  expect_silent(rtf_body(data.frame(a = 1)))
  expect_error(expect_no_warning(rtf_body(data.frame(a = 1), last_row = "bad")), "type")
})

test_that("values that are changed after rtf_body() are displayed", {
  skip_on_cran() # Many combinations, which need several seconds

  long <- paste(rep("long text", 60), collapse = " ")
  df <- data.frame(
    g = rep(c("A", "B", "-----"), each = 4), s = rep(c("S1", "S2"), c(8, 4)), a = "short", n = "10",
    stringsAsFactors = FALSE
  )
  format <- matrix(c("", "b"), nrow = nrow(df), ncol = ncol(df))
  body <- list(
    list(), list(page_by = "g"), list(page_by = "g", pageby_row = "first_row"), list(subline_by = "s"),
    list(group_by = "g"), list(subline_by = "s", page_by = "g", new_page = TRUE), list(page_by = c("s", "g")),
    list(page_by = "g", new_page = TRUE, rows_per_page = 3), list(page_by = "g", text_format = format)
  )
  change <- list(
    function(x) {
      x$n[1] <- "11 (*)"
      x
    },
    function(x) {
      x[3, "a"] <- long
      x
    },
    function(x) {
      x$n <- seq_len(nrow(x))
      x$n[2] <- NA
      x
    },
    function(x) {
      x$g <- factor(rep(c("A", "Group C", "D"), c(2, 3, 7)))
      x$s <- paste("Site", x$s)
      x
    },
    function(x) x[rev(seq_len(nrow(x))), ]
  )
  for (args in body) {
    add_body <- function(x) do.call(rtf_body, c(list(x), args))
    page <- function(x) rtf_page(x, nrow = 35, border_color_first = "red")
    before <- rtf(add_body(page(df)))
    for (f in change) {
      expected <- rtf(add_body(page(f(df))))
      expect_identical(rtf(f(add_body(page(df)))), expected)
      expect_false(identical(expected, before))
    }
    # rtf_page() after rtf_body(), and a list of tables
    expect_identical(rtf(page(f(add_body(df)))), expected)
    if (is.null(args$rows_per_page)) {
      x <- add_body(page(df))
      expect_identical(rtf(list(x, f(x))), rtf(list(x, add_body(page(f(df))))))
    }
  }

  # The attributes of a table that is not changed stay as they are
  x <- rtf_body(df, page_by = "g")
  expect_identical(update_changed_value(x), x)
  attr(attr(x, "rtf_pageby_row")$g, "text_justification")[1, 1] <- "r"
  expect_match(rtf(x), "\\\\qr[^\n]*\\{\\\\f0 A\\}")

  # Formats of the copies stay if the groups are the same, also with other labels
  bold <- matrix("", nrow = 12, ncol = 3)
  bold[1, 2] <- "b"
  attr(attr(x, "rtf_pageby_table"), "text_format") <- bold
  x$a[1] <- "new"
  x$g[1:4] <- "AA"
  expect_match(rtf(x), "\\\\qr[^\n]*\\{\\\\f0 AA\\}")
  expect_match(rtf(x), "\\{\\\\f0\\\\b new\\}")
  x$g[4] <- "B"
  expect_no_match(rtf(x), "\\\\qr|\\\\b new")
  y <- rtf_body(df, subline_by = "s")
  attr(attr(y, "rtf_by_subline_row"), "text_format") <- matrix("i", nrow = 2, ncol = 1)
  y$n[1] <- "11"
  expect_match(rtf(y), "\\{\\\\f0\\\\i S1\\}")
})

test_that("values of group_by can be removed after rtf_body()", {
  df <- data.frame(g = c("A", "A", "B", "B"), a = 1:4, stringsAsFactors = FALSE)
  x <- rtf_body(df, group_by = "g")
  expected <- rtf(x)
  x$g[c(2, 4)] <- ""
  expect_identical(rtf(x), expected)
  x$g[c(2, 4)] <- NA
  expect_identical(rtf(x), expected)

  # The first value of a group can be changed too
  x$g[1] <- "C"
  df$g <- c("C", "C", "B", "B")
  expect_identical(rtf(x), rtf(rtf_body(df, group_by = "g")))
})

test_that("repeated values of several group_by columns can be removed after rtf_body()", {
  df <- data.frame(
    p = "Drug", id = rep(c("S1", "S2"), each = 4), v = rep(c("V1", "V2"), each = 2, times = 2), n = 1:8,
    stringsAsFactors = TRUE
  )
  for (args in list(list(page_by = "p"), list(subline_by = "p"), list())) {
    body <- function(df) rtf_page(do.call(rtf_body, c(list(df, group_by = c("id", "v")), args)), nrow = 14)
    x <- body(df)
    x$id <- ifelse(duplicated(df$id), "", as.character(df$id))
    expect_identical(rtf(x), rtf(body(df)))
    x$v <- ifelse(duplicated(df[c("id", "v")]), NA, as.character(df$v))
    expect_identical(rtf(x), rtf(body(df)))
  }
})

test_that("rows can have another order after repeated values of group_by were removed", {
  df <- data.frame(id = c("S1", "S1", "S2", "S2"), n = 1:4, stringsAsFactors = FALSE)
  row <- c(3, 4, 1, 2)
  expected <- rtf(rtf_body(df[row, ], group_by = "id"))

  x <- rtf_body(df, group_by = "id")[row, ]
  x$id[duplicated(x$id)] <- ""
  expect_identical(rtf(x), expected)

  x <- rtf_body(df, group_by = "id")
  x$id[duplicated(x$id)] <- ""
  expect_identical(rtf(x[row, ]), expected)

  # The row names are new, but the rows have the same order
  x <- rtf_body(df[row, ], group_by = "id")
  x$id[duplicated(x$id)] <- ""
  rownames(x) <- NULL
  expect_identical(rtf(x), expected)
})

test_that("removed values of group_by belong to their group if rows are moved", {
  df <- data.frame(id = rep(c("S1", "S2"), each = 3), n = paste0("n", 1:6), stringsAsFactors = FALSE)
  removed <- function(x, row) {
    x$id[duplicated(x$id)] <- ""
    x[row, ]
  }
  x <- rtf_body(df, group_by = "id")

  # Rows are moved in their group
  row <- c(3, 1, 2, 5, 4, 6)
  expected <- rtf(rtf_body(df[row, ], group_by = "id"))
  expect_identical(rtf(removed(x, row)), expected)
  expect_identical(rtf(removed(x[row, ], 1:6)), expected)

  # The groups are not together
  row <- c(1, 2, 4, 3, 5, 6)
  expect_error(rtf_encode(removed(x, row)), "Data is not sorted by id")
  expect_error(rtf_encode(removed(x[row, ], 1:6)), "Data is not sorted by id")

  # Other values are changed too
  row <- c(4:6, 1:3)
  changed <- data.frame(id = rep(c("B", "A"), each = 3), n = "", stringsAsFactors = FALSE)
  x <- removed(x, row)
  x$id[c(1, 4)] <- c("B", "A")
  x$n <- ""
  expect_identical(rtf(x), rtf(rtf_body(changed, group_by = "id")))

  # New groups for the rows in their new order, with and without repeated values
  new_group <- function(row, id, full) {
    x <- rtf_body(df, group_by = "id")[row, ]
    x$id <- id
    expect_identical(rtf(x), rtf(rtf_body(data.frame(id = full, n = df$n[row], stringsAsFactors = FALSE), group_by = "id")))
  }
  new_group(c(1, 3, 2, 4:6), c("A", "", "B", "C", "", ""), c("A", "A", "B", "C", "C", "C"))
  new_group(c(2, 1, 3:6), c("A", "B", "", "C", "", ""), c("A", "B", "B", "C", "C", "C"))
  new_group(c(1, 2, 4, 3, 5, 6), c("S1", "", "", "S2", "", ""), df$id)
  new_group(c(1, 3, 2, 5, 6, 4), c("S1", "", "", "", "S2", ""), c("S1", "S1", "S1", "S1", "S2", "S2"))

  # A new value in one of two columns
  two <- data.frame(id = c("S1", "S1", "S2"), v = "x", n = 1:3, stringsAsFactors = FALSE)
  x <- rtf_body(two, group_by = c("id", "v"))
  x$id[2] <- x$v[2] <- ""
  x <- x[c(3, 1, 2), ]
  x$id[2] <- "S1*"
  two <- data.frame(id = c("S2", "S1*", "S1*"), v = "x", n = c(3, 1, 2), stringsAsFactors = FALSE)
  expect_identical(rtf(x), rtf(rtf_body(two, group_by = c("id", "v"))))

  # The first value of a group is removed, and no value is above it
  x <- rtf_body(df, group_by = "id")
  x$id[4] <- ""
  expect_equal(restore_repeated_value(x, attr(x, "rtf_body_value"), "id", NULL)$id, c("S1", "S1", "S1", "", "S2", "S2"))
})

test_that("rows can be moved and have new row names", {
  # The data was sorted before rtf_body(), so the new names 1, 2, 3, ... are also names in rtf_body()
  raw <- data.frame(g = c("B", "C", "", "C"), n = paste0("n", 1:4), stringsAsFactors = FALSE)
  df <- raw[order(raw$g), ]
  row <- c(2, 4, 3, 1)
  x <- rtf_body(df, group_by = "g")[row, ]
  rownames(x) <- NULL
  x$g[duplicated(x$g)] <- ""
  expect_identical(rtf(x), rtf(rtf_body(df[row, ], group_by = "g")))

  # NA instead of repeated empty values
  df <- data.frame(g = rep(c("", "S1", "S2"), each = 2), n = paste0("n", 1:6), stringsAsFactors = FALSE)
  row <- c(3:6, 1, 2)
  x <- rtf_body(df, group_by = "g")[row, ]
  rownames(x) <- NULL
  x$g[duplicated(x$g)] <- NA
  expect_identical(rtf(x), rtf(rtf_body(df[row, ], group_by = "g")))
})

test_that("empty values of group_by are values of their own", {
  df <- data.frame(p = rep(c("Drug", "Placebo"), each = 3), g = c("", "Week 2", "Week 4"), n = 1:6, stringsAsFactors = FALSE)
  body <- list(
    list(group_by = "g", page_by = "p"), list(group_by = "g", subline_by = "p"), list(group_by = c("p", "g")),
    list(group_by = "g", page_by = "p", pageby_row = "first_row")
  )
  for (empty in c("", NA)) {
    df$g[c(1, 4)] <- empty
    changed <- df
    changed$n[2] <- "2*"
    for (args in body) {
      x <- do.call(rtf_body, c(list(df), args))
      x$n[2] <- "2*"
      expect_identical(rtf(x), rtf(do.call(rtf_body, c(list(changed), args))))
    }
  }

  # NA is replaced with "" if repeated values are removed
  df <- data.frame(g = c("", "A", "A", NA, NA), n = 1:5, stringsAsFactors = FALSE)
  x <- rtf_body(df, group_by = "g")
  expected <- rtf(x)
  x$g[duplicated(x$g)] <- ""
  expect_identical(rtf(x), expected)
  # The rows have another order
  df <- data.frame(g = c("A", "A", "B", ""), v = "V1", n = 1:4, stringsAsFactors = FALSE)
  row <- c(3, 4, 1, 2)
  expect_identical(rtf(rtf_body(df, group_by = c("g", "v"))[row, ]), rtf(rtf_body(df[row, ], group_by = c("g", "v"))))

  # A new value is only for its row if the other rows were empty before
  x$g[4] <- "B"
  expect_equal(restore_repeated_value(x, attr(x, "rtf_body_value"), "g", NULL)$g, c("", "A", "A", "B", ""))

  # NA is replaced with "" after rows were moved
  df <- data.frame(g = c("", "", NA, "B"), n = c(1, 3, 2, 4), stringsAsFactors = FALSE)
  x <- rtf_body(df, group_by = "g")
  x <- x[order(x$n), ]
  x$g[is.na(x$g)] <- ""
  expect_identical(rtf(x), rtf(rtf_body(data.frame(g = c("", "", "", "B"), n = 1:4, stringsAsFactors = FALSE), group_by = "g")))

  # NA and "" are different values if a value is between them
  df <- data.frame(g = c("", "X", NA), n = 1:3, stringsAsFactors = FALSE)
  x <- rtf_body(data.frame(g = "", n = 1:3, stringsAsFactors = FALSE), group_by = "g")
  x$g <- df$g
  expect_identical(rtf(x), rtf(rtf_body(df, group_by = "g")))
})

test_that("formats stay in their row if other rows are the labels", {
  df <- data.frame(g = rep(c("A", "-----"), c(4, 3)), a = paste0("r", 1:7), stringsAsFactors = FALSE)
  format <- matrix("", 7, 2)
  format[4, ] <- "b"
  body <- function(df) rtf_body(df, page_by = "g", pageby_row = "first_row", text_format = format, as_colheader = FALSE)
  x <- body(df)
  df$g <- x$g <- rep(c("-----", "B"), c(3, 4))
  expect_identical(rtf(x), rtf(body(df)))
})

test_that("values that are changed after rtf_body() are checked", {
  df <- data.frame(g = c("A", "A", "B"), a = 1:3)
  message <- function(x) tryCatch(rtf(x), error = conditionMessage)
  after <- ". The values were changed after `rtf_body()`; change them before `rtf_body()`"
  for (args in list(list(page_by = "g"), list(subline_by = "g"), list(group_by = "g"))) {
    x <- do.call(rtf_body, c(list(df), args))
    x$g <- c("A", "B", "A")
    expect_equal(message(x), paste0("Data is not sorted by g", after))
  }
  x <- rtf_body(df, page_by = "g")
  x$g[1] <- NA
  expect_match(message(x), "`page_by` column 'g' has missing values")
  x$g <- 1:3
  x$a <- list(1, 2, 3)
  expect_match(message(x), "Column `a` of `tbl` is a list")
  x$a <- 3
  names(x) <- c("G", "a")
  expect_match(message(x), "`page_by` must name columns of `tbl`; not found: g")

  x <- rtf_body(data.frame(g = "A", a = 1:4), page_by = "g", pageby_row = "first_row")
  x$g[4] <- "B"
  expect_equal(message(x), paste0("first_row can not be used if a group only have one record", after))
})

test_that("the number of rows and columns can not be changed after rtf_body()", {
  df <- data.frame(g = c("A", "A", "B", "B"), a = 1:4)
  message <- function(x) tryCatch(rtf(x), error = conditionMessage)
  size <- function(name, unit, before, after) {
    paste0(
      "The number of ", unit, " of `", name, "` was ", before, " in `rtf_body()`, and is ", after, " now. ",
      "Add or remove rows and columns before `rtf_body()`"
    )
  }
  for (args in list(list(), list(page_by = "g"), list(subline_by = "g"), list(group_by = "g", cell_nrow = 1))) {
    x <- do.call(rtf_body, c(list(df), args))
    expect_equal(message(head(x, 2)), size("tbl", "rows", 4, 2))
    expect_equal(message(rbind(x, x)), size("tbl", "rows", 4, 8))
    expect_equal(message(list(x, x[1, ])), size("tbl[[2]]", "rows", 4, 1))
    more <- less <- moved <- x
    moved$g <- NULL
    moved$g <- df$g
    expect_equal(
      message(moved), "The columns of `tbl` have another order than in `rtf_body()`. Change the order before `rtf_body()`"
    )
    more$b <- 1
    less$a <- NULL
    expect_equal(message(more), size("tbl", "columns", 2, 3))
    expect_equal(message(less), size("tbl", "columns", 2, 1))

    # A table that has lost all rows is a table without rows
    expect_identical(rtf(x[0, ]), rtf(do.call(rtf_body, c(list(df[0, ]), args))))
  }
})
