test_that("Test case when page_by is NULL and new_page is TRUE", {
  expect_error(iris[1:2, ] |>
    rtf_body() |>
    rtf_pageby(page_by = NULL, new_page = TRUE, pageby_header = TRUE))
})

test_that("Test case when page_by is not NULL and data is sorted by the page_by variable", {
  expect_output(str(iris[1:2, ] |>
    dplyr::arrange(Petal.Length) |>
    rtf_body() |>
    rtf_pageby(
      page_by = c("Petal.Length"), new_page = TRUE,
      pageby_header = TRUE
    )), "2 obs")

  a <- iris[1:2, ] |>
    dplyr::arrange(Sepal.Width) |>
    rtf_body() |>
    rtf_pageby(
      page_by = c("Sepal.Width"), new_page = TRUE,
      pageby_header = TRUE
    )
  expect_equal(attributes(a)$rtf_pageby$by_var, "Sepal.Width")
})

test_that("Test if page_by attributes are assigned correctly to tbl", {
  x <- iris[1:2, ] |>
    dplyr::arrange(Petal.Length) |>
    rtf_body() |>
    rtf_pageby(page_by = c("Petal.Length"), new_page = TRUE, pageby_header = TRUE)

  expect_true(attributes(x)$rtf_pageby$new_page)
  expect_equal(attributes(x)$rtf_pageby$by_var, "Petal.Length")
  expect_equal(attributes(x)$rtf_pageby$id, factor(x$Petal.Length))
  expect_true(attributes(x)$rtf_pageby$pageby_header)

  y <- iris[1:2, ] |>
    rtf_body() |>
    rtf_pageby(page_by = NULL, new_page = FALSE, pageby_header = TRUE)

  expect_false(attributes(y)$rtf_pageby$new_page)
  expect_equal(attributes(y)$rtf_pageby$by_var, NULL)
  expect_equal(attributes(y)$rtf_pageby$id, NULL)
})


test_that("Test if there are more than one page_by variables", {
  x <- iris[1:60, ] |>
    dplyr::arrange(Petal.Width, Petal.Length) |>
    rtf_body() |>
    rtf_pageby(page_by = c("Petal.Width", "Petal.Length"), new_page = TRUE, pageby_header = TRUE)

  expect_true(attributes(x)$rtf_pageby$new_page)
  expect_equal(attributes(x)$rtf_pageby$by_var, c("Petal.Width", "Petal.Length"))
  expect_true(attributes(x)$rtf_pageby$pageby_header)
})

# add tests for new features
test_that("Test case when pageby_row='first_row'", {
  x <- iris[c(1:4, 51:54), 3:5] |>
    dplyr::mutate(s2 = paste0(Species, 1:2), s3 = s2) |>
    dplyr::arrange(Species, s2) |>
    rtf_colheader("patelLength|patelWidth|s3") |>
    rtf_body(subline_by = "Species") |>
    rtf_pageby(
      page_by = "s2",
      pageby_row = "first_row"
    )

  expect_false(attributes(x)$rtf_pageby$new_page)
  expect_equal(attributes(x)$rtf_pageby$by_var, "s2")
  expect_true(attributes(x)$rtf_pageby$pageby_header)
  expect_equal(attributes(x)$rtf_pageby$pageby_row, "first_row")
})


test_that("Test case when subline is not NULL", {
  x <- iris[c(1:4, 51:54), 3:5] |>
    dplyr::mutate(s2 = paste0(Species, 1:2), s3 = s2) |>
    dplyr::arrange(Species, s2) |>
    rtf_colheader("patelLength|patelWidth|s3") |>
    rtf_body(subline_by = "Species") |>
    rtf_pageby(
      page_by = "s2",
      pageby_row = "first_row"
    )

  expect_equal(as.character(attributes(x)$rtf_by_subline_row$x), unique(x$Species))
  expect_equal(attributes(x)$rtf_by_subline$by_var, "Species")
  expect_equal(attributes(x)$rtf_by_subline$new_page, TRUE)
})

# Cells of each table row, without the RTF code, pasted with a space
row_text <- function(tbl) {
  row <- strsplit(paste(rtf_encode(tbl)$body, collapse = "\n"), "\\intbl\\row", fixed = TRUE)[[1]]
  cell <- regmatches(row, gregexpr("(?<=\\\\f0 )[^}]*(?=\\}\\\\cell)", row, perl = TRUE))
  vapply(cell[lengths(cell) > 0], paste, character(1), collapse = " ")
}
# Table rows in each page
page_row <- function(tbl) {
  page <- strsplit(paste(rtf_encode(tbl)$body, collapse = "\n"), "\\page{", fixed = TRUE)[[1]]
  lengths(regmatches(page, gregexpr("\\intbl\\row", page, fixed = TRUE)))
}

test_that("pageby_row = 'first_row' displays each record once, with the columns of the table", {
  tbl <- data.frame(
    g = rep(c("G1", "G2"), each = 4), h = rep(c("H1", "H2"), each = 2),
    id = 1:8, x = letters[1:8], stringsAsFactors = FALSE
  )
  tbl <- rtf_colheader(tbl, "ID | X")
  record <- c("ID X", paste(1:8, letters[1:8]))

  x <- rtf_body(tbl, page_by = c("g", "h"), pageby_row = "first_row")
  expect_equal(row_text(x), record)
  body <- paste(rtf_encode(x)$body, collapse = "\n")
  expect_equal(unique(regmatches(body, gregexpr("cellx[0-9]+", body))[[1]]), c("cellx4500", "cellx9000"))

  # Each subline has a new page with the column header
  x <- rtf_body(tbl, page_by = "h", subline_by = "g", pageby_row = "first_row")
  expect_equal(row_text(x), c(record[1:5], record[c(1, 6:9)]))
})

test_that("a group with the label '-----' uses no line of the page", {
  tbl <- data.frame(g = rep(c("-----", "G2", "G3"), each = 30), id = 1:90, stringsAsFactors = FALSE)
  tbl <- rtf_colheader(tbl, "ID")
  expect_equal(page_row(rtf_body(tbl, page_by = "g")), c(39, 40, 18))
  expect_equal(page_row(rtf_body(tbl, page_by = "g", pageby_row = "first_row")), c(39, 40, 16))

  # The label is accepted for groups that are not next to each other
  tbl <- data.frame(g = c("-----", "A", "A", "-----", "B", "B"), id = 1:6, stringsAsFactors = FALSE)
  expect_equal(row_text(rtf_body(tbl, page_by = "g")), c("id", "1", "A", "2", "3", "4", "B", "5", "6"))
  tbl <- data.frame(a = "A", b = c("-----", "x", "x", "-----"), id = 1:4, stringsAsFactors = FALSE)
  expect_equal(row_text(rtf_body(tbl, page_by = c("a", "b"))), c("id", "A", "1", "x", "2", "3", "4"))
  # In other variables, it is a value like all others
  expect_error(rtf_body(data.frame(s = c("-----", "A", "-----")), subline_by = "s"), "Data is not sorted by s")
  expect_error(rtf_body(data.frame(s = c("-----", "A", "-----")), group_by = "s"), "Data is not sorted by s")

  tbl$b[4] <- "y"
  tbl$b[3] <- "-----"
  tbl$b[1] <- "y"
  expect_error(rtf_body(tbl, page_by = c("a", "b")), "Data is not sorted")
})

test_that("cell_nrow defines the lines of each row with page_by and subline_by", {
  tbl <- data.frame(s = rep(c("S1", "S2"), each = 6), g = rep(c("A", "B"), each = 3), id = 1:12, stringsAsFactors = FALSE)
  tbl <- rtf_page(tbl, nrow = 10)
  nrow <- c(3, 1, 2, 1, 4, 1, 1, 2, 1, 1, 1, 3)
  info <- function(...) rtf_encode(rtf_body(tbl, cell_nrow = nrow, ...), verbose = TRUE)$info
  line <- function(x) as.vector(tapply(x$nrow, x$page, sum))

  # A page has 9 lines without the column header, and one line for the subline
  x <- info(page_by = "s")
  expect_equal(x$nrow[!x$pageby], nrow)
  # The label is one line
  expect_equal(unique(x$nrow[x$pageby]), 1)
  expect_lte(max(line(x)), 9)

  x <- info(subline_by = "s")
  expect_equal(x$nrow, nrow)
  expect_equal(line(x), c(7, 5, 6, 3))

  x <- info(subline_by = "s", page_by = "g", pageby_row = "first_row")
  expect_equal(x$nrow[1:3], nrow[1:3])
  expect_lte(max(line(x)), 8)

  # One value for all rows
  x <- rtf_encode(rtf_body(tbl, page_by = "s", cell_nrow = 2), verbose = TRUE)$info
  expect_equal(x$nrow, 2 - x$pageby)
})

test_that("the first row of the table has the border of the page if there is no column header", {
  tbl <- data.frame(g = rep(c("A", "B"), each = 20), id = 1:40, stringsAsFactors = FALSE)
  top <- function(tbl, ...) {
    body <- rtf_encode(rtf_body(tbl, page_by = "g", as_colheader = FALSE, ...))$body
    row <- unlist(strsplit(body, "\\intbl\\row", fixed = TRUE))
    border <- regmatches(row, regexpr("clbrdrt\\\\brdrdb\\\\brdrw15(\\\\brdrcf[0-9]+)?", row))
    c(grep("\\clbrdrt\\brdrdb", row, fixed = TRUE), if (any(grepl("brdrcf", border))) "color")
  }

  # Only the first row of the document, and not the page by row that is repeated in page 2
  tbl <- rtf_page(tbl, nrow = 15)
  expect_equal(top(tbl, pageby_row = "first_row"), 1)
  expect_equal(top(rtf_page(tbl, nrow = 15, border_color_first = "red"), pageby_row = "first_row"), c("1", "color"))

  tbl$g[1:20] <- "-----"
  expect_equal(top(tbl, pageby_row = "first_row"), 1)
})

test_that("the first page by row has the border of the page if there is no column header", {
  tbl <- data.frame(
    s = rep(c("S1", "S2"), each = 4), g = rep(c("A", "B"), each = 4), h = rep(c("C", "D"), each = 4), id = 1:8,
    stringsAsFactors = FALSE
  )
  # Text and top border of the first cell of the first rows in each page
  top <- function(tbl, ..., n = 3) {
    if (is.data.frame(tbl)) tbl <- rtf_body(tbl, ..., as_colheader = FALSE)
    body <- paste(unlist(rtf_encode(tbl)), collapse = "\n")
    lapply(strsplit(body, "\\page{", fixed = TRUE)[[1]], function(page) {
      row <- utils::head(strsplit(page, "\\trowd", fixed = TRUE)[[1]][-1], n)
      border <- sub(".*?clbrdrt(.*?)\\\\brdrw15((\\\\brdrcf[0-9]+)?).*", "\\1\\2", gsub("\n", "", row), perl = TRUE)
      stats::setNames(border, sub(".*?\\{\\\\f0 (.*?)\\}.*", "\\1", gsub("\n", "", row), perl = TRUE))
    })
  }
  single <- "\\brdrs"
  double <- "\\brdrdb"

  # A row at the top of page 2 has the border of the body
  first <- list(c(A = double, "1" = single, "2" = ""), c(A = single, "4" = single, B = single))
  expect_equal(top(rtf_page(tbl[1:6, c("g", "id")], nrow = 5), page_by = "g"), first)
  first[[2]] <- c("4" = single, B = single, "5" = "")
  expect_equal(top(rtf_page(tbl[1:6, c("g", "id")], nrow = 5), page_by = "g", pageby_header = FALSE), first)

  # A new page, and the lines of subline_by
  first <- list(c(A = double, "1" = single, "2" = ""), c(B = single, "5" = single, "6" = ""))
  expect_equal(top(tbl[c("g", "id")], page_by = "g", new_page = TRUE), first)
  expect_equal(top(tbl[c("s", "g", "id")], page_by = "g", subline_by = "s"), first)

  # Only the first of several page by rows
  expect_equal(top(tbl[c("g", "h", "id")], page_by = c("g", "h")), list(c(A = double, C = single, "1" = single)))

  # A group without label
  x <- tbl[c("g", "h", "id")]
  x$g[1:4] <- "-----"
  expect_equal(top(x, page_by = c("g", "h")), list(c(C = double, "1" = single, "2" = "")))
  expect_equal(top(x[c("g", "id")], page_by = "g"), list(c("1" = double, "2" = "", "3" = "")))

  # The borders of the body are displayed in the first record
  x <- rtf_page(tbl[c("g", "id")], border_first = "dash", border_color_first = "red")
  first <- c(A = "\\brdrdash\\brdrcf552", "1" = "\\brdrdot\\brdrcf26", "2" = "")
  expect_equal(top(x, page_by = "g", border_first = "dot", border_color_first = "blue"), list(first))

  # No border of the page
  x <- tbl[c("g", "id")]
  expect_equal(top(rtf_page(x, border_first = ""), page_by = "g"), list(c(A = "", "1" = single, "2" = "")))
  expect_equal(top(rtf_page(x, border_first = NULL), page_by = "g"), list(c(A = single, "1" = single, "2" = "")))

  # Only the first table of a list
  x <- rtf_body(x[1:2, ], page_by = "g", as_colheader = FALSE)
  first <- c(A = double, "1" = single, "2" = "", A = single, "1" = single, "2" = "")
  expect_equal(top(list(x, x), n = 6), list(first))

  # The border is above the column header
  x <- rtf_body(tbl[c("g", "id")], page_by = "g")
  expect_equal(top(list(x)), list(c(id = double, A = single, "1" = single)))
})
