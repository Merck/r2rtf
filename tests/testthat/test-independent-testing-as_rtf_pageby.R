test_that("Test for case when output has title, footnote and source", {
  x <- iris[1:2, ] |>
    rtf_title("Title") |>
    rtf_footnote("Footnote") |>
    rtf_source("DataSource") |>
    rtf_body() |>
    rtf_pageby(page_by = "Species", new_page = TRUE, pageby_header = TRUE) |>
    as_rtf_pageby()

  expect_snapshot_output(x)
})

test_that("Test the pageby rows are the last rows of a page", {
  x <- iris |>
    rtf_title("Title") |>
    rtf_footnote("Footnote") |>
    rtf_source("DataSource") |>
    rtf_body() |>
    rtf_pageby(page_by = "Species", new_page = TRUE, pageby_header = FALSE)

  y <- as.data.frame(attributes(as_rtf_pageby(x))) |>
    dplyr::group_by(info.id) |>
    dplyr::summarise_all(dplyr::last) |>
    dplyr::mutate(row = substr(as.character(info.page), 1, 1))

  z <- as.data.frame(table(x$Species)) |>
    dplyr::mutate(cu = cumsum(Freq))
  z <- z |> dplyr::mutate(cum = cu + as.numeric(rownames(z)))

  expect_equal(y$row, rownames(y))
  expect_equal(y$info.index, z$cum)
  expect_false(all(y$info.pageby))
})

test_that("Test if border type/color for first/last row are assigned correctly", {
  x <- iris |>
    rtf_body(
      border_first = c("single", "dash", "dot", "triple", ""),
      border_last = c("single", "dash", "dot", "triple", ""),
      border_color_top = c("black", "gold", "ivory", "blue", "white"),
      border_color_bottom = c("black", "gold", "ivory", "blue", "white"),
      border_color_first = c("azure", "gold", "ivory", "bisque", "white"),
      border_color_last = c("red", "gold", "ivory", "bisque", "white")
    ) |>
    rtf_pageby(page_by = "Species", new_page = TRUE, pageby_header = TRUE) |>
    as_rtf_pageby()

  attr(x, "info") <- NULL

  expect_snapshot_output(x[1])
})

test_that("Test if page_dict attribute is created for tbl", {
  x <- iris |>
    rtf_body() |>
    rtf_pageby(page_by = "Species", new_page = TRUE, pageby_header = FALSE)

  y <- as_rtf_pageby(x)

  expect_equal(names(attributes(y)), "info")
  if (interactive()) expect_snapshot_output(y)
})


test_that("Test for more than one page_by var", {
  x <- iris |>
    dplyr::mutate(cat = rep(1:5, 30)) |>
    dplyr::arrange(Species, cat) |>
    rtf_page(nrow = 5) |>
    rtf_body() |>
    rtf_pageby(page_by = c("Species", "cat"), new_page = TRUE, pageby_header = TRUE)

  y <- as_rtf_pageby(x)
  expect_equal(names(attributes(y)), c("names", "info"))
  if (interactive()) expect_snapshot_output(y)
})


test_that("Test if new_page is FALSE and group_by is NOT NULL", {
  iris1 <- iris
  iris1$cat <- iris1$Species
  x <- iris1 |>
    rtf_body(group_by = "cat") |>
    rtf_pageby(page_by = "Species", new_page = FALSE, pageby_header = FALSE)
  y <- as_rtf_pageby(x)

  expect_equal(names(attributes(y)), "info")

  if (interactive()) expect_snapshot_output(y)
})

test_that("Test whether lines with '-----' were removed correctly", {
  x <- dplyr::distinct(iris |> subset(Species != "virginica"), Species, .keep_all = TRUE) |>
    dplyr::mutate(Species = ifelse(Species == "setosa", "-----", Species)) |>
    rtf_colheader("Sepal.Length | Sepal.Width | Petal.Length | Petal.Width",
      col_rel_width = rep(1, 4)
    ) |>
    rtf_body(
      page_by = "Species",
      text_justification = c(rep("c", 4), "l"),
      border_top = c(rep("", 4), "single"),
      border_bottom = c(rep("", 4), "single")
    ) |>
    rtf_encode()

  expect_snapshot_output(x$body)
})


test_that("Test when using subline_by and page_by together in rtf_body", {
  tbl1 <- iris[c(1:4, 51:54), 3:5] |>
    dplyr::mutate(s2 = paste0(Species, 1:2), s3 = s2) |>
    dplyr::arrange(Species, s2) |>
    rtf_body(
      subline_by = "s2",
      page_by = "Species"
    ) |>
    rtf_encode()

  expect_snapshot_output(tbl1$body)
})


test_that("Test when using subline_by and page_by with pageby_row = 'first_row' in rtf_body", {
  tbl2 <- iris[c(1:4, 51:54), 3:5] |>
    dplyr::mutate(s2 = paste0(Species, 1:2), s3 = s2) |>
    dplyr::arrange(Species, s2) |>
    rtf_body(
      subline_by = "s2",
      page_by = "Species",
      pageby_row = "first_row"
    ) |>
    rtf_encode()

  expect_snapshot_output(tbl2$body)
})

# Rows on each page: "S" is a section row and "d" is a data row
page_layout <- function(tbl) {
  info <- rtf_encode(tbl, verbose = TRUE)$info
  as.vector(tapply(ifelse(info$pageby, "S", "d"), info$page, paste, collapse = ""))
}

test_that("Section rows stay with their first data row if rows move for footnotes", {
  adsl <- r2rtf_adsl[order(r2rtf_adsl$TRT01A, r2rtf_adsl$USUBJID), ]
  adsl <- head(adsl[c("TRT01A", "USUBJID", "AGE", "SEX")], 7)

  layout <- function(tbl, nrow, page_by) {
    tbl |>
      rtf_page(nrow = nrow) |>
      rtf_body(page_by = page_by) |>
      rtf_footnote(c("Footnote 1", "Footnote 2", "Footnote 3")) |>
      page_layout()
  }

  # Examples in issue #298
  expect_equal(layout(adsl, 9, c("TRT01A", "USUBJID")), c("SSdSd", "SSdSdSd", "SSdSd"))
  expect_equal(layout(adsl[-1], 9, "USUBJID"), c("SdSdSd", "SdSd", "SdSd"))

  for (nrow in 7:20) {
    expect_no_match(layout(adsl, nrow, c("TRT01A", "USUBJID")), "S$")
    expect_no_match(layout(adsl[-1], nrow, "USUBJID"), "S$")
  }
})

test_that("Only rows of the last page move for footnotes", {
  x <- data.frame(trt = rep(c("A", "B"), c(5, 1)), x = 1:6) |>
    rtf_page(nrow = 6) |>
    rtf_body(page_by = "trt", new_page = TRUE) |>
    rtf_footnote(c("Footnote 1", "Footnote 2", "Footnote 3"))

  expect_equal(page_layout(x), c("Sddd", "Sdd", "Sd"))
})

test_that("Section rows stay with a data row that is taller than a page", {
  x <- data.frame(trt = c("A", "A", "B"), x = c("a", "b", strrep("word ", 200))) |>
    rtf_page(nrow = 5) |>
    rtf_body(page_by = "trt")

  expect_equal(page_layout(x), c("Sdd", "Sd"))
})

test_that("Fewer rows move for footnotes if three rows are the whole last page", {
  layout <- function(n, nrow, footnote, group = "G", ...) {
    data.frame(g = group, x = seq_len(n)) |>
      rtf_page(nrow = nrow) |>
      rtf_body(page_by = "g", ...) |>
      rtf_footnote(paste("Footnote", seq_len(footnote))) |>
      page_layout()
  }

  # One column header, one section row, three data rows, and two footnotes are seven lines
  expect_equal(layout(3, nrow = 7, footnote = 2), "Sddd")
  expect_equal(layout(3, nrow = 6, footnote = 2), c("Sd", "Sdd"))
  expect_equal(layout(3, nrow = 6, footnote = 3), c("Sdd", "Sd"))
  expect_equal(layout(2, nrow = 5, footnote = 2), c("Sd", "Sd"))

  # Section rows that are not displayed do not use a line
  expect_equal(layout(3, nrow = 6, footnote = 2, group = "-----"), "ddd")
  expect_equal(layout(3, nrow = 6, footnote = 3, group = "-----"), c("d", "dd"))
  expect_equal(layout(3, nrow = 6, footnote = 3, pageby_header = FALSE), c("Sd", "dd"))

  # The page is not split if the table has only one data row
  x <- data.frame(g = "G", x = 1) |>
    rtf_page(nrow = 4) |>
    rtf_body(page_by = "g") |>
    rtf_footnote("Footnote") |>
    rtf_encode(verbose = TRUE)
  expect_equal(x$info$page, c(1, 1))
})

# Text of the table cells on each page
page_text <- function(tbl) {
  body <- rtf_encode(tbl, verbose = TRUE)$body
  text <- regmatches(body, gregexpr("(?<=\\\\f0 )[^}]*(?=\\}\\\\cell)", body, perl = TRUE))
  unname(vapply(text, paste, character(1), collapse = " "))
}

test_that("Section rows are repeated for the correct subline_by section", {
  x <- data.frame(
    site = rep(c("SiteA", "SiteB"), each = 4),
    group = rep(c("G1", "G1", "G2", "G2"), 2),
    x = 1:8
  )
  expected <- paste(x$group, x$x)

  expect_equal(page_text(rtf_body(x, subline_by = "site", page_by = "group", rows_per_page = 1)), expected)

  # One column header, one section row, and one data row on each page
  x <- rtf_page(x, nrow = 3)
  expect_equal(page_text(rtf_body(x, subline_by = "site", page_by = "group")), expected)
})

test_that("Section rows are repeated with two page_by variables", {
  x <- data.frame(
    outer = rep(c("O1", "O2"), each = 6),
    inner = rep(c("I1", "I2"), each = 3, times = 2),
    x = paste0("x", 1:12)
  )

  expect_equal(
    page_text(rtf_body(x, page_by = c("outer", "inner"), rows_per_page = 2))[1:3],
    c("O1 I1 x1 x2", "O1 I1 x3 I2 x4", "O1 I2 x5 x6")
  )

  # The section row of `outer` is its first row, including the value of `inner`, and the reverse
  text <- page_text(rtf_body(x,
    page_by = c("outer", "inner"), pageby_row = "first_row", rows_per_page = 1
  ))
  expect_equal(text[1:4], c("I1 x1 O1 x1 x2", "I1 x1 O1 x1 x3", "I1 x1 O1 x4 x5", "I1 x1 O1 x4 x6"))
  expect_equal(text[5:8], c("I1 x7 O2 x7 x8", "I1 x7 O2 x7 x9", "I1 x7 O2 x10 x11", "I1 x7 O2 x10 x12"))
})
