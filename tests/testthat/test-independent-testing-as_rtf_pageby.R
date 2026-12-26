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
