test_that("Test for case when output has title, footnote and source", {
  x <- iris[1:2, ] |>
    rtf_title("Title") |>
    rtf_footnote("Footnote") |>
    rtf_source("DataSource") |>
    rtf_body() |>
    rtf_pageby(page_by = "Species", new_page = TRUE, pageby_header = TRUE) |>
    as_rtf_pageby()

  expect_snapshot_rtf(x)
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
      border_first = c("single", "dash", "dot", "double", ""),
      border_last = c("single", "dash", "dot", "double", ""),
      border_color_top = c("black", "gold", "ivory", "blue", "white"),
      border_color_bottom = c("black", "gold", "ivory", "blue", "white"),
      border_color_first = c("azure", "gold", "ivory", "bisque", "white"),
      border_color_last = c("red", "gold", "ivory", "bisque", "white")
    ) |>
    rtf_pageby(page_by = "Species", new_page = TRUE, pageby_header = TRUE) |>
    as_rtf_pageby()

  attr(x, "info") <- NULL

  expect_snapshot_rtf(x[1])
})

test_that("Test if page_dict attribute is created for tbl", {
  x <- iris |>
    rtf_body() |>
    rtf_pageby(page_by = "Species", new_page = TRUE, pageby_header = FALSE)

  y <- as_rtf_pageby(x)

  expect_equal(names(attributes(y)), "info")
  expect_snapshot_rtf(y)
})


test_that("Test for more than one page_by var", {
  x <- iris |>
    dplyr::mutate(cat = rep(1:5, 30)) |>
    dplyr::arrange(Species, cat) |>
    rtf_page(nrow = 5) |>
    rtf_body() |>
    rtf_pageby(page_by = c("Species", "cat"), new_page = TRUE, pageby_header = TRUE)

  y <- as_rtf_pageby(x)
  expect_equal(names(attributes(y)), "info")
  expect_snapshot_rtf(y)
})


test_that("Test if new_page is FALSE and group_by is NOT NULL", {
  iris1 <- iris
  iris1$cat <- iris1$Species
  x <- iris1 |>
    rtf_body(group_by = "cat") |>
    rtf_pageby(page_by = "Species", new_page = FALSE, pageby_header = FALSE)
  y <- as_rtf_pageby(x)

  expect_equal(names(attributes(y)), "info")

  expect_snapshot_rtf(y)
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

  expect_snapshot_rtf(x$body)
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

  expect_snapshot_rtf(tbl1$body)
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

  expect_snapshot_rtf(tbl2$body)
})

# Rows on each page: "S" is a page_by (section) row and "d" is a data row
page_layout <- function(tbl) {
  info <- rtf_encode(tbl, verbose = TRUE)$info
  as.vector(tapply(ifelse(info$pageby, "S", "d"), info$page, paste, collapse = ""))
}

test_that("Test page_by rows stay with their first data row when rows move for footnotes", {
  adsl <- r2rtf_adsl[order(r2rtf_adsl$TRT01A, r2rtf_adsl$USUBJID), ]
  adsl <- head(adsl[c("TRT01A", "USUBJID", "AGE", "SEX")], 7)

  layout <- function(tbl, nrow, page_by) {
    tbl |>
      rtf_page(nrow = nrow) |>
      rtf_body(page_by = page_by) |>
      rtf_footnote(c("Footnote 1", "Footnote 2", "Footnote 3")) |>
      page_layout()
  }

  # Two page_by variables
  two <- lapply(7:30, function(i) layout(adsl, i, c("TRT01A", "USUBJID")))
  expect_true(all(grepl("^S(Sd)+$", unlist(two))))
  expect_equal(two[[2]], c("SSdSd", "SSdSd", "SSdSd", "SSd"))
  expect_equal(two[[3]], c("SSdSd", "SSdSdSd", "SSdSd"))
  expect_equal(two[[4]], c("SSdSdSd", "SSdSdSd", "SSd"))

  # One page_by variable
  one <- lapply(6:30, function(i) layout(adsl[-1], i, "USUBJID"))
  expect_true(all(grepl("^(Sd)+$", unlist(one))))
  expect_equal(one[[4]], c("SdSdSd", "SdSd", "SdSd"))
})

test_that("Test footnotes only move rows of the last page", {
  tbl <- data.frame(
    site = rep(c("Site 1", "Site 2"), c(5, 1)),
    trt = rep(c("A", "B"), c(5, 1)),
    x = 1:6
  )
  footnote <- paste("Footnote", 1:3)

  # The last page has fewer than three rows
  x <- rtf_page(tbl, nrow = 6)
  new_page <- rtf_body(x, page_by = "trt", new_page = TRUE)
  # One more line for the subline_by paragraph
  subline <- rtf_body(rtf_page(tbl, nrow = 7), page_by = "trt", subline_by = "site")
  expect_equal(page_layout(new_page), c("Sddd", "Sdd", "Sd"))
  expect_equal(page_layout(rtf_footnote(new_page, footnote)), c("Sddd", "Sdd", "Sd"))
  expect_equal(page_layout(subline), c("Sddd", "Sdd", "Sd"))
  expect_equal(page_layout(rtf_footnote(subline, footnote)), c("Sddd", "Sdd", "Sd"))

  # The last page has enough space for footnotes without page_by header
  no_header <- data.frame(trt = "A", x = 1:7) |>
    rtf_page(nrow = 7) |>
    rtf_body(page_by = "trt", pageby_header = FALSE) |>
    rtf_footnote(footnote)
  expect_equal(page_layout(no_header), c("Sdddd", "ddd"))
})

test_that("Test page breaks use the height of rows", {
  # Lines of each data row on each page
  page_line <- function(tbl) {
    info <- rtf_encode(tbl, verbose = TRUE)$info
    as.vector(tapply(ifelse(info$pageby, "S", info$nrow), info$page, paste, collapse = ""))
  }
  layout <- function(row, word, nrow, footnote = NULL) {
    tbl <- data.frame(trt = rep(c("A", "B"), 4:3), x = "short", y = 1:7)
    tbl$x[row] <- paste(rep("word", word), collapse = " ")
    tbl <- tbl |>
      rtf_page(nrow = nrow) |>
      rtf_body(page_by = "trt", col_rel_width = c(1, 1, 3))
    if (!is.null(footnote)) tbl <- rtf_footnote(tbl, footnote)
    page_line(tbl)
  }

  # Move only the rows that leave enough space for footnotes
  expect_equal(layout(row = 7, word = 12, nrow = 8), c("S1111", "S113"))
  expect_equal(layout(row = 7, word = 12, nrow = 8, footnote = c("a", "b")), c("S1111", "S1", "S13"))
  expect_equal(layout(row = 7, word = 12, nrow = 8, footnote = c("a", "b", "c")), c("S1111", "S11", "S3"))

  # A page_by row stays with a data row that is higher than a page
  expect_equal(layout(row = 5, word = 24, nrow = 5), c("S11", "S11", "S6", "S11"))
})

test_that("Test footnotes with a small page_by table", {
  tbl <- data.frame(trt = c("A", "A", "B"), id = c("a", "b", "c"), x = 1:3)
  layout <- function(n, page_by) {
    tbl[seq_len(n), ] |>
      rtf_page(nrow = 5 + length(page_by)) |>
      rtf_body(page_by = page_by) |>
      rtf_footnote(c("Footnote 1", "Footnote 2", "Footnote 3")) |>
      page_layout()
  }

  expect_equal(layout(1, "trt"), "Sd")
  expect_equal(layout(2, "trt"), c("Sd", "Sd"))
  expect_equal(layout(3, "trt"), c("Sdd", "Sd"))
  expect_equal(layout(1, c("trt", "id")), "SSd")
  expect_equal(layout(2, c("trt", "id")), c("SSd", "SSd"))
  expect_equal(layout(3, c("trt", "id")), c("SSd", "SSd", "SSd"))

  # A single row
  expect_equal(pageby_dict_move(data.frame(pageby = FALSE, nrow = 2), total = 1, header = 0), TRUE)
})

test_that("Test error message if a page has no data row", {
  # Place each row on its own page
  local_mocked_bindings(paginate = function(nrow, ...) seq_along(nrow))
  x <- iris[1:2, ] |>
    rtf_body(page_by = c("Species", "Petal.Width"))

  expect_error(as_rtf_pageby(x), "The page contains no table. Try to increase nrow in rtf_page", fixed = TRUE)
})

test_that("Test outer page_by header is repeated in the next page if pageby_row = 'first_row'", {
  # Row id of all rows displayed in each page
  page_id <- function(tbl) {
    body <- rtf_encode(tbl, verbose = TRUE)$body
    expect_false(any(grepl("(^|\n)NA(\n|$)", body)))
    unname(vapply(regmatches(body, gregexpr("r[0-9]{2}", body)), paste, character(1), collapse = " "))
  }

  # The second level has the same values in each section of the first level
  tbl <- data.frame(
    arm = rep(c("A", "B"), each = 8),
    visit = rep(c("v1", "v2", "v1", "v2"), each = 4),
    id = sprintf("r%02d", 1:16)
  )
  first_row <- function(tbl, nrow = 8, ...) {
    rtf_body(rtf_page(tbl, nrow = nrow), pageby_row = "first_row", ...)
  }

  # r01 and r09 are the first row of an arm and of a visit, and are displayed once. Page 2 and
  # 4 start with the first row of the arm, followed by the first row of the visit
  expected <- c("r01 r02 r03 r04", "r01 r05 r06 r07 r08 r09 r10", "r09 r11 r12 r13 r14 r15", "r09 r13 r16")
  expect_equal(page_id(first_row(tbl, page_by = c("arm", "visit"))), expected)

  # A column named x is not used to define the header
  expect_equal(page_id(first_row(setNames(tbl, c("arm", "visit", "x")), page_by = c("arm", "visit"))), expected)

  # The same arm in two sublines, with one more line for the subline_by paragraph
  subline <- data.frame(site = tbl$arm, arm = "A", tbl[-1])
  expected <- c("r01 r02 r03 r04", "r01 r05 r06 r07 r08", "r09 r10 r11 r12", "r09 r13 r14 r15 r16")
  expect_equal(page_id(first_row(subline, nrow = 9, subline_by = "site", page_by = c("arm", "visit"))), expected)
})

test_that("Test repeated page_by header is from the correct section if subline_by is used", {
  tbl <- data.frame(
    site = rep(c("Site 1", "Site 2"), each = 12),
    arm = rep(rep(c("Placebo", "Drug"), each = 6), 2),
    id = sprintf("r%02d", 1:24)
  )

  # First page_by header and first data row in each page
  first <- function(body, pattern) unname(vapply(regmatches(body, regexpr(pattern, body)), identity, character(1)))
  check_header <- function(tbl, ...) {
    body <- rtf_encode(rtf_body(rtf_page(tbl, nrow = 6), subline_by = "site", ...), verbose = TRUE)$body
    row <- match(first(body, "r[0-9]{2}"), tbl$id)
    expect_equal(first(body, "Placebo|Drug"), tbl$arm[row])
    if (!is.null(tbl$visit)) expect_equal(first(body, "v1|v2"), tbl$visit[row])
    expect_gt(length(body), 4)
  }

  check_header(tbl, page_by = "arm")
  check_header(tbl, page_by = "arm", new_page = TRUE)

  # Two page_by variables
  tbl2 <- data.frame(tbl[1:2], visit = rep(c("v1", "v2"), each = 3, times = 4), tbl["id"])
  check_header(tbl2, page_by = c("arm", "visit"))
})

test_that("Test the repeated page_by header if values have a hyphen", {
  # Site A with arm B-C, and site C-A with arm B, are the same if they are pasted with "-"
  tbl <- data.frame(
    site = rep(c("A", "C-A", "D"), each = 6),
    arm = rep(c("B-C", "B", "E"), each = 6),
    id = sprintf("r%02d", 1:18)
  )
  body <- tbl |>
    rtf_page(nrow = 6) |>
    rtf_body(subline_by = "site", page_by = "arm") |>
    rtf_encode(verbose = TRUE)
  first <- function(pattern) regmatches(body$body, regexpr(pattern, body$body, perl = TRUE))
  row <- match(first("r[0-9]{2}"), tbl$id)
  expect_equal(as.vector(first("(?<=\\\\f0 )(B-C|B|E)(?=})")), tbl$arm[row])
})
