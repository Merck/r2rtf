test_that("Case in defalut", {
  x <- iris[1:1, ] |>
    dplyr::select(1) |>
    rtf_body() |>
    as_rtf_table() |>
    strsplit("\n")

  expect_snapshot_output(x[[1]])
})

test_that("Case for border_color_left and border_color_top", {
  x <- iris[1:1, ] |>
    dplyr::select(1) |>
    rtf_body(border_color_left = "red", border_color_top = "blue") |>
    as_rtf_table() |>
    strsplit("\n")

  expect_snapshot_output(x[[1]])
})

test_that("Case for having group_by without page_by", {
  x <- iris[1:2, 4:5] |>
    rtf_body(group_by = "Species") |>
    as_rtf_table() |>
    strsplit("\n")

  expect_snapshot_output(x[[1]])
})


# add additional test to increase coverage and for new feature
test_that("Test case when subline is not NULL", {
  x <- iris[c(1:4, 51:54), 3:5] |>
    dplyr::mutate(s2 = paste0(Species, 1:2), s3 = s2) |>
    dplyr::arrange(Species, s2) |>
    rtf_body(
      subline_by = "Species",
      page_by = "s2",
    ) |>
    as_rtf_table() |>
    strsplit("\n")

  expect_snapshot_output(x[[1]])


  data(r2rtf_adae)
  ae <- r2rtf_adae[200:260, ] |>
    dplyr::arrange(SITEID, TRTA, USUBJID, ASTDY)

  ae <- ae |>
    dplyr::mutate(
      AEDECODNUM = as.character(rownames(ae)),
      SUBLINEBY = paste0(
        "Trial Number: ", STUDYID,
        ", Site Number: ", SITEID
      ),
    ) |>
    dplyr::select(USUBJID, ASTDY, AEDECODNUM, TRTA, SUBLINEBY) |>
    dplyr::arrange(SUBLINEBY, TRTA, USUBJID, ASTDY) |>
    rtf_colheader("Subject| Rel Day | Adverse Code|") |>
    rtf_body(
      subline_by = "SUBLINEBY",
      page_by = c("TRTA"),
      group_by = c("USUBJID", "ASTDY"),
    ) |>
    as_rtf_table() |>
    strsplit("\n")

  expect_snapshot_output(ae[[1]])
})

test_that("Only rows of the last page move for footnotes", {
  page <- function(x, nrow, footnote, ...) {
    data.frame(x, group = "a") |>
      rtf_page(nrow = nrow) |>
      rtf_body(...) |>
      rtf_footnote(paste("Footnote", seq_len(footnote))) |>
      rtf_encode(verbose = TRUE)
  }

  # The last three rows move
  expect_equal(page(1:5, nrow = 6, footnote = 1)$info$page, c(1, 1, 2, 2, 2))

  # Three rows are the whole page, so fewer rows move
  expect_equal(page(1:3, nrow = 6, footnote = 3)$info$page, c(1, 2, 2))
  expect_equal(page(1:3, nrow = 6, footnote = 4)$info$page, c(1, 1, 2))

  # Footnotes do not fit on a page with any row
  expect_equal(page(1:3, nrow = 6, footnote = 5)$info$page, c(1, 1, 1))

  # The last page has only one row
  expect_equal(page(1, nrow = 5, footnote = 4)$info$page, 1)
  expect_equal(page(c(1:4, strrep("word ", 200)), nrow = 5, footnote = 1)$info$nrow[5] > 3, TRUE)
  expect_length(page(c(1:4, strrep("word ", 200)), nrow = 5, footnote = 1)$body, 2)

  # The last page is a subline_by section with one row
  x <- data.frame(site = c("a", "a", "a", "b"), x = 1:4)
  x <- page(x, nrow = 5, footnote = 4, subline_by = "site")
  expect_equal(as.vector(table(x$info$page)), c(3, 1))
  expect_length(x$sublineby, 2)
})
