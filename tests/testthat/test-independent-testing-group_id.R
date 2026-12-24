# Text of all cells
cells <- function(tbl) {
  body <- paste(rtf_encode(tbl)$body, collapse = "\n")
  gsub("\\{\\\\f0 |\\}\\\\cell", "", regmatches(body, gregexpr("\\{\\\\f0 [^}]*\\}\\\\cell", body))[[1]])
}

test_that("groups are not mixed up if values have a hyphen", {
  x <- data.frame(a = c("A-B", "A-B", "A", "A"), b = c("C", "C", "B-C", "B-C"))
  expect_equal(as.integer(group_id(x)), c(1, 1, 2, 2))
  expect_equal(levels(group_id(x)), c("A-B-C", "A-B-C.1"))
  expect_equal(as.integer(group_id(data.frame(x = c("NA", NA, "NA")))), c(1, 2, 1))

  x$id <- 1:4
  expect_equal(cells(rtf_body(x, page_by = c("a", "b"))), c("id", "A-B", "C", "1", "2", "A", "B-C", "3", "4"))
  expect_equal(
    cells(rtf_body(x, group_by = c("a", "b"))),
    c("a", "b", "id", "A-B", "C", "1", "", "", "2", "A", "B-C", "3", "", "", "4")
  )

  # Each group has its own page
  page <- function(...) rtf_encode(rtf_body(x, ...), verbose = TRUE)$info$page
  expect_equal(rank(unique(page(page_by = c("a", "b"), new_page = TRUE))), 1:2)
  expect_equal(rank(unique(page(subline_by = c("a", "b")))), 1:2)
  expect_equal(unique(page(page_by = c("a", "b"), new_page = TRUE, rows_per_page = 10)), 1:2)
})

test_that("the output does not depend on hyphens in the values", {
  x <- data.frame(
    s = rep(c("1-2", "1"), each = 8), a = rep(c("3", "2-3", "3-4", "4"), each = 4),
    b = rep(c("5", "4-5"), each = 2, times = 4), id = letters[1:16]
  )
  y <- x
  y[] <- lapply(x, gsub, pattern = "-", replacement = "#")

  for (arg in list(
    list(page_by = c("s", "a", "b")), list(page_by = c("s", "a", "b"), new_page = TRUE),
    list(page_by = c("a", "b"), subline_by = "s"), list(group_by = c("s", "a", "b")),
    list(page_by = "s", group_by = c("a", "b"), pageby_row = "first_row"),
    list(page_by = c("s", "a"), rows_per_page = 3)
  )) {
    body <- function(x) rtf_encode(do.call(rtf_body, c(list(rtf_page(x, nrow = 9)), arg)))$body
    expect_equal(gsub("(?<=[0-9])-(?=[0-9])", "#", body(x), perl = TRUE), body(y))
  }
})

test_that("pageby_row = 'first_row' works with group_by", {
  x <- data.frame(g = rep(c("G1", "G2"), each = 4), h = rep(rep(c("H1", "H2"), each = 2), 2), id = 1:8)
  expect_equal(
    cells(rtf_body(x, page_by = "g", group_by = "h", pageby_row = "first_row")),
    c("h", "id", "H1", "1", "H1", "2", "H2", "3", "", "4", "H1", "5", "H1", "6", "H2", "7", "", "8")
  )
  expect_error(rtf_body(x[c(1:4, 5), ], page_by = "g", group_by = "h", pageby_row = "first_row"), "only have one record")
})

test_that("'-----' does not display a page_by row in any level", {
  x <- data.frame(a = rep(c("A1", "A2"), each = 4), b = rep(rep(c("-----", "B2"), each = 2), 2), id = 1:8)
  label <- c("id", "A1", "1", "2", "B2", "3", "4", "A2", "5", "6", "B2", "7", "8")
  expect_equal(cells(rtf_body(x, page_by = c("a", "b"))), label)

  names(x)[1:2] <- c("b", "a")
  x$b[1:4] <- "-----"
  expect_equal(cells(rtf_body(x, page_by = c("b", "a"))), label[-2])

  # The header repeated in the next page
  x <- data.frame(a = "A1", b = "-----", id = 1:4)
  expect_equal(cells(rtf_body(rtf_page(x, nrow = 5), page_by = c("a", "b"))), c("id", "A1", "1", "2", "id", "A1", "3", "4"))
})

test_that("missing values are not accepted in page_by and subline_by", {
  x <- data.frame(g = c("G1", "G1", NA, NA), id = 1:4)
  expect_error(rtf_body(x, page_by = "g"), "`page_by` column 'g' has missing values.*-----")
  expect_error(rtf_body(x, subline_by = "g"), "`subline_by` column 'g' has missing values")
  expect_equal(cells(rtf_body(x, group_by = "g"))[c(3, 5)], c("G1", ""))
})

test_that("the header of three page_by variables is repeated", {
  x <- data.frame(a = "A", b = "B", c = rep(c("C1", "C2"), each = 6), id = 1:12)
  body <- rtf_encode(rtf_body(rtf_page(x, nrow = 7), page_by = c("a", "b", "c")), verbose = TRUE)$body
  expect_gt(length(body), 3)
  for (label in c("A", "B", "C[12]")) expect_match(body, paste0("f0 ", label, "}"))

  # The second page starts with rows of the second and third variable
  x <- data.frame(a = "A", b = c("B1", "B1", "B2", "B2"), c = c("C1", "C1", "C2", "C2"), id = 1:4)
  expect_equal(
    cells(rtf_body(x, page_by = c("a", "b", "c"), rows_per_page = 2)),
    c("id", "A", "B1", "C1", "1", "2", "id", "A", "B2", "C2", "3", "4")
  )
})
