skip_if_not_installed("dplyr")

# Tables with the classes of tibble and dplyr. dplyr::rowwise() does not accept the result of rtf_body()
convert <- list(
  tibble = dplyr::as_tibble,
  group_by = function(x) dplyr::group_by(x, !!as.name(names(x)[1])),
  rowwise = function(x) dplyr::rowwise(dplyr::as_tibble(x))
)

# The output is that of the data frame if the table is converted after rtf_body()
expect_same_output <- function(tbl, ..., label = NULL) {
  expected <- rtf_encode(tbl, ..., verbose = TRUE)
  for (name in names(convert)) {
    expect_identical(rtf_encode(convert[[name]](tbl), ..., verbose = TRUE), expected, label = paste(label, name))
  }
  invisible(expected)
}

text <- strrep("Dizziness and headache ", 1:12)
data <- data.frame(
  site = rep(c("A-B", "C"), each = 12),
  sex = rep(c("Female", "Male"), each = 6, times = 2),
  id = rep(1:12, each = 2),
  text = c(text, rev(text)),
  value = seq(0, 1, length.out = 24),
  stringsAsFactors = FALSE
)

test_that("the cells of a tibble are displayed after rtf_body()", {
  tbl <- rtf_body(data.frame(arm = c("Placebo", "Drug"), n = c("12 (3.4)", "15 (4.1)")))
  body <- unname(expect_same_output(tbl)$body)
  cell <- regmatches(body, gregexpr("(?<=\\\\f0 )[^}]*", body, perl = TRUE))[[1]]
  expect_equal(cell, c("Placebo", "12 (3.4)", "Drug", "15 (4.1)"))
})

test_that("a tibble has the same pages as the data frame", {
  tbl <- rtf_page(data, nrow = 24)
  rtf <- expect_same_output(rtf_body(tbl, col_rel_width = c(1, 1, 1, 3, 1)))
  expect_gt(length(rtf$body), 2)
  expect_gt(max(rtf$info$nrow), 3)

  argument <- list(
    group_by = list(group_by = c("site", "sex", "id")),
    page_by = list(page_by = c("site", "sex")),
    new_page = list(page_by = c("site", "sex"), new_page = TRUE),
    first_row = list(page_by = c("site", "sex"), pageby_row = "first_row"),
    subline_by = list(subline_by = "site"),
    all = list(subline_by = "site", page_by = "sex", group_by = "id"),
    all_first_row = list(subline_by = "site", page_by = "sex", group_by = "id", pageby_row = "first_row"),
    text_convert = list(text_convert = FALSE)
  )
  for (name in names(argument)) {
    body <- do.call(rtf_body, c(list(rtf_page(data, nrow = 32)), argument[[name]]))
    expect_same_output(body, label = name)
  }
  expect_same_output(rtf_body(data[c("site", "id")], page_by = "site", new_page = TRUE, rows_per_page = c(5, 6)))
})

test_that("a tibble has the same output as the data frame for all types and sizes", {
  type <- data.frame(
    factor = factor(c("b", "a", NA)), date = as.Date(c("2024-01-02", NA, "2024-05-06")),
    number = c(1.5, NA, 1e5), logical = c(NA, TRUE, FALSE), text = c("\u2265 1", NA, "\\alpha{^a}")
  )
  expect_same_output(rtf_body(type))
  expect_same_output(rtf_body(data[1, ]))
  expect_same_output(rtf_body(data["text"]))
  expect_same_output(rtf_body(data[1, "text", drop = FALSE]))
  expect_same_output(rtf_body(data[0, ]))
})

test_that("the rtf_*() functions can be used after a table is converted", {
  data <- data[c(1, 2, 13), c("site", "id", "value")]
  add <- list(
    page = function(x) rtf_page(x, orientation = "landscape"),
    page_header = rtf_page_header,
    page_footer = function(x) rtf_page_footer(x, "Footer"),
    title = function(x) rtf_title(x, "Title", "Subtitle"),
    subline = function(x) rtf_subline(x, "Subline"),
    colheader = function(x) rtf_colheader(x, "Site | ID | Value"),
    footnote = function(x) rtf_footnote(x, c("Footnote", "Second line")),
    source = function(x) rtf_source(x, "Source", as_table = TRUE)
  )
  add$all <- function(x) Reduce(function(x, f) f(x), add[1:8], x)
  body <- function(x) rtf_body(x, page_by = "site", text_format = "b")

  for (name in names(add)) {
    f <- add[[name]]
    after_body <- rtf_encode(f(body(data)))
    before_body <- rtf_encode(body(f(data)))
    for (class in names(convert)) {
      to_class <- convert[[class]]
      label <- paste(name, class)
      expect_identical(rtf_encode(f(to_class(body(data)))), after_body, label = label)
      # The attributes of a function before rtf_body(), such as the title, are not lost
      expect_identical(rtf_encode(body(to_class(f(data)))), before_body, label = label)
    }
  }
  for (page in c("all", "first", "last")) {
    expect_same_output(add$all(body(data)), page_title = page, page_footnote = page, page_source = page)
  }
})

test_that("a list can have tibbles and data frames", {
  tbl <- list(
    rtf_page_header(rtf_footnote(rtf_title(rtf_body(data, page_by = "site"), "Title"), "Footnote")),
    rtf_body(data[1:3, ], group_by = "site"),
    rtf_page_header(rtf_body(data, subline_by = "site"))
  )
  expected <- rtf_encode(tbl)
  for (to_class in convert) {
    for (i in list(1, 2, 1:3)) {
      converted <- tbl
      converted[i] <- lapply(tbl[i], to_class)
      expect_identical(rtf_encode(converted), expected)
    }
    expect_identical(rtf_encode(list(to_class(tbl[[1]]))), rtf_encode(tbl[[1]]))
  }
})

test_that("changed values and removed cells of a tibble are found", {
  tbl <- rtf_body(data, page_by = "site")
  changed <- tbl
  changed$text[2] <- "New"
  for (to_class in convert) {
    converted <- to_class(tbl)
    converted$text[2] <- "New"
    expect_identical(rtf_encode(converted), rtf_encode(changed))

    converted <- to_class(tbl)
    expect_error(rtf_encode(converted[1:2, ]), "The number of rows of `tbl` was 24 in `rtf_body()`, and is 2 now", fixed = TRUE)
    expect_error(rtf_encode(converted[, 1:4]), "The number of columns of `tbl` was 5 in `rtf_body()`, and is 4 now", fixed = TRUE)
    expect_error(rtf_encode(converted[c(2, 1, 3:5)]), "The columns of `tbl` have another order", fixed = TRUE)
    expect_error(rtf_encode(list(tbl, converted[1:2, ])), "The number of rows of `tbl[[2]]` was 24", fixed = TRUE)
    expect_error(rtf_encode(to_class(data)), "`tbl` has no table body", fixed = TRUE)
  }
})

test_that("only the classes of tibble and dplyr are removed", {
  tbl <- rtf_body(data)
  expect_identical(remove_tibble_class(tbl), tbl)
  other <- structure(tbl, class = c("r2rtf_test_table", "data.frame"))
  expect_identical(remove_tibble_class(other), other)

  for (to_class in convert) {
    plain <- remove_tibble_class(to_class(tbl))
    expect_identical(class(plain), "data.frame")
    expect_setequal(names(attributes(plain)), names(attributes(tbl)))
  }
})
