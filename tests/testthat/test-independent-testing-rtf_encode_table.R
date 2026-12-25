## create temporary dataset to run the testing
data1 <- iris[1:2, ]
data2 <- data1 |> rtf_body(
  as_colheader = TRUE,
  col_rel_width = c(5, 9, 13, 18, 9)
)

# create rtf encode table
attr(data2, "page")$page_title <- "all"
attr(data2, "page")$page_footnote <- "last"
attr(data2, "page")$page_source <- "last"

data3 <- data2 |> rtf_encode_table()

test_that("RTF page, margin encoding", {
  expect_snapshot_rtf(data3)
})

test_that("RTF colheader", {
  d1 <- iris[1:100, ]
  d2 <- d1 |> rtf_body(
    as_colheader = TRUE,
    col_rel_width = rep(1, ncol(d1))
  )

  attr(d2, "page")$page_title <- "all"
  attr(d2, "page")$page_footnote <- "last"
  attr(d2, "page")$page_source <- "last"

  encode2 <- rtf_encode_table(d2)

  colheader <- attr(d2, "rtf_colheader")

  if (length(colheader) > 0) {
    head <- attributes(colheader[[1]])$border_top
    attributes(colheader[[1]])$border_top <- matrix(attr(d2, "page")$border_first, nrow = 1, ncol = ncol(head))

    colheader_rtftext_1 <- lapply(colheader, rtf_table_content,
      use_border_bottom = TRUE,
      col_total_width = attr(d2, "page")$col_width
    )

    colheader_rtftext_2 <- unlist(colheader_rtftext_1)

    colheader_rtftext_3 <- paste(unlist(colheader_rtftext_2), collapse = "\n")
  }

  expect_true(grep(colheader_rtftext_3, encode2, fixed = TRUE) == 2)
})


test_that("RTF header, footnote and source encoding", {
  # create test data
  d1 <- iris[1:2, ]
  d2 <- d1 |> rtf_body(
    as_colheader = TRUE,
    col_rel_width = rep(1, ncol(d1)),
    border_width = 12,
    cell_height = 0.15,
    page_by = NULL,
    new_page = FALSE
  )

  d3 <- d2 |>
    rtf_footnote("Test footnote xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx",
      border_width = 15,
      cell_height = 0.15,
      cell_justification = "c",
    ) |>
    rtf_source("[Source:  mk9999testing]",
      text_indent_first = 1, text_indent_left = 0,
      text_indent_right = 0
    ) |>
    rtf_title("Title Testing")


  attr(d3, "page")$page_title <- "last"
  attr(d3, "page")$page_footnote <- "first"
  attr(d3, "page")$page_source <- "last"

  encode <- d3 |> rtf_encode_table()

  # The table has one page, so the footnote is the last row
  k <- d3
  attr(attr(k, "rtf_footnote"), "border_bottom") <- attr(d3, "page")$border_last
  expect_true(grep(as_rtf_footnote(k), encode, fixed = TRUE) == 2)
  expect_true(grep(as_rtf_source(d3), encode, fixed = TRUE) == 2)
  expect_true(grep(as_rtf_title(d3), encode, fixed = TRUE) == 2)
})


test_that("RTF header, footnote and source encoding for different location", {
  # create test data
  d1 <- iris[1:2, ]
  d2 <- d1 |> rtf_body(
    as_colheader = TRUE,
    col_rel_width = rep(1, ncol(d1)),
    border_width = 12,
    cell_height = 0.15,
    page_by = NULL,
    new_page = FALSE
  )

  d3 <- d2 |>
    rtf_footnote("Test footnote xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx",
      border_width = 15,
      cell_height = 0.15,
      cell_justification = "c",
    ) |>
    rtf_source("[Source:  mk9999testing]",
      text_indent_first = 1, text_indent_left = 0,
      text_indent_right = 0
    ) |>
    rtf_title("Title Testing")

  attr(d3, "page")$page_title <- "first"
  attr(d3, "page")$page_footnote <- "last"
  attr(d3, "page")$page_source <- "first"

  encode1 <- d3 |> rtf_encode_table()

  # assign defult value ..
  k <- attr(d3, "rtf_footnote")
  attr(k, "border_bottom") <- attr(d3, "page")$border_last
  attr(d3, "rtf_footnote") <- k
  footnote_rtftext_1 <- as_rtf_footnote(d3)


  expect_true(grep(as_rtf_footnote(d3), encode1, fixed = TRUE) == 2)
  expect_true(grep(as_rtf_source(d3), encode1, fixed = TRUE) == 2)
  expect_true(grep(as_rtf_title(d3), encode1, fixed = TRUE) == 2)
})


test_that("input value test if data frame or list of data frames", {
  m <- iris[1:2, ]
  m1 <- m |> rtf_body(
    as_colheader = TRUE,
    col_rel_width = c(5, 9, 13, 18, 9)
  )

  attr(m1, "page")$page_title <- "all"
  attr(m1, "page")$page_footnote <- "last"
  attr(m1, "page")$page_source <- "last"
  m1 <- rtf_encode_table(m1)

  expect_snapshot_rtf(m1)
})


test_that("Test case when source are included as table", {
  m <- iris[1:2, ]
  m1 <- m |>
    rtf_body(
      as_colheader = TRUE,
      col_rel_width = c(5, 9, 13, 18, 9)
    ) |>
    rtf_source("source text", as_table = TRUE)

  attr(m1, "page")$page_title <- "all"
  attr(m1, "page")$page_footnote <- "last"
  attr(m1, "page")$page_source <- "last"
  m1 <- rtf_encode_table(m1)

  expect_snapshot_rtf(m1)
})

test_that("Test case when page_by var is not NULL", {
  m <- iris[1:60, ]
  m1 <- m |>
    dplyr::arrange(Species) |>
    rtf_body(
      page_by = "Species",
      as_colheader = TRUE,
      col_rel_width = c(5, 9, 13, 18, 9),
      border_color_bottom = "black",
      border_color_last = "red"
    )

  attr(m1, "page")$page_title <- "all"
  attr(m1, "page")$page_footnote <- "last"
  attr(m1, "page")$page_source <- "last"
  m1 <- rtf_encode_table(m1)

  expect_snapshot_rtf(m1)
})


test_that("Test case when footnote and source display in all pages", {
  m <- iris[1:60, ]
  m1 <- m |>
    dplyr::arrange(Species) |>
    rtf_body(
      page_by = "Species",
      as_colheader = TRUE,
      col_rel_width = c(5, 9, 13, 18, 9),
      border_color_bottom = "black",
      border_color_last = "red"
    )

  attr(m1, "page")$page_title <- "all"
  attr(m1, "page")$page_footnote <- "last"
  attr(m1, "page")$page_source <- "last"

  m1 <- rtf_encode_table(m1)

  expect_snapshot_rtf(m1)
})


# add additional test to increase coverage and for new feature
test_that("Test case when page$border_color_first is not NULL", {
  ir <- head(iris, 2) |>
    rtf_page(border_color_first = "red") |>
    rtf_body()

  ir <- rtf_encode_table(ir)

  expect_snapshot_rtf(ir)
})

test_that("Test case when pageby$border_color_last is not NULL", {
  ir2 <- head(iris, 2) |>
    rtf_page(border_color_last = "red") |>
    rtf_body()

  ir2 <- rtf_encode_table(ir2)

  expect_snapshot_rtf(ir2)
})

test_that("Test case when subline is not NULL", {
  ir3 <- iris[c(1:4, 51:54), 3:5] |>
    dplyr::mutate(s2 = paste0(Species, 1:2)) |>
    dplyr::arrange(Species, s2) |>
    rtf_colheader("patelLength|patelWidth|s2") |>
    rtf_body(subline_by = "Species")

  ir3 <- rtf_encode_table(ir3)

  expect_snapshot_rtf(ir3)
})

test_that("Test case when subline is not NULL and verbose equals to TRUE", {
  ir3 <- iris[c(1:4, 51:54), 3:5] |>
    dplyr::mutate(s2 = paste0(Species, 1:2)) |>
    dplyr::arrange(Species, s2) |>
    rtf_colheader("patelLength|patelWidth|s2") |>
    rtf_body(subline_by = "Species")

  ir3 <- rtf_encode_table(ir3, verbose = TRUE)

  expect_true(length(ir3$info) > 0)
})

test_that("Test case when using subline_by, page_by, group_by simultaneously in rtf_body", {
  data(r2rtf_adae)
  ae_t1 <- r2rtf_adae[200:260, ] |>
    dplyr::mutate(
      SUBLINEBY = paste0(
        "Trial Number: ", STUDYID,
        ", Site Number: ", SITEID
      ),
    ) |>
    dplyr::select(USUBJID, ASTDY, AEDECOD, TRTA, SUBLINEBY) |>
    dplyr::arrange(SUBLINEBY, TRTA, USUBJID, ASTDY) |>
    rtf_colheader("Subject| Rel Day | Adverse |") |>
    rtf_body(
      subline_by = "SUBLINEBY",
      page_by = c("TRTA"),
      group_by = c("USUBJID", "ASTDY"),
    )

  ae_t1 <- rtf_encode_table(ae_t1)

  expect_snapshot_rtf(ae_t1)
})


test_that("Test case when using subline_by, page_by, group_by simultaneously with pageby_row = 'first_row' and new_page = TRUE in rtf_body", {
  data(r2rtf_adae)
  ae_t2 <- r2rtf_adae[200:260, ] |>
    subset(USUBJID != "01-701-1442") |>
    dplyr::mutate(
      SUBLINEBY = paste0(
        "Trial Number: ", STUDYID,
        ", Site Number: ", SITEID
      ),
    ) |>
    dplyr::select(USUBJID, ASTDY, AEDECOD, TRTA, SUBLINEBY) |>
    dplyr::arrange(SUBLINEBY, TRTA, USUBJID, ASTDY) |>
    rtf_colheader("Subject| Rel Day | Adverse |",
      border_bottom = "single"
    ) |>
    rtf_body(
      subline_by = "SUBLINEBY",
      page_by = c("TRTA"),
      pageby_row = "first_row",
      new_page = TRUE,
      group_by = c("USUBJID", "ASTDY")
    )

  ae_t2 <- rtf_encode_table(ae_t2)

  expect_snapshot_rtf(ae_t2)
})

test_that("Test case when using subline_by, page_by, group_by simultaneously with pageby_row = 'first_row' and new_page = TRUE in rtf_body and rtf_subline not null and page_title is 'first' or 'last'", {
  data(r2rtf_adae)
  ae_t3 <- r2rtf_adae[200:260, ] |>
    subset(USUBJID != "01-701-1442") |>
    dplyr::mutate(
      SUBLINEBY = paste0(
        "Trial Number: ", STUDYID,
        ", Site Number: ", SITEID
      ),
    ) |>
    dplyr::select(USUBJID, ASTDY, AEDECOD, TRTA, SUBLINEBY) |>
    dplyr::arrange(SUBLINEBY, TRTA, USUBJID, ASTDY) |>
    rtf_colheader("Subject| Rel Day | Adverse |",
      border_bottom = "single"
    ) |>
    rtf_body(
      subline_by = "SUBLINEBY",
      page_by = c("TRTA"),
      pageby_row = "first_row",
      new_page = TRUE,
      group_by = c("USUBJID", "ASTDY")
    ) |>
    rtf_subline("subline")

  attr(ae_t3, "page")$page_title <- "first"
  ae_t3a <- rtf_encode_table(ae_t3)

  tmp <- lapply(
    strsplit(ae_t3a$body, "\\page", fixed = TRUE)[[1]],
    function(x) grepl("subline", x)
  )
  expect_true(tmp[[1]])

  attr(ae_t3, "page")$page_title <- "last"
  ae_t3b <- rtf_encode_table(ae_t3)

  tmp <- lapply(
    strsplit(ae_t3b$body, "\\page", fixed = TRUE)[[1]],
    function(x) grepl("subline", x)
  )
  expect_true(tmp[[length(tmp)]])
})

test_that("Test pagenumber_hardcoding with multi-page table", {
  tbl <- iris[1:100, ] |>
    rtf_title("Table: Iris Data (\\pagenumber_hardcoding/\\totalpage)") |>
    rtf_colheader("Sepal.Length | Sepal.Width | Petal.Length | Petal.Width | Species") |>
    rtf_body(col_rel_width = rep(1, 5))

  encoded <- rtf_encode_table(tbl)

  expect_snapshot_rtf(encoded)
})

test_that("Test pagenumber_hardcoding replaces correctly per page", {
  tbl <- iris[1:100, ] |>
    rtf_title("Table (\\pagenumber_hardcoding/\\totalpage)") |>
    rtf_body(col_rel_width = rep(1, 5))

  encoded <- rtf_encode_table(tbl)

  pages <- strsplit(encoded$body, "\\\\page")[[1]]
  n_pages <- length(pages)

  for (i in seq_len(n_pages)) {
    expect_true(grepl(as.character(i), pages[i], fixed = TRUE))
    expect_true(grepl(as.character(n_pages), pages[i], fixed = TRUE))
  }
})

test_that("Test pagenumber_hardcoding in page header", {
  text <- "Page \\pagenumber_hardcoding of \\totalpage \\\\totalpage"
  tbl <- iris[1:100, ] |>
    rtf_page() |>
    rtf_body()
  encode <- function(tbl) rtf_encode_table(tbl)$body
  count <- function(text, x) lengths(regmatches(x, gregexpr(text, x, fixed = TRUE)))
  n_page <- count("\\page{", encode(tbl)) + 1
  expect_gt(n_page, 2)

  # The header and footer are written once, so the number of the page is a field
  x <- encode(rtf_page_footer(rtf_page_header(tbl, text), text))
  number <- paste0("{\\f0 Page \\chpgn  of ", n_page, " \\\\totalpage}")
  expect_equal(count("{\\header", x), 1)
  expect_equal(count("{\\footer", x), 1)
  expect_equal(count(number, x), 2)
  expect_equal(count("\\paperw", x), n_page)
  expect_true(startsWith(x, "{\\header"))

  # The numbers start again in each file of assemble_rtf()
  expect_equal(count("\\pgnrestart", x), 1)
  expect_match(x, "\\\\footery[0-9]+\n\\\\pgnrestart\\\\pgnstarts1\n")

  x <- encode(rtf_page_header(tbl))
  expect_equal(count("{\\header", x), 1)
  expect_equal(count("\\pgnrestart", x), 0)
})

test_that("Test pagenumber_hardcoding with totalpage in footnote", {
  tbl <- iris[1:100, ] |>
    rtf_body(col_rel_width = rep(1, 5)) |>
    rtf_footnote("Page \\pagenumber_hardcoding of \\totalpage")

  attr(tbl, "page")$page_footnote <- "all"

  encoded <- rtf_encode_table(tbl)

  pages <- strsplit(encoded$body, "\\\\page")[[1]]
  n_pages <- length(pages)

  for (i in seq_len(min(3, n_pages))) {
    expect_true(grepl(as.character(i), pages[i]))
    expect_true(grepl(as.character(n_pages), pages[i]))
  }
})

test_that("Test pagenumber_hardcoding survives without extra spaces", {
  tbl <- iris[1:50, ] |>
    rtf_title("Test (\\pagenumber_hardcoding/\\totalpage)") |>
    rtf_body()

  encoded <- rtf_encode_table(tbl)

  expect_false(grepl("\\\\totalpage ", encoded$body, fixed = TRUE))
  expect_false(grepl("\\\\pgnhardcoding", encoded$body, fixed = TRUE))
})

test_that("a table without rows displays its column header, title, footnote, and source", {
  skip_on_cran() # Many combinations, which need several seconds

  tbl <- data.frame(g = "G", id = "1", x = "a", stringsAsFactors = FALSE)
  # RTF code of the table rows, without the row of data
  row <- function(...) {
    row <- strsplit(paste(rtf_encode(...)$body, collapse = "\n"), "\\intbl\\row\\pard", fixed = TRUE)[[1]]
    row[-length(row)]
  }
  bottom <- function(row) unique(regmatches(row, gregexpr("clbrdrb\\\\[a-z]+", row))[[1]])
  text <- function(row) {
    unlist(regmatches(row, gregexpr("(?<=\\\\f0 )[^}]*(?=\\}\\\\cell)", row, perl = TRUE)))
  }

  expect_equal(nrow(rtf_body(tbl[0, ])), 0)
  x <- row(rtf_body(tbl[0, ]))
  expect_equal(text(x), c("g", "id", "x"))
  # The column header has the last border of the page
  expect_equal(bottom(x), "clbrdrb\\brdrdb")
  expect_equal(x, sub("clbrdrb\\brdrw15", "clbrdrb\\brdrdb\\brdrw15", row(rtf_body(tbl))[1], fixed = TRUE) |>
    gsub(pattern = "clbrdrb\\brdrw15", replacement = "clbrdrb\\brdrdb\\brdrw15", fixed = TRUE))

  # A footnote below the column header. The column header has the last border of the body
  x <- row(rtf_footnote(rtf_body(tbl[0, ], border_last = c("dash", "dot", "dot"), border_color_last = "red"), "Footnote"))
  expect_equal(text(x), c("g", "id", "x", "Footnote"))
  expect_equal(bottom(x[1]), c("clbrdrb\\brdrdash", "clbrdrb\\brdrdot"))
  expect_equal(bottom(x[2]), "clbrdrb\\brdrdb")

  # Columns of page_by and subline_by are not displayed
  expect_equal(text(row(rtf_body(tbl[0, ], page_by = "g"))), c("id", "x"))
  expect_equal(text(row(rtf_body(tbl[0, ], page_by = "g", pageby_row = "first_row", new_page = TRUE))), c("id", "x"))
  expect_equal(text(row(rtf_body(tbl[0, ], subline_by = "g", page_by = "id", border_last = "dash"))), "x")
  expect_equal(text(row(rtf_body(tbl[0, ], group_by = "g", rows_per_page = 2))), c("g", "id", "x"))

  # Attributes that are created from the data have no values
  x <- rtf_body(tbl[0, ],
    text_format = matrix("b", 0, 3), text_color = character(),
    text_font_size = ifelse(tbl$x[0] == "a", 9, 8), border_width = ifelse(tbl$x[0] == "a", 15, 30), cell_nrow = integer()
  )
  expect_equal(text(row(x)), c("g", "id", "x"))

  # They have the default value
  default <- rtf_encode(rtf_footnote(rtf_body(tbl[0, ]), "Footnote"))
  no_value <- ifelse(tbl$x[0] == "a", 1, 2)
  for (arg in grep("^(text|border|cell)_", names(formals(rtf_body)), value = TRUE)) {
    for (value in list(no_value, character(), matrix("a", 0, 3))) {
      x <- do.call(rtf_body, c(list(tbl[0, ]), stats::setNames(list(value), arg)))
      expect_equal(rtf_encode(rtf_footnote(x, "Footnote")), default)
    }
  }
  expect_error(rtf_body(tbl, text_format = logical()), "`text_format`")
  expect_error(rtf_body(data.frame()), "`tbl` has no columns")

  # The names of rtflite, and a color table
  x <- rtf_footnote(rtf_body(tbl[0, ], border_last = "dashed", border_color_last = "red"), "Footnote")
  expect_equal(bottom(row(x)[1]), "clbrdrb\\brdrdash")
  expect_match(row(x)[1], "clbrdrb\\brdrdash\\brdrw15\\brdrcf552", fixed = TRUE)
  expect_match(rtf_encode(x)$start, "colortbl", fixed = TRUE)

  # An empty value keeps the color of the header, like for the last row of a table
  color <- function(n, last, header) {
    x <- rtf_colheader(rtf_page(tbl[seq_len(n), 2:3]), "A|B", border_color_bottom = header)
    x <- rtf_body(x, border_color_bottom = header, border_color_last = last)
    x <- row(rtf_footnote(x, "Footnote"))
    x <- x[length(x) - 1]
    code <- regmatches(x, gregexpr("(?<=brdrcf)[0-9]+(?=\\\\clvertal)", x, perl = TRUE))[[1]]
    colors()[as.numeric(code)]
  }
  expect_equal(color(0, c("", "blue"), c("green", "red")), c("green", "blue"))
  expect_equal(color(0, "", c("green", "red")), c("green", "red"))
  for (last in list(c("", "blue"), c("blue", ""), "", "blue")) {
    expect_equal(color(0, last, "green"), color(1, last, "green"))
  }

  # The border of the page has the color of the table body, or its own color
  color <- function(n, ...) {
    x <- row(rtf_body(rtf_page(tbl[seq_len(n), ], ...), border_color_last = c("red", "blue", "")))
    x <- regmatches(x[length(x)], gregexpr("clbrdrb[^c]*(cf[0-9]+)?", x[length(x)]))[[1]]
    sub("\\\\$", "", x)
  }
  expect_equal(color(0), paste0("clbrdrb\\brdrdb\\brdrw15", c("\\brdrcf552", "\\brdrcf26", "")))
  expect_equal(color(0), color(1))
  expect_equal(color(0, border_color_last = "green"), rep("clbrdrb\\brdrdb\\brdrw15\\brdrcf254", 3))
  expect_equal(color(0, border_last = NULL, border_color_last = "green"), color(1, border_last = NULL, border_color_last = "green"))

  # Without column header
  x <- rtf_encode(rtf_title(rtf_body(tbl[0, ], as_colheader = FALSE), "Title"))$body
  expect_match(x, "Title", fixed = TRUE)
  expect_no_match(x, "\\cell", fixed = TRUE)

  x <- rtf_footnote(rtf_title(rtf_body(rtf_page(tbl[0, ], nrow = 2)), "Title"), "Footnote")
  expect_error(rtf_encode(x), "at least 3 lines are required for title (1), column header (1), footnote (1)", fixed = TRUE)
  # rows_per_page gives a warning, as for tables with rows
  expect_warning(rtf_encode(rtf_body(x, rows_per_page = 1)), "has more lines than nrow")
})
