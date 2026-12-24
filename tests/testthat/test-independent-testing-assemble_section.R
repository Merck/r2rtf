create <- function(name, title, ..., header = NULL, color = NULL) {
  file <- file.path(tempdir(), name)
  tbl <- data.frame(a = "1", b = "x") |> rtf_page(...)
  if (!is.null(header)) tbl <- rtf_page_header(tbl, header)
  tbl |>
    rtf_title(title) |>
    rtf_body(text_color = color) |>
    rtf_encode() |>
    write_rtf(file)
}

assemble <- function(...) {
  output <- tempfile(fileext = ".rtf")
  assemble_rtf(c(...), output)
  paste(readLines(output), collapse = "\n")
}

sections <- function(x) strsplit(x, "\\sectd", fixed = TRUE)[[1]][-1]

is_closed_at_end <- function(x) {
  brace <- regmatches(x, gregexpr("[{}]", x))[[1]]
  depth <- cumsum(ifelse(brace == "{", 1, -1))
  which(depth == 0)[1] == length(depth) && grepl("}\\s*$", x)
}

test_that("each file keeps its page setup and header", {
  portrait <- create("portrait.rtf", "T1", header = "HEADER-ONE")
  landscape <- create("landscape.rtf", "T2", orientation = "landscape", header = "HEADER-TWO")

  x <- assemble(portrait, landscape, portrait)
  expect_true(is_closed_at_end(x))
  x <- sections(x)
  expect_length(x, 3)
  expect_equal(grepl("\\pgwsxn12240\\pghsxn15840", x, fixed = TRUE), c(TRUE, FALSE, TRUE))
  expect_equal(grepl("\\pgwsxn15840\\pghsxn12240\\lndscpsxn", x, fixed = TRUE), c(FALSE, TRUE, FALSE))
  expect_equal(grepl("HEADER-ONE", x), c(TRUE, FALSE, TRUE))
  expect_equal(grepl("HEADER-TWO", x), c(FALSE, TRUE, FALSE))
  expect_true(all(grepl("\\marglsxn", x, fixed = TRUE)))
  expect_false(any(grepl("\\\\paperw|\\\\margl[0-9]", x)))
})

test_that("a file without a header does not have the header of the file before it", {
  x <- sections(assemble(
    create("plain.rtf", "T1"), create("header.rtf", "T2", header = "HEADER"), create("plain.rtf", "T1")
  ))
  expect_equal(grepl("{\\header", x, fixed = TRUE), c(FALSE, TRUE, TRUE))
  expect_equal(grepl("{\\header\\pard\\par}", x, fixed = TRUE), c(FALSE, FALSE, TRUE))
})

test_that("files with different fonts and colors are combined", {
  plain <- create("plain.rtf", "TITLE-ONE")
  i18n <- create("i18n.rtf", "TITLE-TWO", use_i18n = TRUE)
  color <- create("color.rtf", "TITLE-THREE", color = "red")

  for (file in list(c(plain, i18n, color), c(color, i18n, plain))) {
    x <- assemble(file)
    expect_true(is_closed_at_end(x))
    expect_equal(lengths(gregexpr("TITLE-", x)), 3)
    expect_equal(lengths(gregexpr("{\\fonttbl", x, fixed = TRUE)), 1)
    expect_equal(lengths(gregexpr("{\\colortbl", x, fixed = TRUE)), 1)
    expect_equal(lengths(gregexpr("SimSun", x)), 1)
    expect_lt(regexpr("colortbl", x), regexpr("sectd", x))
  }
})

test_that("landscape of assemble_rtf() is deprecated", {
  file <- create("plain.rtf", "T1")
  expect_warning(assemble_rtf(file, tempfile(fileext = ".rtf"), landscape = TRUE), "deprecated")
  expect_silent(assemble_rtf(file, tempfile(fileext = ".rtf")))
})

test_that("assemble_docx() uses the page direction of each file if one is missing", {
  skip_if_not_installed("officer")
  skip_if_not_installed("systemfonts")

  file <- create("plain.rtf", "T1")
  output <- tempfile(fileext = ".docx")
  suppressWarnings(assemble_docx(
    c(file, file.path(tempdir(), "missing.rtf"), file), output,
    landscape = c(FALSE, TRUE, FALSE)
  ))
  size <- xml2::xml_find_all(officer::docx_body_xml(officer::read_docx(output)), "//w:pgSz")
  expect_false("landscape" %in% xml2::xml_attr(size, "orient"))
})

test_that("files that cannot be combined are an error", {
  output <- tempfile(fileext = ".rtf")
  file <- create("plain.rtf", "T1")
  change <- function(from, to, ...) {
    x <- readLines(create("changed.rtf", "T2", ...))
    x <- sub(from, to, x, fixed = TRUE)
    changed <- tempfile(fileext = ".rtf")
    writeLines(x, changed)
    changed
  }

  # The last word of the name is the same
  other <- change("Times New Roman Greek;", "Arial Greek;")
  expect_error(assemble_rtf(c(file, other), output), "fonts have different numbers")

  color <- create("color.rtf", "T1", color = "red")
  other <- change("\\red240\\green248\\blue255;", "\\red1\\green2\\blue3;", color = "red")
  expect_error(assemble_rtf(c(color, other), output), "color tables")

  text <- tempfile(fileext = ".rtf")
  writeLines("text", text)
  expect_error(assemble_rtf(text, output), "not an RTF document of r2rtf")
  expect_error(suppressWarnings(assemble_rtf(file.path(tempdir(), "missing.rtf"), output)), "No input files")
})
