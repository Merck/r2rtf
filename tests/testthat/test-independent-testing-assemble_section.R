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

test_that("a document that starts with a table has an empty line before it", {
  file <- function(name, ...) {
    x <- data.frame(a = name) |> rtf_page()
    for (f in list(...)) x <- f(x)
    write_rtf(rtf_encode(rtf_body(x)), file.path(tempdir(), name))
  }
  table <- file("table.rtf")
  header <- file("table_header.rtf", rtf_page_header, function(x) rtf_page_footer(x, "Footer"))
  title <- file("title.rtf", function(x) rtf_title(x, "Title"))
  subline <- file("subline.rtf", function(x) rtf_subline(x, "Subline"))
  line <- "{\\pard\\fs2\\par}\n\\trowd"

  for (first in c(table, header)) {
    x <- sections(assemble(first, table, title))
    expect_length(x, 3)
    # The line is after the page setup and the page header, and before the table
    expect_match(x[1], line, fixed = TRUE)
    expect_lt(regexpr("\\headery", x[1], fixed = TRUE), regexpr(line, x[1], fixed = TRUE))
    expect_equal(regexpr("\\trowd", x[1], fixed = TRUE)[1], regexpr(line, x[1], fixed = TRUE)[1] + nchar(line) - 6)
    expect_false(any(grepl(line, x[-1], fixed = TRUE)))
  }

  # It is not required before other text, or for one file
  for (x in list(assemble(title, table), assemble(subline, table), assemble(table))) {
    expect_false(grepl(line, x, fixed = TRUE))
  }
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

test_that("missing input files are an error, and no file is written", {
  file <- create("plain.rtf", "T1")
  missing <- file.path(tempdir(), c("missing1.rtf", "missing2.rtf"))
  directory <- tempfile("output")
  output <- file.path(directory, c("all.rtf", "all.docx"))

  expect_silent(expect_error(assemble_rtf(c(file, missing, file), output[1]), "`input` .*missing1.rtf, .*missing2.rtf$"))
  expect_silent(expect_error(
    assemble_docx(c(file, missing, file), output[2], landscape = c(FALSE, TRUE, TRUE, FALSE)),
    "`input` .*missing1.rtf, .*missing2.rtf$"
  ))
  expect_error(assemble_docx(missing, output[2]), "missing1.rtf, .*missing2.rtf$")
  expect_error(assemble_rtf(character(0), output[1]), "`input` has no files")
  expect_error(assemble_docx(character(0), output[2]), "`input` has no files")
  expect_false(dir.exists(directory))
})

test_that("a directory is not an input file", {
  file <- create("plain.rtf", "T1")
  directory <- tempfile("input")
  dir.create(directory)
  output <- file.path(directory, c("all.rtf", "all.docx"))

  expect_silent(expect_error(assemble_rtf(c(file, directory), output[1]), paste0("`input` .*", basename(directory), "$")))
  expect_silent(expect_error(assemble_docx(c(file, directory), output[2]), paste0("`input` .*", basename(directory), "$")))
  expect_equal(list.files(directory), character(0))
})

test_that("names of the input files have no effect", {
  file <- c(create("plain.rtf", "T1"), create("i18n.rtf", "T2", use_i18n = TRUE))
  expected <- assemble(file)
  expect_silent(expect_equal(assemble(c(t1 = file[1], t2 = file[2])), expected))
  expect_silent(expect_equal(assemble(c(t1 = file[1], file[2])), expected))
})

test_that("the path of an input file of assemble_docx() can have special characters", {
  skip_if_not_installed("officer")
  skip_if_not_installed("systemfonts")

  # Windows does not allow < and > in the name of a file
  name <- if (.Platform$OS.type == "windows") "R&D &amp;" else "R&D &amp; <a>"
  directory <- file.path(tempfile("input"), name)
  dir.create(directory, recursive = TRUE)
  file <- file.path(directory, "t.rtf")
  file.copy(create("plain.rtf", "T1"), file)
  output <- tempfile(fileext = ".docx")
  assemble_docx(c(t1 = file), output)

  body <- officer::docx_body_xml(officer::read_docx(output))
  field <- xml2::xml_text(xml2::xml_find_all(body, "//w:instrText"))
  expect_match(field[2], paste0(name, "\\\\t.rtf\""), fixed = TRUE)
})

test_that("the extension of the output file is checked", {
  file <- create("plain.rtf", "T1")
  directory <- tempfile("output")

  for (name in c("all.docx", "all", "rtf")) {
    expect_error(assemble_rtf(file, file.path(directory, name)), "`output` must have the extension \"[.]rtf\"")
  }
  for (name in c("all.rtf", "all", "docx")) {
    expect_error(assemble_docx(file, file.path(directory, name)), "`output` must have the extension \"[.]docx\"")
  }
  expect_error(assemble_rtf(file, NULL), "`output` must have the extension")
  expect_error(assemble_docx(file, NA_character_), "`output` must have the extension")
  expect_false(dir.exists(directory))

  output <- file.path(directory, "ALL.RTF")
  expect_equal(assemble_rtf(file, output), output)
  expect_true(file.exists(output))
})

test_that("assemble_docx() creates the directory, and uses the page direction of each file", {
  skip_if_not_installed("officer")
  skip_if_not_installed("systemfonts")

  file <- create("plain.rtf", "T1")
  output <- file.path(tempfile("output"), "new", "all.docx")
  expect_equal(assemble_docx(c(file, file, file), output, landscape = c(FALSE, TRUE, FALSE)), output)
  size <- xml2::xml_find_all(officer::docx_body_xml(officer::read_docx(output)), "//w:pgSz")
  expect_equal(xml2::xml_attr(size, "orient")[1:3], c("portrait", "landscape", "portrait"))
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
})
