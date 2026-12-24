test_that("Write function test for simple text and dataset", {
  a <- "{\\rtf1 Just a random Text and Symbols.!@#$%^&*()[],:; \ <>}"
  write_rtf(a, file = file.path(tempdir(), "tabel.rtf"))
  b <- paste(readLines(file.path(tempdir(), "tabel.rtf")), collapse = "\n")

  x <- head(iris) |>
    rtf_body() |>
    rtf_encode()
  write_rtf(x, file = file.path(tempdir(), "tabel.rtf"))
  y <- paste(readLines(file.path(tempdir(), "tabel.rtf")), collapse = "\n")

  expect_equal(paste(unlist(a), collapse = "\n"), b)
  expect_equal(paste(unlist(x), collapse = "\n"), y)
})

test_that("Write function test for simple text", {
  a <- "Just a random Text and Symbols.!@#$%^&*()[],:; \ <>"
  write_rtf_para(a, file = file.path(tempdir(), "tabel.rtf"))
  b <- paste(readLines(file.path(tempdir(), "tabel.rtf")), collapse = "\n")

  cl <- color_table()
  rt_cl <- paste(c("{\\colortbl\n;", cl$rtf_code, "}"), collapse = "\n")
  st_rt <- paste(as_rtf_init(), as_rtf_font(), rt_cl, sep = "\n")
  c <- paste(st_rt, "{\\pard \\par}", paste(a, collapse = ""), as_rtf_end(), sep = "\n")

  expect_equal(b, c)
})

test_that("Write function test for dataset input", {
  x <- head(iris) |>
    rtf_body() |>
    rtf_encode()
  write_rtf_para(x, file = file.path(tempdir(), "tabel.rtf"))
  y <- paste(readLines(file.path(tempdir(), "tabel.rtf")), collapse = "\n")

  cl <- color_table()
  rt_cl <- paste(c("{\\colortbl\n;", cl$rtf_code, "}"), collapse = "\n")
  st_rt <- paste(as_rtf_init(), as_rtf_font(), rt_cl, sep = "\n")
  z <- paste(st_rt, "{\\pard \\par}", paste(x, collapse = ""), as_rtf_end(), sep = "\n")

  expect_equal(y, z)
})

test_that("write_docx creates DOCX file from RTF encoding", {
  skip_on_os("windows") # rtf_convert_format only supports Unix/Linux/macOS
  skip_if(
    inherits(try(find_libreoffice(), silent = TRUE), "try-error"),
    "LibreOffice is not installed"
  )

  # Create RTF encoding
  rtf <- head(iris) |>
    rtf_body() |>
    rtf_encode()

  # Write to DOCX
  docx_file <- file.path(tempdir(), "test_table.docx")
  result <- write_docx(rtf, docx_file)

  # Verify file was created
  expect_true(file.exists(docx_file))
  expect_equal(result, docx_file)

  # Clean up
  unlink(docx_file)
})

test_that("write_docx creates output directory if needed", {
  skip_on_os("windows") # rtf_convert_format only supports Unix/Linux/macOS
  skip_if(
    inherits(try(find_libreoffice(), silent = TRUE), "try-error"),
    "LibreOffice is not installed"
  )

  # Create RTF encoding
  rtf <- head(cars) |>
    rtf_body() |>
    rtf_encode()

  # Create nested path
  nested_path <- file.path(tempdir(), "test_output_dir", "nested", "test.docx")

  # Write to DOCX
  result <- write_docx(rtf, nested_path)

  # Verify directory and file were created
  expect_true(dir.exists(dirname(nested_path)))
  expect_true(file.exists(nested_path))

  # Clean up
  unlink(file.path(tempdir(), "test_output_dir"), recursive = TRUE)
})

test_that("write_docx fails gracefully when LibreOffice is not available", {
  skip_on_os("windows") # rtf_convert_format only supports Unix/Linux/macOS
  skip_if_not(
    inherits(try(find_libreoffice(), silent = TRUE), "try-error"),
    "Skip if LibreOffice IS installed"
  )

  rtf <- head(iris) |>
    rtf_body() |>
    rtf_encode()

  expect_error(
    write_docx(rtf, file.path(tempdir(), "test.docx")),
    "Can't find libreoffice"
  )
})

test_that("write_html creates HTML file from RTF encoding", {
  skip_on_os("windows") # rtf_convert_format only supports Unix/Linux/macOS
  skip_if(
    inherits(try(find_libreoffice(), silent = TRUE), "try-error"),
    "LibreOffice is not installed"
  )

  # Create RTF encoding
  rtf <- head(iris) |>
    rtf_body() |>
    rtf_encode()

  # Write to HTML
  html_file <- file.path(tempdir(), "test_table.html")
  result <- write_html(rtf, html_file)

  # Verify file was created
  expect_true(file.exists(html_file))
  expect_equal(result, html_file)

  # Clean up
  unlink(html_file)
})

test_that("write_html creates output directory if needed", {
  skip_on_os("windows") # rtf_convert_format only supports Unix/Linux/macOS
  skip_if(
    inherits(try(find_libreoffice(), silent = TRUE), "try-error"),
    "LibreOffice is not installed"
  )

  # Create RTF encoding
  rtf <- head(cars) |>
    rtf_body() |>
    rtf_encode()

  # Create nested path
  nested_path <- file.path(tempdir(), "test_html_output", "nested", "test.html")

  # Write to HTML
  result <- write_html(rtf, nested_path)

  # Verify directory and file were created
  expect_true(dir.exists(dirname(nested_path)))
  expect_true(file.exists(nested_path))

  # Clean up
  unlink(file.path(tempdir(), "test_html_output"), recursive = TRUE)
})

test_that("write_rtf writes to connections and the console", {
  rtf <- head(iris) |>
    rtf_body() |>
    rtf_encode()
  expected <- strsplit(paste(unlist(rtf), collapse = "\n"), "\n")[[1]]

  expect_equal(capture.output(write_rtf(rtf, stdout())), expected)
  expect_equal(capture.output(write_rtf(rtf, "")), expected)

  file <- tempfile(fileext = ".rtf")
  connection <- file(file, "w")
  write_rtf(rtf, connection)
  close(connection)
  expect_equal(readLines(file), expected)
})

test_that("write_rtf writes to a command", {
  skip_on_os("windows")

  file <- tempfile(fileext = ".rtf")
  write_rtf("{\\rtf1 abc}", paste0("|cat > ", shQuote(file)))
  expect_equal(readLines(file), "{\\rtf1 abc}")

  # The command can end with a slash
  write_rtf("{\\rtf1 def}", paste0("|cat > ", shQuote(file), "; cd /"))
  expect_equal(readLines(file), "{\\rtf1 def}")
})

test_that("objects that are not RTF code are an error", {
  directory <- tempfile("output")
  tbl <- head(iris) |> rtf_body()
  invalid <- list(tbl, head(letters), rtf_encode(tbl)$body, NULL, character(0), list(tbl, tbl))

  for (write in list(write_rtf, write_docx, write_html, write_pdf)) {
    for (x in invalid) {
      expect_error(write(x, file.path(directory, "table")), "`rtf_encode()` missing", fixed = TRUE)
    }
  }
  expect_false(dir.exists(directory))
})

test_that("a wrong path is an error that names the argument", {
  directory <- tempfile("output")
  dir.create(directory)
  x <- rtf_encode(rtf_body(data.frame(a = 1)))

  for (write in list(write_rtf, write_docx, write_html, write_pdf)) {
    expect_error(write(x, NULL), "`file` can not be NULL", fixed = TRUE)
    expect_error(write(x, NA), "`file`: The argument type did not match: character", fixed = TRUE)
    expect_error(write(x, NA_character_), "`file` has missing values", fixed = TRUE)
    expect_error(write(x, file.path(directory, c("a", "b"))), "`file` must be the path of one file; got 2", fixed = TRUE)
    expect_error(write(x, directory), paste0("Can't write file: ", directory, " is a directory"), fixed = TRUE)
  }
  expect_error(write_pdf(x, ""), "`file` must be the path of a file", fixed = TRUE)
  # file.path() removes the slash at the end on Windows
  expect_error(write_pdf(x, paste0(directory, "/new/")), "new/ is a directory", fixed = TRUE)
  expect_equal(list.files(directory), character(0))
})

test_that("the lines of an RTF file can be written", {
  file <- tempfile(c("table", "copy"), fileext = ".rtf")
  figure <- rtf_read_figure(test_path("fig", "fig2.png")) |> rtf_figure()
  tbl <- head(iris) |> rtf_body()

  for (x in list(
    rtf_encode(tbl), rtf_encode(tbl, verbose = TRUE), rtf_encode(list(tbl, tbl)),
    rtf_encode(figure, doc_type = "figure")
  )) {
    write_rtf(x, file[1])
    write_rtf(readLines(file[1]), file[2])
    expect_equal(readLines(file[2]), readLines(file[1]))
  }
})

test_that("write_pdf creates a PDF file and its directory", {
  skip_on_os("windows") # rtf_convert_format only supports Unix/Linux/macOS
  skip_if(
    inherits(try(find_libreoffice(), silent = TRUE), "try-error"),
    "LibreOffice is not installed"
  )

  rtf <- head(iris) |>
    rtf_body() |>
    rtf_encode()

  directory <- tempfile("pdf")
  file <- file.path(directory, "nested", "Table 14.1.pdf")
  expect_equal(write_pdf(rtf, file), file)
  expect_equal(readChar(file, 5, useBytes = TRUE), "%PDF-")

  # An existing file is replaced
  size <- file.size(file)
  rtf <- cars |>
    rtf_body() |>
    rtf_encode()
  write_pdf(rtf, file)
  expect_false(file.size(file) == size)
  expect_equal(list.files(directory, recursive = TRUE), "nested/Table 14.1.pdf")

  unlink(directory, recursive = TRUE)
})

test_that("the result with verbose = TRUE is written as a document", {
  tbl <- iris[1:60, ] |>
    rtf_page_header() |>
    rtf_title("Page \\pagenumber_hardcoding of \\totalpage") |>
    rtf_body(subline_by = "Species") |>
    rtf_footnote("Note")
  file <- tempfile(fileext = ".rtf")
  read <- function(rtf) readLines(write_rtf(rtf, file))
  expect_equal(read(rtf_encode(tbl, verbose = TRUE)), read(rtf_encode(tbl)))
})

test_that("the page header has a field for the number of the page in other formats", {
  skip_if(
    inherits(try(find_libreoffice(), silent = TRUE), "try-error"),
    "LibreOffice is not installed"
  )

  directory <- tempfile("docx")
  file <- file.path(directory, "table.docx")
  data.frame(a = 1:90) |>
    rtf_page_header("Page \\pagenumber_hardcoding of \\totalpage") |>
    rtf_body() |>
    rtf_encode() |>
    write_docx(file)
  utils::unzip(file, exdir = directory)
  header <- list.files(file.path(directory, "word"), "^header", full.names = TRUE)
  header <- vapply(header, function(x) paste(readLines(x, warn = FALSE), collapse = ""), character(1))
  header <- header[grepl("Page", header)]
  expect_true(length(header) > 0)
  expect_true(all(grepl(">\\s*PAGE\\s*<", header)))
  unlink(directory, recursive = TRUE)
})
