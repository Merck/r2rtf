with_path <- function(path, code) {
  old_path <- Sys.getenv("PATH")
  on.exit(Sys.setenv(PATH = old_path))
  Sys.setenv(PATH = path)
  force(code)
}

create_program <- function(directory, name, version, warning = "") {
  file <- file.path(directory, name)
  writeLines(c("#!/bin/sh", paste0("echo \"", warning, "\" >&2"), paste0("echo \"LibreOffice ", version, ".1.2\"")), file)
  Sys.chmod(file, "755")
}

test_that("LibreOffice is found by its names", {
  skip_on_os("windows")

  old <- options(r2rtf.libreoffice = NULL)
  on.exit(options(old))
  directory <- tempfile("program")
  dir.create(directory)

  skip_if(file.exists("/Applications/LibreOffice.app"))
  expect_error(with_path(directory, find_libreoffice()), "Can't find libreoffice")

  create_program(directory, "soffice", "24.2")
  expect_equal(with_path(directory, find_libreoffice()), "soffice")

  create_program(directory, "libreoffice7.6", "7.6")
  create_program(directory, "libreoffice25.2", "25.2")
  expect_equal(with_path(directory, find_libreoffice()), "libreoffice25.2")

  create_program(directory, "libreoffice25.2", "25.2", warning = "Warning: GTK 1.2 is old")
  expect_equal(with_path(directory, find_libreoffice()), "libreoffice25.2")

  create_program(directory, "libreoffice25.2", "7.0")
  expect_error(with_path(directory, find_libreoffice()), "must be >= 7.1")
})

test_that("the path of LibreOffice can be set", {
  skip_on_os("windows")

  old <- options(r2rtf.libreoffice = "/does/not/exist")
  on.exit(options(old))
  expect_error(find_libreoffice(), "r2rtf.libreoffice")
})

test_that("a conversion without output is an error", {
  skip_on_os("windows")

  directory <- tempfile("program")
  dir.create(directory)
  create_program(directory, "soffice", "24.2")
  old <- options(r2rtf.libreoffice = file.path(directory, "soffice"))
  on.exit(options(old))

  x <- data.frame(a = 1) |>
    rtf_body() |>
    rtf_encode()
  expect_error(write_docx(x, file.path(directory, "a.docx")), "File conversion error")
})

test_that("different files with the same output file are an error", {
  skip_on_os("windows")

  # This program creates the file, as LibreOffice does
  directory <- tempfile("program")
  dir.create(directory)
  program <- file.path(directory, "soffice")
  writeLines(c(
    "#!/bin/sh",
    "if [ \"$1\" = \"--version\" ]; then echo \"LibreOffice 24.2\"; exit; fi",
    "cp \"$7\" \"$6/$(basename \"$7\" .rtf).$4\""
  ), program)
  Sys.chmod(program, "755")
  old <- options(r2rtf.libreoffice = program)
  on.exit(options(old))

  file <- file.path(directory, c("study1", "study2", "study2"), c("ae.rtf", "dm.rtf", "ae.rtf"))
  for (path in file) write_rtf("{\\rtf1 a}", path)
  output <- file.path(directory, "output")
  dir.create(output)
  for (overwrite in c(FALSE, TRUE)) {
    expect_error(
      rtf_convert_format(file, output_dir = output, overwrite = overwrite),
      paste0("`input` has different files with the output file .*ae.pdf: ", file[1], ", ", file[3], "$")
    )
  }
  expect_error(rtf_convert_format(file[1:2], output_file = c("a", "a"), output_dir = output), "different files")
  expect_equal(list.files(output), character(0))

  expect_equal(rtf_convert_format(file[1:2], output_dir = output), file.path(output, c("ae.pdf", "dm.pdf")))
  # The same file has the same output
  same <- c(file[1], file.path(directory, "output", "..", "study1", "ae.rtf"))
  expect_equal(rtf_convert_format(same, output_dir = output), rep(file.path(output, "ae.pdf"), 2))
  expect_equal(list.files(output), c("ae.pdf", "dm.pdf"))
})

test_that("files with special characters in the name are written", {
  directory <- file.path(tempfile("output"), "new directory")
  x <- data.frame(a = 1) |>
    rtf_body() |>
    rtf_encode()

  file <- file.path(directory, "Table 14.1 (Safety).rtf")
  write_rtf(x, file)
  expect_true(file.exists(file))

  skip_on_cran()
  skip_on_os("windows")
  skip_if(inherits(try(find_libreoffice(), silent = TRUE), "try-error"), "LibreOffice is not installed")

  for (name in c("my table", "Table 14.1 (Safety)", "it's", "a & b; $HOME")) {
    file <- file.path(directory, paste0(name, ".docx"))
    expect_equal(basename(write_docx(x, file)), basename(file))
    expect_true(file.exists(file))
  }
  file <- file.path(directory, "my table.html")
  write_html(x, file)
  expect_true(file.exists(file))
})

test_that("only the output file is written", {
  skip_on_cran()
  skip_on_os("windows")
  skip_if(inherits(try(find_libreoffice(), silent = TRUE), "try-error"), "LibreOffice is not installed")

  directory <- tempfile("output")
  dir.create(file.path(directory, "directory"), recursive = TRUE)
  existing <- file.path(directory, c("table.html", "table.pdf", "table.docx"))
  for (file in existing) writeLines("existing", file)
  x <- data.frame(a = 1) |>
    rtf_body() |>
    rtf_encode()

  write_html(x, file.path(directory, "table.htm"))
  write_pdf(x, file.path(directory, "table"))
  write_docx(x, file.path(directory, "table.doc"))
  expect_setequal(
    list.files(directory),
    c("directory", "table.html", "table.pdf", "table.docx", "table.htm", "table", "table.doc")
  )
  expect_equal(vapply(existing, readLines, character(1), USE.NAMES = FALSE), rep("existing", 3))
  expect_match(readLines(file.path(directory, "table.htm"), n = 1), "<!DOCTYPE html>", fixed = TRUE)
  expect_equal(readChar(file.path(directory, "table"), 5, useBytes = TRUE), "%PDF-")

  # The path is returned as given, also if the file exists
  old <- setwd(directory)
  on.exit(setwd(old), add = TRUE)
  expect_equal(write_pdf(x, "table"), "table")
  setwd(old)

  expect_error(write_pdf(x, file.path(directory, "directory")), "Can't write file")
  expect_equal(list.files(file.path(directory, "directory")), character(0))
})

test_that("each paragraph of a text is part of the HTML file", {
  skip_on_cran()
  skip_on_os("windows")
  skip_if(inherits(try(find_libreoffice(), silent = TRUE), "try-error"), "LibreOffice is not installed")

  text <- function(name) paste0(name, 1:3)
  tbl <- data.frame(a = "cell") |>
    rtf_page_header(text("header"), text_justification = c("l", "c", "r")) |>
    rtf_title(text("title"), text_justification = c("l", "c", "r")) |>
    rtf_subline(text("subline"), text_indent_left = c(1, 2, 3)) |>
    rtf_body() |>
    rtf_footnote(text("footnote"), as_table = FALSE, text_space_before = c(1, 2, 3)) |>
    rtf_encode()
  figure <- rtf_read_figure(test_path("fig", "fig2.png")) |>
    rtf_title(text("title"), text_justification = c("l", "c", "r")) |>
    rtf_figure() |>
    rtf_encode(doc_type = "figure")

  file <- tempfile(fileext = ".html")
  on.exit(unlink(file), add = TRUE)
  component <- function(x) {
    write_html(x, file)
    html <- paste(readLines(file, warn = FALSE), collapse = " ")
    regmatches(html, gregexpr("(header|title|subline|footnote|cell)[1-3](?=<)", html, perl = TRUE))[[1]]
  }
  expect_equal(component(tbl), c(text("header"), text("title"), text("subline"), text("footnote")))
  expect_equal(component(figure), text("title"))

  # `\par` in a text, and a path with an escaped backslash
  data.frame(a = "cell") |>
    rtf_title(c("title1\\par title2", "C:\\params\\title3")) |>
    rtf_body() |>
    rtf_encode() |>
    write_html(file)
  html <- gsub("<[^>]*>|\\s", "", paste(readLines(file, warn = FALSE), collapse = " "))
  expect_match(html, "title1title2C:\\params\\title3", fixed = TRUE)
})

test_that("page numbers in an HTML file are those of the RTF file", {
  skip_on_cran()
  skip_on_os("windows")
  skip_if(inherits(try(find_libreoffice(), silent = TRUE), "try-error"), "LibreOffice is not installed")

  text <- "\\pagenumber of \\pagefield"
  x <- data.frame(a = rep("x", 30)) |>
    rtf_page(nrow = 20) |>
    rtf_page_header(paste("Header", text)) |>
    rtf_page_footer("Footer \\pagenumber_hardcoding of \\totalpage") |>
    rtf_title(paste("Title", text)) |>
    rtf_body() |>
    rtf_encode()
  file <- tempfile(fileext = ".html")
  on.exit(unlink(file), add = TRUE)
  number <- function(x) {
    html <- paste(readLines(write_html(x, file), warn = FALSE), collapse = " ")
    html <- gsub("\\s+", " ", gsub("<[^>]*>", " ", html))
    regmatches(html, gregexpr("(Header|Title|Footer) [0-9]+ of [0-9]+", html))[[1]]
  }
  # The page header and page footer are displayed once
  expect_equal(number(x), c("Header 1 of 2", "Title 1 of 2", "Title 2 of 2", "Footer 1 of 2"))

  # The second file has a page number that starts again
  input <- write_rtf(x, tempfile(fileext = ".rtf"))
  output <- assemble_rtf(c(input, input), tempfile(fileext = ".rtf"))
  expect_equal(
    grep("Title", number(readLines(output)), value = TRUE),
    c("Title 1 of 4", "Title 2 of 4", "Title 1 of 4", "Title 2 of 4")
  )
})

test_that("fields for page numbers are replaced", {
  total <- "{\\field{\\*\\fldinst NUMPAGES }}"
  break_page <- "{\\pard\\fs2\\par}\\page{\\pard\\fs2\\par}"
  break_section <- "{\\pard\\fs2\\sect}"

  expect_equal(
    replace_page_fields(c(
      paste("\\chpgn  of", total), "", "\\tab\\chpgn\\b x", break_page, "\\chpgn \\page \\chpgn",
      break_section, "\\sectd", "\\chpgn", break_section, "\\pgnrestart\\pgnstarts1",
      paste0("\\chpgn /", total), break_page, "\\chpgn "
    )),
    c(
      "{1} of {6}", "", "\\tab{1}\\b x", break_page, "{2}\\page {3}",
      break_section, "\\sectd", "{4}", break_section, "\\pgnrestart\\pgnstarts1",
      "{1}/{6}", break_page, "{2}"
    )
  )

  # Displayed text, and other names
  text <- c("\\\\chpgn \\\\page \\*", "\\pagebb\\chpgnx", "NUMPAGES")
  expect_equal(replace_page_fields(text), text)
  expect_equal(replace_page_fields(c(text, "\\\\\\chpgn")), c(text, "\\\\{1}"))

  # A file of another program can have bytes that are not valid, or UTF-8
  byte <- lapply(list(0xE9, c(0xC3, 0xA9)), function(x) c(as.raw(x), charToRaw(" \\chpgn")))
  text <- vapply(byte, rawToChar, character(1))
  expect_silent(x <- replace_page_fields(text))
  expect_equal(lapply(x, charToRaw), lapply(byte, function(x) c(x[1:(length(x) - 6)], charToRaw("{1}"))))
})

test_that("figures are part of the HTML file", {
  skip_on_cran()
  skip_on_os("windows")
  skip_if(inherits(try(find_libreoffice(), silent = TRUE), "try-error"), "LibreOffice is not installed")

  directory <- tempfile("output")
  x <- rtf_read_figure(test_path("fig", c("fig2.png", "fig3.jpeg"))) |>
    rtf_title("Title") |>
    rtf_figure() |>
    rtf_encode(doc_type = "figure")
  write_html(x, file.path(directory, "Figure 14.1 (50%).html"))
  expect_equal(list.files(directory), "Figure 14.1 (50%).html")

  html <- paste(readLines(file.path(directory, "Figure 14.1 (50%).html"), warn = FALSE), collapse = "\n")
  image <- regmatches(html, gregexpr("<img [^>]*>", html))[[1]]
  expect_length(image, 2)
  # The start of a PNG and of a JPEG file in base64
  expect_match(image[1], "src=\"data:image/png;base64,iVBORw0KGgo", fixed = TRUE)
  expect_match(image[2], "src=\"data:image/jpeg;base64,/9j/", fixed = TRUE)
})
