# The names of LibreOffice that rtf_convert_format() accepts
libreoffice <- c(
  paste0("libreoffice", c("24.8", "24.2", "7.6", "7.5", "7.4", "7.3", "7.2", "7.1")),
  "libreoffice"
)

create_rtf <- function(directory) {
  dir.create(directory)
  file <- file.path(directory, "tmp.rtf")
  iris |>
    head() |>
    rtf_body() |>
    rtf_encode() |>
    write_rtf(file)
  file
}

test_that("Report ERROR if libreoffice is not available", {
  skip_on_os("windows")
  skip_if(file.exists("/Applications/LibreOffice.app"), "LibreOffice is installed as an application")

  # With an empty directory as PATH, no program is found
  directory <- tempfile("rtf_convert")
  empty_dir <- tempfile("empty")
  file <- create_rtf(directory)
  dir.create(empty_dir)
  old_path <- Sys.getenv("PATH")
  old_options <- options(r2rtf.libreoffice = NULL)
  on.exit(
    {
      Sys.setenv(PATH = old_path)
      options(old_options)
      unlink(c(directory, empty_dir), recursive = TRUE)
    },
    add = TRUE
  )
  Sys.setenv(PATH = empty_dir)

  expect_error(
    rtf_convert_format(input = file, output_dir = directory),
    "Can't find libreoffice"
  )
})

test_that("Convert to PDF if libreoffice is available", {
  skip_on_cran()
  skip_on_os(c("windows", "mac", "solaris"))
  skip_if_not(any(nzchar(Sys.which(libreoffice))), "LibreOffice is not installed")

  directory <- tempfile("rtf_convert")
  file <- create_rtf(directory)
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  output <- file.path(directory, "tmp.pdf")

  expect_equal(
    rtf_convert_format(input = file, output_dir = directory, overwrite = TRUE),
    output
  )
  expect_true(file.exists(output))
})

test_that("A file without difference is not written again", {
  skip_on_cran()
  skip_on_os(c("windows", "mac", "solaris"))
  skip_if_not(any(nzchar(Sys.which(libreoffice))), "LibreOffice is not installed")

  directory <- tempfile("rtf_convert")
  file <- create_rtf(directory)
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  other <- file.path(directory, "other.rtf")
  writeLines(gsub("Sepal", "Other", readLines(file)), other)

  for (format in c("pdf", "docx", "html")) {
    convert <- function(input) {
      rtf_convert_format(input, output_file = "output", output_dir = directory, format = format)
    }
    output <- convert(file)
    # Files in a DOCX file have a time in steps of 2 seconds
    if (format == "docx") Sys.sleep(2)
    old <- file.info(output)$mtime - 60
    Sys.setFileTime(output, old)

    expect_warning(convert(file), NA)
    expect_equal(file.info(output)$mtime, old)
    expect_warning(convert(other), NA)
    expect_gt(file.info(output)$mtime, old)
  }

  # Files that are not valid
  writeLines("a", output)
  expect_equal(unname(file_content(output, "docx")), list())
  expect_equal(file_content(output, "pdf"), charToRaw("a\n"))
})

test_that("The time of the conversion is not part of the content of a PDF file", {
  # The structure of the files of LibreOffice 24.2 and 26.2
  file <- tempfile(fileext = ".pdf")
  on.exit(unlink(file), add = TRUE)
  content <- function(time, text = "text", metadata = TRUE) {
    if (metadata) {
      metadata <- paste0("<xmp:CreateDate>", time, "</xmp:CreateDate>\n<xmp:ModifyDate>", time, "</xmp:ModifyDate>\n")
    } else {
      metadata <- ""
    }
    pdf <- paste0("%PDF-1.7\n", metadata, text, "\n<</Creator<FEFF>/CreationDate(D:", time, ")>>\n/ID [<", time, ">]")
    # A PDF file also has bytes that are not text
    writeBin(c(as.raw(c(0, 255)), charToRaw(pdf)), file)
    file_content(file, "pdf")
  }

  for (metadata in c(TRUE, FALSE)) {
    x <- content("20261224180243", metadata = metadata)
    expect_equal(content("20261224180244", metadata = metadata), x)
    expect_false(identical(content("20261224180243", "other", metadata), x))
  }
})

test_that("Convert several files", {
  skip_on_cran()
  skip_on_os(c("windows", "mac", "solaris"))
  skip_if_not(any(nzchar(Sys.which(libreoffice))), "LibreOffice is not installed")

  # The files have the same name in different directories
  directory <- tempfile(c("rtf_convert", "rtf_convert", "output"))
  file <- vapply(directory[1:2], create_rtf, character(1), USE.NAMES = FALSE)
  rtf <- readLines(file[2])
  writeLines(gsub("Sepal", "Other", rtf), file[2])
  dir.create(directory[3])
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)

  output <- file.path(directory[3], c("a.html", "b.html"))
  convert <- function() {
    rtf_convert_format(file, output_file = basename(output), output_dir = directory[3], format = "html")
  }
  expect_equal(convert(), output)
  html <- vapply(output, function(x) paste(readLines(x), collapse = "\n"), character(1), USE.NAMES = FALSE)
  expect_equal(grepl("Sepal", html), c(TRUE, FALSE))
  expect_equal(grepl("Other", html), c(FALSE, TRUE))
  expect_false(any(grepl("line-height", html)))
  expect_equal(list.files(directory[3]), basename(output))
})
