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

  # A file without difference is not written again. The time of the conversion is not compared
  old <- file.info(output)$mtime - 60
  Sys.setFileTime(output, old)
  expect_warning(rtf_convert_format(input = file, output_dir = directory), NA)
  expect_equal(file.info(output)$mtime, old)

  writeLines(gsub("Sepal", "Other", readLines(file)), file)
  expect_warning(rtf_convert_format(input = file, output_dir = directory), NA)
  expect_gt(file.info(output)$mtime, old)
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
