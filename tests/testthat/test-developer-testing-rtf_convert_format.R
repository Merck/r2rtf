# The names of LibreOffice that rtf_convert_format() accepts
libreoffice <- c(
  paste0("libreoffice", c("24.8", "24.2", "7.6", "7.5", "7.4", "7.3", "7.2", "7.1")),
  "libreoffice"
)

create_rtf <- function(name) {
  file <- file.path(tempdir(), name)
  iris |>
    head() |>
    rtf_body() |>
    rtf_encode() |>
    write_rtf(file)
  file
}

test_that("Report ERROR if libreoffice is not available", {
  skip_on_os("windows")

  file <- create_rtf("tmp.rtf")

  # With an empty directory as PATH, no program is found
  empty_dir <- tempfile("empty")
  dir.create(empty_dir)
  old_path <- Sys.getenv("PATH")
  on.exit(Sys.setenv(PATH = old_path), add = TRUE)
  Sys.setenv(PATH = empty_dir)

  expect_error(
    rtf_convert_format(input = file, output_dir = tempdir()),
    "Can't find libreoffice"
  )
})

test_that("Convert to PDF if libreoffice is available", {
  skip_on_cran()
  skip_on_os(c("windows", "mac", "solaris"))
  skip_if_not(any(nzchar(Sys.which(libreoffice))), "LibreOffice is not installed")

  file <- create_rtf("tmp.rtf")
  output <- file.path(tempdir(), "tmp.pdf")

  expect_equal(
    rtf_convert_format(input = file, output_dir = tempdir(), overwrite = TRUE),
    output
  )
  expect_true(file.exists(output))
})
