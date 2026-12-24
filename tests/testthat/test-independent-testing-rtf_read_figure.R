test_that("Test fig_format attribute", {
  a <- rtf_read_figure(c("fig/fig3.jpeg", "fig/fig2.png", "fig/fig4.emf"))

  expect_equal(sum(attr(a, "fig_format") == c("jpeg", "png", "emf")), 3)
})

test_that("Test outputs", {
  a <- rtf_read_figure(c("fig/fig3.jpeg", "fig/fig2.png", "fig/fig4.emf")) |>
    rtf_figure() |>
    rtf_encode(doc_type = "figure")

  expect_snapshot_rtf(a)
})

test_that("extensions of JPEG files are accepted", {
  file <- tempfile(fileext = c(".jpg", ".JPE", ".jfif"))
  for (i in file) file.copy("fig/fig3.jpeg", i)
  a <- rtf_read_figure(file)
  expect_equal(attr(a, "fig_format"), rep("jpeg", 3))
  expect_equal(a[[3]], rtf_read_figure("fig/fig3.jpeg")[[1]])

  skip_on_os("windows")
  url <- paste0("file://", normalizePath("fig/fig3.jpeg"))
  expect_equal(rtf_read_figure(url)[[1]], a[[3]])
})

test_that("a wrong path is an error that names the argument", {
  directory <- file.path(tempfile("output"), "a.png")
  dir.create(directory, recursive = TRUE)

  expect_error(rtf_read_figure(NULL), "`file` can not be NULL", fixed = TRUE)
  expect_error(rtf_read_figure(NA_character_), "`file` has missing values", fixed = TRUE)
  expect_error(rtf_read_figure(1), "`file`: The argument type did not match: character", fixed = TRUE)
  expect_error(rtf_read_figure(character(0)), "`file` has no file names", fixed = TRUE)
  expect_error(
    rtf_read_figure(c("fig/fig2.png", "no.png", directory)),
    paste0("`file` has files that do not exist: no.png, ", directory),
    fixed = TRUE
  )
  empty <- file.path(dirname(directory), "empty.png")
  file.create(empty)
  expect_error(rtf_read_figure(empty), paste0("`file` has files that are empty: ", empty), fixed = TRUE)
  expect_error(rtf_read_figure("a.txt"), "Unsupported figure format: a.txt", fixed = TRUE)
})
