test_that("the format of a figure does not depend on the case of the extension", {
  directory <- tempfile("figure")
  dir.create(directory)
  pict <- function(name) {
    file <- file.path(directory, name)
    writeBin(as.raw(1:10), file)
    x <- rtf_read_figure(file) |>
      rtf_figure() |>
      rtf_encode(doc_type = "figure")
    regmatches(x$body, regexpr("\\\\pict.*(?=\\\\picwgoal)", x$body, perl = TRUE))
  }

  expect_equal(pict("a.jpeg"), "\\pict\\jpegblip")
  expect_equal(pict("b.jpg"), "\\pict\\jpegblip")
  expect_equal(pict("c.JPG"), "\\pict\\jpegblip")
  expect_equal(pict("d.PNG"), "\\pict\\pngblip")
  expect_equal(pict("e.emf"), "\\pict\\emfblip")

  expect_error(pict("f.txt"), "Unsupported figure format: .*f.txt. Supported formats are emf, png, jpeg")
  expect_error(pict("g.bmp"), "Unsupported figure format")
})

test_that("fig_format is checked", {
  x <- list(as.raw(1:10))
  expect_error(rtf_figure(x, fig_format = "tiff"), "Unsupported figure format: tiff")
  expect_equal(attr(rtf_figure(x, fig_format = "JPG"), "fig_format")[1], "jpeg")
})
