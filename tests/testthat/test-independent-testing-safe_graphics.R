safe_device_ids <- function() {
  devices <- grDevices::dev.list()
  if (is.null(devices)) integer() else unname(devices)
}

close_new_devices <- function(before_ids) {
  after_ids <- safe_device_ids()
  new_ids <- setdiff(after_ids, before_ids)
  if (length(new_ids) > 0) {
    for (id in new_ids) {
      grDevices::dev.off(id)
    }
  }
  invisible(new_ids)
}

test_that("file_null returns the platform null device", {
  expected <- if (.Platform$OS.type == "windows") "nul:" else "/dev/null"
  expect_identical(r2rtf:::file_null(), expected)
})

test_that("with_graphics_device restores device state", {
  before <- safe_device_ids()
  on.exit(close_new_devices(before), add = TRUE)

  width <- r2rtf:::with_graphics_device({
    graphics::plot.new()
    graphics::strwidth("x")
  })

  expect_true(is.numeric(width))
  expect_identical(safe_device_ids(), before)
})

test_that("with_graphics_device does not add devices when one is active", {
  before <- safe_device_ids()
  on.exit(close_new_devices(before), add = TRUE)

  grDevices::pdf(file = r2rtf:::file_null())
  open_devices <- safe_device_ids()

  width <- r2rtf:::with_graphics_device({
    graphics::plot.new()
    graphics::strwidth("x")
  })

  expect_true(is.numeric(width))
  expect_identical(safe_device_ids(), open_devices)
})

test_that("the width of text does not depend on open devices and options", {
  before <- safe_device_ids()
  on.exit(close_new_devices(before), add = TRUE)
  old <- options(device = "postscript")
  on.exit(options(old), add = TRUE)

  width <- function() rtf_strwidth(rtf_body(iris[1:2, ], text_font = 1:5, text_format = c("", "b", "i", "bi", "")))
  expected <- width()
  expect_identical(safe_device_ids(), before)

  # An open device stays the active one, with the same parameters
  grDevices::postscript(file = r2rtf:::file_null())
  active <- grDevices::dev.cur()
  grDevices::pdf(file = r2rtf:::file_null())
  grDevices::dev.set(active)
  graphics::par(mfrow = c(3, 3))
  open_devices <- safe_device_ids()

  expect_identical(width(), expected)
  expect_identical(safe_device_ids(), open_devices)
  expect_identical(grDevices::dev.cur(), active)
  expect_equal(graphics::par("mfrow"), c(3, 3))

  # An error closes the device
  expect_error(r2rtf:::with_graphics_device(stop("error")), "error")
  expect_identical(safe_device_ids(), open_devices)
})
