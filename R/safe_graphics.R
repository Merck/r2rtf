#' Evaluate graphics code without leaking devices
#'
#' Functions like [graphics::strwidth()] and [graphics::par()] require an
#' active graphics device. When no device is active, they may implicitly
#' open the default device, which can leave a device open and/or create
#' `Rplots.*` files.
#'
#' This helper always evaluates an expression with its own PDF device, which
#' creates no file. The widths of the text are the same with all operating
#' systems, locales, open devices, and values of `getOption("device")`. The
#' original device state is restored on exit.
#'
#' @noRd
with_graphics_device <- function(expr) {
  expr <- substitute(expr)

  previous <- grDevices::dev.cur()
  grDevices::pdf(file = file_null(), encoding = "ISOLatin1.enc")
  device <- grDevices::dev.cur()
  on.exit({
    grDevices::dev.off(device)
    if (previous != 1) grDevices::dev.set(previous)
  })

  eval(expr, envir = parent.frame())
}

file_null <- function() {
  if (.Platform$OS.type == "windows") "nul:" else "/dev/null"
}
