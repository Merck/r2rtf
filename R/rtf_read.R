#    Copyright (c) 2022 Merck & Co., Inc., Rahway, NJ, USA and its affiliates. All rights reserved.
#
#    This file is part of the r2rtf program.
#
#    r2rtf is free software: you can redistribute it and/or modify
#    it under the terms of the GNU General Public License as published by
#    the Free Software Foundation, either version 3 of the License, or
#    (at your option) any later version.
#
#    This program is distributed in the hope that it will be useful,
#    but WITHOUT ANY WARRANTY; without even the implied warranty of
#    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
#    GNU General Public License for more details.
#
#    You should have received a copy of the GNU General Public License
#    along with this program.  If not, see <http://www.gnu.org/licenses/>.

#' Read Figures into Binary Files
#'
#' Supported format is listed in \code{r2rtf:::fig_format()}.
#'
#' @param file A character vector of figure file paths.
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Read PNG figures into binary file using \code{lapply} and \code{readBin}
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @return a list of binary data vector returned by \code{readBin}
#'
#' @examples
#' \dontrun{
#'
#' # Read in PNG file in binary format
#' file <- tempfile("figure", fileext = ".png")
#' png(file)
#' plot(1:10)
#' dev.off()
#'
#'
#' rtf_read_figure(file)
#'
#' # Read in EMF file in binary format
#' library(devEMF)
#' file <- tempfile("figure", fileext = ".emf")
#' emf(file)
#' plot(1:10)
#' dev.off()
#'
#' rtf_read_figure(file)
#' }
#' @export
rtf_read_figure <- function(file) {
  check_args(file, type = "character")
  check_value(file)
  if (length(file) == 0) stop("`file` has no file names", call. = FALSE)
  # Check the format before the files are read
  format <- check_fig_format(tools::file_ext(file), file)

  # readBin() also reads a URL
  path <- file[!grepl("^(file|https?|ftp)://", file, ignore.case = TRUE)]
  missing_file <- path[!file.exists(path) | dir.exists(path)]
  if (length(missing_file) > 0) {
    stop("`file` has files that do not exist: ", paste(missing_file, collapse = ", "), call. = FALSE)
  }
  empty_file <- path[file.size(path) == 0]
  if (length(empty_file) > 0) {
    stop("`file` has files that are empty: ", paste(empty_file, collapse = ", "), call. = FALSE)
  }

  out <- lapply(file, readBin, what = "raw", size = 1, signed = TRUE, endian = "little", n = 1e8)

  attr(out, "fig_format") <- format

  out
}

#' Check the Format of Figures
#'
#' @param x A character vector of formats or file extensions.
#' @param name The names of the figures that are displayed in the error message.
#'
#' @return The formats as in `fig_format()$type`.
#'
#' @noRd
check_fig_format <- function(x, name = x) {
  format <- tolower(x)
  format[format %in% c("jpg", "jpe", "jfif")] <- "jpeg"

  valid <- fig_format()$type
  invalid <- !format %in% valid
  if (any(invalid)) {
    stop("Unsupported figure format: ", paste(name[invalid], collapse = ", "),
      ". Supported formats are ", paste(valid, collapse = ", "),
      call. = FALSE
    )
  }

  format
}

#' Read PNG Figures into Binary Files
#'
#' @param file A character vector of PNG file paths.
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Deprecated: rtf_read_png. Use rtf_read_figure instead
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @return a list of binary data vector returned by \code{readBin}
#'
#' @export
rtf_read_png <- function(file) {
  warning("Deprecated: rtf_read_png. Use rtf_read_figure instead")
  rtf_read_figure(file)
}
