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

#' Add Figure Attributes
#'
#' @inheritParams rtf_body
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item If page attributes are NULL then assign default page attributes using `rtf_page()` function.
#'    \item Check if input width and height are greater than zero, and have one value or one value for each figure.
#'    \item Define figure width and height attributes based on the inputs.
#'    \item Return to `tbl` with figure width and height attributes.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @param tbl The figures from `rtf_read_figure()`.
#' @param fig_width the width of figures in inch, one value or one value for each figure
#' @param fig_height the height of figures in inch, one value or one value for each figure
#' @param fig_format the figure format defined in `r2rtf:::fig_format()`
#' @param fig_align the alignment of all figures, `"left"`, `"center"`, or `"right"`
#'
#' @return the same data frame \code{tbl} with additional attributes for figure body
#'
#' @examples
#' \dontrun{
#' library(dplyr) # required to run examples
#' file <- file.path(tempdir(), "figure1.png")
#' png(file)
#' plot(1:10)
#' dev.off()
#'
#' # Read in PNG file in binary format
#' rtf_read_figure(file) %>%
#'   rtf_figure() %>%
#'   attributes()
#' }
#'
#' @export
rtf_figure <- function(tbl,
                       fig_width = 5,
                       fig_height = 5,
                       fig_format = NULL,
                       fig_align = "center") {
  # Set Default Page Attributes
  if (is.null(attr(tbl, "page"))) {
    tbl <- rtf_page(tbl)
  }

  # Check argument type and values
  for (name in c("fig_width", "fig_height")) {
    if (is.null(get(name))) stop("`", name, "` is required", call. = FALSE)
  }
  check_args(fig_width, type = c("integer", "numeric"))
  check_args(fig_height, type = c("integer", "numeric"))
  check_args(fig_format, type = "character")
  check_number(fig_width)
  check_number(fig_height)

  # One value, or one value for each figure
  foo <- function(x, name = deparse(substitute(x))) {
    check_size(x, tbl, unit = "figure", name = name)
    matrix(x, nrow = length(tbl), ncol = 1)
  }

  check_args(fig_align, type = "character", length = 1)
  match_arg(fig_align, c("left", "center", "right"))
  attr(tbl, "fig_align") <- fig_align

  attr(tbl, "fig_width") <- foo(fig_width)
  attr(tbl, "fig_height") <- foo(fig_height)

  if (is.null(attr(tbl, "fig_format"))) {
    if (is.null(fig_format)) stop("fig_format is required")
    fig_format <- check_fig_format(fig_format)
    attr(tbl, "fig_format") <- foo(fig_format)
  } else {
    attr(tbl, "fig_format")[] <- check_fig_format(attr(tbl, "fig_format"))
  }

  tbl
}
