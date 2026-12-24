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

#' Create an RTF Table Border Object
#'
#' @inheritParams rtf_footnote
#' @inheritParams rtf_page
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Input checks using \code{check_args()}, \code{match_arg()} and \code{check_number()}.
#'    \item Define border attributes based on the input.
#'    \item Register use_color attribute.
#'    \item Return \code{tbl} with attributes.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @return the same \code{tbl} with additional border attributes
#'
#' @importFrom grDevices colors
#'
#' @noRd
obj_rtf_border <- function(tbl,
                           border_left = "single",
                           border_right = "single",
                           border_top = "",
                           border_bottom = "",
                           border_first = "single",
                           border_last = "single",
                           border_color_left = NULL,
                           border_color_right = NULL,
                           border_color_top = NULL,
                           border_color_bottom = NULL,
                           border_color_first = NULL,
                           border_color_last = NULL,
                           border_width = 15,
                           cell_height = 0.15,
                           cell_justification = "c",
                           cell_vertical_justification = "top",
                           cell_nrow = NULL) {
  # Use the names of r2rtf for the names that rtflite uses
  border_left <- replace_alias(border_left, border_alias())
  border_right <- replace_alias(border_right, border_alias())
  border_top <- replace_alias(border_top, border_alias())
  border_bottom <- replace_alias(border_bottom, border_alias())
  border_first <- replace_alias(border_first, border_alias())
  border_last <- replace_alias(border_last, border_alias())
  cell_vertical_justification <- replace_alias(cell_vertical_justification, vertical_alias())

  # Check argument type
  check_args(border_left, type = c("character"))
  check_args(border_right, type = c("character"))
  check_args(border_top, type = c("character"))
  check_args(border_bottom, type = c("character"))
  check_args(border_first, type = c("character"))
  check_args(border_last, type = c("character"))

  check_args(border_color_left, type = c("character"))
  check_args(border_color_right, type = c("character"))
  check_args(border_color_top, type = c("character"))
  check_args(border_color_bottom, type = c("character"))
  check_args(border_color_first, type = c("character"))
  check_args(border_color_last, type = c("character"))

  check_args(border_width, type = c("integer", "numeric"))

  check_args(cell_height, type = c("integer", "numeric"))
  check_args(cell_justification, type = c("character"))
  check_args(cell_vertical_justification, type = c("character"))
  check_cell_nrow(cell_nrow, n_row = NROW(tbl))

  # Check argument values
  match_arg(border_left, border_type()$name, several.ok = TRUE)
  match_arg(border_right, border_type()$name, several.ok = TRUE)
  match_arg(border_top, border_type()$name, several.ok = TRUE)
  match_arg(border_bottom, border_type()$name, several.ok = TRUE)
  match_arg(border_first, border_type()$name, several.ok = TRUE)
  match_arg(border_last, border_type()$name, several.ok = TRUE)

  match_color(border_color_left)
  match_color(border_color_right)
  match_color(border_color_top)
  match_color(border_color_bottom)
  match_color(border_color_first)
  match_color(border_color_last)

  # `NULL` is only an error if the text is displayed as a table
  if (!is.null(border_width)) {
    check_number(border_width)
    # The width is rounded in the RTF code
    if (any(round(border_width) < 1)) {
      stop("`border_width` must be at least 1; got ", show_values(min(border_width)), call. = FALSE)
    }
  }
  if (!is.null(cell_height)) check_number(cell_height)

  match_arg(cell_justification, c("l", "c", "r"), several.ok = TRUE)
  match_arg(cell_vertical_justification, vertical_justification()$type, several.ok = TRUE)

  # All cells of a row have the same height and justification
  row <- if (is.null(dim(tbl))) "line of text" else "row"
  check_size(border_width, tbl)
  check_size(cell_height, tbl, unit = row)
  check_size(cell_justification, tbl, unit = row)
  check_size(cell_vertical_justification, tbl)

  # The borders of the other rows are black, which does not need a color
  if (!is.null(border_color_first)) border_color_top <- border_color_top %||% ""
  if (!is.null(border_color_last)) border_color_bottom <- border_color_bottom %||% ""

  # One value for each cell of a table. Lines of text can also have a single value
  n_row <- nrow(tbl)
  n_col <- ncol(tbl)

  foo <- function(x, name = deparse(substitute(x))) {
    check_size(x, tbl, name = name)
    if (is.null(dim(tbl))) text_value(x, tbl) else as_cell_matrix(x, n_row, n_col)
  }

  border_top <- foo(border_top)
  border_left <- foo(border_left)
  border_right <- foo(border_right)
  border_bottom <- foo(border_bottom)

  border_first <- foo(border_first)
  border_last <- foo(border_last)

  border_color_left <- foo(border_color_left)
  border_color_right <- foo(border_color_right)
  border_color_top <- foo(border_color_top)
  border_color_bottom <- foo(border_color_bottom)

  border_color_first <- foo(border_color_first)
  border_color_last <- foo(border_color_last)

  if (!is.null(cell_nrow)) {
    cell_nrow <- rep_len(cell_nrow, length.out = n_row)
  }

  # Add Attributions
  attr(tbl, "border_top") <- border_top
  attr(tbl, "border_left") <- border_left
  attr(tbl, "border_right") <- border_right
  attr(tbl, "border_bottom") <- border_bottom

  attr(tbl, "border_first") <- border_first
  attr(tbl, "border_last") <- border_last

  attr(tbl, "border_color_left") <- border_color_left
  attr(tbl, "border_color_right") <- border_color_right
  attr(tbl, "border_color_top") <- border_color_top
  attr(tbl, "border_color_bottom") <- border_color_bottom

  attr(tbl, "border_color_first") <- border_color_first
  attr(tbl, "border_color_last") <- border_color_last

  attr(tbl, "border_width") <- text_value(border_width, tbl)

  attr(tbl, "cell_height") <- text_value(cell_height, tbl)
  attr(tbl, "cell_justification") <- text_value(cell_justification, tbl)
  attr(tbl, "cell_vertical_justification") <- text_value(cell_vertical_justification, tbl)
  attr(tbl, "cell_nrow") <- cell_nrow

  # Register Color Use
  color <- list(
    border_color_left, border_color_right, border_color_top,
    border_color_bottom, border_color_first, border_color_last
  )

  if (!all(unlist(color) %in% c("black", ""))) {
    attr(tbl, "use_color") <- TRUE
  } else {
    attr(tbl, "use_color") <- FALSE
  }

  # Define Class
  class(tbl) <- c(class(tbl), "rtf_border")

  tbl
}
