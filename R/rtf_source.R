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

#' @title Add Data Source Attributes to the Table
#'
#' @param source A character vector. Each value is a separate line. A missing value is an error.
#'               There is no source if the vector has no values.
#'               A source of an earlier call is not removed.
#' @inheritParams rtf_footnote
#'
#' @details
#' All arguments for text and borders have one value, or one value for each line of the source.
#' Any other number of values is an error. The lines are one paragraph. If they have different
#' values of `text_justification`, an indentation, or a space, each line is a paragraph. If
#' `as_table = TRUE`, the lines are displayed in one table cell. If the lines have an indentation,
#' or different values of an argument, each line is a row of the table.
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Define data source attributes of \code{tbl} based on the input.
#'    \item Return \code{tbl}.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @return the same data frame \code{tbl} with additional attributes for data source of a table
#'
#' @examples
#' library(dplyr) # required to run examples
#' data(r2rtf_tbl1)
#' r2rtf_tbl1 %>%
#'   rtf_source("Source: [study999:adam-adeff]") %>%
#'   attr("rtf_source")
#' @export
rtf_source <- function(tbl,
                       source = "",
                       border_left = "single",
                       border_right = "single",
                       border_top = "",
                       border_bottom = "single",
                       border_color_left = NULL,
                       border_color_right = NULL,
                       border_color_top = NULL,
                       border_color_bottom = NULL,
                       border_width = 15,
                       cell_height = 0.15,
                       cell_justification = "c",
                       cell_vertical_justification = "top",
                       cell_nrow = NULL,
                       text_font = 1,
                       text_format = NULL,
                       text_font_size = 9,
                       text_color = NULL,
                       text_background_color = NULL,
                       text_justification = "c",
                       text_indent_first = 0,
                       text_indent_left = 0,
                       text_indent_right = 0,
                       text_indent_reference = "table",
                       text_space = 1,
                       text_space_before = 15,
                       text_space_after = 15,
                       text_convert = TRUE,
                       as_table = FALSE,
                       text_hyphenation = !as_table) {
  # Check argument type
  check_value(source)
  check_args(source, type = "character")
  is_empty <- length(source) == 0
  if (is_empty) source <- ""
  check_args(as_table, type = "logical", length = 1)
  if (is.null(as_table) || is.na(as_table)) stop("`as_table` must be TRUE or FALSE", call. = FALSE)
  check_indent_reference(text_indent_reference)
  if (as_table) {
    check_value(border_width)
    check_value(cell_height)
  } else {
    check_value(text_indent_reference)
  }

  # Convert tbl to a data frame, each column is a character
  if (any(class(tbl) %in% "data.frame")) tbl <- as.data.frame(tbl, stringsAsFactors = FALSE)

  # Set Default Page Attributes
  if (is.null(attr(tbl, "page"))) {
    tbl <- rtf_page(tbl)
  }

  # Get use_i18n from page attributes
  use_i18n <- attr(tbl, "page")$use_i18n %||% FALSE

  # Define text object
  source <- obj_rtf_text(source,
    text_font,
    text_format,
    text_font_size,
    text_color,
    text_background_color,
    text_justification,
    text_indent_first,
    text_indent_left,
    text_indent_right,
    text_space,
    text_space_before,
    text_space_after,
    text_new_page = FALSE,
    text_hyphenation = text_hyphenation,
    text_convert = text_convert,
    use_i18n = use_i18n
  )

  # Define border object. The arguments are also checked if they are not used
  bordered <- obj_rtf_border(source,
    border_left,
    border_right,
    border_top,
    border_bottom,
    border_first = NULL,
    border_last = NULL,
    border_color_left,
    border_color_right,
    border_color_top,
    border_color_bottom,
    border_color_first = NULL,
    border_color_last = NULL,
    border_width = border_width,
    cell_height = cell_height,
    cell_justification = cell_justification,
    cell_vertical_justification = cell_vertical_justification
  )
  check_cell_nrow(cell_nrow)

  # Without text, the arguments are checked, but there is no source
  if (is_empty) {
    return(tbl)
  }

  if (attr(source, "use_color")) attr(tbl, "page")$use_color <- TRUE
  if (as_table) {
    source <- bordered
    if (attr(source, "use_color")) attr(tbl, "page")$use_color <- TRUE
  }

  attr(source, "as_table") <- as_table
  attr(source, "col_rel_width") <- 1
  attr(source, "cell_nrow") <- cell_nrow
  if (!as_table) source <- set_indent_reference(source, tbl, text_indent_reference)
  attr(tbl, "rtf_source") <- source

  tbl
}
