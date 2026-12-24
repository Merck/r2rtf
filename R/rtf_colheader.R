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

#' @title Add Column Header Attributes to Table
#'
#' @param tbl A data frame.
#' @param colheader A character string that uses " | " to separate column names. If it is NULL
#'                  or "", there is no customized column header, and `rtf_body()` creates one from
#'                  the names of the columns, with the other arguments of the last call without text.
#'                  They are not used if there is a customized column header. Use
#'                  `rtf_body(as_colheader = FALSE)` for a table without column header. A customized column header replaces the one of
#'                  `rtf_body()`, also if `rtf_colheader()` is called after `rtf_body()`.
#' @param col_rel_width A Column relative width in a vector e.g. c(2,1,1) refers to 2:1:1.
#'                      Default is NULL. Then a header with one cell for each column that is
#'                      displayed in the table has the column widths of `rtf_body()`, and any other
#'                      header has equal column width. Columns in `page_by` and `subline_by` are
#'                      not displayed as columns.
#' @param text_hyphenation A logical value to control whether display text linked with hyphenation.
#'                         Default is FALSE. To vary it by column, use a logical vector with one
#'                         value for each column.
#' @inheritParams rtf_footnote
#'
#' @details
#' All arguments for text and borders have one value, or one value for each column of the header.
#' `cell_height`, `cell_justification`, and `text_space` have one value. Any other number of values
#' is an error.
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Input checks using \code{check_args()}, \code{match_arg()} and \code{check_number()}.
#'    The required argument is \code{tbl}, i.e. A data frame must define by \code{tbl}.
#'    \item Set default page attributes and register use_color attribute.
#'    \item Define column header attributes of \code{tbl} based on the input.
#'    \item Return \code{tbl}.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @return The same data frame \code{tbl} with additional attributes for table column header.
#'
#' @examples
#' library(dplyr) # required to run examples
#' data(r2rtf_tbl1)
#' r2rtf_tbl1 %>%
#'   rtf_colheader(
#'     colheader = "Treatment | N | Mean (SD) | N | Mean (SD) | N |
#'                   Mean (SD) | LS Mean (95% CI)\\dagger",
#'     text_format = c("b", "", "u", "", "u", "", "u", "i")
#'   ) %>%
#'   attr("rtf_colheader")
#' @export
rtf_colheader <- function(tbl,
                          colheader = NULL,
                          col_rel_width = NULL,
                          border_left = "single",
                          border_right = "single",
                          border_top = "single",
                          border_bottom = "",
                          border_color_left = NULL,
                          border_color_right = NULL,
                          border_color_top = NULL,
                          border_color_bottom = NULL,
                          border_width = 15,
                          cell_height = 0.15,
                          cell_justification = "c",
                          cell_vertical_justification = "bottom",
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
                          text_space = 1,
                          text_space_before = 15,
                          text_space_after = 15,
                          text_hyphenation = FALSE,
                          text_convert = TRUE) {
  # Check argument type
  check_args(tbl, type = c("data.frame"))

  check_args(colheader, type = c("character"))
  if (length(colheader) > 1) {
    stop("`colheader` must be a single string; ",
      "use one call of `rtf_colheader()` for each row of the column header",
      call. = FALSE
    )
  }
  if (anyNA(colheader)) stop("`colheader` must not be a missing value", call. = FALSE)
  check_args(col_rel_width, type = c("integer", "numeric"))

  # Convert tbl to a data frame, each column is a character
  if (any(class(tbl) %in% "data.frame")) tbl <- as.data.frame(tbl, stringsAsFactors = FALSE)

  # Set Default Page Attributes
  if (is.null(attr(tbl, "page"))) {
    tbl <- rtf_page(tbl)
  }

  # Without text, the other arguments are for the header with the names of the columns
  if (length(colheader) == 0 || colheader == "") {
    argument <- setdiff(names(match.call())[-1], c("tbl", "colheader"))
    if (length(argument) > 0) {
      attr(tbl, "automatic_colheader") <- mget(argument)
      tbl <- update_automatic_colheader(tbl)
    }
    return(tbl)
  }

  colheader <- as_utf8(colheader)

  # Split input by "|". rtf_body() also gives the cells, because a column name can have "|".
  cells <- attr(colheader, "cells")
  if (is.null(cells)) {
    cells <- unlist(strsplit(colheader, "|", fixed = TRUE))
  }
  colheader <- data.frame(t(trimws(cells)), stringsAsFactors = FALSE)

  # Get use_i18n from page attributes
  use_i18n <- attr(tbl, "page")$use_i18n %||% FALSE

  # Define text attributes
  colheader <- obj_rtf_text(colheader,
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
  if (attr(colheader, "use_color")) attr(tbl, "page")$use_color <- TRUE

  # Define border attributes
  check_value(border_width)
  check_value(cell_height)
  colheader <- obj_rtf_border(colheader,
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
    cell_vertical_justification = cell_vertical_justification,
    cell_nrow = cell_nrow
  )

  if (attr(colheader, "use_color")) attr(tbl, "page")$use_color <- TRUE

  # rtf_encode() replaces the default widths by those of the body, if the columns are the same
  attr(colheader, "default_width") <- is.null(col_rel_width)

  # Define column relative width attribute
  attr(colheader, "col_rel_width") <- check_col_rel_width(col_rel_width %||% 1, ncol(colheader))

  # Define a list for column header
  if (is.null(attr(tbl, "rtf_colheader"))) {
    attr(tbl, "rtf_colheader") <- list()
  }

  attr(tbl, "rtf_colheader")[[length(attr(tbl, "rtf_colheader")) + 1]] <- colheader

  tbl
}

#' Create the Column Header with the Names of the Columns
#'
#' @param tbl A data frame.
#' @param col_name The text of the cells.
#' @param displayed A logical value for each column of `tbl`. Columns in `page_by` and `subline_by`
#'   are not displayed.
#' @param col_rel_width The relative widths of the columns. `NULL` for the widths of the table body.
#'
#' @return `tbl` with a column header that has the arguments of the last call of `rtf_colheader()`
#'   without text.
#'
#' @noRd
automatic_colheader <- function(tbl, col_name, displayed, col_rel_width = NULL) {
  # As in rtf_body(), an argument can also have one value for each column of the data, but not if
  # it has one value for the header
  argument <- attr(tbl, "automatic_colheader")
  one_value <- c("cell_nrow", "cell_height", "cell_justification", "text_space")
  is_column <- vapply(argument, function(x) is.null(dim(x)) && length(x) == length(displayed), logical(1)) &
    !names(argument) %in% one_value
  argument[is_column] <- lapply(argument[is_column], function(x) x[displayed])
  argument$col_rel_width <- argument$col_rel_width %||% col_rel_width

  colheader <- structure(paste(col_name, collapse = " | "), cells = col_name)
  # rtf_body() also calls this function, and has arguments with the same names
  tbl <- tryCatch(
    do.call(rtf_colheader, c(list(tbl, colheader = colheader), argument)),
    error = function(e) stop("`rtf_colheader()` without text: ", conditionMessage(e), call. = FALSE)
  )
  # rtf_colheader() can also be called later, and replaces this header
  attr(attr(tbl, "rtf_colheader")[[1]], "automatic") <- TRUE
  tbl
}

# Use new arguments, if rtf_body() already created the header
update_automatic_colheader <- function(tbl) {
  colheader <- attr(tbl, "rtf_colheader")
  # Another header replaces the automatic one
  if (length(colheader) != 1 || !isTRUE(attr(colheader[[1]], "automatic"))) {
    return(tbl)
  }
  label <- c(attr(tbl, "rtf_by_subline")$by_var, attr(tbl, "rtf_pageby")$by_var)
  attr(tbl, "rtf_colheader") <- NULL
  automatic_colheader(tbl, unlist(colheader[[1]], use.names = FALSE), !names(tbl) %in% label)
}
