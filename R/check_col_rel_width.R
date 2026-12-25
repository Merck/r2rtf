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


#' Check Relative Column Widths
#'
#' @param col_rel_width A vector of relative widths.
#' @param n_col The number of columns.
#' @param is_label A logical value for each column. The width of labels can be 0, because
#' they are not a column of the table.
#'
#' @return The relative width of each column. A single value is used for all columns.
#'
#' @noRd
check_col_rel_width <- function(col_rel_width, n_col, is_label = rep(FALSE, n_col)) {
  is_valid <- is.finite(col_rel_width) & col_rel_width > 0
  if (length(col_rel_width) == n_col) is_valid <- is_valid | (is_label & col_rel_width %in% 0)
  if (!all(is_valid)) {
    stop("`col_rel_width` must be positive; got ", paste(col_rel_width, collapse = ", "),
      if (any(is_label)) ". Only `page_by` and `subline_by` columns can have the width 0",
      call. = FALSE
    )
  }
  if (!length(col_rel_width) %in% c(1, n_col)) {
    stop("`col_rel_width` must have one value for each column (", n_col, "); got ",
      length(col_rel_width), " values",
      call. = FALSE
    )
  }

  rep(as.vector(col_rel_width), length.out = n_col)
}
