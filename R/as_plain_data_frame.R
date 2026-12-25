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

#' Convert a Table to a Data Frame Without the Classes of tibble and dplyr
#'
#' The attributes of the `rtf_*()` functions are kept. The `as.data.frame()` method for a table from
#' `dplyr::group_by()` would remove them.
#'
#' @param tbl A data frame, or an object of a subclass, such as a tibble.
#'
#' @noRd
as_plain_data_frame <- function(tbl) {
  if (inherits(tbl, c("grouped_df", "rowwise_df"))) {
    class(tbl) <- c("tbl_df", "tbl", "data.frame")
    attr(tbl, "groups") <- NULL
  }
  as.data.frame(tbl, stringsAsFactors = FALSE)
}

#' Remove the Class of a Tibble
#'
#' For a tibble, `tbl[, i]` is a table with one column, and not a vector. `as.character()` of this
#' table is R code. Other subclasses of a data frame, such as a data.table, are not changed.
#'
#' @param tbl A data frame.
#'
#' @noRd
remove_tibble_class <- function(tbl) {
  if (inherits(tbl, "tbl_df")) as_plain_data_frame(tbl) else tbl
}
