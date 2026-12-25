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

#' Identify the Group of Each Row
#'
#' The values are compared column by column. They are not pasted to define a group,
#' because, for example, "A-B" and "C" are not the same group as "A" and "B-C".
#'
#' @param x A data frame with the grouping columns, starting with the outermost one.
#' @param page_by The names of the `page_by` columns. Their value "-----" means that rows
#' have no label, so it can be in several groups.
#'
#' @return A factor with one value for each row. The levels are in the order of the rows.
#' The labels are the values pasted with "-", with a number if a label is used twice.
#'
#' @noRd
group_id <- function(x, page_by = NULL) {
  is_page_by <- names(x) %in% page_by
  x <- unname(lapply(x, as.character))

  id <- rep(1L, length(x[[1]]))
  for (i in seq_along(x)) {
    # Numbers pasted with a space are unique
    number <- match(x[[i]], unique(x[[i]]))
    if (is_page_by[i]) {
      no_label <- x[[i]] %in% "-----"
      number[no_label] <- paste0("-", cumsum(c(TRUE, diff(number) != 0)))[no_label]
    }
    id <- paste(id, number)
    id <- match(id, unique(id))
  }

  first <- !duplicated(id)
  label <- do.call(paste, c(lapply(x, function(value) value[first]), sep = "-"))
  factor(id, levels = seq_along(label), labels = make.unique(label))
}

#' First Row, Last Row, and Number of Rows of Each Group
#'
#' @param id A factor created by `group_id()`.
#'
#' @noRd
group_row <- function(id) {
  row <- data.frame(nrow = as.numeric(table(id)))
  row$row_end <- cumsum(row$nrow)
  row$row_start <- with(row, row_end - nrow + 1)
  row
}
