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

#' @title Add Pageby Attributes to Table
#'
#' @inheritParams rtf_body
#' @param hidden_label The names of the `page_by` columns without rows for their values.
#'
#' @noRd
rtf_pageby <- function(tbl,
                       page_by = NULL,
                       new_page = FALSE,
                       pageby_header = TRUE,
                       pageby_row = "column",
                       hidden_label = NULL) {
  if (is.null(page_by)) {
    if (new_page) {
      stop("new_page must be FALSE if page_by is not specified")
    }

    attr(tbl, "rtf_pageby") <- list(
      new_page = new_page,
      by_var = NULL,
      id = NULL
    )
  } else {
    by <- page_by
    id <- group_id(as.list(tbl)[by], page_by = by)
    index_var <- which(names(tbl) %in% by)

    db <- list()
    for (i in 1:length(by)) {
      by_i <- by[1:i]
      index_var_i <- which(names(tbl) %in% by[i])

      if (!is.null(attr(tbl, "rtf_by_subline"))) {
        by_i <- c(attr(tbl, "rtf_by_subline")$by_var, by_i)
      }

      # start, end and number of row
      row <- group_row(group_id(as.list(tbl)[by_i], page_by = by))

      # Split information for each row

      # The first row of a group has the columns of the table body
      db[[i]] <- switch(pageby_row,
        "column" = rtf_subset(tbl, row$row_start, index_var_i),
        "first_row" = rtf_subset(tbl, row = row$row_start, col = -index_var)
      )

      if (pageby_row == "column") {
        # The number of lines is defined for the records, and not for the labels
        attr(db[[i]], "cell_nrow") <- NULL
        # The name of a single label column is always "x"
        names(db[[i]]) <- "x"
      }

      attr(db[[i]], "record") <- row$row_start
      attr(db[[i]], "row") <- row
      attr(db[[i]], "label") <- as.character(tbl[[by[i]]])[row$row_start]
      if (by[i] %in% hidden_label) attr(db[[i]], "label")[] <- "-----"
    }
    names(db) <- by

    # re-arrange source data columns
    if (pageby_row == "first_row") {
      data_row <- pageby_data_row(as.list(tbl)[c(attr(tbl, "rtf_by_subline")$by_var, by)], page_by = by)

      tbl0 <- rtf_subset(tbl, row = data_row)
      for (i in 1:length(by)) {
        by_i <- by[1:i]

        if (!is.null(attr(tbl, "rtf_by_subline"))) {
          by_i <- c(attr(tbl, "rtf_by_subline")$by_var, by_i)
        }

        # start, end and number of row
        row <- group_row(group_id(as.list(tbl0)[by_i], page_by = by))

        attr(db[[i]], "row") <- row
      }

      db_table <- rtf_subset(tbl, row = data_row, col = -index_var)
      id <- id[data_row]
    }

    if (pageby_row == "column") {
      db_table <- rtf_subset(tbl, col = -index_var)
    }

    if (!is.null(attr(tbl, "rtf_by_subline")$by_var)) {
      index_subline <- which(names(db_table) %in% attr(tbl, ("rtf_by_subline"))$by_var)
      db_table <- rtf_subset(db_table, col = -index_subline)

      if (pageby_row == "first_row") {
        attr(db_table, "rtf_by_subline")$id <- attr(db_table, "rtf_by_subline")$id[data_row]
        db <- lapply(db, function(x) rtf_subset(x, col = -index_subline))
      }
    }

    attr(db_table, "row") <- row
    attr(tbl, "rtf_pageby_row") <- db
    attr(tbl, "rtf_pageby_table") <- db_table
    attr(tbl, "rtf_pageby") <- list(
      by_var = by,
      new_page = new_page,
      id = id,
      pageby_header = pageby_header,
      pageby_row = pageby_row,
      hidden_label = hidden_label
    )
  }

  tbl
}

#' Rows of the Table Body if `pageby_row = "first_row"`
#'
#' The first row of a group is displayed as its page by row, and not in the table body. A
#' group with the label "-----" does not have a page by row, so all its rows stay in the
#' table body.
#'
#' @param tbl A data frame with the columns of `subline_by` and `page_by`.
#' @param page_by The names of the `page_by` columns.
#'
#' @return The index of the rows. A group without rows gives an error.
#'
#' @noRd
pageby_data_row <- function(tbl, page_by) {
  tbl <- lapply(tbl, as.character)
  is_label <- rep(FALSE, length(tbl[[1]]))
  for (by in page_by) {
    id <- group_id(tbl[seq_len(match(by, names(tbl)))], page_by = page_by)
    is_label <- is_label | (!duplicated(id) & !tbl[[by]] %in% "-----")
  }

  if (any(tapply(!is_label, id, sum) < 1)) {
    stop("first_row can not be used if a group only have one record", call. = FALSE)
  }

  which(!is_label)
}
