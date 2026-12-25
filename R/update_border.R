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

#' @title Update First Border Line Based on Page Information
#'
#' @description
#' Update first border line type and color type based on page information.
#'
#' @param tbl A data frame
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item \code{tbl} is a data frame.
#'    \item Return a data frame \code{tbl} with updated top border type and top border color type attributes.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @return a data frame \code{tbl} with updated top border type and top border color type attributes
#'
#' @examples
#' library(dplyr)
#' tbl <- iris[c(1:3, 51:54), ] %>%
#'   rtf_body(page_by = "Species") %>%
#'   r2rtf:::update_border_first()
#'
#' @noRd
update_border_first <- function(tbl) {
  tbl <- resolve_border_color(tbl)
  page <- attr(tbl, "page")
  colheader <- attr(tbl, "rtf_colheader")
  pageby <- attr(tbl, "rtf_pageby_table")

  if (nrow(tbl) == 0 && is.null(colheader)) {
    row_first <- "null"
  } else if (is.null(colheader)) {
    row_first <- "body"
  } else {
    row_first <- "colheader"
  }

  if (is.null(page$border_first)) {
    row_first <- "null"
  }


  if (row_first == "colheader") {
    attributes(colheader[[1]])$border_top <- matrix(page$border_first, nrow = 1, ncol = ncol(colheader[[1]]))

    if (!is.null(page$border_color_first)) {
      attributes(colheader[[1]])$border_color_top <- matrix(page$border_color_first, nrow = 1, ncol = ncol(colheader[[1]]))
    }
  }

  if (row_first == "body") {
    attributes(tbl)$border_first[1, ] <- matrix(page$border_first, nrow = 1, ncol = ncol(tbl))

    if (!is.null(page$border_color_first)) {
      attributes(tbl)$border_color_first[1, ] <- matrix(page$border_color_first, nrow = 1, ncol = ncol(tbl))
    }

    if (!is.null(pageby)) {
      # The first data row keeps these borders if there is a page by row above it
      attr(pageby, "border_body") <- list(
        border_first = attr(pageby, "border_first"), border_color_first = attr(pageby, "border_color_first")
      )

      attributes(pageby)$border_first[1, ] <- matrix(page$border_first, nrow = 1, ncol = ncol(pageby))

      if (!is.null(page$border_color_first)) {
        attributes(pageby)$border_color_first[1, ] <- matrix(page$border_color_first, nrow = 1, ncol = ncol(pageby))
      }
    }
  }

  attr(tbl, "page") <- page
  attr(tbl, "rtf_colheader") <- colheader
  attr(tbl, "rtf_pageby_table") <- pageby

  tbl
}


#' @title Update Last Border Line Based on Page Information
#'
#' @description
#' Update last border line type and color type based on page information.
#'
#' @param tbl A data frame
#' @param one_page A boolean value to define if the table has only one page.
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item \code{tbl} is a data frame.
#'    \item Return a data frame \code{tbl} with updated last border type and last border color type attributes.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @return a data frame \code{tbl} with updated last border type and last border color type attributes
#'
#' @examples
#' library(dplyr)
#' tbl <- iris[c(1:3, 51:54), ] %>%
#'   rtf_body(page_by = "Species") %>%
#'   r2rtf:::update_border_last()
#'
#' @noRd
update_border_last <- function(tbl, one_page = FALSE) {
  tbl <- resolve_border_color(tbl)
  page <- attr(tbl, "page")
  pageby <- attr(tbl, "rtf_pageby_table")
  footnote <- attr(tbl, "rtf_footnote")
  source <- attr(tbl, "rtf_source")

  # A footnote or source in the first page is not below the last row of the table
  is_last <- function(x, location) {
    !is.null(x) && isTRUE(attr(x, "as_table")) && (one_page || !identical(location, "first"))
  }
  row_last <- "body"
  if (is_last(footnote, page$page_footnote)) row_last <- "footnote"
  if (is_last(source, page$page_source)) row_last <- "source"

  if (is.null(page$border_last)) {
    row_last <- "null"
  }

  if (row_last == "footnote") {
    footnote <- update_border_text(footnote, page)
  }

  if (row_last == "source") {
    source <- update_border_text(source, page)
  }

  # The column header is the last row of a table without rows
  if (nrow(tbl) == 0) {
    attr(tbl, "rtf_colheader") <- update_border_no_row(tbl, if (row_last == "body") page)
    row_last <- "colheader"
  }

  if (row_last == "body") {
    attributes(tbl)$border_last[nrow(tbl), ] <- matrix(page$border_last, nrow = 1, ncol = ncol(tbl))

    if (!is.null(page$border_color_last)) {
      attributes(tbl)$border_color_last[nrow(tbl), ] <- matrix(page$border_color_last, nrow = 1, ncol = ncol(tbl))
    }

    if (!is.null(pageby)) {
      attributes(pageby)$border_last[nrow(pageby), ] <- matrix(page$border_last, nrow = 1, ncol = ncol(pageby))

      if (!is.null(page$border_color_last)) {
        attributes(pageby)$border_color_last[nrow(pageby), ] <- matrix(page$border_color_last, nrow = 1, ncol = ncol(pageby))
      }
    }
  }

  attr(tbl, "page") <- page
  attr(tbl, "rtf_pageby_table") <- pageby
  attr(tbl, "rtf_footnote") <- footnote
  attr(tbl, "rtf_source") <- source

  tbl
}

#' Update the Bottom Border of a Footnote or Source in the Table
#'
#' If the lines are rows of the table, they keep the borders between them.
#'
#' @param text A text object.
#' @param page The page attributes.
#'
#' @noRd
update_border_text <- function(text, page) {
  by_row <- needs_row(text)
  n <- length(text)

  # One value of `border_bottom` is only the border below the last line
  border <- attr(text, "border_bottom")
  attr(text, "border_bottom") <- if (by_row && length(border) > 1) replace(border, n, page$border_last) else page$border_last
  if (!is.null(page$border_color_last)) {
    color <- rep_len(attr(text, "border_color_bottom") %||% "", n)
    attr(text, "border_color_bottom") <- if (by_row) replace(color, n, page$border_color_last) else page$border_color_last
  }
  attr(text, "by_row") <- by_row
  text
}

#' Column Headers of a Table Without Rows, with the Border Below the Table
#'
#' @param tbl A data frame.
#' @param page The page attributes, if the last border of the page is below the column header.
#' If it is `NULL`, the border is the last border of the table body.
#'
#' @noRd
update_border_no_row <- function(tbl, page) {
  colheader <- attr(tbl, "rtf_colheader")
  n <- length(colheader)
  if (n == 0) {
    return(colheader)
  }

  # Columns of page_by and subline_by are not displayed
  hidden <- c(attr(tbl, "rtf_pageby")$by_var, attr(tbl, "rtf_by_subline")$by_var)
  update <- function(x) {
    if (is.null(x)) {
      return(NULL)
    }
    if (length(x) > 1) x <- x[!names(tbl) %in% hidden]
    # A header with other columns has the border of the first column
    if (length(x) != ncol(colheader[[n]])) x <- x[1]
    matrix(x, nrow = 1, ncol = ncol(colheader[[n]]))
  }

  border <- attr(tbl, "border_no_row")
  bottom <- update(page$border_last %||% border$last)
  # The border of the page has the color of the table body if the page has no color
  color <- update((if (!is.null(page$border_last)) page$border_color_last) %||% border$color_last)
  if (!is.null(bottom)) attr(colheader[[n]], "border_bottom") <- bottom
  if (!is.null(color)) {
    # An empty value keeps the color of the header, like for the last row of a table
    before <- attr(colheader[[n]], "border_color_bottom") %||% ""
    color[color == ""] <- rep_len(before, length(color))[color == ""]
    attr(colheader[[n]], "border_color_bottom") <- color
  }
  colheader
}

#' Create the Border Colors that are Set by the Page Attributes
#'
#' `update_border_first()` and `update_border_last()` write the colors of
#' `rtf_page()` in some cells of these matrices. All other cells have no color.
#'
#' @param tbl A data frame.
#'
#' @noRd
resolve_border_color <- function(tbl) {
  page <- attr(tbl, "page")
  name <- c(
    if (!is.null(page$border_color_first)) c("border_color_first", "border_color_top"),
    if (!is.null(page$border_color_last)) c("border_color_last", "border_color_bottom")
  )

  create <- function(x) {
    for (i in name) {
      if (is.null(attr(x, i))) attr(x, i) <- matrix("", nrow = nrow(x), ncol = ncol(x))
    }
    x
  }

  if (is.data.frame(tbl)) {
    tbl <- create(tbl)
    if (!is.null(attr(tbl, "rtf_pageby_table"))) {
      attr(tbl, "rtf_pageby_table") <- create(attr(tbl, "rtf_pageby_table"))
    }
  }

  tbl
}

# Use the color of the first or last border for some rows. An empty string is no color, so these
# cells keep the color of the top or bottom border
update_border_color <- function(tbl, side, position, row) {
  name <- paste0("border_color_", side)
  color <- attr(tbl, paste0("border_color_", position))[row, , drop = FALSE]
  old <- attr(tbl, name)[row, , drop = FALSE]
  attr(tbl, name)[row, ] <- ifelse(color == "", old, color)
  tbl
}
