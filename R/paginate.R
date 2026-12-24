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

# Page breaks of `as_rtf_table()` and `as_rtf_pageby()`. All numbers are lines.

#' Lines Available for the Table Body in a Page
#'
#' @param rtf_nrow A data frame with one row: the lines of a page (`page`), and the lines
#' used by each component.
#' @param page The page attributes, with the location of titles, footnotes, and sources.
#' @param first,last Is it the first or last page of the table?
#'
#' @noRd
page_total <- function(rtf_nrow, page, first = FALSE, last = FALSE) {
  shown <- function(location) {
    switch(location,
      first = first,
      last = last,
      all = TRUE
    )
  }

  total <- rtf_nrow$page - rtf_nrow$col_header - sum(rtf_nrow$subline_by, rtf_nrow$pageby)
  if (shown(page$page_title)) total <- total - rtf_nrow$title - rtf_nrow$subline
  if (shown(page$page_footnote)) total <- total - rtf_nrow$footnote
  if (shown(page$page_source)) total <- total - rtf_nrow$source
  total
}

#' Assign Rows to Pages
#'
#' A row is moved to a new page if it does not fit in the current page. A section row
#' (`header`) is always on the page of the first data row below it. A data row that is
#' higher than a page has its own page.
#'
#' `rtf_nrow$pageby` lines of each page are reserved for section rows that are repeated
#' at the top of a page.
#'
#' @param nrow A vector with the lines of each row.
#' @param rtf_nrow,page See `page_total()`.
#' @param section A factor. Each section starts a new page. The default is one section.
#' @param header A logical vector. Is the row a section row?
#' @param repeated A vector with one value for each data row: the lines of the section
#' rows that are repeated if a page starts with this data row and its own section rows.
#' @param used_line The lines that other tables use on the first page, or `NULL` if there are
#' no other tables. If the first row does not fit below them, the pages start with number 2.
#'
#' @return A vector with the page number of each row. The page numbers of a section start
#' with 1e6 times the number of the section.
#'
#' @noRd
paginate <- function(nrow,
                     rtf_nrow,
                     page,
                     section = NULL,
                     header = rep(FALSE, length(nrow)),
                     repeated = rep(0, sum(!header)),
                     used_line = NULL) {
  shared <- !is.null(used_line)
  used_line <- used_line %||% 0
  total <- page_total(rtf_nrow, page)
  first <- page_total(rtf_nrow, page, first = TRUE)
  last <- page_total(rtf_nrow, page, last = TRUE)
  one_page <- page_total(rtf_nrow, page, first = TRUE, last = TRUE)
  reserved <- sum(rtf_nrow$pageby)

  # Section rows have the number of the first data row below them
  id <- cumsum(!header) + header
  n <- sum(!header)

  # A table with one row has only one page, which has all components
  minimum <- min(total, first, last, if (n == 1 && !shared) one_page)
  if (minimum < 1) stop_page_total(rtf_nrow, minimum)
  line <- as.vector(tapply(nrow, id, sum))
  line_header <- as.vector(tapply(nrow * header, id, sum))
  new_section <- if (is.null(section)) rep(FALSE, n) else c(FALSE, diff(as.integer(section[!header])) != 0)

  # Lines used by a data row and its section rows at the top of a page. Section rows at the
  # end of the page before, with `left` free lines, move to the new page with their data
  # row. They use the reserved lines, so the page has space for the same number of data rows
  # as a page that starts with a data row
  start_page <- function(i, left, available) {
    move <- max(0, min(line_header[i], reserved - repeated[i]))
    used <- line[i] + max(0, repeated[i] - reserved)
    moved <- max(0, min(move, left))
    if (used - moved > available) moved <- min(move, moved + available)
    used - moved
  }

  number <- rep(1, n)
  available <- first - used_line
  used <- start_page(1, 0, available)
  if (shared && used > available) {
    number[1] <- 2
    shared <- FALSE
    used_line <- 0
    available <- first
    used <- start_page(1, 0, available)
  }
  for (i in seq_len(n)[-1]) {
    if (new_section[i]) {
      available <- total
      used <- start_page(i, 0, available)
    } else if (used + line[i] > available) {
      number[i] <- number[i - 1] + 1
      used <- start_page(i, available - used, total)
      available <- total
    } else {
      number[i] <- number[i - 1]
      used <- used + line[i]
    }
  }

  number <- number[id]
  if (!is.null(section)) number <- as.integer(section) * 1e6 + number

  # Move rows of the last page to a new page if there is no space for the components that
  # are only displayed in the last page. The reserved lines are not used for this check, so
  # a page with just enough space can still be split. This keeps the page breaks of
  # existing tables
  last_page <- number == number[length(number)]
  only <- all(last_page)
  if (!only) used_line <- 0
  start <- id[last_page][1]
  used <- sum(nrow[last_page]) + max(0, repeated[start] - reserved)
  if (used + used_line > if (only) one_page else last) {
    number[last_page] <- number[last_page] + pageby_dict_move(
      data.frame(pageby = header, nrow = nrow)[last_page, ],
      total = last + reserved,
      # If all rows of the first page are moved, the new page is the first page
      total_all = (if (only && !shared) one_page else last) + reserved,
      header = (repeated + line_header)[unique(id[last_page])]
    )
  }

  number
}

# Identify rows of the last page to move to a new page for footnote and data source
pageby_dict_move <- function(last_page, total, header, total_all = total) {
  # Work from the bottom of the page
  x <- last_page[rev(seq_len(nrow(last_page))), ]

  # Number data rows. A page by row has the number of the first data row below it
  id <- cumsum(!x$pageby)

  # Number of lines if the new page starts with each data row, including the `header` lines
  # of page by rows on top of it
  line <- cumsum(x$nrow)[!x$pageby] + rev(header)

  # Move the last three rows with their page by rows, or fewer if there is not enough space
  n <- id[min(3, nrow(x))]
  total <- c(rep(total, length(line) - 1), total_all)
  n <- max(1, which((line <= total)[seq_len(n)]))

  rev(id <= n)
}

# Error if a page has no space for a row of the table body
stop_page_total <- function(rtf_nrow, total, n_row = 1) {
  name <- c(
    title = "title", subline = "subline", subline_by = "subline_by", col_header = "column header",
    pageby = "page_by header", footnote = "footnote", source = "source"
  )
  line <- unlist(rtf_nrow[intersect(names(name), names(rtf_nrow))])
  line <- line[line > 0]
  stop(
    "Increase nrow in rtf_page, can not display table body. `nrow` is ", rtf_nrow$page,
    ", but at least ", rtf_nrow$page + n_row - total, " lines are required for ",
    if (n_row == 1) "one row of the table and ",
    paste0(name[names(line)], " (", line, ")", collapse = ", "),
    call. = FALSE
  )
}

# Warning if a page defined by rows_per_page in rtf_body() has more lines than nrow in rtf_page()
check_page_line <- function(page_dict, rtf_nrow, page) {
  # Repeated page by headers are rows of page_dict
  rtf_nrow$pageby <- NULL
  line <- as.vector(tapply(page_dict$nrow, page_dict$page, sum))
  n_page <- length(line)
  total <- vapply(seq_len(n_page), function(i) {
    page_total(rtf_nrow, page, first = i == 1, last = i == n_page)
  }, numeric(1))

  index <- which(line > total)
  if (length(index) > 0) {
    warning(
      "Page ", paste(index, collapse = ", "), " defined by rows_per_page has more lines than nrow in rtf_page",
      call. = FALSE
    )
  }
}
