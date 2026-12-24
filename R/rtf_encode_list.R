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

#' Render List to RTF Encoding
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Collect color attributes from \code{tbl} object.
#'    \item Initiate RTF using \code{as_rtf_init()}, \code{as_rtf_font()} and color syntax obtained from previous step.
#'    \item Translate all \code{tbl} attributes into RTF syntax.
#'    \item Combine all components into a single RTF code string.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @inheritParams rtf_encode
#'
#' @noRd
rtf_encode_list <- function(tbl) {
  tbl <- lapply(tbl, resolve_attributes)

  # Page Input checking
  page <- lapply(tbl, function(x) attr(x, "page"))
  width <- length(unique(lapply(page, function(x) x$width))) > 1
  height <- length(unique(lapply(page, function(x) x$height))) > 1
  orientation <- length(unique(lapply(page, function(x) x$orientation))) > 1
  use_color <- any(unlist(lapply(page, function(x) x$use_color)))

  if (width) {
    stop("Page width must be the same")
  }
  if (height) {
    stop("Page height must be the same")
  }
  if (orientation) {
    stop("Page orientation must be the same")
  }

  page_title <- unlist(unique(lapply(page, function(x) x$page_title)))
  page_footnote <- unlist(unique(lapply(page, function(x) x$page_footnote)))
  page_source <- unlist(unique(lapply(page, function(x) x$page_source)))
  if (length(page_title) > 1) {
    stop("Table title location must be the same")
  }
  if (length(page_footnote) > 1) {
    stop("Table footnote location must be the same")
  }
  if (length(page_source) > 1) {
    stop("Table source location must be the same")
  }
  if (page_title != "all") {
    stop("Only page_title = 'all' is supported in list")
  }
  if (page_footnote != "last") {
    stop("Only page_footnote = 'last' is supported in list")
  }
  if (page_source != "last") {
    stop("Only page_source = 'last' is supported in list")
  }

  # The font table of the first table is used for all tables
  if (any(vapply(tbl, function(x) isTRUE(attr(x, "page")$use_i18n) || uses_font(x, 11), logical(1)))) {
    attr(tbl[[1]], "page")$use_i18n <- TRUE
  }

  # Number of tbls
  n <- length(tbl)
  if (n < 2) {
    stop("The length of input list must >= 2")
  }

  if (any(vapply(tbl, function(x) !is.null(attr(x, "rtf_row_page")), logical(1)))) {
    stop("rows_per_page in rtf_body is not supported in list")
  }

  # Footnote and Data Source
  tbl[2:n] <- lapply(tbl[2:n], function(x) {
    if (!is.null(attr(x, "rtf_footnote"))) {
      message("Only rtf_footnote in first item is used")
    }

    if (!is.null(attr(x, "rtf_source"))) {
      message("Only rtf_source in first item is used")
    }

    attr(x, "page")$nrow <- attr(tbl[[1]], "page")$nrow
    x
  })

  if (n > 2) {
    tbl[2:(n - 1)] <- lapply(tbl[2:(n - 1)], function(x) {
      attr(x, "page")$border_first <- NULL
      attr(x, "page")$border_last <- NULL
      attr(x, "page")$border_color_first <- NULL
      attr(x, "page")$border_color_last <- NULL
      x
    })
  }

  attr(tbl[[1]], "page")$border_last <- NULL
  attr(tbl[[1]], "page")$border_color_last <- NULL
  attr(tbl[[1]], "page")$use_color <- use_color
  attr(tbl[[n]], "page")$border_first <- NULL
  attr(tbl[[n]], "page")$border_color_first <- NULL
  attr(tbl[[n]], "rtf_footnote") <- attr(tbl[[1]], "rtf_footnote")
  attr(tbl[[n]], "rtf_source") <- attr(tbl[[1]], "rtf_source")
  attr(tbl[[1]], "rtf_footnote") <- NULL
  attr(tbl[[1]], "rtf_source") <- NULL

  # Encode the tables one after the other. A table starts below the table before it, if there
  # is space for its column header and first row
  pages <- character()
  used_line <- 0
  title <- NULL
  for (x in tbl) {
    # Each section of subline_by and new_page starts a new page
    new_page <- attr(x, "rtf_pageby")$new_page || attr(x, "rtf_by_subline")$new_page
    x <- encode_list_item(x, used_line = if (new_page) 0 else used_line, title = title)

    if (x$shared) {
      last <- length(pages)
      pages[last] <- paste(pages[last], "", x$pages[1], sep = "\n")
      x$pages <- x$pages[-1]
    }
    # The font and color tables are those of the first table
    if (length(pages) == 0) start <- x$start
    pages <- c(pages, x$pages)
    used_line <- x$used_line
    title <- x$title
  }

  # Page numbers
  for (i in seq_along(pages)) {
    pages[i] <- gsub("\\pgnhardcoding", i, pages[i], fixed = TRUE)
    pages[i] <- gsub("\\totalpage", length(pages), pages[i], fixed = TRUE)
  }

  body <- paste0(paste(pages, collapse = paste0("\n", as_rtf_new_page(), "\n")), "\n")

  list(start = start, body = body, end = as_rtf_end())
}

#' Encode One Table of a List
#'
#' @param tbl A data frame.
#' @param used_line The lines that the tables before it use on their last page. If the value
#' is 0, the table starts a new page.
#' @param title The RTF code of the title that is displayed on this page.
#'
#' @return A list with the RTF code of the header (`start`) and of each page (`pages`), whether the first page is the last
#' page of the table before it (`shared`), and `used_line` and `title` for the next table.
#'
#' @noRd
encode_list_item <- function(tbl, used_line, title) {
  line <- attr(rtf_nrow(tbl), "rtf_nrow_meta")

  encode <- function(used_line) {
    attr(tbl, "rtf_used_line") <- used_line
    x <- rtf_encode_table(tbl, verbose = TRUE)
    # paginate() starts with page 2 if the first row does not fit below the other tables
    x$shared <- used_line != 0 && x$info$page[1] == 1
    x
  }

  x <- encode(used_line)
  hide_title <- FALSE
  # If this page has no space for the table with its title, the same title is not repeated
  if (used_line != 0 && !(x$shared && length(x$body) == 1) && identical(x$header, title)) {
    y <- encode(used_line - line$title)
    if (y$shared) {
      x <- y
      used_line <- used_line - line$title
      hide_title <- TRUE
    }
  }

  n_page <- length(x$body)
  header <- rep(x$header %||% "", n_page)
  if (hide_title) header[1] <- ""

  pages <- paste(
    x$page,
    x$margin,
    header,
    x$subline,
    x$sublineby,
    x$colheader,
    x$body,
    x$footnote,
    x$source,
    sep = "\n"
  )

  # An empty line after each table
  pages[n_page] <- paste0(pages[n_page], "\n")

  # Lines on the last page
  used <- sum(x$info$nrow[x$info$page == x$info$page[nrow(x$info)]]) +
    line$col_header + line$title + line$subline + nrow_subline_by(tbl) +
    line$footnote + line$source
  if (x$shared && n_page == 1) {
    used <- used + used_line
    # A table without title is part of the title above it
    x$header <- x$header %||% title
  }

  list(start = x$start, pages = pages, shared = x$shared, used_line = used, title = x$header)
}
