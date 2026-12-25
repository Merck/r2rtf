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

#' RTF Table Page By Encoding
#'
#' @param tbl A data frame.
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Collect all attributes from \code{tbl} object.
#'    \item Define table attributes using \code{rtf_table_content()}.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @noRd
as_rtf_pageby <- function(tbl) {
  # Calculate Number of rows for each entry.
  tbl <- rtf_nrow(tbl)

  # Other attributes
  page <- attr(tbl, "page")
  pageby <- attr(tbl, "rtf_pageby")
  pageby_row <- attr(tbl, "rtf_pageby_row")
  group_by <- attr(tbl, "rtf_groupby")
  col_width <- attr(tbl, "page")$col_width
  rtf_nrow <- attr(tbl, "rtf_nrow_meta")
  row_page <- attr(tbl, "rtf_row_page")

  # Lines at the top of each page for the page by rows that are repeated
  rtf_nrow$pageby <- length(setdiff(names(pageby_row), pageby$hidden_label))

  # Check if column is used to display pageby header
  pageby_column <- attr(tbl, "rtf_pageby")$pageby_row == "column"

  # Identify Table Content
  if (is.null(attr(tbl, "rtf_pageby_table"))) {
    cell_tbl <- tbl
  } else {
    cell_tbl <- attr(tbl, "rtf_pageby_table")
  }

  # Page by rows with the first and last data row of their group
  label <- do.call(rbind, lapply(seq_along(pageby_row), function(i) {
    x <- pageby_row[[i]]
    data.frame(
      level = i, section = seq_len(nrow(x)), record = attr(x, "record"),
      attr(x, "row")[c("row_start", "row_end")], nrow = attr(x, "rtf_nrow"),
      is_shown = !attr(x, "label") %in% "-----"
    )
  }))
  # A group with the label "-----" does not have a page by row
  label <- label[label$is_shown, ]
  label <- label[order(label$row_start, label$level), ]
  # The first row of groups in several levels is one row. It belongs to the outer level
  if (!pageby_column) label <- label[!duplicated(label$record), ]

  # Rows of the table, with the page by rows above the first data row of their group
  index <- sort(c(seq_len(nrow(cell_tbl)), label$row_start))
  table_nrow <- attr(cell_tbl, "rtf_nrow")

  rtf_nrow$subline_by <- nrow_subline_by(tbl)

  # Page Dictionary
  page_dict <- data.frame(
    page_id = pageby$id[index],
    id = pageby$id[index],
    subline = pageby$id[index],
    pageby = c(diff(index) == 0, FALSE),
    nrow = table_nrow[index],
    total = page_total(rtf_nrow, page),
    stringsAsFactors = FALSE
  )
  page_dict$nrow[page_dict$pageby] <- label$nrow

  if (!is.null(attr(tbl, "rtf_by_subline")$id)) {
    page_dict$subline <- attr(cell_tbl, "rtf_by_subline")$id[index]
    page_dict$id <- group_id(page_dict[c("page_id", "subline")])
  }

  ## Adjust page number if pageby$new_page is true
  new_page <- pageby$new_page | attr(tbl, "rtf_by_subline")$new_page
  if (!is.null(row_page)) {
    # Use rows_per_page in rtf_body(). A page by row has the index of the first data row below it
    page_dict$page <- row_page[index]
  } else {
    section <- NULL
    if (pageby$new_page) section <- page_dict$page_id
    if (attr(tbl, "rtf_by_subline")$new_page) section <- page_dict$subline
    if (pageby$new_page & attr(tbl, "rtf_by_subline")$new_page) section <- page_dict$id

    # Lines of the page by rows that are repeated if a page starts with a data row
    repeated <- rep(0, nrow(cell_tbl))
    if (pageby$pageby_header) {
      for (i in which(label$row_end > label$row_start)) {
        below <- (label$row_start[i] + 1):label$row_end[i]
        repeated[below] <- repeated[below] + label$nrow[i]
      }
    }

    page_dict$page <- paginate(page_dict$nrow, rtf_nrow, page,
      section = section, header = page_dict$pageby, repeated = repeated,
      used_line = attr(tbl, "rtf_used_line")
    )
  }

  page_dict$index <- cumsum(!page_dict$pageby)

  page_dict_db <- subset(page_dict, !pageby)

  if (new_page & pageby_column) {
    split_id <- paste(as.integer(page_dict_db$id), page_dict_db$page)
  } else {
    split_id <- page_dict_db$page
  }

  ## Remove repeated records if group_by is not null
  if (!is.null(group_by)) {
    tmp <- cell_tbl
    tmp$`.pageby` <- pageby$id
    tmp$`.order` <- seq_len(nrow(tmp))
    tmp <- rtf_group_by_enhance(tmp,
      group_by = c(".pageby", group_by),
      page_index = subset(page_dict, !pageby)$page
    )

    stopifnot(all(seq_len(nrow(tmp)) == tmp$`.order`))
    tmp <- tmp[, !names(tmp) %in% c(".pageby", ".order"), drop = FALSE]
    attributes(tmp) <- attributes(cell_tbl)
    cell_tbl <- tmp
  }

  # Without a column header, the first row of the table has the border of the page. If it is a page
  # by row, the first data row has the border of the body
  border_page <- is.null(attr(tbl, "rtf_colheader")) && !is.null(page$border_first)
  if (border_page && page_dict$pageby[1]) {
    border_body <- attr(cell_tbl, "border_body")
    for (name in names(border_body)) attr(cell_tbl, name) <- border_body[[name]]
  }

  # Add border type for first and last row
  page_dict_first <- do.call(rbind, lapply(split(page_dict_db, split_id), function(x) x[1, ]))
  page_dict_last <- do.call(rbind, lapply(split(page_dict_db, split_id), function(x) x[nrow(x), ]))

  if ((!is.null(attr(cell_tbl, "border_first"))) & pageby_column) {
    attr(cell_tbl, "border_top")[page_dict_first$index, ] <- attr(cell_tbl, "border_first")[page_dict_first$index, ]
  }

  if (!is.null(attr(cell_tbl, "border_last"))) {
    attr(cell_tbl, "border_bottom")[page_dict_last$index, ] <- attr(cell_tbl, "border_last")[page_dict_last$index, ]
  }
  if ((!is.null(attr(cell_tbl, "border_color_first"))) & pageby_column) {
    cell_tbl <- update_border_color(cell_tbl, "top", "first", page_dict_first$index)
  }

  if (!is.null(attr(cell_tbl, "border_color_last"))) {
    cell_tbl <- update_border_color(cell_tbl, "bottom", "last", page_dict_last$index)
  }

  # The border of the page is not displayed if the page by row is repeated in other pages
  first_label <- NULL
  if (border_page) {
    first_border <- function(x) {
      attr(x, "border_top")[1, ] <- page$border_first
      if (!is.null(page$border_color_first)) {
        attr(x, "border_color_top") <- attr(x, "border_color_top") %||% matrix("", nrow(x), ncol(x))
        attr(x, "border_color_top")[1, ] <- page$border_color_first
      }
      x
    }
    if (page_dict$pageby[1]) {
      first_label <- first_border(rtf_subset(pageby_row[[label$level[1]]], row = 1))
    } else if (!pageby_column) {
      cell_tbl <- first_border(cell_tbl)
    }
  }

  # Encode RTF
  rtf_row_list <- lapply(pageby_row, rtf_table_content,
    col_total_width = col_width,
    use_border_bottom = TRUE
  )

  rtf_table <- rtf_table_content(cell_tbl,
    col_total_width = col_width,
    use_border_bottom = TRUE
  )

  # Combine Section Title and Table body
  rtf_row <- lapply(rtf_row_list, function(x) apply(x, 2, paste, collapse = "\n"))
  rtf_label <- unlist(Map(function(i, j) rtf_row[[i]][j], label$level, label$section), use.names = FALSE)

  rtf <- c()
  rtf[!page_dict$pageby] <- apply(rtf_table, 2, paste, collapse = "\n")
  rtf[page_dict$pageby] <- rtf_label
  if (!is.null(first_label)) {
    rtf[1] <- paste(
      rtf_table_content(first_label, col_total_width = col_width, use_border_bottom = TRUE),
      collapse = "\n"
    )
  }
  page_dict$index <- seq_len(nrow(page_dict))

  if (pageby$pageby_header) {
    # Show pageby header at the top of each page
    page_start <- which(!duplicated(page_dict$page))
    page_end <- which(!duplicated(page_dict$page, fromLast = TRUE))
    if (any(page_dict$pageby[page_end])) stop("The page contains no table. Try to increase nrow in rtf_page")

    header <- do.call(rbind, lapply(page_start, function(i) {
      repeated <- which(label$row_start < index[i] & label$row_end >= index[i])
      data.frame(start = rep(i, length(repeated)), label = repeated)
    }))

    if (nrow(header) > 0) {
      # Restructure page_dict to add pageby header
      page_header <- page_dict[header$start, ]
      page_header$pageby <- TRUE
      page_header$nrow <- label$nrow[header$label]
      page_header$index <- page_header$index - 0.5

      page_dict <- rbind(page_dict, page_header)
      page_dict_order <- order(page_dict$index)
      page_dict <- page_dict[page_dict_order, ]

      # Restructure rtf encoding
      rtf <- c(rtf, rtf_label[header$label])[page_dict_order]
      page_dict$index <- seq_len(nrow(page_dict))
    }
  }

  # Check number of lines after all page by rows are added
  if (!is.null(row_page)) check_page_line(page_dict, rtf_nrow, page)

  attr(rtf, "info") <- page_dict
  rtf
}
