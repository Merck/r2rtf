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

  # Get number of row for each entry
  row <- lapply(pageby_row, function(x) attr(x, "row"))
  row_index <- do.call(rbind, row)
  rtf_nrow$pageby <- length(row)

  # Check if column is used to display pageby header
  pageby_column <- attr(tbl, "rtf_pageby")$pageby_row == "column"

  # Identify Table Content
  if (is.null(attr(tbl, "rtf_pageby_table"))) {
    cell_tbl <- tbl
  } else {
    cell_tbl <- attr(tbl, "rtf_pageby_table")
  }

  # Number of rows in cells based on column size
  index <- sort(c(seq_len(nrow(cell_tbl)), do.call(rbind, row)$row_start))

  # Number of row in each table entry
  if (is.null(attr(cell_tbl, "cell_nrow"))) {
    table_nrow <- attr(cell_tbl, "rtf_nrow")
  } else {
    table_nrow <- attr(cell_tbl, "cell_nrow")
  }

  # Lines of the page by rows in each level for each data row
  row_start <- lapply(row, function(x) x$row_start)
  row_line <- lapply(pageby_row, function(x) rep_len(attr(x, "cell_nrow") %||% attr(x, "rtf_nrow"), nrow(x)))

  rtf_nrow$subline_by <- nrow_subline_by(tbl)

  # Page by rows are in the order of the levels
  pageby_index <- data.frame(
    level = rep(seq_along(row), vapply(row, nrow, numeric(1))),
    section = unlist(lapply(row, function(x) seq_len(nrow(x)))),
    row_start = row_index$row_start,
    row.names = NULL
  )[order(row_index$row_start, -row_index$row_end), ]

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
  page_dict$nrow[page_dict$pageby] <- unlist(row_line)[as.integer(rownames(pageby_index))]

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

    # Lines of the page by rows of other levels, which are repeated at the top of a page
    repeated <- rep(0, nrow(cell_tbl))
    if (pageby$pageby_header) {
      for (i in seq_along(row)) {
        line <- row_line[[i]][findInterval(seq_along(repeated), row_start[[i]])]
        repeated <- repeated + ifelse(seq_along(repeated) %in% row_start[[i]], 0, line)
      }
    }

    page_dict$page <- paginate(page_dict$nrow, rtf_nrow, page,
      section = section, header = page_dict$pageby, repeated = repeated,
      used_line = attr(tbl, "rtf_used_line") %||% 0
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
    attr(cell_tbl, "border_color_top")[page_dict_first$index, ] <- attr(cell_tbl, "border_color_first")[page_dict_first$index, ]
  }

  if (!is.null(attr(cell_tbl, "border_color_last"))) {
    attr(cell_tbl, "border_color_bottom")[page_dict_last$index, ] <- attr(cell_tbl, "border_color_last")[page_dict_last$index, ]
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
  row_label <- lapply(pageby_row, function(x) attr(x, "label"))
  row_encode <- function(level, section) {
    unlist(Map(function(i, j) rtf_row[[i]][j], level, section), use.names = FALSE)
  }

  rtf <- c()
  rtf[!page_dict$pageby] <- apply(rtf_table, 2, paste, collapse = "\n")
  rtf[page_dict$pageby] <- row_encode(pageby_index$level, pageby_index$section)

  # Level and section of each page by row
  page_dict_level <- rep(0, nrow(page_dict))
  page_dict_level[page_dict$pageby] <- pageby_index$level
  page_dict_section <- rep(0, nrow(page_dict))
  page_dict_section[page_dict$pageby] <- pageby_index$section
  page_dict$index <- seq_len(nrow(page_dict))

  if (pageby$pageby_header) {
    # Show pageby header at the top of each page
    page_start <- which(!duplicated(page_dict$page))
    page_end <- which(!duplicated(page_dict$page, fromLast = TRUE))
    if (any(page_dict$pageby[page_end])) stop("The page contains no table. Try to increase nrow in rtf_page")

    # Page by rows of the levels that do not start in this page
    header <- do.call(rbind, lapply(page_start, function(i) {
      level <- seq_along(row)
      if (page_dict$pageby[i]) level <- level[level < page_dict_level[i]]
      section <- vapply(row_start[level], function(x) findInterval(index[i], x), numeric(1))
      data.frame(start = rep(i, length(level)), level = level, section = section)
    }))

    if (nrow(header) > 0) {
      # Restructure page_dict to add pageby header
      page_header <- page_dict[header$start, ]
      page_header$pageby <- TRUE
      page_header$nrow <- unlist(Map(function(i, j) row_line[[i]][j], header$level, header$section))
      page_header$index <- page_header$index - 0.5

      page_dict <- rbind(page_dict, page_header)
      page_dict_order <- order(page_dict$index)
      page_dict <- page_dict[page_dict_order, ]

      # Restructure rtf encoding
      rtf <- c(rtf, row_encode(header$level, header$section))[page_dict_order]
      page_dict_level <- c(page_dict_level, header$level)[page_dict_order]
      page_dict_section <- c(page_dict_section, header$section)[page_dict_order]
    }
  }

  # Remove page by rows with the label "-----" in any level
  is_label <- rep(TRUE, nrow(page_dict))
  is_label[page_dict$pageby] <- !unlist(Map(
    function(i, j) row_label[[i]][j] %in% "-----",
    page_dict_level[page_dict$pageby], page_dict_section[page_dict$pageby]
  ))
  rtf <- rtf[is_label]
  page_dict <- page_dict[is_label, ]
  page_dict$index <- seq_len(nrow(page_dict))

  # Check number of lines after all page by rows are added or removed
  if (!is.null(row_page)) check_page_line(page_dict, rtf_nrow, page)

  attr(rtf, "info") <- page_dict
  rtf
}
