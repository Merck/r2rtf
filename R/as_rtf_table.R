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

#' Combine RTF Table Encoding
#'
#' @param tbl A data frame.
#' @importFrom utils tail
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Calculate number of rows for table content, title, header, footnote and source for each page from `tbl` object.
#'    \item Assign rows to pages using \code{paginate()}.
#'    \item Extract first and last row for each page, assign border type and color attributes based on input from `rtf_body()`.
#'    \item Convert to RTF encoding using `rtf_table_content()`.
#'    \item Combine all components into a single code string.
#'    \item Add info attributes into `tbl`.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @noRd
as_rtf_table <- function(tbl) {
  # Remove subline_by column
  if (!is.null(attr(tbl, "rtf_by_subline")$by_var)) {
    index_subline <- which(names(tbl) %in% attr(tbl, ("rtf_by_subline"))$by_var)
    tbl <- rtf_subset(tbl, col = -index_subline)
  }

  # Calculate Number of rows for each entry.
  tbl <- rtf_nrow(tbl)

  # tbl attributes
  page <- attr(tbl, "page")
  group_by <- attr(tbl, "rtf_groupby")
  col_width <- attr(tbl, "page")$col_width

  # Get number of row for each entry
  rtf_nrow <- attr(tbl, "rtf_nrow_meta")

  # Number of rows in cells based on column size
  cell_tbl <- tbl

  # Number of rows in cells based on column size
  index <- 1:nrow(cell_tbl)

  # Number of row in each table entry
  table_nrow <- attr(cell_tbl, "rtf_nrow")

  rtf_nrow$subline_by <- nrow_subline_by(tbl)

  # Page Dictionary
  page_dict <- data.frame(
    index = index,
    nrow = table_nrow,
    total = page_total(rtf_nrow, page),
    stringsAsFactors = FALSE
  )

  row_page <- attr(tbl, "rtf_row_page")
  subline_id <- attr(tbl, "rtf_by_subline")$id
  if (!is.null(subline_id)) {
    page_dict$id <- subline_id
    page_dict$subline <- subline_id
  }

  if (!is.null(row_page)) {
    # Use rows_per_page in rtf_body()
    page_dict$page <- row_page
    check_page_line(page_dict, rtf_nrow, page)
  } else {
    page_dict$page <- paginate(page_dict$nrow, rtf_nrow, page,
      section = subline_id, used_line = attr(tbl, "rtf_used_line")
    )
  }

  # Remove repeated records if group_by is not null
  if (!is.null(group_by)) {
    cell_tbl <- rtf_group_by_enhance(cell_tbl,
      group_by = group_by,
      page_index = page_dict$page
    )
  }

  # Add border type for first and last row
  page_dict_first <- do.call(rbind, lapply(split(page_dict, page_dict$page), function(x) x[1, ]))
  page_dict_last <- do.call(rbind, lapply(split(page_dict, page_dict$page), function(x) x[nrow(x), ]))

  if (!is.null(attr(cell_tbl, "border_first"))) {
    attr(cell_tbl, "border_top")[page_dict_first$index, ] <- attr(cell_tbl, "border_first")[page_dict_first$index, ]
  }

  if (!is.null(attr(cell_tbl, "border_last"))) {
    attr(cell_tbl, "border_bottom")[page_dict_last$index, ] <- attr(cell_tbl, "border_last")[page_dict_last$index, ]
  }

  if (!is.null(attr(cell_tbl, "border_color_first"))) {
    cell_tbl <- update_border_color(cell_tbl, "top", "first", page_dict_first$index)
  }

  if (!is.null(attr(cell_tbl, "border_color_last"))) {
    cell_tbl <- update_border_color(cell_tbl, "bottom", "last", page_dict_last$index)
  }

  # RTF encode
  rtf_table <- rtf_table_content(cell_tbl,
    col_total_width = col_width,
    use_border_bottom = TRUE
  )

  rtf <- apply(rtf_table, 2, paste, collapse = "\n")

  attr(rtf, "info") <- page_dict
  rtf
}

# A table without rows has one page with the column header, title, footnote, and source
as_rtf_no_row <- function(tbl) {
  tbl <- rtf_nrow(tbl)
  rtf_nrow <- attr(tbl, "rtf_nrow_meta")
  total <- page_total(rtf_nrow, attr(tbl, "page"), first = TRUE, last = TRUE)
  if (total < 0) {
    if (is.null(attr(tbl, "rtf_row_page"))) stop_page_total(rtf_nrow, total, n_row = 0)
    warning("Page 1 defined by rows_per_page has more lines than nrow in rtf_page", call. = FALSE)
  }

  # Page 2 if there is no space below the other tables of a list, like in paginate()
  used_line <- attr(tbl, "rtf_used_line") %||% 0
  page <- if (used_line > total) 2 else 1
  structure("", info = data.frame(index = 1, nrow = 0, total = total, page = page, stringsAsFactors = FALSE))
}
