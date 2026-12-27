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
#'    \item Calculate number of pages using total number of rows divided by number of rows in each page.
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
  rows_per_page <- attr(tbl, "rtf_rows_per_page")

  # Number of rows in cells based on column size
  cell_tbl <- tbl

  # Number of rows in cells based on column size
  index <- 1:nrow(cell_tbl)

  # Number of row in each table entry
  if (is.null(attr(cell_tbl, "cell_nrow"))) {
    table_nrow <- attr(cell_tbl, "rtf_nrow")
  } else {
    table_nrow <- attr(cell_tbl, "cell_nrow")
  }

  rtf_nrow_body <- rtf_nrow
  if (page$page_title != "all") rtf_nrow_body$title <- 0
  if (page$page_footnote != "all") rtf_nrow_body$footnote <- 0
  if (page$page_source != "all") rtf_nrow_body$source <- 0

  # Page Dictionary
  page_dict <- data.frame(
    index = index,
    nrow = table_nrow,
    total = rtf_nrow$page - sum(rtf_nrow_body[-1]),
    stringsAsFactors = FALSE
  )

  if (!is.null(attr(tbl, "rtf_by_subline")$id)) {
    page_dict$id <- attr(tbl, "rtf_by_subline")$id
    page_dict$subline <- attr(tbl, "rtf_by_subline")$id
  }

  if (!is.null(rows_per_page)) {
    section <- if (is.null(page_dict$id)) rep(1, nrow(page_dict)) else page_dict$id
    page_dict$page <- page_dict_rows(section, rows_per_page)
    check_page_nrow(page_dict, rtf_nrow, tbl)
  } else if (!is.null(page_dict$id)) {
    page_dict$page <- unlist(lapply(split(page_dict, page_dict$id), page_dict_page))
    page_dict$page <- as.numeric(page_dict$id) * 1e6 + page_dict$page
  } else {
    page_dict$page <- page_dict_page(page_dict)
  }

  # Move to next page for footnote and data source
  if (is.null(rows_per_page)) {
    page_dict <- page_dict_move(page_dict, rtf_nrow$page - sum(rtf_nrow[-1]))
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
    attr(cell_tbl, "border_color_top")[page_dict_first$index, ] <- attr(cell_tbl, "border_color_first")[page_dict_first$index, ]
  }

  if (!is.null(attr(cell_tbl, "border_color_last"))) {
    attr(cell_tbl, "border_color_bottom")[page_dict_last$index, ] <- attr(cell_tbl, "border_color_last")[page_dict_last$index, ]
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

# Define page number for each row
page_dict_page <- function(page_dict) {
  # Page Number
  with(page_dict, (cumsum(nrow) - 1) %/% total) + 1
}

# Move rows of the last page to a new page if it does not have enough room for footnotes and
# data source. `total` is the number of lines for table body on a page with them, after `section`
# lines are reserved for the section rows that `pageby_header` repeats at the top of the page.
page_dict_move <- function(page_dict, total, section = 0, pageby_header = FALSE) {
  n <- nrow(page_dict)
  last_page <- which(page_dict$page == page_dict$page[n])
  if (sum(page_dict$nrow[last_page]) <= total) {
    return(page_dict)
  }

  # Rows that can start the new page. The first row of the last page has to stay, otherwise the
  # page is not split. A row right below a section row stays with the section row.
  pageby <- page_dict$pageby %||% rep(FALSE, n)
  start <- last_page[-1]
  start <- start[!pageby[start - 1]]

  # Move the last three rows, and the section rows right above them
  first <- start[start <= n - 2]
  if (length(first) > 0) {
    first <- max(first)
  } else {
    # Three rows are the whole page. Move two rows or one row if the page has too many lines, and
    # the rows fit on the new page. A section row with "-----" is not displayed.
    hidden <- if (is.null(page_dict$page_id)) pageby else page_dict$page_id == "-----"
    is_over <- function(i) {
      row <- i:n
      top <- sum(cumprod(pageby[row])) # Number of section rows at the top of the page
      repeated <- if (pageby_header && !hidden[i]) max(section - top, 0) else 0
      sum(page_dict$nrow[row][!(pageby & hidden)[row]]) + repeated > total + section
    }
    first <- start[!vapply(start, is_over, logical(1))]
    if (!is_over(last_page[1]) || length(first) == 0) {
      return(page_dict)
    }
    first <- min(first)
  }

  page_dict$page[first:n] <- page_dict$page[first:n] + 1
  page_dict
}

# Define page number for each row using the number of rows per page.
# A new section always starts on a new page. The last value is used for all remaining pages.
page_dict_rows <- function(section, rows_per_page) {
  page <- rep(1, length(section))
  n <- 1 # Number of rows on the current page
  for (i in seq_along(page)[-1]) {
    limit <- rows_per_page[min(page[i - 1], length(rows_per_page))]
    is_new <- n >= limit || section[i] != section[i - 1]
    page[i] <- page[i - 1] + is_new
    n <- if (is_new) 1 else n + 1
  }
  page
}

# Warn about pages with more lines than nrow in rtf_page()
check_page_nrow <- function(page_dict, rtf_nrow, tbl) {
  page <- attr(tbl, "page")
  line <- as.vector(tapply(page_dict$nrow, page_dict$page, sum))
  id <- seq_along(line)
  display <- function(location) {
    switch(location,
      first = id == 1,
      last = id == length(id),
      all = TRUE
    )
  }

  line <- line + rtf_nrow$col_header +
    display(page$page_title) * (rtf_nrow$title + rtf_nrow$subline) +
    display(page$page_footnote) * rtf_nrow$footnote +
    display(page$page_source) * rtf_nrow$source

  # Each page displays one paragraph for each variable in subline_by
  if (!is.null(attr(tbl, "rtf_by_subline")$id)) {
    size <- page$width - sum(page$margin[c(1, 2)])
    strwidth <- attr(attr(tbl, "rtf_by_subline_row"), "strwidth")
    subline_nrow <- apply(strwidth, 1, function(x) {
      sum(vapply(x, function(w) nrow_paragraph(structure(list(), strwidth = w), size), numeric(1)))
    })
    subline <- tapply(as.numeric(page_dict$subline), page_dict$page, function(x) x[1])
    line <- line + subline_nrow[subline]
  }

  over <- id[line > rtf_nrow$page]
  if (length(over) > 0) {
    warning(
      "`rows_per_page` puts more lines than `nrow` in `rtf_page()` on ",
      if (length(over) > 1) "pages " else "page ",
      paste(over, collapse = ", "),
      call. = FALSE
    )
  }
}
