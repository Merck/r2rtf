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

#' @title Add Table Body Attributes to the Table
#'
#' @details
#' A table without rows has one page with the column header, title, footnote, and source.
#'
#' Values that are changed after `rtf_body()`, for example with `tbl$n[1] <- "11 (*)"`, are displayed.
#' Add or remove rows and columns before `rtf_body()`.
#'
#' @param tbl A data frame. The columns are displayed as text. A column that is a list, a data frame,
#'            or a matrix with several columns is an error. Convert it to text first.
#' @param text_justification Justification type for text. Default is NULL for center
#'                           justification, and left justification for the columns in `page_by`
#'                           and `subline_by`. To vary text justification by column, use character
#'                           vector with length of vector equal to number of columns
#'                           e.g. c("c","l","r").
#'                           All possible input can be found in `r2rtf:::justification()$type`.
#' @param as_colheader A boolean value to indicate whether to add default column header to the table.
#'                  Default is TRUE to use data frame column names as column header, if there is no
#'                  column header from `rtf_colheader()`.
#' @param col_rel_width Column relative width in a vector e.g. c(2,1,1) refers to 2:1:1.
#'                      A single value is used for all columns. The width of
#'                      columns in `subline_by` and `page_by` can be left out. If the width of a
#'                      `page_by` column is 0, the row above each group with its value is not
#'                      displayed (if `pageby_row = "column"`), and the groups do not change.
#'                      Default is NULL for equal column width.
#' @param group_by A character vector of variable names in `tbl`.
#' @param page_by Column names in a character vector to group by table in sections.
#' @param new_page A boolean value to indicate whether to separate grouped table into pages
#'                 by sections. Default is FALSE.
#' @param pageby_header A boolean value to display `pageby` header at the beginning of each page.
#' Default is `TRUE`. If the value is `FALSE`, the `pageby` header is displayed in the first page of the `pageby`
#' group. The special `pageby` value `"-----"` is to avoid displaying a `pageby` header for this group.
#' It can be used in each variable of `page_by`, and in groups that are not next to each other. If
#' `pageby_row = "first_row"`, the first record of the group stays in the table body.
#' @param pageby_row The row that starts each section of `page_by`. Possible input are `"column"` for a row with the
#' value of the `page_by` variable, or `"first_row"` for the first record of the section, with the columns of the table.
#' If a record is the first one for several `page_by` variables, it is displayed once. It is repeated in the next
#' pages of the outermost section that it starts.
#' @param subline_by Column names in a character vector to subline by table in sections.
#' @param last_row Deprecated, this argument has no effect. A boolean value to indicate whether
#'                 the table contains the last row of the
#'                 final table.
#' @param rows_per_page A numeric vector of the number of table body rows in each page. For example,
#' `c(5, 6)` displays the first 5 rows in page 1 and the next 6 rows in page 2. The last value is used
#' for all remaining pages. A page also ends at the end of a section if `new_page = TRUE` or `subline_by`
#' is used. Section rows of `page_by` are not counted, including the first row of each section if
#' `pageby_row = "first_row"`. Default is NULL to define pages by `nrow` in `rtf_page()`. If the value is
#' not NULL, `nrow` does not split pages, and there is a warning for pages with more lines than `nrow`.
#' In a list of tables, it can only be used if one table is displayed. Tables without rows and column
#' header are not displayed.
#' @param border_first Top border type of the first row of the table body in each page. `NULL` is the same as
#' `border_top`. If there is no column header, the first row of the table has `border_first` of `rtf_page()`.
#' All possible input can be found in `r2rtf:::border_type()$name`.
#' @param border_last Bottom border type of the last row of the table body in each page. `NULL` is the same as
#' `border_bottom`. The last row of the table has `border_last` of `rtf_page()`, unless a footnote or source is
#' displayed below it as a table.
#' All possible input can be found in `r2rtf:::border_type()$name`.
#' @param text_hyphenation A logical value to control whether display text linked with hyphenation. Default is
#' FALSE. To vary it by column, use a logical vector with one value for each column. The text of `subline_by` always
#' has hyphenation.
#' @inheritParams rtf_footnote
#' @inheritParams rtf_page
#'
#' @details
#' All arguments for text and borders of cells have one value, one value for each column of `tbl`,
#' or one value for each cell. The values for each cell are a matrix with the dimension of `tbl`,
#' or a vector in the order of the rows. The columns in `page_by`, `subline_by`, and `group_by` also
#' need a value. `cell_height` and `cell_justification` have one value, or one value for each row,
#' and `text_space` has one value. Any other number of values is an error.
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Validate if input tbl argument is of type data.frame.
#'    \item Validate if input column relative width argument is of type integer or numeric.
#'    \item Validate if input column header argument is of type logical.
#'    \item Validate if input border and border color arguments are of type character.
#'    \item Validate if input border width and cell height arguments are of type integer or numeric.
#'    \item Validate if input cell justification argument is of type character.
#'    \item Validate if input text font, font size, space before and space after arguments are of type integer or numeric.
#'    \item Validate if input text format, color, background color and justification arguments are of type character.
#'    \item Validate if input group by and page by arguments are of type character.
#'    \item Validate if input new page, pageby header and last row arguments are of type integer or numeric.
#'    \item Validate if input border left, right, top, bottom, first and last arguments are valid using \code{border_type()$name}.
#'    \item Validate if input border color left, right, top, bottom, first and last arguments are valid using \code{colors()}.
#'    \item Validate if input text color and background color arguments are valid using \code{colors()}.
#'    \item Validate if input cell justification and text justification arguments are valid using \code{justification()$type}.
#'    \item Validate if input text font argument is valid using \code{font_type()$type}.
#'    \item Validate if input text format argument is valid using \code{font_format()$type}.
#'    \item Validate if input border width, cell height and text font size arguments are greater than 0.#'
#'    \item Validate if input text space before and text space after arguments are greater than or equal to 0.
#'    \item Add default page attributes if missing for input table data frame using \code{rtf_page()}.
#'    \item Add page attribute use_color as TRUE if the input text, background or border color arguments are not black.
#'    \item Add column header attribute rtf_colheader if input column header argument is TRUE using \code{rtf_colheader()}.
#'    \item Add black as default text color attribute if input text background color argument is not NULL and text color argument is NULL.
#'    \item Define matrices of same dimensions as input table data frame for non missing input arguments for border top, bottom, left, right, first and last.
#'    \item Define matrices of same dimensions as input table data frame for non missing input arguments for border color top, bottom, left, right, first and last.
#'    \item Define matrices of same dimensions as input table data frame for non missing input arguments for text font, format, color, background color, justification and font size.
#'    \item Add the defined matrices as attributes to input table data frame.
#'    \item Define pageby attributes using input page by, new page, pageby header arguments and \code{rtf_pageby()}.
#'    \item Define table body attributes of \code{tbl} based on the input.
#'    \item Return \code{tbl}.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @return the same data frame \code{tbl} with additional attributes for table body
#'
#' @examples
#' library(dplyr) # required to run examples
#' data(r2rtf_tbl1)
#' r2rtf_tbl1 %>%
#'   rtf_body(
#'     col_rel_width = c(3, 1, 3, 1, 3, 1, 3, 5),
#'     text_justification = c("l", rep("c", 7))
#'   ) %>%
#'   attributes()
#'
#' # Display the first 2 rows in page 1 and the next 4 rows in page 2
#' r2rtf_tbl1[1:6, ] %>%
#'   rtf_body(rows_per_page = c(2, 4)) %>%
#'   rtf_encode() %>%
#'   write_rtf(file.path(tempdir(), "rows_per_page.rtf"))
#' @export
rtf_body <- function(tbl,
                     col_rel_width = rep(1, ncol(tbl)),
                     as_colheader = TRUE,
                     border_left = "single",
                     border_right = "single",
                     border_top = NULL,
                     border_bottom = NULL,
                     border_first = "single",
                     border_last = "single",
                     border_color_left = NULL,
                     border_color_right = NULL,
                     border_color_top = NULL,
                     border_color_bottom = NULL,
                     border_color_first = NULL,
                     border_color_last = NULL,
                     border_width = 15,
                     cell_height = 0.15,
                     cell_justification = "c",
                     cell_vertical_justification = "top",
                     cell_nrow = NULL,
                     text_font = 1,
                     text_format = NULL,
                     text_font_size = 9,
                     text_color = NULL,
                     text_background_color = NULL,
                     text_justification = NULL,
                     text_indent_first = 0,
                     text_indent_left = 0,
                     text_indent_right = 0,
                     text_space = 1,
                     text_space_before = 15,
                     text_space_after = 15,
                     text_convert = TRUE,
                     group_by = NULL,
                     page_by = NULL,
                     new_page = FALSE,
                     pageby_header = TRUE,
                     pageby_row = "column",
                     subline_by = NULL,
                     last_row = TRUE,
                     rows_per_page = NULL,
                     text_hyphenation = FALSE) {
  # Check argument type
  check_not_null(tbl)
  check_args(tbl, type = c("data.frame"))
  if (ncol(tbl) == 0) stop("`tbl` has no columns", call. = FALSE)
  check_column_type(tbl)

  # Arguments that are created from the data have no values if the table has no rows, for example
  # `text_format = ifelse(tbl$x == "Total", "b", "")`
  if (nrow(tbl) == 0) {
    default <- formals(rtf_body)
    for (arg in grep("^(text|border|cell)_", names(default), value = TRUE)) {
      value <- get(arg, inherits = FALSE)
      if (!is.null(value) && length(value) == 0) assign(arg, default[[arg]])
    }
  }

  check_args(col_rel_width, type = c("integer", "numeric"))
  check_args(as_colheader, type = c("logical"), length = 1)

  check_args(group_by, type = c("character"))

  check_args(page_by, type = c("character"))
  check_args(subline_by, type = c("character"))
  check_args(new_page, type = c("logical"), length = 1)
  check_args(pageby_header, type = c("logical"))
  check_args(pageby_row, type = c("character"), length = 1)
  check_value(as_colheader)
  check_value(new_page)
  check_value(pageby_row)
  check_value(border_width)
  check_value(cell_height)

  # A vector without names is no variable
  if (length(group_by) == 0) group_by <- NULL
  if (length(page_by) == 0) page_by <- NULL
  if (length(subline_by) == 0) subline_by <- NULL
  if (!is.null(page_by)) {
    check_value(pageby_header)
    check_args(pageby_header, type = c("logical"), length = 1)
  }

  if (identical(last_row, FALSE)) {
    warning("`last_row` of `rtf_body()` is deprecated, because it has no effect", call. = FALSE)
  }

  check_args(last_row, type = c("logical"))
  check_args(rows_per_page, type = c("integer", "numeric"))

  # Convert tbl to a data frame, each column is a character
  if (any(class(tbl) %in% "data.frame")) tbl <- as_plain_data_frame(tbl)

  # Values of a group and names of columns are compared, so they need the same encoding
  tbl <- as_utf8(tbl)
  group_by <- as_utf8(group_by)
  page_by <- as_utf8(page_by)
  subline_by <- as_utf8(subline_by)

  # Check valid value
  match_arg(pageby_row, c("first_row", "column"))
  if (!is.null(rows_per_page)) {
    if (length(rows_per_page) == 0 || !all(is.finite(rows_per_page) & rows_per_page >= 1 & rows_per_page %% 1 == 0)) {
      stop("rows_per_page must be positive whole numbers")
    }
  }

  check_by_value(tbl, subline_by = subline_by, page_by = page_by, group_by = group_by, pageby_row = pageby_row)

  # The width of columns that are only displayed as labels is not required. It can be 0
  if (is.null(col_rel_width)) col_rel_width <- rep(1, ncol(tbl))
  for (label in list(subline_by, c(subline_by, page_by))) {
    is_column <- !names(tbl) %in% label
    if (length(col_rel_width) > 1 && length(col_rel_width) == sum(is_column)) {
      width <- rep(1, ncol(tbl))
      width[is_column] <- col_rel_width
      col_rel_width <- width
    }
  }
  col_rel_width <- check_col_rel_width(col_rel_width, ncol(tbl), is_label = names(tbl) %in% c(subline_by, page_by))
  hidden_label <- if (pageby_row == "column") intersect(page_by, names(tbl)[col_rel_width == 0])
  col_rel_width[col_rel_width == 0] <- 1

  if (all(names(tbl) %in% c(subline_by, page_by))) {
    stop("`page_by` and `subline_by` contain all columns of `tbl`. ",
      "At least one other column is required for the table body",
      call. = FALSE
    )
  }

  # Redefine value to character
  for (i in 1:ncol(tbl)) {
    tbl[[i]] <- as.character(tbl[[i]])
  }

  # Set Default Page Attributes
  if (is.null(attr(tbl, "page"))) {
    tbl <- rtf_page(tbl)
  }

  # Set Default Value for Boarder Top and Bottom
  if (is.null(border_top)) {
    top_null <- TRUE
    border_top <- rep("", ncol(tbl))

    if (pageby_row == "column") {
      border_top[names(tbl) %in% page_by] <- "single"
    }
  } else {
    top_null <- FALSE
  }

  if (is.null(border_bottom)) {
    bottom_null <- TRUE
    border_bottom <- rep("", ncol(tbl))

    if (pageby_row == "column") {
      border_bottom[names(tbl) %in% page_by] <- "single"
    }
  } else {
    bottom_null <- FALSE
  }

  # Set Default Value for Text Justification
  if (is.null(text_justification)) {
    text_justification <- rep("c", ncol(tbl))
    text_justification[names(tbl) %in% c(subline_by, page_by)] <- "l"
  }

  # Remove the automatic column header of an earlier call
  attr(tbl, "rtf_colheader") <- remove_automatic_colheader(attr(tbl, "rtf_colheader"))

  ## check whether to add column header or not
  if (as_colheader == TRUE) {
    if (is.null(attr(tbl, "rtf_colheader"))) {
      displayed <- !names(tbl) %in% c(subline_by, page_by)
      col_name <- names(tbl)[displayed]
      if (any(col_name != "")) {
        tbl <- automatic_colheader(tbl, col_name, displayed, col_rel_width[displayed])
      }
    }
  } else {
    tbl <- rtf_colheader(tbl, colheader = NULL)
  }

  # Define text attributes
  tbl <- obj_rtf_text(tbl,
    text_font,
    text_format,
    text_font_size,
    text_color,
    text_background_color,
    text_justification,
    text_indent_first,
    text_indent_left,
    text_indent_right,
    text_space,
    text_space_before,
    text_space_after,
    text_new_page = FALSE,
    text_hyphenation = text_hyphenation,
    text_convert = text_convert
  )
  if (attr(tbl, "use_color")) attr(tbl, "page")$use_color <- TRUE

  # Define border attributes
  tbl <- obj_rtf_border(
    tbl,
    border_left,
    border_right,
    border_top,
    border_bottom,
    border_first %||% border_top,
    border_last %||% border_bottom,
    border_color_left,
    border_color_right,
    border_color_top,
    border_color_bottom,
    border_color_first,
    border_color_last,
    border_width = border_width,
    cell_height = cell_height,
    cell_justification = cell_justification,
    cell_vertical_justification = cell_vertical_justification,
    cell_nrow = cell_nrow
  )
  if (attr(tbl, "use_color")) attr(tbl, "page")$use_color <- TRUE

  # The column header is the last row of a table without rows
  if (nrow(tbl) == 0) {
    attr(tbl, "border_no_row") <- list(
      last = replace_alias(border_last, border_alias()), color_last = border_color_last
    )
  }

  # Add Additional Attributions
  attr(tbl, "col_rel_width") <- col_rel_width

  attr(tbl, "rtf_groupby") <- group_by

  attr(tbl, "last_row") <- last_row

  add_by_attributes(tbl,
    subline_by = subline_by,
    page_by = page_by,
    new_page = new_page,
    pageby_header = pageby_header,
    pageby_row = pageby_row,
    rows_per_page = rows_per_page,
    hidden_label = hidden_label
  )
}

#' Check the Values of the Grouping Variables
#'
#' @inheritParams rtf_body
#'
#' @noRd
check_by_value <- function(tbl, subline_by, page_by, group_by, pageby_row) {
  check_columns(group_by, tbl)
  check_columns(page_by, tbl)
  check_columns(subline_by, tbl)

  # Sort data in proper order if subline_by, page_by or group_by is used.
  by_var <- c(subline_by, page_by, group_by)

  # A missing value can not be the label of a group
  for (by in c("subline_by", "page_by")) {
    name <- list(subline_by = subline_by, page_by = page_by)[[by]]
    name <- name[vapply(tbl[name], anyNA, logical(1))]
    if (length(name) > 0) {
      stop("`", by, "` column ", paste0("'", name, "'", collapse = ", "), " has missing values, ",
        "which can not be the label of a group. Please replace them",
        if (by == "page_by") ", for example with \"-----\" for rows without a label",
        call. = FALSE
      )
    }
  }

  if (pageby_row == "first_row" && !is.null(page_by)) {
    # Check that each group has a row below its first row
    pageby_data_row(tbl[c(subline_by, page_by)], page_by = page_by)
  }

  if (!is.null(by_var)) {
    if (length(by_var) != length(unique(by_var))) {
      stop("Variables in subline_by, page_by and group_by can not be overlapped", call. = FALSE)
    }

    for (i in seq_along(by_var)) {
      # Rows of a group are next to each other
      if (is.unsorted(as.integer(group_id(tbl[by_var[1:i]], page_by = page_by)))) {
        stop("Data is not sorted by ", paste(by_var, collapse = ", "), call. = FALSE)
      }
    }
  }
}

#' Add the Attributes with Copies of the Values
#'
#' The values can be changed after `rtf_body()`. See `update_changed_value()`.
#'
#' @inheritParams rtf_body
#'
#' @noRd
add_by_attributes <- function(tbl, subline_by, page_by, new_page, pageby_header, pageby_row, rows_per_page,
                              hidden_label = NULL) {
  # Remove the values and page numbers of an earlier call before the attributes are copied
  attr(tbl, "rtf_row_page") <- NULL
  attr(tbl, "rtf_body_value") <- NULL

  # Sublineby Attributes
  tbl <- rtf_by_subline(tbl, subline_by = subline_by)

  # Pageby Attributes
  tbl <- rtf_pageby(tbl,
    page_by = page_by,
    new_page = new_page,
    pageby_header = pageby_header,
    pageby_row = pageby_row,
    hidden_label = hidden_label
  )

  # Page number of each row in the table body
  if (!is.null(rows_per_page)) {
    section_by <- c(subline_by, if (new_page) page_by)
    section <- if (is.null(section_by)) rep(1, nrow(tbl)) else group_id(as.list(tbl)[section_by], page_by = page_by)

    # The first row of each section is a section row, not a row in the table body
    if (!is.null(page_by) && pageby_row == "first_row") {
      section <- section[pageby_data_row(as.list(tbl)[c(subline_by, page_by)], page_by = page_by)]
    }

    attr(tbl, "rtf_row_page") <- row_page(rows_per_page, section)
  }

  attr(tbl, "rtf_body_value") <- list(
    value = body_value(tbl), name = names(tbl), row = rownames(tbl), rows_per_page = rows_per_page
  )
  tbl
}

# Values of a table without names and attributes
body_value <- function(tbl) unname(lapply(tbl, as.character))

#' Define Page Number for Each Row Based on Number of Rows in Each Page
#'
#' @param rows_per_page A numeric vector of number of rows in each page. The last value is
#' used for all remaining pages.
#' @param section A vector with the section of each row. A new section starts a new page.
#'
#' @return a vector of page number for each row
#'
#' @noRd
row_page <- function(rows_per_page, section) {
  page <- rep(1, length(section))
  n <- 1
  for (i in seq_along(section)[-1]) {
    full <- n == rows_per_page[min(page[i - 1], length(rows_per_page))]
    new_page <- full || section[i] != section[i - 1]
    page[i] <- page[i - 1] + new_page
    n <- if (new_page) 1 else n + 1
  }

  page
}
