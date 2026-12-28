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

#' Add RTF File Page Information
#'
#' @param tbl A data frame.
#' @param orientation Orientation in 'portrait' or 'landscape'.
#' @param width A numeric value of page width in inches.
#' @param height A numeric value of page width in inches.
#' @param margin A numeric vector of length 6 for page margin. The value set left, right, top, bottom, header and footer
#'               margin in order. Default value depends on the page orientation and set by `r2rtf:::set_margin("wma", orientation)`
#' @param nrow   Number of rows in each page.
#' @param border_first First top border type of the whole table.
#'                      All possible input can be found in `r2rtf:::border_type()$name`.
#' @param border_last  Last bottom border type of the whole table.
#'                      All possible input can be found in `r2rtf:::border_type()$name`.
#' @param border_color_first First top border color type of the whole table. Default is NULL for black.
#'                         All possible input can be found in `grDevices::colors()`.
#' @param border_color_last Last bottom border color type of the whole table. Default is NULL for black.
#'                            All possible input can be found in `grDevices::colors()`.
#' @param col_width A numeric value of total column width in inch. Default is `width - ifelse(orientation == "portrait", 2, 2.5)`
#' @param use_color A logical value to use color in the output.
#' @param use_i18n A logical value to enable internationalization fonts (e.g., SimSun for Chinese). Default is FALSE.
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'
#'    \item Check if all argument types and values are valid inputs.
#'    \item Add attributes to `tbl` based on the inputs.
#'    \item Register the use of color in page attributes.
#'    \item Return to `tbl` with page attributes.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @return the same data frame \code{tbl} with additional attributes for page features
#'
#' @examples
#' library(dplyr) # required to run examples
#' data(r2rtf_tbl1)
#' r2rtf_tbl1 %>%
#'   rtf_page() %>%
#'   attr("page")
#' @export
rtf_page <- function(tbl,
                     orientation = "portrait",
                     width = ifelse(orientation == "portrait", 8.5, 11),
                     height = ifelse(orientation == "portrait", 11, 8.5),
                     margin = set_margin("wma", orientation),
                     nrow = ifelse(orientation == "portrait", 40, 24),
                     border_first = "double",
                     border_last = "double",
                     border_color_first = NULL,
                     border_color_last = NULL,
                     col_width = width - ifelse(orientation == "portrait", 2.25, 2.5),
                     use_color = FALSE,
                     use_i18n = FALSE) {
  # Check argument type
  check_args(width, type = c("integer", "numeric"), length = 1)
  check_args(height, type = c("integer", "numeric"), length = 1)
  check_args(orientation, type = c("character"), length = 1)
  check_args(margin, type = c("integer", "numeric"), length = 6)
  check_args(nrow, type = c("integer", "numeric"), length = 1)
  check_args(col_width, type = c("integer", "numeric"), length = 1)
  check_args(use_i18n, type = "logical", length = 1)

  # Convert tbl to a data frame, each column is a character
  if (any(class(tbl) %in% "data.frame")) tbl <- as.data.frame(tbl, stringsAsFactors = FALSE)

  # Check argument values
  stopifnot(width > 0)
  stopifnot(height > 0)
  stopifnot(all(margin > 0))
  match.arg(orientation, c("portrait", "landscape"))
  stopifnot(nrow > 0)
  stopifnot(col_width > 0)

  # Add attributes
  attr(tbl, "page")$width <- width
  attr(tbl, "page")$height <- height
  attr(tbl, "page")$orientation <- orientation
  attr(tbl, "page")$margin <- margin
  attr(tbl, "page")$nrow <- nrow
  attr(tbl, "page")$col_width <- col_width

  attr(tbl, "page")$border_first <- border_first
  attr(tbl, "page")$border_last <- border_last

  attr(tbl, "page")$border_color_first <- border_color_first
  attr(tbl, "page")$border_color_last <- border_color_last

  attr(tbl, "page")$page_title <- "all"
  attr(tbl, "page")$page_footnote <- "last"
  attr(tbl, "page")$page_source <- "last"

  # Register Color Use
  color <- list(border_color_first, border_color_last)
  if (!all(unlist(color) %in% c("black", ""))) {
    attr(tbl, "page")$use_color <- TRUE
  } else {
    attr(tbl, "page")$use_color <- FALSE
  }

  if (use_color) {
    attr(tbl, "page")$use_color <- TRUE
  }

  # Store i18n flag
  attr(tbl, "page")$use_i18n <- use_i18n

  tbl
}

#' Add RTF Page Header Information
#'
#' @param text A character vector. See Details for how elements are arranged.
#' @param col_rel_width Relative width of the cells in a vector, e.g. `c(2, 1)` refers to 2:1.
#'   Default is `NULL` for equal width, e.g. 1:1 if `text` has two elements.
#' @inheritParams rtf_footnote
#'
#' @details
#' If `text` has more than one element, it is displayed side by side in a borderless table.
#' The table has one column for each value of `col_rel_width`, and its total width is `col_width`
#' in [rtf_page()]. By default, all elements are on the same line with equal width.
#'
#' `text` fills the cells from left to right and by row, so its length must be a multiple of the
#' length of `col_rel_width`. Use `""` for an empty cell. Use `col_rel_width = 1` to display each
#' element on its own line.
#'
#' All `text_*` arguments can be a vector. With cells, the length must be 1 (all cells),
#' the number of columns (repeated in each row), or the length of `text` (one value for each cell).
#'
#' If `text_justification` is not provided and there is more than one column, text is aligned by
#' position: left in the first column, right in the last column, and center in between.
#'
#' @examples
#' library(dplyr) # required to run examples
#' data(r2rtf_tbl1)
#'
#' # Left and right aligned text on the same line
#' r2rtf_tbl1 %>%
#'   rtf_page_header(
#'     text = c("Protocol: ABC-123", "Page \\pagenumber of \\pagefield")
#'   ) %>%
#'   attr("rtf_page_header")
#'
#' @export
rtf_page_header <- function(tbl,
                            text = "Page \\pagenumber of \\pagefield",
                            text_font = 1,
                            text_format = NULL,
                            text_font_size = 12,
                            text_color = NULL,
                            text_background_color = NULL,
                            text_justification = "r",
                            text_indent_first = 0,
                            text_indent_left = 0,
                            text_indent_right = 0,
                            text_space = 1,
                            text_space_before = 15,
                            text_space_after = 15,
                            text_convert = TRUE,
                            col_rel_width = NULL) {
  # Convert tbl to a data frame, each column is a character
  if (any(class(tbl) %in% "data.frame")) tbl <- as.data.frame(tbl, stringsAsFactors = FALSE)

  # Set Default Page Attributes
  if (is.null(attr(tbl, "page"))) {
    tbl <- rtf_page(tbl)
  }

  # Get use_i18n from page attributes
  use_i18n <- attr(tbl, "page")$use_i18n %||% FALSE

  text <- obj_rtf_page_text(text,
    col_rel_width = col_rel_width,
    align_by_position = missing(text_justification),
    text_attr = list(
      text_font = text_font,
      text_format = text_format,
      text_font_size = text_font_size,
      text_color = text_color,
      text_background_color = text_background_color,
      text_justification = text_justification,
      text_indent_first = text_indent_first,
      text_indent_left = text_indent_left,
      text_indent_right = text_indent_right,
      text_space = text_space,
      text_space_before = text_space_before,
      text_space_after = text_space_after,
      text_convert = text_convert
    ),
    use_i18n = use_i18n
  )

  attr(tbl, "rtf_page_header") <- text

  # Register Color Use
  if (attr(text, "use_color")) attr(tbl, "page")$use_color <- TRUE

  tbl
}

#' Add RTF Page Footer Information
#'
#' @param text A character vector. See Details for how elements are arranged.
#' @param col_rel_width Relative width of the cells in a vector, e.g. `c(2, 1)` refers to 2:1.
#'   Default is `NULL` for equal width, e.g. 1:1 if `text` has two elements.
#' @inheritParams rtf_footnote
#'
#' @details
#' If `text` has more than one element, it is displayed side by side in a borderless table.
#' The table has one column for each value of `col_rel_width`, and its total width is `col_width`
#' in [rtf_page()]. By default, all elements are on the same line with equal width.
#'
#' `text` fills the cells from left to right and by row, so its length must be a multiple of the
#' length of `col_rel_width`. Use `""` for an empty cell. Use `col_rel_width = 1` to display each
#' element on its own line.
#'
#' All `text_*` arguments can be a vector. With cells, the length must be 1 (all cells),
#' the number of columns (repeated in each row), or the length of `text` (one value for each cell).
#'
#' If `text_justification` is not provided and there is more than one column, text is aligned by
#' position: left in the first column, right in the last column, and center in between.
#'
#' @examples
#' library(dplyr) # required to run examples
#' data(r2rtf_tbl1)
#'
#' # Left, center and right aligned text on the same line
#' r2rtf_tbl1 %>%
#'   rtf_page_footer(
#'     text = c("Program: t-ae.R", "Confidential", "Draft"),
#'     text_justification = c("l", "c", "r"),
#'     col_rel_width = c(2, 1, 1)
#'   ) %>%
#'   attr("rtf_page_footer")
#'
#' @export
rtf_page_footer <- function(tbl,
                            text,
                            text_font = 1,
                            text_format = NULL,
                            text_font_size = 12,
                            text_color = NULL,
                            text_background_color = NULL,
                            text_justification = "c",
                            text_indent_first = 0,
                            text_indent_left = 0,
                            text_indent_right = 0,
                            text_space = 1,
                            text_space_before = 15,
                            text_space_after = 15,
                            text_convert = TRUE,
                            col_rel_width = NULL) {
  # Convert tbl to a data frame, each column is a character
  if (any(class(tbl) %in% "data.frame")) tbl <- as.data.frame(tbl, stringsAsFactors = FALSE)

  # Set Default Page Attributes
  if (is.null(attr(tbl, "page"))) {
    tbl <- rtf_page(tbl)
  }

  # Get use_i18n from page attributes
  use_i18n <- attr(tbl, "page")$use_i18n %||% FALSE

  text <- obj_rtf_page_text(text,
    col_rel_width = col_rel_width,
    align_by_position = missing(text_justification),
    text_attr = list(
      text_font = text_font,
      text_format = text_format,
      text_font_size = text_font_size,
      text_color = text_color,
      text_background_color = text_background_color,
      text_justification = text_justification,
      text_indent_first = text_indent_first,
      text_indent_left = text_indent_left,
      text_indent_right = text_indent_right,
      text_space = text_space,
      text_space_before = text_space_before,
      text_space_after = text_space_after,
      text_convert = text_convert
    ),
    use_i18n = use_i18n
  )

  attr(tbl, "rtf_page_footer") <- text

  # Register Color Use
  if (attr(text, "use_color")) attr(tbl, "page")$use_color <- TRUE

  tbl
}

#' Create an RTF Page Header or Footer Text Object
#'
#' @param text A character vector.
#' @param text_attr A named list of `text_*` arguments in `obj_rtf_text()`.
#' @param col_rel_width Relative width of the cells, or `NULL` for equal width.
#' @param align_by_position A logical value to align text by position if there is more than one column.
#' @param use_i18n A logical value to enable internationalization fonts.
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item If col_rel_width is NULL and text is a vector with more than one element, use one column with equal width for each element.
#'    \item If col_rel_width is not NULL, arrange text in a matrix by row with one column for each value.
#'    \item If align_by_position is TRUE and there is more than one column, use left, center and right justification by position.
#'    \item If col_rel_width is not NULL, expand each text attribute to a matrix with the same dimension as text.
#'    \item Define text attributes using \code{obj_rtf_text()}.
#'    \item Add the col_rel_width attribute.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @return the same text (vector or matrix) with additional attributes
#'
#' @noRd
obj_rtf_page_text <- function(text,
                              text_attr,
                              col_rel_width = NULL,
                              align_by_position = FALSE,
                              use_i18n = FALSE) {
  # Display a vector of text side by side with equal width by default
  if (is.null(col_rel_width) && is.null(dim(text)) && length(text) > 1) {
    col_rel_width <- rep(1, length(text))
  }

  if (!is.null(col_rel_width)) {
    check_args(col_rel_width, type = c("integer", "numeric"))
    stopifnot(all(col_rel_width > 0))

    if (!is.null(dim(text))) {
      stop("`text` must be a character vector if `col_rel_width` is provided")
    }

    n_col <- length(col_rel_width)
    n_text <- length(text)
    if (n_text == 0 || n_text %% n_col != 0) {
      stop(
        "The length of `text` (", n_text, ") must be a multiple of ",
        "the length of `col_rel_width` (", n_col, ")"
      )
    }

    text <- matrix(text, ncol = n_col, byrow = TRUE)

    if (align_by_position && n_col > 1) {
      text_attr$text_justification <- c("l", rep("c", n_col - 2), "r")
    }

    # Transfer attributes to matrix by row
    for (name in names(text_attr)) {
      x <- text_attr[[name]]
      if (is.null(x) || identical(dim(x), dim(text))) next

      if (!is.null(dim(x)) || !length(x) %in% c(1, n_col, n_text)) {
        stop(
          "The length of `", name, "` must be ",
          paste(unique(c(1, n_col, n_text)), collapse = " or ")
        )
      }
      text_attr[[name]] <- matrix(x, nrow = nrow(text), ncol = n_col, byrow = TRUE)
    }
  }

  text <- do.call(obj_rtf_text, c(
    list(text = text),
    text_attr,
    list(text_new_page = NULL, text_hyphenation = NULL, use_i18n = use_i18n)
  ))

  attr(text, "col_rel_width") <- col_rel_width

  text
}
