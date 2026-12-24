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
#' @param height A numeric value of page height in inches.
#' @param margin A numeric vector of length 6 for page margin in inches. The value set left, right, top, bottom, header and footer
#'               margin in order. A margin can be 0. Default value depends on the page orientation and set by `r2rtf:::set_margin("wma", orientation)`
#' @param nrow   Number of rows in each page, including title, column header, footnote and source.
#'               Use `rows_per_page` in `rtf_body()` to define the number of table body rows in each page.
#'               Then `nrow` does not define page breaks, and a warning is given if a page has more lines than `nrow`.
#' @param border_first First top border type of the whole table.
#'                      All possible input can be found in `r2rtf:::border_type()$name`.
#'                      `NULL` keeps the top border of the first row, and `""` removes it.
#' @param border_last  Last bottom border type of the whole table.
#'                      All possible input can be found in `r2rtf:::border_type()$name`.
#'                      `NULL` keeps the bottom border of the last row, and `""` removes it.
#' @param border_color_first First top border color type of the whole table. Default is NULL for black.
#'                         All possible input can be found in `grDevices::colors()`, or `""` for no color.
#' @param border_color_last Last bottom border color type of the whole table. Default is NULL for black.
#'                            All possible input can be found in `grDevices::colors()`, or `""` for no color.
#' @param col_width A numeric value of total column width in inch. Default is `width - ifelse(orientation == "portrait", 2.25, 2.5)`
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
  # Other default values depend on the orientation, so check it first
  check_value(orientation)
  check_args(orientation, type = c("character"), length = 1)
  match_arg(orientation, c("portrait", "landscape"))
  check_value(width)
  check_value(height)
  check_value(margin)
  check_args(width, type = c("integer", "numeric"), length = 1)
  check_args(height, type = c("integer", "numeric"), length = 1)
  check_args(margin, type = c("integer", "numeric"), length = 6)
  check_args(nrow, type = c("integer", "numeric"), length = 1)
  check_args(col_width, type = c("integer", "numeric"), length = 1)
  check_args(use_color, type = "logical", length = 1)
  check_value(use_color)
  check_args(use_i18n, type = "logical", length = 1)
  check_missing(use_i18n)

  # Figures do not have rows and columns
  if (is.data.frame(tbl)) {
    check_value(nrow)
    check_value(col_width)
  }

  # Convert tbl to a data frame, each column is a character
  if (any(class(tbl) %in% "data.frame")) tbl <- as.data.frame(tbl, stringsAsFactors = FALSE)

  # Use the names of r2rtf for the names that rtflite uses
  border_first <- replace_alias(border_first, border_alias())
  border_last <- replace_alias(border_last, border_alias())

  # Check argument values
  check_number(width)
  check_number(height)
  check_number(margin, "zero")
  check_args(border_first, type = "character", length = 1)
  check_args(border_last, type = "character", length = 1)
  check_args(border_color_first, type = "character", length = 1)
  check_args(border_color_last, type = "character", length = 1)
  match_arg(border_first, border_type()$name)
  match_arg(border_last, border_type()$name)
  match_color(border_color_first)
  match_color(border_color_last)
  if (identical(border_color_first, "")) border_color_first <- NULL
  if (identical(border_color_last, "")) border_color_last <- NULL
  if (!is.null(nrow)) check_number(nrow)
  if (!is.null(col_width)) {
    if (missing(col_width) && !all(col_width > 0)) {
      stop("`width` is too small for the default value of `col_width`; got ", show_values(width), call. = FALSE)
    }
    check_number(col_width)
  }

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
#' @param text A character vector. Each value is a separate paragraph. A missing value is an error.
#'             There is no page header if the vector has no values.
#'             A page header of an earlier call is not removed.
#' @param text_hyphenation A logical value to control whether display text linked with hyphenation. Default is NULL
#'                         for the setting of the program that displays the document.
#' @inheritParams rtf_footnote
#'
#' @details
#' All arguments for text have one value, or one value for each paragraph. Any other number of
#' values is an error.
#'
#' The page header and page footer are written once for a document, and displayed on each page.
#' `\\pagenumber_hardcoding` is a field with the number of the page, and `\\totalpage` is the number of
#' pages. In a document from `assemble_rtf()`, they are the page and the pages of the file, so the
#' numbers start again. `\\pagenumber` in the title of this file, and in the files after it, continues
#' with these numbers. LibreOffice also counts a blank page between two pages with odd numbers, so
#' `\\pagefield` can be higher than the number of pages. Use only one kind of numbers in the files:
#' `\\pagenumber` and `\\pagefield`, or `\\pagenumber_hardcoding` and `\\totalpage`.
#'
#' A list of tables in `rtf_encode()` has one page header and one page footer. Use `assemble_rtf()` if
#' the tables need different ones.
#'
#' @return the same data frame \code{tbl} with additional attributes for page header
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
                            text_indent_reference = "page_margin",
                            text_hyphenation = NULL) {
  check_value(text)
  is_empty <- is.character(text) && length(text) == 0
  if (is_empty) text <- ""
  check_value(text_indent_reference)
  check_indent_reference(text_indent_reference)

  # Convert tbl to a data frame, each column is a character
  if (any(class(tbl) %in% "data.frame")) tbl <- as.data.frame(tbl, stringsAsFactors = FALSE)

  # Set Default Page Attributes
  if (is.null(attr(tbl, "page"))) {
    tbl <- rtf_page(tbl)
  }

  # Get use_i18n from page attributes
  use_i18n <- attr(tbl, "page")$use_i18n %||% FALSE

  text <- obj_rtf_text(text,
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
    text_new_page = NULL,
    text_hyphenation = text_hyphenation,
    text_convert = text_convert,
    use_i18n = use_i18n
  )

  # Without text, the arguments are checked, but there is no page header
  if (is_empty) {
    return(tbl)
  }

  attr(tbl, "rtf_page_header") <- set_indent_reference(text, tbl, text_indent_reference)

  # Register Color Use
  if (attr(text, "use_color")) attr(tbl, "page")$use_color <- TRUE

  tbl
}

#' Add RTF Page Footer Information
#'
#' @param text A character vector. Each value is a separate paragraph. A missing value is an error.
#'             There is no page footer if the vector has no values.
#'             A page footer of an earlier call is not removed.
#' @param text_hyphenation A logical value to control whether display text linked with hyphenation. Default is NULL
#'                         for the setting of the program that displays the document.
#' @inheritParams rtf_footnote
#'
#' @details
#' All arguments for text have one value, or one value for each paragraph. Any other number of
#' values is an error.
#'
#' The page header and page footer are written once for a document, and displayed on each page.
#' `\\pagenumber_hardcoding` is a field with the number of the page, and `\\totalpage` is the number of
#' pages. In a document from `assemble_rtf()`, they are the page and the pages of the file, so the
#' numbers start again. `\\pagenumber` in the title of this file, and in the files after it, continues
#' with these numbers. LibreOffice also counts a blank page between two pages with odd numbers, so
#' `\\pagefield` can be higher than the number of pages. Use only one kind of numbers in the files:
#' `\\pagenumber` and `\\pagefield`, or `\\pagenumber_hardcoding` and `\\totalpage`.
#'
#' A list of tables in `rtf_encode()` has one page header and one page footer. Use `assemble_rtf()` if
#' the tables need different ones.
#'
#' @return the same data frame \code{tbl} with additional attributes for page footer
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
                            text_indent_reference = "page_margin",
                            text_hyphenation = NULL) {
  check_value(text)
  is_empty <- is.character(text) && length(text) == 0
  if (is_empty) text <- ""
  check_value(text_indent_reference)
  check_indent_reference(text_indent_reference)

  # Convert tbl to a data frame, each column is a character
  if (any(class(tbl) %in% "data.frame")) tbl <- as.data.frame(tbl, stringsAsFactors = FALSE)

  # Set Default Page Attributes
  if (is.null(attr(tbl, "page"))) {
    tbl <- rtf_page(tbl)
  }

  # Get use_i18n from page attributes
  use_i18n <- attr(tbl, "page")$use_i18n %||% FALSE

  text <- obj_rtf_text(text,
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
    text_new_page = NULL,
    text_hyphenation = text_hyphenation,
    text_convert = text_convert,
    use_i18n = use_i18n
  )

  # Without text, the arguments are checked, but there is no page footer
  if (is_empty) {
    return(tbl)
  }

  attr(tbl, "rtf_page_footer") <- set_indent_reference(text, tbl, text_indent_reference)

  # Register Color Use
  if (attr(text, "use_color")) attr(tbl, "page")$use_color <- TRUE

  tbl
}
