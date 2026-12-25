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

#' @title Add Footnote Attributes to Table
#'
#' @param tbl A data frame.
#' @param footnote A vector of character for footnote text. Each value is a separate line. A missing value is
#'                 an error. There is no footnote if the vector has no values.
#'                 A footnote of an earlier call is not removed.
#' @param border_left Left border type. To vary left border by column or by line of a footnote or source, use
#'                    character vector with length of vector equal to number of columns or lines
#'                    e.g. c("single","single","single"). All possible input can be found in
#'                    `r2rtf:::border_type()$name`. The names "dotted", "dashed", "small-dash",
#'                    "dash-dotted", and "dash-dot-dotted" of the Python package rtflite are also accepted.
#'                    LibreOffice 24.2, which `write_docx()`, `write_html()`, and `write_pdf()` use, does not
#'                    display "thick", "triple", "wavy", "double-wavy", "striped", and "frame".
#' @param border_right Right border type. To vary right border by column or by line of a footnote or source, use
#'                     character vector with length of vector equal to number of columns or lines
#'                     e.g. c("single","single","single"). All possible input can be found in
#'                     `r2rtf:::border_type()$name`.
#' @param border_top Top border type. To vary top border by column or by line of a footnote or source, use
#'                   character vector with length of vector equal to number of columns or lines
#'                   e.g. c("single","single","single"). If it is the first row in a table for this
#'                   page, the top border is set to "double" otherwise the border is set to "single".
#'                   All possible input can be found in `r2rtf:::border_type()$name`.
#' @param border_bottom Bottom border type.
#'                      To vary bottom border by column or by line of a footnote or source, use character vector with length of vector
#'                      equal to number of columns or lines e.g. c("single","single","single").
#'                      All possible input can be found in `r2rtf:::border_type()$name`.
#' @param border_color_left Left border color type. Default is NULL for black. To vary left
#'                          border color by column or by line of a footnote or source, use character vector with length of vector
#'                          equal to number of columns or lines e.g. c("white","red","blue").
#'                          All possible input can be found in `grDevices::colors()`, or `""` for no color.
#' @param border_color_right Right border color type. Default is NULL for black. To vary right
#'                           border color by column or by line of a footnote or source, use character vector with length of vector
#'                           equal to number of columns or lines e.g. c("white","red","blue").
#'                           All possible input can be found in `grDevices::colors()`, or `""` for no color.
#' @param border_color_top Top border color type. Default is NULL for black. To vary top
#'                         border color by column or by line of a footnote or source, use character vector with length of vector
#'                         equal to number of columns or lines e.g. c("white","red","blue").
#'                         All possible input can be found in `grDevices::colors()`, or `""` for no color.
#' @param border_color_bottom Bottom border color type. Default is NULL for black. To vary bottom
#'                            border color by column or by line of a footnote or source, use character vector with length of vector
#'                            equal to number of columns or lines e.g. c("white","red","blue").
#'                            All possible input can be found in `grDevices::colors()`, or `""` for no color.
#' @param border_width Border width in twips. Default is 15 for 0.0104 inch.
#' @param cell_justification Justification type for cell.
#'                           All possible input are "l", "c", and "r".
#' @param cell_vertical_justification Vertical justification type for cell.
#'                           All possible input can be found in `r2rtf:::vertical_justification()$type`.
#'                                    The name "center" is the same as "middle".
#' @param cell_height Space between the text of neighboring cells in inches, with one half on each side
#'                    of a cell. Default is 0.15 for 0.15 inch. It is not the height of the row, which
#'                    is defined by its text. Use `text_space_before` and `text_space_after` for higher rows,
#'                    and `cell_nrow`, because page breaks do not count this space.
#' @param cell_nrow The number of lines of each row, or of the footnote or source, that is used to define
#'   page breaks. Default is NULL for the number of lines calculated from the width of the text.
#'   The lines of `page_by` labels are always calculated.
#' @param text_justification Justification type for text. The default value is in the usage above.
#'                           To vary text justification by column or by line of text, use character vector with
#'                           length of vector equal to number of columns or lines e.g. c("c","l","r").
#'                           All possible input can be found in `r2rtf:::justification()$type`.
#'                           The type "d" is the same as "j" (justified). It does not align numbers
#'                           at the decimal point.
#' @param text_font Text font type. Default is 1 for Times New Roman. To vary text font type
#'                  by column or by line of text, use numeric vector with length of vector equal to number of
#'                  columns or lines e.g. c(1,2,3).All possible input can be found
#'                  in `r2rtf:::font_type()$type`.
#'                  The width of text, which is used for page breaks, is measured with Times New
#'                  Roman for Calibri, Symbol, and SimSun, and with Arial for Helvetica, Georgia,
#'                  and Cambria.
#' @param text_font_size Text font size.  To vary text font size by column or by line of text, use
#'                       numeric vector with length of vector equal to number of columns or lines
#'                       e.g. c(9,20,40).
#' @param text_format Text format type. Default is NULL for normal. Combination of format type
#'                    are permitted as input for e.g. "ub" for bold and underlined text. To vary
#'                    text format by column or by line of text, use character vector with length of vector equal to
#'                    number of columns or lines e.g. c("i","u","ib"). All possible input
#'                    can be found in `r2rtf:::font_format()$type`. A letter that is repeated has no effect.
#' @param text_color Text color type. Default is NULL for black. To vary text color by column or by line of text,
#'                   use character vector with length of vector equal to number of columns or lines
#'                   e.g. c("white","red","blue"). All possible input can be found
#'                   in `grDevices::colors()`, or `""` for no color.
#' @param text_background_color Text background color type. Default is NULL for white. To vary
#'                              text color by column or by line of text, use character vector with length of vector
#'                              equal to number of columns or lines e.g. c("white","red","blue").
#'                              All possible input can be found in `grDevices::colors()`, or `""` for no color.
#' @param text_indent_first A value of text indent in first line. The unit is twip.
#' @param text_indent_left  A value of text left indent. The unit is twip.
#' @param text_indent_right A value of text right indent. The unit is twip.
#' @param text_indent_reference The reference start point of text indent. Accept `table` or `page_margin`
#' @param text_space Line space. All possible input are 1 (single, the default), 1.5, and 2 (double).
#' @param text_space_before Line space before a paragraph in twips.
#' @param text_space_after Line space after a paragraph in twips.
#' @param as_table A logical value to display it as a table.
#' @param text_hyphenation A logical value to control whether display text linked with hyphenation. For a footnote or
#'                         source, the default is FALSE in a table, and TRUE in a paragraph.
#' @param text_convert A logical value to convert LaTeX commands, such as `"\\alpha"` and
#'                     `"\\bar{x}"`, and the shortcuts `^`, `_`, `>=`, and `<=`. If it is `FALSE`,
#'                     a line break is displayed as a space. Only complete names of commands are
#'                     converted, so write `"{\\dagger}a"` for a symbol before a letter. Units can
#'                     follow the micro sign, as in `"\\mug/mL"`. RTF control words for characters and
#'                     paragraphs, such as `"\\line"`, are always used. Other backslashes and braces
#'                     are displayed as they are, for example in the path `"C:\\data"`. Write
#'                     `"\\\\"` in a string for a backslash before the name of a command or control
#'                     word, as in `"C:\\\\in"`, or before a tilde or hyphen, because `"\\~"` and `"\\-"`
#'                     are the RTF code of a space without line break and of an optional hyphen.
#'                     If `text_convert` is `TRUE`, write `"\\_"` or `"\\^"` (for example, `"SITE\\_0011"`)
#'                     for a literal underscore or caret. If it is `FALSE`, write them without a
#'                     backslash, because `"\\_"` is the RTF code of a hyphen without line break then.
#'                     The path `C:\_macros` is `"C:\\\\_macros"` in this case.
#'
#' @details
#' All arguments for text and borders have one value, or one value for each line of the footnote.
#' Any other number of values is an error. The lines are displayed in one table cell. If the
#' lines have an indentation, or different values of an argument, each line is a row of the table.
#' If `as_table = FALSE`, the lines are one paragraph. If they have different values of
#' `text_justification`, an indentation, or a space, each line is a paragraph.
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Define footnote attributes of \code{tbl} based on the input.
#'    \item Return \code{tbl}.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @return the same data frame \code{tbl} with additional attributes for table footnote
#'
#' @examples
#' library(dplyr) # required to run examples
#' data(r2rtf_tbl1)
#' r2rtf_tbl1 %>%
#'   rtf_footnote("\\dagger Based on an ANCOVA model.") %>%
#'   attr("rtf_footnote")
#' @export
rtf_footnote <- function(tbl,
                         footnote = "",
                         border_left = "single",
                         border_right = "single",
                         border_top = "",
                         border_bottom = "single",
                         border_color_left = NULL,
                         border_color_right = NULL,
                         border_color_top = NULL,
                         border_color_bottom = NULL,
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
                         text_justification = "l",
                         text_indent_first = 0,
                         text_indent_left = 0,
                         text_indent_right = 0,
                         text_indent_reference = "table",
                         text_space = 1,
                         text_space_before = 15,
                         text_space_after = 15,
                         text_convert = TRUE,
                         as_table = TRUE,
                         text_hyphenation = !as_table) {
  # Check argument type
  check_value(footnote)
  check_args(footnote, type = "character")
  is_empty <- length(footnote) == 0
  if (is_empty) footnote <- ""
  check_args(as_table, type = "logical", length = 1)
  if (is.null(as_table) || is.na(as_table)) stop("`as_table` must be TRUE or FALSE", call. = FALSE)
  check_indent_reference(text_indent_reference)
  # The footnote of a figure is always a paragraph, so its borders are not used
  if (!as_table) check_value(text_indent_reference)
  if (as_table && is.data.frame(tbl)) {
    check_value(border_width)
    check_value(cell_height)
  }

  # Convert tbl to a data frame, each column is a character
  if (any(class(tbl) %in% "data.frame")) tbl <- as.data.frame(tbl, stringsAsFactors = FALSE)

  # Set Default Page Attributes
  if (is.null(attr(tbl, "page"))) {
    tbl <- rtf_page(tbl)
  }

  # Get use_i18n from page attributes
  use_i18n <- attr(tbl, "page")$use_i18n %||% FALSE

  # Define text object
  footnote <- obj_rtf_text(footnote,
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
    text_convert = text_convert,
    use_i18n = use_i18n
  )

  # Define border object. The arguments are also checked if they are not used
  bordered <- obj_rtf_border(footnote,
    border_left,
    border_right,
    border_top,
    border_bottom,
    border_first = NULL,
    border_last = NULL,
    border_color_left,
    border_color_right,
    border_color_top,
    border_color_bottom,
    border_color_first = NULL,
    border_color_last = NULL,
    border_width = border_width,
    cell_height = cell_height,
    cell_justification = cell_justification,
    cell_vertical_justification = cell_vertical_justification
  )
  check_cell_nrow(cell_nrow)

  # Without text, the arguments are checked, but there is no footnote
  if (is_empty) {
    return(tbl)
  }

  if (attr(footnote, "use_color")) attr(tbl, "page")$use_color <- TRUE
  if (as_table) {
    footnote <- bordered
    if (attr(footnote, "use_color")) attr(tbl, "page")$use_color <- TRUE
  }

  attr(footnote, "as_table") <- as_table
  attr(footnote, "default_hyphenation") <- missing(text_hyphenation)
  attr(footnote, "col_rel_width") <- 1
  attr(footnote, "cell_nrow") <- cell_nrow
  if (!as_table) footnote <- set_indent_reference(footnote, tbl, text_indent_reference)
  attr(tbl, "rtf_footnote") <- footnote

  tbl
}
