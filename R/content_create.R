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


#' Create RTF Header Encode
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Initiate RTF table by defining language #1033 (U.S. English).
#'    \item Define the initiation in RTF syntax.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @noRd
as_rtf_init <- function() {
  # The number 1033 is U.S. English
  paste("{", "\\rtf1\\ansi\n\\deff0\\deflang1033", sep = "")
}


#' Create RTF Font Encode
#'
#' @param tbl A data frame with potential page attributes containing use_i18n flag.
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Initiate RTF font type using \code{font_type()}.
#'    \item Combine all components into a single RTF code string.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @noRd
as_rtf_font <- function(tbl = NULL) {
  # Get use_i18n flag from table attributes if available
  use_i18n <- FALSE
  if (!is.null(tbl) && !is.null(attr(tbl, "page"))) {
    use_i18n <- attr(tbl, "page")$use_i18n %||% FALSE
  }

  # SimSun is only defined if it is used
  use_i18n <- use_i18n || uses_font(tbl, 11)

  font_type <- font_type(use_i18n = use_i18n)
  font_rtf <- factor(seq_along(font_type$type), levels = font_type$type, labels = font_type$rtf_code)
  font_style <- factor(seq_along(font_type$type), levels = font_type$type, labels = font_type$style)
  font_name <- factor(seq_along(font_type$type), levels = font_type$type, labels = font_type$name)
  font_charset <- factor(seq_along(font_type$type), levels = font_type$type, labels = font_type$charset)

  font_table <- paste0(
    "{\\fonttbl",
    paste(paste0("{", font_rtf, font_style, font_charset, "\\fprq2 ", font_name, ";}\n"), collapse = ""),
    "}\n"
  )

  font_table
}

#' Check if a font is used in any part of the document
#'
#' @param tbl A data frame.
#' @param font The type in `font_type()`.
#'
#' @noRd
uses_font <- function(tbl, font) {
  code <- font_type()$rtf_code[font]
  font %in% unlist(lapply(text_parts(tbl), attr, which = "text_font")) ||
    has_control_word(tbl, paste0("\\", code, "(?![0-9])"))
}

#' Create RTF Color Encode
#'
#' @param tbl A data frame.
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Initiate RTF color using \code{color_table()} if use_color is TRUE in page attribute.
#'    \item Combine all components into a single RTF code string.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @noRd
as_rtf_color <- function(tbl) {
  if (attr(tbl, "page")$use_color) rtf_color_table()
}

rtf_color_table <- function() {
  paste(c("{\\colortbl\n;", color_table()$rtf_code, "}"), collapse = "\n")
}


#' Create RTF Page Size Encode
#'
#' @param tbl A data frame.
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Collect page attributes from \code{tbl} object.
#'    \item Convert page size from inch to twip using \code{inch_to_twip()}.
#'    \item Define page size in width, height and orientation (landscape or portrait) in RTF syntax.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @noRd
as_rtf_page <- function(tbl) {
  page <- attr(tbl, "page")

  page_size <- c("\\paperw", "\\paperh")
  page_size <- paste(paste0(page_size, rtf_number(inch_to_twip(c(page$width, page$height)))), collapse = "")

  if (page$orientation == "landscape") {
    page_size <- paste0(page_size, "\\landscape\n")
  }

  if (page$orientation == "portrait") {
    page_size <- paste0(page_size, "\n")
  }

  # The page header and page footer are the same for all pages, so the number of the page is a field
  area <- c(as_rtf_page_area(tbl, "header"), as_rtf_page_area(tbl, "footer"))
  paste(c(insert_page_field(area), page_size), collapse = "\n")
}

#' Create Page Header or Page Footer RTF Encode
#'
#' @param tbl A data frame.
#' @param area `"header"` or `"footer"`.
#'
#' @return The RTF code, or `NULL` if there is no header or footer.
#'
#' @noRd
as_rtf_page_area <- function(tbl, area) {
  text <- attr(tbl, paste0("rtf_page_", area))
  if (is.null(text)) {
    return(NULL)
  }

  paste(c(paste0("{\\", area), as_rtf_paragraph(text, combine = FALSE), "}"), collapse = "\n")
}

#' Create Page Size and Margin RTF Encode for Each Page
#'
#' @param tbl A data frame.
#' @param n_page The number of pages.
#'
#' @return A list with the page size and the margins of each page. All pages are in one section, so
#'   the page header and page footer are only written before the first page.
#'
#' @noRd
as_rtf_page_setup <- function(tbl, n_page) {
  area <- c(as_rtf_page_area(tbl, "header"), as_rtf_page_area(tbl, "footer"))
  # The number of the page is a field. It starts again in each file that assemble_rtf() combines
  restart <- if (any(area != insert_page_field(area))) "\\pgnrestart\\pgnstarts1\n"

  page <- as_rtf_page(tbl)
  margin <- as_rtf_margin(tbl)
  attr(tbl, "rtf_page_header") <- NULL
  attr(tbl, "rtf_page_footer") <- NULL
  list(
    page = c(page, rep(as_rtf_page(tbl), n_page - 1)),
    margin = c(paste0(margin, restart), rep(margin, n_page - 1))
  )
}


#' Create RTF Page Margin Encode
#'
#' @param tbl A data frame.
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Collect margin attributes from \code{tbl} object.
#'    \item Convert margin from inch to twip using \code{inch_to_twip()}.
#'    \item Define margin in RTF syntax.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @noRd
as_rtf_margin <- function(tbl) {
  page <- attr(tbl, "page")

  margin <- c("\\margl", "\\margr", "\\margt", "\\margb", "\\headery", "\\footery")
  margin <- paste(paste0(margin, rtf_number(inch_to_twip(page$margin))), collapse = "")
  margin <- paste0(margin, "\n")

  margin
}


#' Create RTF New Page Encode
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Define new page in RTF syntax.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @noRd
as_rtf_new_page <- function() {
  paste("{\\pard\\fs2\\par}\\page{\\pard\\fs2\\par}")
}


#' Create Table Title RTF Encode
#'
#' @param tbl A data frame.
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Obtain title attributes from \code{tbl} object.
#'    \item Define title in RTF syntax using \code{as_rtf_paragraph()} if it is not NULL, otherwise return NULL.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @noRd
as_rtf_title <- function(tbl) {
  title <- attr(tbl, "rtf_title")

  if (is.null(title)) {
    return(NULL)
  }

  as_rtf_line(title)
}

#' Create Table Subline RTF Encode
#'
#' @param tbl A data frame.
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Obtain title and subtitle text from \code{tbl} using \code{rtf_text()}.
#'    \item Define title and subtitle text font, size, format and color attributes.
#'    \item Return title/subtitle to header using \code{rtf_paragraph()} if not NULL, otherwise return NULL to header.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @noRd
as_rtf_subline <- function(tbl) {
  subline <- attr(tbl, "rtf_subline")

  if (is.null(subline)) {
    return(NULL)
  }

  as_rtf_line(subline)
}

#' Create Lines of Text RTF Encode
#'
#' The lines are one paragraph with line breaks. If they have different attributes of a
#' paragraph, each line is a paragraph.
#'
#' @param text A text object.
#'
#' @noRd
as_rtf_line <- function(text) {
  if (has_same_attributes(text, paragraph_attributes())) {
    as_rtf_paragraph(text, combine = TRUE)
  } else {
    paste(as_rtf_paragraph(text, combine = FALSE), collapse = "")
  }
}

# Attributes that belong to a paragraph, and not to the text in it
paragraph_attributes <- function() {
  c(
    "text_justification", "text_indent_first", "text_indent_left", "text_indent_right",
    "text_space", "text_space_before", "text_space_after", "text_hyphenation"
  )
}

# Check if all lines of a text have the same value of each attribute
has_same_attributes <- function(text, name) {
  all(vapply(attributes(text)[name], function(x) length(unique(as.vector(x))) < 2, logical(1)))
}

# Check if each line of a footnote or source in the table needs its own row. The lines of one
# cell have the same attributes, and the indentation is only used for the first line
needs_row <- function(text) {
  indent <- unlist(attributes(text)[c("text_indent_first", "text_indent_left", "text_indent_right")])
  name <- c(
    paragraph_attributes(),
    "text_font", "text_format", "text_font_size", "text_color", "text_background_color",
    "text_convert", "border_left", "border_right", "border_top", "border_bottom",
    "border_color_left", "border_color_right", "border_color_top", "border_color_bottom",
    "border_width", "cell_height", "cell_justification", "cell_vertical_justification"
  )
  any(indent != 0) || !has_same_attributes(text, name)
}

#' Create Column Header RTF Encode
#'
#' @param tbl A data frame.
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Obtain column header attributes from \code{tbl} object.
#'    \item Extract column header total width from page col_width attribute.
#'    \item Define column header in RTF syntax using \code{rtf_table_content()}.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @noRd
as_rtf_colheader <- function(tbl) {
  rtf_colheader <- attr(tbl, "rtf_colheader")

  rtf_code <- lapply(rtf_colheader, function(x) {
    rtf_table_content(x,
      use_border_bottom = TRUE,
      col_total_width = attr(tbl, "page")$col_width
    )
  })

  unlist(rtf_code)
}


#' Create Footnote RTF Encode
#'
#' @param tbl A data frame.
#' @param attr_name a character value of attribute name.
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Obtain footnote attributes from \code{tbl}.
#'    \item Define footnote in RTF syntax using \code{rtf_table_content()} if as_table attribute is TRUE.
#'    \item Define footnote in RTF syntax using \code{rtf_paragraph()} if as_table attribute is FALSE.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @noRd
as_rtf_footnote <- function(tbl, attr_name = "rtf_footnote") {
  text <- attr(tbl, attr_name)

  if (is.null(text)) {
    return(NULL)
  }

  # The footnote of a figure is always a paragraph, also if `as_table` was TRUE
  if (isTRUE(attr(text, "default_hyphenation"))) {
    attr(text, "text_hyphenation") <- !attr(text, "as_table")
  }

  if (attr(text, "as_table")) {
    if (attr(text, "by_row") %||% needs_row(text)) {
      text_matrix <- matrix(text, ncol = 1)
      attributes(text_matrix) <- append(attributes(text_matrix), attributes(text))

      # A single value is the border below the last line
      border_bottom <- attr(text_matrix, "border_bottom")
      if (length(border_bottom) == 1) {
        border_bottom <- c(rep("", nrow(text_matrix) - 1), border_bottom)
      }
      attr(text_matrix, "border_bottom") <- border_bottom

      encode <- rtf_table_content(text_matrix,
        col_total_width = attr(tbl, "page")$col_width,
        use_border_bottom = TRUE
      )
    } else {
      # All lines have the same format
      start <- rtf_text("",
        font = attr(text, "text_font")[1],
        font_size = attr(text, "text_font_size")[1],
        format = attr(text, "text_format")[1],
        color = attr(text, "text_color")[1],
        background_color = attr(text, "text_background_color")[1]
      )
      text_matrix <- join_lines(encode_text(text, attr(text, "text_convert")), sub(" }$", "", start))

      text_matrix <- matrix(text_matrix, nrow = 1, ncol = 1)

      attributes(text_matrix) <- append(attributes(text_matrix), lapply(attributes(text), `[`, 1))
      attr(text_matrix, "is_encoded") <- TRUE
      attr(text_matrix, "col_rel_width") <- 1

      encode <- rtf_table_content(text_matrix,
        col_total_width = attr(tbl, "page")$col_width,
        use_border_bottom = TRUE
      )
    }
    paste(encode, collapse = "\n")
  } else {
    as_rtf_line(text)
  }
}


#' Create Data Source RTF Encode
#'
#' @param tbl A data frame.
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Obtain source attributes from \code{tbl}.
#'    \item Define source in RTF syntax using \code{rtf_table_content()} if as_table attribute is TRUE.
#'    \item Define source in RTF syntax using \code{rtf_paragraph()} if as_table attribute is FALSE.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @noRd
as_rtf_source <- function(tbl) {
  as_rtf_footnote(tbl, "rtf_source")
}

#' End RTF Encode
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Add symbol right curly bracket at the end of code.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @noRd
as_rtf_end <- function() {
  paste("}", sep = "")
}
