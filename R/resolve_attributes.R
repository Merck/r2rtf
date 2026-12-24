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


#' Resolve Attributes that Depend on Other Components
#'
#' The functions that add a component, such as `rtf_title()`, can be called before
#' or after `rtf_page()`. This function is called at the start of the encoding, when
#' all components are known, so the output does not depend on the order of the calls.
#'
#' @param tbl A data frame.
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Update the space beside the table in the indentation of titles, sublines, footnotes, and sources.
#'    \item Set the page attribute use_color to TRUE if a component or its text has a color.
#'    \item Use the page attribute use_i18n for all components.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @noRd
resolve_attributes <- function(tbl) {
  for (name in c("rtf_title", "rtf_subline", "rtf_footnote", "rtf_source")) {
    text <- attr(tbl, name)
    reference <- attr(text, "text_indent_reference")
    if (!is.null(reference)) {
      space <- footnote_source_space(tbl, reference)
      change <- space - attr(text, "text_indent_space")
      justification <- attr(text, "text_justification")

      left <- justification == "l"
      right <- justification == "r"
      attr(text, "text_indent_left")[left] <- attr(text, "text_indent_left")[left] + change
      attr(text, "text_indent_right")[right] <- attr(text, "text_indent_right")[right] + change
      attr(text, "text_indent_space") <- space
      attr(tbl, name) <- text
    }
  }

  if (uses_color(tbl)) {
    attr(tbl, "page")$use_color <- TRUE
  }

  use_i18n <- attr(tbl, "page")$use_i18n %||% FALSE
  components <- c(
    "rtf_page_header", "rtf_page_footer", "rtf_title", "rtf_subline",
    "rtf_by_subline_row", "rtf_footnote", "rtf_source"
  )
  for (name in components) {
    if (!is.null(attr(tbl, name))) attr(attr(tbl, name), "use_i18n") <- use_i18n
  }
  for (i in seq_along(attr(tbl, "rtf_colheader"))) {
    attr(attr(tbl, "rtf_colheader")[[i]], "use_i18n") <- use_i18n
  }

  # The tables of page_by have a copy of the page attributes
  if (!is.null(attr(tbl, "rtf_pageby_table"))) {
    attr(attr(tbl, "rtf_pageby_table"), "page")$use_i18n <- use_i18n
  }
  for (i in seq_along(attr(tbl, "rtf_pageby_row"))) {
    attr(attr(tbl, "rtf_pageby_row")[[i]], "page")$use_i18n <- use_i18n
  }

  tbl
}

#' Record the Reference of the Indentation
#'
#' @param text A text object.
#' @param tbl A data frame.
#' @param text_indent_reference The reference point of the indentation.
#'
#' @noRd
set_indent_reference <- function(text, tbl, text_indent_reference) {
  attr(text, "text_indent_reference") <- text_indent_reference
  attr(text, "text_indent_space") <- footnote_source_space(tbl, text_indent_reference)
  text
}

#' Check if Any Component of a Table Uses a Color
#'
#' @param tbl A data frame.
#'
#' @noRd
uses_color <- function(tbl) {
  color <- c(
    "text_color", "text_background_color",
    "border_color_left", "border_color_right", "border_color_top", "border_color_bottom",
    "border_color_first", "border_color_last"
  )
  color <- unlist(lapply(text_parts(tbl), function(x) attributes(x)[color]))

  !all(color %in% c("black", "")) ||
    has_control_word(tbl, "\\\\(cf|cb|chcbpat|chcfpat|highlight)0*[1-9]")
}

# All parts of a table with text
text_parts <- function(tbl) {
  c(
    list(tbl),
    attr(tbl, "rtf_colheader"),
    lapply(
      c("rtf_page_header", "rtf_page_footer", "rtf_title", "rtf_subline", "rtf_footnote", "rtf_source"),
      function(x) attr(tbl, x)
    )
  )
}

# Check if the text of a table has an RTF control word, for example of `rtf_rich_text()`
has_control_word <- function(tbl, pattern) {
  # The data of a figure is not text
  is_text <- function(x) is.data.frame(x) || is.character(x)
  text <- unlist(Filter(is_text, text_parts(tbl)), use.names = FALSE)
  text <- text[grepl("\\", text, fixed = TRUE)]
  any(grepl(pattern, mask_backslash(text), perl = TRUE))
}
