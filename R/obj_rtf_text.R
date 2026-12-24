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

#' Create an RTF Text Object
#'
#' @inheritParams rtf_footnote
#' @param text A character string.
#' @param text_new_page A logical value to control whether display text in new page.
#' @param text_hyphenation A logical value to control whether display text linked with hyphenation.
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Input checks using \code{check_args()}, \code{match_arg()} and \code{check_number()}.
#'    \item Define text attributes based on the input.
#'    \item Return text with attributes.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @return the same text (data frame or text) with additional attributes
#'
#' @importFrom grDevices colors
#'
#' @noRd
obj_rtf_text <- function(text,
                         text_font = 1,
                         text_format = NULL,
                         text_font_size = 9,
                         text_color = NULL,
                         text_background_color = NULL,
                         text_justification = "l",
                         text_indent_first = 0,
                         text_indent_left = 0,
                         text_indent_right = 0,
                         text_space = 1,
                         text_space_before = 15,
                         text_space_after = 15,
                         text_new_page = FALSE,
                         text_hyphenation = TRUE,
                         text_convert = TRUE,
                         use_i18n = FALSE) {
  # Check argument type
  check_args(text, type = c("character", "data.frame"))
  text <- as_utf8(text)

  check_args(text_font, type = c("integer", "numeric"))
  check_args(text_format, type = c("character"))
  check_args(text_font_size, type = c("integer", "numeric"))

  check_args(text_color, type = c("character"))
  check_args(text_background_color, type = c("character"))
  check_args(text_justification, type = c("character"))

  check_args(text_indent_first, type = c("integer", "numeric"))
  check_args(text_indent_left, type = c("integer", "numeric"))
  check_args(text_indent_right, type = c("integer", "numeric"))

  check_args(text_space_before, type = c("integer", "numeric"))
  check_args(text_space_after, type = c("integer", "numeric"))

  check_args(text_new_page, type = c("logical"))
  check_args(text_hyphenation, type = c("logical"))
  check_args(text_convert, type = c("logical"))

  check_value(text_font)
  check_number(text_font_size)
  check_number(text_indent_first, "finite")
  check_number(text_indent_left, "finite")
  check_number(text_indent_right, "finite")
  check_number(text_space_before, "finite")
  check_number(text_space_after, "finite")
  check_value(text_convert)

  match_arg(text_font, font_type()$type, several.ok = TRUE)

  # Validate argument value
  if (!is.null(text_format)) {
    type <- font_format()$type
    valid <- vapply(strsplit(text_format, ""), function(x) all(x %in% type), logical(1))
    if (!all(valid)) {
      stop("`text_format` must be one of ", show_values(type, max = 20), ", or several of these letters; got ",
        show_values(unique(text_format[!valid])),
        call. = FALSE
      )
    }
  }

  match_color(text_color)
  match_color(text_background_color)
  match_arg(text_justification, justification()$type, several.ok = TRUE)

  # The line space of a table is the same for all cells
  is_table <- !is.null(dim(text))
  if (!is_table) text_space <- text_space %||% 1
  check_text_space(text_space, several.ok = !is_table)

  check_size(text_space, text)
  check_size(text_space_before, text)
  check_size(text_space_after, text)
  check_size(text_hyphenation, text)

  check_missing(text_hyphenation)

  # One value for each cell of a table, or for each line of text
  foo <- function(x, name = deparse(substitute(x))) {
    check_size(x, text, name = name)
    if (is_table) {
      as_cell_matrix(x, nrow(text), ncol(text))
    } else if (!is.null(x)) {
      rep(x, length.out = length(text))
    }
  }

  text_font <- foo(text_font)
  text_format <- foo(text_format)
  text_font_size <- foo(text_font_size)

  text_color <- foo(text_color)
  text_background_color <- foo(text_background_color)
  text_justification <- foo(text_justification)

  text_convert <- foo(text_convert)

  text_indent_first <- foo(text_indent_first)
  text_indent_left <- foo(text_indent_left)
  text_indent_right <- foo(text_indent_right)

  # Add attributes

  attr(text, "text_font") <- text_font
  attr(text, "text_format") <- text_format
  attr(text, "text_font_size") <- text_font_size

  attr(text, "text_color") <- text_color
  attr(text, "text_background_color") <- text_background_color
  attr(text, "text_justification") <- text_justification

  attr(text, "text_space") <- text_value(text_space, text)
  attr(text, "text_space_before") <- text_value(text_space_before, text)
  attr(text, "text_space_after") <- text_value(text_space_after, text)

  attr(text, "text_indent_first") <- text_indent_first
  attr(text, "text_indent_left") <- text_indent_left
  attr(text, "text_indent_right") <- text_indent_right

  attr(text, "text_new_page") <- text_new_page
  attr(text, "text_hyphenation") <- text_value(text_hyphenation, text)
  attr(text, "text_convert") <- text_convert
  attr(text, "use_i18n") <- use_i18n
  attr(text, "strwidth") <- rtf_strwidth(text)

  # Register Color Use
  color <- list(text_color, text_background_color)
  if (!all(unlist(color) %in% c("black", ""))) {
    attr(text, "use_color") <- TRUE
  } else {
    attr(text, "use_color") <- FALSE
  }

  # Define Class
  class(text) <- c(class(text), "rtf_text")

  text
}
