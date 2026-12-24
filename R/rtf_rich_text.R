#    Copyright (c) 2023 Merck & Co., Inc., Rahway, NJ, USA and its affiliates. All rights reserved.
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

#' Text to Formatted RTF Encode
#'
#' @param text A character vector. Text in braces that starts with a tag, such as
#'   `{.emph text}`, is formatted. Tags can be nested. Other braces are not changed.
#' @param theme Named list defining themes for tags. Each item is a list with any of
#'   `font`, `font_size`, `format`, `color`, and `background_color`. Other attributes
#'   are those of the text around the tag, for example of the table cell.
#'
#' @return A character vector of the same length as `text`.
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Validate if theme list items correspond to \code{font_type()} arguments.
#'    \item Find tags, and validate that they are defined in the \code{theme} argument.
#'    \item Replace each tag by the RTF code of its attributes.
#'    \item Convert special characters.
#'  }
#' }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @export
#'
#' @return A character string with RTF code.
#'
#' @examples
#' rtf_rich_text(
#'   text = paste(
#'     "This is {.emph important}.",
#'     "This is {.strong relevant}.", "This is {.zebra ZEBRA}."
#'   ),
#'   theme = list(
#'     .emph = list(format = "i"),
#'     .strong = list(format = "b"),
#'     .zebra = list(color = "white", background_color = "black")
#'   )
#' )
rtf_rich_text <- function(
  text,
  theme = list(
    .emph = list(format = "i"),
    .strong = list(format = "b")
  )
) {
  # Bulletproof the styles requested within the `theme` argument
  theme_arg <- theme
  names(theme_arg) <- NULL
  unique_styles <- unique(names(unlist(theme_arg)))
  bad_style <- unique_styles[!(unique_styles %in% names(formals(rtf_style)))]
  if (length(bad_style) > 0) {
    stop(
      "Theme lists have styles which are not supported (",
      paste0(bad_style, collapse = ", "), ").",
      call. = FALSE
    )
  }

  style <- vapply(theme, function(x) do.call(rtf_style, x), character(1))

  vapply(as.character(text), function(x) {
    if (is.na(x)) {
      return(NA_character_)
    }
    as.vector(convert(replace_tags(x, style)))
  }, character(1), USE.NAMES = FALSE)
}

#' Create the RTF Code for Attributes of a Text
#'
#' @inheritParams rtf_text
#'
#' @return A character string with control words. It is empty if there are no attributes.
#'
#' @noRd
rtf_style <- function(font = NULL,
                      font_size = NULL,
                      format = NULL,
                      color = NULL,
                      background_color = NULL) {
  font_type <- font_type()
  font_format <- font_format()
  col_tb <- color_table()
  format <- unlist(strsplit(as.character(format), ""))

  stopifnot(
    font %in% font_type$type,
    is.null(font_size) || (is.numeric(font_size) && is.finite(font_size) && font_size > 0),
    format %in% font_format$type,
    color %in% col_tb$color,
    background_color %in% col_tb$color
  )

  color <- col_tb$type[match(color, col_tb$color)]
  background_color <- col_tb$type[match(background_color, col_tb$color)]

  paste(c(
    if (!is.null(font_size)) paste0("\\fs", round(font_size * 2, 0)),
    font_type$rtf_code[match(font, font_type$type)],
    font_format$rtf_code[match(format, font_format$type)],
    if (length(color) > 0) paste0("\\cf", color),
    if (length(background_color) > 0) {
      paste0("\\chshdng0", "\\chcbpat", background_color, "\\cb", background_color)
    }
  ), collapse = "")
}

#' Replace Tags by RTF Code
#'
#' @param text A character string.
#' @param style A named vector with the RTF code of each tag.
#'
#' @noRd
replace_tags <- function(text, style) {
  # Tokens are escaped characters, the start of a tag, and braces
  pattern <- "\\\\[\\\\{}]|\\{\\.[A-Za-z][A-Za-z0-9_-]*(\\s|(?=\\}))|[{}]"
  position <- gregexpr(pattern, text, perl = TRUE)
  token <- regmatches(text, position)[[1]]
  other <- regmatches(text, position, invert = TRUE)[[1]]

  is_tag <- startsWith(token, "{.")
  if (!any(is_tag)) {
    return(text)
  }

  # Validate that tags in text are reflected in the `themes` argument
  tag <- trimws(sub("{", "", token[is_tag], fixed = TRUE))
  missing_themes <- setdiff(tag, names(style))
  if (length(missing_themes) != 0) {
    stop(
      "Input text has tags which are not available in the theme (",
      paste0(missing_themes, collapse = ", "), ").",
      call. = FALSE
    )
  }

  code <- style[tag]
  start <- ifelse(code == "", "", paste0("{", code, " "))

  depth <- cumsum(ifelse(startsWith(token, "{"), 1, ifelse(token == "}", -1, 0)))
  if (depth[length(depth)] != 0) stop("Number of opening { and closing } must match.", call. = FALSE)
  if (any(depth < 0)) stop("Input has at least one unpaired '{'.", call. = FALSE)

  # A tag without attributes does not need a group, so its closing brace is removed
  for (i in which(is_tag)[code == ""]) {
    end <- i + which(depth[-seq_len(i)] == depth[i] - 1)[1]
    token[end] <- ""
  }
  token[is_tag] <- start

  paste(c(rbind(other, c(token, ""))), collapse = "")
}
