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

#' Format Parts of a Text
#'
#' The tag in `{.tag text}` defines the format of the text in the braces. The result can be
#' used for all text of a table, for example for values of the data frame, column headers,
#' titles, and footnotes. The colors are displayed without a color argument of the component.
#'
#' A tag starts with a dot and a letter, and can have letters, digits, `_`, and `-`. There
#' must be a space after it. Tags can be nested. If a text has a tag, each brace must have a
#' closing brace. Write `\\{` or `\\}` in a string to display a brace that has none, and for
#' braces directly after a tag, as in `{.emph \\{1, 2\\}}`. Without the backslashes, they
#' are a part of the format, and are not displayed.
#'
#' A tag must end in the same cell. In [rtf_colheader()], write a tag for each cell, as in
#' `{.strong A} | {.strong B}`, and not `{.strong A | B}`.
#'
#' LaTeX commands, the shortcuts `^`, `_`, `>=`, and `<=`, and other special characters are
#' not changed by this function. They are converted by the component that displays the text,
#' see `text_convert` in [rtf_body()].
#'
#' @param text A character vector. A value without a tag is not changed, and missing values
#'   are allowed.
#' @param theme A named list with the styles of tags. They are added to the default tags
#'   `.emph` (italic) and `.strong` (bold), and replace a default tag with the same name.
#'   Each style is a named list with any of `font`, `font_size`, `format`, `color`, and
#'   `background_color`. The values are those of the `text_*` arguments of [rtf_body()].
#'   Other attributes are those of the text around the tag, for example of the table cell.
#'
#' @return A character vector of the same length as `text`, with RTF control words instead of
#'   the tags.
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Validate if theme list items correspond to \code{font_type()} arguments.
#'    \item Find tags, and validate that they are defined in the \code{theme} argument.
#'    \item Replace each tag by the RTF code of its attributes.
#'  }
#' }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @export
#'
#' @examples
#' library(dplyr) # required to run examples
#'
#' text <- rtf_rich_text(
#'   text = paste(
#'     "This is {.emph important}.",
#'     "This is {.strong relevant}.", "This is {.zebra ZEBRA}."
#'   ),
#'   theme = list(
#'     .zebra = list(color = "white", background_color = "black")
#'   )
#' )
#' text
#'
#' data.frame(x = text) %>%
#'   rtf_title(rtf_rich_text("Title with {.emph format}")) %>%
#'   rtf_body() %>%
#'   rtf_encode() %>%
#'   write_rtf(file.path(tempdir(), "rich-text.rtf"))
rtf_rich_text <- function(text, theme = NULL) {
  # A column without values is logical
  if (is.factor(text) || (is.logical(text) && all(is.na(text)))) text <- as.character(text)
  check_args(text, type = "character")
  text <- as_utf8(as.vector(text))

  check_args(theme, type = "list")
  tag <- names(theme)
  if (length(tag) != length(theme) || !all(grepl(paste0("^", rich_text_tag, "$"), tag, perl = TRUE))) {
    stop("`theme` must have names that start with a dot and a letter, such as \".emph\"; got ",
      if (is.null(tag)) "no names" else show_values(tag),
      call. = FALSE
    )
  }

  style <- list(.emph = list(format = "i"), .strong = list(format = "b"))
  style[tag] <- theme

  style <- vapply(names(style), function(x) rtf_style(style[[x]], paste0("theme$", x)), character(1))

  has_tag <- grep("{.", text, fixed = TRUE)
  text[has_tag] <- vapply(text[has_tag], replace_tags, character(1), style = style)
  text
}

# The name of a tag
rich_text_tag <- "\\.[A-Za-z][A-Za-z0-9_-]*"

#' Create the RTF Code for a Style of a Theme
#'
#' @param style A list or a named vector with the attributes, or `NULL`.
#' @param name The name of the style that is displayed in an error message.
#'
#' @return A character string with control words.
#'
#' @noRd
rtf_style <- function(style, name) {
  style <- as.list(style)
  attribute <- names(style)
  if (length(attribute) != length(style) || anyDuplicated(attribute) || any(attribute %in% c("", NA))) {
    stop("`", name, "` must be a list with a different name for each value, such as ",
      "`list(format = \"b\")`",
      call. = FALSE
    )
  }

  # Bulletproof the styles requested within the `theme` argument
  bad_style <- setdiff(attribute, c("font", "font_size", "format", "color", "background_color"))
  if (length(bad_style) > 0) {
    stop("`", name, "` has attributes which are not supported (", paste(bad_style, collapse = ", "), ")",
      call. = FALSE
    )
  }

  font_type <- font_type()
  font_format <- font_format()
  col_tb <- color_table()

  # The name of an attribute in an error message, for example `theme$.emph$format`
  label <- function(attribute) paste0(name, "$", attribute)

  # `$` would also find `font_size`
  font <- style[["font"]]
  check_args(font, type = c("integer", "numeric"), length = 1, name = label("font"))
  match_arg(font, font_type$type, name = label("font"))

  font_size <- style$font_size
  check_args(font_size, type = c("integer", "numeric"), length = 1, name = label("font_size"))
  # RTF has font sizes in half points
  if (!is.null(font_size) && !(is.finite(font_size) && font_size >= 0.5)) {
    stop("`", label("font_size"), "` must be at least 0.5; got ", font_size, call. = FALSE)
  }

  check_args(style$format, type = "character", length = 1, name = label("format"))
  format <- unlist(strsplit(as.character(style$format), ""))
  match_arg(format, font_format$type, several.ok = TRUE, name = label("format"))

  color <- style$color
  check_args(color, type = "character", length = 1, name = label("color"))
  match_color(color, name = label("color"))

  background_color <- style$background_color
  check_args(background_color, type = "character", length = 1, name = label("background_color"))
  match_color(background_color, name = label("background_color"))

  # An empty string is no color
  color <- col_tb$type[match(color[color != ""], col_tb$color)]
  background_color <- col_tb$type[match(background_color[background_color != ""], col_tb$color)]

  code <- c(
    font_type$rtf_code[match(font, font_type$type)],
    if (length(font_size) > 0) paste0("\\fs", rtf_number(font_size * 2)),
    font_format$rtf_code[font_format$type %in% format],
    if (length(color) > 0) paste0("\\cf", color),
    if (length(background_color) > 0) {
      paste0("\\chshdng0", "\\chcbpat", background_color, "\\cb", background_color)
    }
  )
  # A control word without effect separates the text from a command before the tag
  if (length(code) == 0) code <- "\\uc1"

  paste(code, collapse = "")
}

#' Replace Tags by RTF Code
#'
#' @param text A character string.
#' @param style A named vector with the RTF code of each tag.
#'
#' @noRd
replace_tags <- function(text, style) {
  # Tokens are escaped characters, the start of a tag, and braces. The space after a tag is
  # a space, a tab, or a line break
  pattern <- paste0("\\\\[\\\\{}]|\\{", rich_text_tag, "[ \\x09-\\x0D]?|[{}]")
  position <- gregexpr(pattern, text, perl = TRUE)
  token <- regmatches(text, position)[[1]]

  is_tag <- startsWith(token, "{.")
  if (!any(is_tag)) {
    return(text)
  }

  # Validate that tags in text are reflected in the `theme` argument
  tag <- sub("[ \\x09-\\x0D]$", "", substring(token[is_tag], 2), perl = TRUE)
  missing_themes <- setdiff(tag, names(style))
  if (length(missing_themes) != 0) {
    stop(
      "`text` has tags which are not available in the theme (",
      paste0(missing_themes, collapse = ", "), "); got ", show_values(text),
      call. = FALSE
    )
  }
  if (any(nchar(tag) == nchar(token[is_tag]) - 1)) {
    stop("A tag in `text` must be followed by a space; got ", show_values(text), call. = FALSE)
  }

  depth <- cumsum(startsWith(token, "{") - (token == "}"))
  if (any(depth < 0) || depth[length(depth)] != 0) {
    stop("Number of opening { and closing } in `text` must match; got ", show_values(text), call. = FALSE)
  }

  token[is_tag] <- paste0("{", style[tag], " ")
  regmatches(text, position) <- list(token)
  text
}
