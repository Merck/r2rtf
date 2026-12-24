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

#' @title Calculate String Width in Inches
#'
#' @description
#' Calculate string width in inches based on font (Times New Roman, Arial, etc.), font size, font style (bold, italic, bold-italic etc.), and text indent.
#'
#' @param tbl A data frame
#' @param by_line A logical value to return a list with the width of each line of the texts with
#' line breaks. Empty lines at the end are left out. The other texts are `NULL`.
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item \code{tbl} is a data frame.
#'    \item Return an object with string width corresponding to each cell in the data frame \code{tbl}.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @return an object with string width corresponding to each cell in the data frame \code{tbl}
#'
#' @examples
#' library(dplyr)
#' tbl <- data.frame(
#'   x = rep("This is a long sentence", 5),
#'   y = "short"
#' )
#' tbl %>%
#'   rtf_body(text_font = c(1, 3)) %>%
#'   r2rtf:::rtf_strwidth()
#'
#' @noRd
rtf_strwidth <- function(tbl, by_line = FALSE) {
  # A table without rows
  if (length(tbl) > 0 && NROW(tbl) == 0) {
    return(if (by_line) list() else matrix(numeric(), nrow = 0, ncol = ncol(tbl)))
  }

  # Text matrix
  if (!is.null(dim(tbl))) {
    text <- apply(tbl, 2, as.character)
  } else {
    text <- as.character(tbl)
  }
  text <- as.vector(converted_text(tbl, text))

  # Text format
  text_format <- attr(tbl, "text_format") %||% ""

  db <- data.frame(
    size = as.numeric(attr(tbl, "text_font_size")),
    is_bold = grepl("b", text_format, fixed = TRUE),
    is_italic = grepl("i", text_format, fixed = TRUE),
    font = as.numeric(attr(tbl, "text_font")),
    text = strip_format(text),
    stringsAsFactors = FALSE
  )
  text_indent <- (attr(tbl, "text_indent_first")) / 1440 # to inch

  text_indent <- rep_len(text_indent, nrow(db))

  # Lines of a text with line breaks, or parts of a text with formats, such as "{\\b text}",
  # which have their own font. Only the first line has the indentation
  has_break <- has_line_break(db$text)
  index <- which(has_break | (!by_line & text != db$text))
  if (!by_line) {
    index <- index[text[index] != db$text[index] | text_indent[index] != 0]
  }
  line_width <- vector("list", nrow(db))
  if (length(index) > 0) {
    value <- unique(text[index])
    part <- text_part(value)
    part <- part[!part$text %in% c("", "\n"), ]

    # Repeat the parts for all cells with the same text
    row <- split(seq_len(nrow(part)), factor(part$id, levels = seq_along(value)))
    row <- row[match(text[index], value)]
    cell <- rep(index, lengths(row))
    part <- part[unlist(row), ]

    part$size <- ifelse(is.na(part$size), db$size[cell], part$size)
    part$font <- ifelse(is.na(part$font), db$font[cell], part$font)
    part$is_bold <- part$is_bold | db$is_bold[cell]
    part$is_italic <- part$is_italic | db$is_italic[cell]

    # The width of a line is the sum of the widths of its parts
    line <- paste(cell, part$line)
    first <- !duplicated(line)
    total <- as.vector(rowsum(font_width(part), line, reorder = FALSE))
    group <- factor(cell[first], index)
    line_width[index] <- Map(function(width, line, indent) {
      width <- replace(numeric(max(1, line)), line, width)
      width[1] <- width[1] + indent
      width
    }, split(total, group), split(part$line[first], group), text_indent[index])
  }
  if (by_line) {
    return(line_width)
  }

  width <- font_width(db) + text_indent
  # The width of a cell is the width of its widest line
  width[index] <- vapply(line_width[index], max, numeric(1))
  width[is.na(width)] <- 0

  if (!is.null(dim(tbl))) {
    width <- matrix(width, nrow = nrow(tbl), ncol = ncol(tbl))
  }

  width
}

# The parts of texts with formats or line breaks, like format_part(), with the number of the
# line in its text
text_part <- function(text) {
  is_format <- grepl("{\\", text, fixed = TRUE)
  part <- list()
  if (any(is_format)) {
    part[[1]] <- format_part(text[is_format])
    part[[1]]$line <- part[[1]]$line - part[[1]]$line[match(part[[1]]$id, part[[1]]$id)] + 1
    part[[1]]$id <- which(is_format)[part[[1]]$id]
  }
  if (!all(is_format)) {
    line <- regmatches(text[!is_format], find_line_break(text[!is_format]), invert = TRUE)
    part[[2]] <- data.frame(
      id = rep(which(!is_format), lengths(line)), line = sequence(lengths(line)), text = unlist(line),
      is_bold = FALSE, is_italic = FALSE, font = NA_real_, size = NA_real_, stringsAsFactors = FALSE
    )
  }
  do.call(rbind, part)
}

# Width in inches of the texts in a data frame with the columns `text`, `font` (the number in
# `font_type()`), `size`, `is_bold`, and `is_italic`
font_width <- function(db) {
  # Fonts with the same style are measured with the same font
  font_type <- font_type()
  family <- font_type$family[font_type$width_group[db$font]]
  # 1 (normal), 2 (bold), 3 (italic), 4 (bold and italic)
  face <- 1 + db$is_bold + 2 * db$is_italic

  width <- numeric(nrow(db))
  for (i in split(seq_len(nrow(db)), list(family, face), drop = TRUE)) {
    width[i] <- text_width(db$text[i], character_width(family[i[1]], face[i[1]])) * db$size[i] / 72
  }
  width
}

#' Width of the Characters of a Font
#'
#' @param family,font The font family and font face of a graphics device.
#'
#' @return A vector with the width of each character of Latin-1 as a multiple of the font
#' size, in the order of the code points.
#'
#' @noRd
character_width <- function(family, font) {
  # Control characters, such as a tab, do not have a width
  code <- c(0x20:0x7E, 0xA0:0xFF)
  width <- numeric(0xFF)

  # All characters of Courier New have the same width
  if (family == "Courier") {
    width[code] <- 0.6
    return(width)
  }

  text <- intToUtf8(code, multiple = TRUE)
  # The graphics device displays a hyphen as a minus sign, which is wider. A parenthesis has
  # the width of a hyphen in all fonts
  text[text == "-"] <- "("
  # The device displays the grave accent as a typographic quote. The acute accent has its width
  text[text == "`"] <- "\u00b4"

  # The width in inches is a multiple of the font size if the font size is one inch
  width[code] <- suppressWarnings(with_graphics_device(graphics::strwidth(
    text,
    units = "inches",
    cex = 72 / graphics::par("ps"),
    font = font,
    family = family
  )))
  # The device also displays the apostrophe as a typographic quote, which is wider. Some symbols,
  # such as U+00B1 and U+00B5, have another width in the fonts of Word than in the fonts of R. The
  # values are those of the normal, bold, italic, and bold italic font
  other <- if (family == "Times") {
    list(
      "27" = c(180, 278, 214, 278), "A4" = 500, "AF" = 500, "B1" = 549, "B5" = 576,
      "B7" = c(333, 333, 250, 250), "F7" = 549
    )
  } else {
    list("27" = c(190, 237, 190, 237), "A4" = 556, "AF" = 552, "B5" = 576, "B7" = 333)
  }
  width[strtoi(names(other), 16)] <- vapply(other, function(x) rep_len(x, 4)[font], numeric(1)) / 1000
  width
}

#' Width of Texts as a Multiple of the Font Size
#'
#' This is the sum of the widths of the characters, because Word does not use kerning.
#' The result does not depend on the R version and the locale.
#'
#' @param text A character vector.
#' @param width The width of the characters of Latin-1, see `character_width()`.
#'
#' @return The width of the widest line of each text.
#'
#' @noRd
text_width <- function(text, width) {
  # Many cells have the same text
  value <- unique(text)
  index <- match(text, value)
  value <- as_utf8(value)
  value[is.na(value)] <- ""

  # Lines of the texts
  part <- as.list(value)
  has_break <- has_line_break(value)
  part[has_break] <- lapply(value[has_break], split_line_break)
  id <- rep(seq_along(value), lengths(part))
  line <- unlist(part)

  # Characters of all lines
  code <- utf8ToInt(paste(line, collapse = "\n"))
  is_break <- code == 10
  code_id <- cumsum(is_break) + 1

  # Letters that are not in Latin-1 are about as wide as "n"
  code_width <- rep(width[utf8ToInt("n")], length(code))
  is_latin1 <- code <= 0xFF
  code_width[is_latin1] <- width[code[is_latin1]]
  if (!all(is_latin1)) {
    # The em dash and ellipsis are as wide as the font size, except in Courier New
    is_courier <- width[utf8ToInt("i")] == width[utf8ToInt("n")]
    code_width[code %in% c(0x2014, 0x2026)] <- if (is_courier) 0.6 else 1
    code_width[is_wide(code)] <- 1
    code_width[is_halfwidth(code)] <- 0.5
    code_width[is_invisible(code)] <- 0
  }
  code_width[is_break] <- 0

  line_width <- numeric(length(line))
  total <- rowsum(code_width, code_id)
  line_width[as.integer(rownames(total))] <- total

  as.vector(tapply(line_width, id, max))[index]
}

# Characters with the East Asian width "wide" or "fullwidth" in Unicode 15.1, for example
# Chinese, Japanese, and Korean characters. Their width is the font size
wide_character <- strsplit(paste(
  "1100-115F 231A-231B 2329-232A 23E9-23EC 23F0 23F3 25FD-25FE 2614-2615 2648-2653 267F",
  "2693 26A1 26AA-26AB 26BD-26BE 26C4-26C5 26CE 26D4 26EA 26F2-26F3 26F5 26FA 26FD 2705",
  "270A-270B 2728 274C 274E 2753-2755 2757 2795-2797 27B0 27BF 2B1B-2B1C 2B50 2B55",
  "2E80-303E 3041-3247 3250-4DBF 4E00-A4C6 A960-A97C AC00-D7A3 F900-FAFF FE10-FE19",
  "FE30-FE6B FF01-FF60 FFE0-FFE6 16FE0-1B2FB 1F004 1F0CF 1F18E 1F191-1F19A 1F200-1F320",
  "1F32D-1F335 1F337-1F37C 1F37E-1F393 1F3A0-1F3CA 1F3CF-1F3D3 1F3E0-1F3F0 1F3F4",
  "1F3F8-1F43E 1F440 1F442-1F4FC 1F4FF-1F53D 1F54B-1F54E 1F550-1F567 1F57A 1F595-1F596",
  "1F5A4 1F5FB-1F64F 1F680-1F6C5 1F6CC 1F6D0-1F6D2 1F6D5-1F6DF 1F6EB-1F6EC 1F6F4-1F6FC",
  "1F7E0-1F7F0 1F90C-1F93A 1F93C-1F945 1F947-1F9FF 1FA70-1FAF8 20000-3FFFD"
), " ")[[1]]
wide_character <- list(
  start = strtoi(sub("-.*", "", wide_character), 16),
  end = strtoi(sub(".*-", "", wide_character), 16)
)

is_wide <- function(code) {
  i <- findInterval(code, wide_character$start)
  i > 0 & code <= wide_character$end[pmax(i, 1)]
}

# Characters with the East Asian width "halfwidth", for example half-width Katakana
is_halfwidth <- function(code) {
  (code >= 0xFF61 & code <= 0xFFDC) | (code >= 0xFFE8 & code <= 0xFFEE)
}

# Characters above U+00FF that are displayed on another character, or not at all
is_invisible <- function(code) {
  result <- code > 0xFF
  text <- intToUtf8(code[result], multiple = TRUE)
  result[result] <- grepl("[\\p{Mn}\\p{Me}\\p{Cf}]", text, perl = TRUE)
  result
}

# Number of wide characters in each text
count_wide <- function(text) {
  count_character(text, is_wide)
}

count_character <- function(text, is_type) {
  n <- numeric(length(text))
  for (i in grep("[^ -~]", text, useBytes = TRUE)) {
    code <- utf8ToInt(enc2utf8(text[i]))
    if (!anyNA(code)) n[i] <- sum(is_type(code))
  }
  n
}
