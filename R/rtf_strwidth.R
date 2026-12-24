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
rtf_strwidth <- function(tbl) {
  # Text matrix
  if (!is.null(dim(tbl))) {
    text <- apply(tbl, 2, as.character)
  } else {
    text <- as.character(tbl)
  }
  text <- displayed_text(tbl, text)

  # Font format
  # text format 1 (plain/normal), 2 (bold), 3 (italic), 4 (bold-italic)
  if (!is.null(attr(tbl, "text_format"))) {
    text_format <- unlist(lapply(strsplit(attr(tbl, "text_format"), ""), function(x) {
      type_check <- c("b", "i") %in% x
      sum(type_check * 1:2) + 1
    }))
  } else {
    text_format <- 1
  }

  # Font type
  font_type_df <- font_type()

  # Font family
  font_num <- as.numeric(attr(tbl, "text_font"))

  # Group font with same style
  font_num <- factor(font_num, levels = seq_along(font_type_df$type), labels = font_type_df$width_group)
  font_num <- as.numeric(as.character(font_num))

  text_family <- font_type()[font_num, "family"]

  text_indent <- (attr(tbl, "text_indent_first")) / 1440 # to inch


  db <- data.frame(
    size = as.numeric(attr(tbl, "text_font_size")),
    font = as.numeric(text_format),
    family = as.character(text_family),
    stringsAsFactors = FALSE
  )

  db$text <- as.character(text)
  db$id <- 1:nrow(db)

  db_dict <- unique(db[, c("font", "family")])
  db_dict$index <- 1:nrow(db_dict)
  db <- merge(db, db_dict, all = TRUE)


  db_list <- split(db, db$index)
  db_list <- lapply(db_list, function(x) {
    # Mapping Windows Font
    if (.Platform$OS.type == "windows") {
      grDevices::windowsFonts("Arial" = grDevices::windowsFont("Arial"))
      grDevices::windowsFonts("Times" = grDevices::windowsFont("Times New Roman"))
      grDevices::windowsFonts("ArialMT" = grDevices::windowsFont("Arial"))
      grDevices::windowsFonts("Helvetica" = grDevices::windowsFont("Helvetica"))
      grDevices::windowsFonts("Calibri" = grDevices::windowsFont("Calibri"))
      grDevices::windowsFonts("Georgia" = grDevices::windowsFont("Georgia"))
      grDevices::windowsFonts("Cambria" = grDevices::windowsFont("Cambria"))
      grDevices::windowsFonts("Courier" = grDevices::windowsFont("Courier New"))
    }

    x$width <- text_width(x$text, character_width(x$family[1], x$font[1])) * x$size / 72
    x
  })
  db <- do.call(rbind, db_list)
  width <- db$width[order(db$id)]

  # Add indent space
  width <- width + text_indent
  width[is.na(width)] <- 0

  if (!is.null(dim(tbl))) {
    width <- matrix(width, nrow = nrow(tbl), ncol = ncol(tbl))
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
  # All characters of Courier New have the same width
  if (family == "Courier") {
    return(rep(0.6, 0xFF))
  }

  code <- c(0x20:0x7E, 0xA0:0xFF)
  text <- intToUtf8(code, multiple = TRUE)
  # The graphics device displays a hyphen as a minus sign, which is wider. A parenthesis has
  # the width of a hyphen in all fonts
  text[text == "-"] <- "("
  # The currency sign has the width of "n". Not all devices have it
  text[code == 0xA4] <- "n"

  width <- numeric(0xFF)
  # The width in inches is a multiple of the font size if the font size is one inch
  width[code] <- suppressWarnings(with_graphics_device(graphics::strwidth(
    text,
    units = "inches",
    cex = 72 / graphics::par("ps"),
    font = font,
    family = family
  )))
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
  value <- enc2utf8(value)
  invalid <- !validUTF8(value)
  value[invalid] <- iconv(value[invalid], "CP1252", "UTF-8", sub = "byte")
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
    # Em dash and ellipsis
    code_width[code %in% c(0x2014, 0x2026)] <- if (all(width == 0.6)) 0.6 else 1
    code_width[is_wide(code)] <- 1
    code_width[is_combining(code)] <- 0
  }
  code_width[is_break] <- 0

  line_width <- numeric(length(line))
  total <- rowsum(code_width, code_id)
  line_width[as.integer(rownames(total))] <- total

  as.vector(tapply(line_width, id, max))[index]
}

# Chinese, Japanese, and Korean characters with the width of the font size. A line can
# end after each of them
is_wide <- function(code) {
  start <- c(0x1100, 0x2E80, 0x3041, 0xA000, 0xAC00, 0xF900, 0xFE30, 0xFF01, 0xFFE0, 0x1F300, 0x20000)
  end <- c(0x115F, 0x303E, 0x9FFF, 0xA4CF, 0xD7A3, 0xFAFF, 0xFE6F, 0xFF60, 0xFFE6, 0x1FAFF, 0x3FFFD)
  i <- findInterval(code, start)
  i > 0 & code <= end[pmax(i, 1)]
}

# Characters that are displayed above or below other characters, or not at all
is_combining <- function(code) {
  (code >= 0x300 & code <= 0x36F) | (code >= 0x200B & code <= 0x200D) | code == 0xFEFF
}

# Number of wide characters in each text
count_wide <- function(text) {
  n <- numeric(length(text))
  for (i in grep("[^ -~]", text, useBytes = TRUE)) {
    code <- utf8ToInt(enc2utf8(text[i]))
    if (!anyNA(code)) n[i] <- sum(is_wide(code))
  }
  n
}
