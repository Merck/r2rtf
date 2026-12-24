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

  # Font size
  text_cex <- attr(tbl, "text_font_size") / with_graphics_device(graphics::par("ps"))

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
    cex = as.numeric(text_cex),
    font = as.numeric(text_format),
    family = as.character(text_family),
    stringsAsFactors = FALSE
  )

  db$text <- as.character(text)
  db$id <- 1:nrow(db)

  db_dict <- unique(db[, c("size", "cex", "font", "family")])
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

    strwidth <- function(text) {
      suppressWarnings(with_graphics_device(graphics::strwidth(
        text,
        units = "inches",
        cex = x$cex[1],
        font = x$font[1],
        family = as.character(x$family[1])
      )))
    }

    size <- x$size[1] / 72
    if (x$family[1] == "Courier") {
      # All characters of Courier New have a width of 0.6 of the font size
      x$width <- text_width(x$text, size, function(text) nchar(text) * size * 0.6, em = NULL)
    } else {
      x$width <- text_width(x$text, size, strwidth)
    }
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

#' Width of Texts That Does Not Depend on the R Version and the Locale
#'
#' @param text A character vector.
#' @param size The font size in inches.
#' @param strwidth A function that returns the width of texts in inches. It only gets
#' characters of Latin-1.
#' @param em The code points of characters that are as wide as the font size, in addition to
#' Chinese, Japanese, and Korean characters. The default is the em dash and the ellipsis.
#'
#' @return The width of the widest line of each text in inches.
#'
#' @noRd
text_width <- function(text, size, strwidth, em = c(0x2014, 0x2026)) {
  # Many cells have the same text
  value <- unique(text)
  index <- match(text, value)
  value <- enc2utf8(value)
  invalid <- !validUTF8(value)
  value[invalid] <- iconv(value[invalid], "CP1252", "UTF-8", sub = "byte")

  # Lines of the texts
  part <- as.list(value)
  has_break <- has_line_break(value)
  part[has_break] <- lapply(value[has_break], split_line_break)
  id <- rep(seq_along(value), lengths(part))
  line <- unlist(part)

  # The graphics devices do not have characters that are not in Latin-1, and the
  # replacement depends on the R version and the locale. The width of a letter is about
  # half of the font size, and the width of a Chinese character is the font size
  full <- numeric(length(line))
  for (i in grep("[^ -~]", line, useBytes = TRUE)) {
    code <- utf8ToInt(line[i])
    if (anyNA(code)) next
    code <- code[!is_combining(code)]
    is_full <- is_wide(code) | code %in% em
    full[i] <- sum(is_full)
    code <- code[!is_full]
    code[!(code < 0x7F | (code >= 0xA0 & code <= 0xFF))] <- utf8ToInt("n")
    line[i] <- intToUtf8(code)
  }

  width <- strwidth(line) + full * size
  if (any(has_break)) width <- as.vector(tapply(width, id, max))
  width[index]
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
