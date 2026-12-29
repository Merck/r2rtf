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

  # Font size
  text_size <- as.numeric(attr(tbl, "text_font_size"))

  # Font format
  # text format 1 (plain/normal), 2 (bold), 3 (italic), 4 (bold-italic)
  if (!is.null(attr(tbl, "text_format"))) {
    text_format <- 1 +
      grepl("b", attr(tbl, "text_format"), fixed = TRUE) +
      2 * grepl("i", attr(tbl, "text_format"), fixed = TRUE)
  } else {
    text_format <- rep(1, length(text))
  }

  # Font family used to measure the text: Times, ArialMT, or Courier.
  # `width_group` is the row of `font_type()` that represents each font.
  font_type_df <- font_type()
  width_group <- font_type_df$width_group[as.numeric(attr(tbl, "text_font"))]
  text_family <- font_type_df$family[width_group]

  text_indent <- (attr(tbl, "text_indent_first")) / 1440 # to inch

  if (length(text) == 0) {
    stop("The table or text must have at least one row")
  }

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

  # "Georgia", "Courier New", and "Symbol" are treated as fixed-width fonts
  fixed <- text_family == "Courier"
  width <- numeric(length(text))
  width[fixed] <- nchar(text[fixed]) * text_size[fixed] * 0.52 / 72

  # Other fonts: one strwidth() call for all cells with the same style
  with_graphics_device(
    for (family in unique(text_family[!fixed])) {
      for (format in unique(text_format)) {
        for (size in unique(text_size)) {
          i <- which(text_family == family & text_format == format & text_size == size)
          width[i] <- graphics::strwidth(
            text[i],
            units = "inches",
            cex = size / graphics::par("ps"),
            font = format,
            family = family
          )
        }
      }
    }
  )

  # Add indent space
  width <- width + text_indent
  width[is.na(width)] <- 0

  if (!is.null(dim(tbl))) {
    width <- matrix(width, nrow = nrow(tbl), ncol = ncol(tbl))
  }

  width
}
