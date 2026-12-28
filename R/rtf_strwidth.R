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
  text_cex <- attr(tbl, "text_font_size") / with_graphics_device(graphics::par("ps"))

  # Font format
  # text format 1 (plain/normal), 2 (bold), 3 (italic), 4 (bold-italic)
  if (!is.null(attr(tbl, "text_format"))) {
    text_format <- 1 +
      grepl("b", attr(tbl, "text_format"), fixed = TRUE) +
      2 * grepl("i", attr(tbl, "text_format"), fixed = TRUE)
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

  # Style of each cell
  cell <- as.character(text)
  n <- length(cell)
  cex <- rep_len(as.numeric(text_cex), n)
  font <- rep_len(as.numeric(text_format), n)
  family <- rep_len(as.character(text_family), n)

  # Index cells by unique combination of font size, format (1 to 4), and family
  u_cex <- unique(cex)
  u_family <- unique(family)
  style <- font +
    4 * (match(family, u_family) - 1) +
    4 * length(u_family) * (match(cex, u_cex) - 1)

  # Measure each distinct string once per style, because cell values often repeat
  width <- numeric(n)
  for (i in split(seq_len(n), style)) {
    u_cell <- unique(cell[i])
    u_width <- with_graphics_device(graphics::strwidth(
      u_cell,
      units = "inches",
      cex = cex[i[1]],
      font = font[i[1]],
      family = family[i[1]]
    ))
    width[i] <- u_width[match(cell[i], u_cell)]
  }

  # Recalculate font size for "Georgia" ,"Courier New", and "Symbol".
  width <- ifelse(font_num %in% 9, nchar(text) * attr(tbl, "text_font_size") * 0.52 / 72, width)

  # Add indent space
  width <- width + text_indent
  width[is.na(width)] <- 0

  if (!is.null(dim(tbl))) {
    width <- matrix(width, nrow = nrow(tbl), ncol = ncol(tbl))
  }

  width
}
