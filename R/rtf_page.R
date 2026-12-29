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

#' Add RTF File Page Information
#'
#' @param tbl A data frame.
#' @param orientation Orientation in 'portrait' or 'landscape'.
#' @param width A numeric value of page width in inches.
#' @param height A numeric value of page width in inches.
#' @param margin A numeric vector of length 6 for page margin. The value set left, right, top, bottom, header and footer
#'               margin in order. Default value depends on the page orientation and set by `r2rtf:::set_margin("wma", orientation)`
#' @param nrow   Number of rows in each page.
#' @param border_first First top border type of the whole table.
#'                      All possible input can be found in `r2rtf:::border_type()$name`.
#' @param border_last  Last bottom border type of the whole table.
#'                      All possible input can be found in `r2rtf:::border_type()$name`.
#' @param border_color_first First top border color type of the whole table. Default is NULL for black.
#'                         All possible input can be found in `grDevices::colors()`.
#' @param border_color_last Last bottom border color type of the whole table. Default is NULL for black.
#'                            All possible input can be found in `grDevices::colors()`.
#' @param col_width A numeric value of total column width in inch. Default is `width - ifelse(orientation == "portrait", 2, 2.5)`
#' @param use_color A logical value to use color in the output.
#' @param use_i18n A logical value to enable internationalization fonts (e.g., SimSun for Chinese). Default is FALSE.
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'
#'    \item Check if all argument types and values are valid inputs.
#'    \item Add attributes to `tbl` based on the inputs.
#'    \item Register the use of color in page attributes.
#'    \item Return to `tbl` with page attributes.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @return the same data frame \code{tbl} with additional attributes for page features
#'
#' @examples
#' library(dplyr) # required to run examples
#' data(r2rtf_tbl1)
#' r2rtf_tbl1 %>%
#'   rtf_page() %>%
#'   attr("page")
#' @export
rtf_page <- function(tbl,
                     orientation = "portrait",
                     width = ifelse(orientation == "portrait", 8.5, 11),
                     height = ifelse(orientation == "portrait", 11, 8.5),
                     margin = set_margin("wma", orientation),
                     nrow = ifelse(orientation == "portrait", 40, 24),
                     border_first = "double",
                     border_last = "double",
                     border_color_first = NULL,
                     border_color_last = NULL,
                     col_width = width - ifelse(orientation == "portrait", 2.25, 2.5),
                     use_color = FALSE,
                     use_i18n = FALSE) {
  # Check argument type
  check_args(width, type = c("integer", "numeric"), length = 1)
  check_args(height, type = c("integer", "numeric"), length = 1)
  check_args(orientation, type = c("character"), length = 1)
  check_args(margin, type = c("integer", "numeric"), length = 6)
  check_args(nrow, type = c("integer", "numeric"), length = 1)
  check_args(col_width, type = c("integer", "numeric"), length = 1)
  check_args(use_i18n, type = "logical", length = 1)

  # Convert tbl to a data frame, each column is a character
  if (any(class(tbl) %in% "data.frame")) tbl <- as.data.frame(tbl, stringsAsFactors = FALSE)

  # Check argument values
  stopifnot(width > 0)
  stopifnot(height > 0)
  stopifnot(all(margin > 0))
  match.arg(orientation, c("portrait", "landscape"))
  stopifnot(nrow > 0)
  stopifnot(col_width > 0)

  # Add attributes
  attr(tbl, "page")$width <- width
  attr(tbl, "page")$height <- height
  attr(tbl, "page")$orientation <- orientation
  attr(tbl, "page")$margin <- margin
  attr(tbl, "page")$nrow <- nrow
  attr(tbl, "page")$col_width <- col_width

  attr(tbl, "page")$border_first <- border_first
  attr(tbl, "page")$border_last <- border_last

  attr(tbl, "page")$border_color_first <- border_color_first
  attr(tbl, "page")$border_color_last <- border_color_last

  attr(tbl, "page")$page_title <- "all"
  attr(tbl, "page")$page_footnote <- "last"
  attr(tbl, "page")$page_source <- "last"

  # Register Color Use
  color <- list(border_color_first, border_color_last)
  if (!all(unlist(color) %in% c("black", ""))) {
    attr(tbl, "page")$use_color <- TRUE
  } else {
    attr(tbl, "page")$use_color <- FALSE
  }

  if (use_color) {
    attr(tbl, "page")$use_color <- TRUE
  }

  # Store i18n flag
  attr(tbl, "page")$use_i18n <- use_i18n

  tbl
}

#' Add RTF Page Header Information
#'
#' @param text A character vector with one line for each element. Use `"|"` to separate a line into
#'   columns, e.g. `"left | right"`, and `"\\'7c"` to display this character. `"\\|"` is the
#'   double vertical bar symbol.
#' @param text_justification Justification type for text. Default is `NULL` to align the first column
#'   to the left, the last column to the right, and other columns to the center. A line without
#'   `"|"` is aligned to the right in the page header and to the center in the page footer.
#'   All possible input can be found in `r2rtf:::justification()$type`.
#' @param col_rel_width Relative width of the columns in a vector, e.g. `c(2, 1)` refers to 2:1.
#'   Default is `NULL` for equal column width.
#' @inheritParams rtf_footnote
#'
#' @examples
#' library(dplyr) # required to run examples
#' data(r2rtf_tbl1)
#' r2rtf_tbl1 %>%
#'   rtf_page_header(text = "Protocol: ABC-123 | Page \\pagenumber of \\pagefield") %>%
#'   attr("rtf_page_header")
#'
#' @export
rtf_page_header <- function(tbl,
                            text = "Page \\pagenumber of \\pagefield",
                            text_font = 1,
                            text_format = NULL,
                            text_font_size = 12,
                            text_color = NULL,
                            text_background_color = NULL,
                            text_justification = NULL,
                            text_indent_first = 0,
                            text_indent_left = 0,
                            text_indent_right = 0,
                            text_space = 1,
                            text_space_before = 15,
                            text_space_after = 15,
                            text_convert = TRUE,
                            text_indent_reference = "page_margin",
                            col_rel_width = NULL) {
  # Convert tbl to a data frame, each column is a character
  if (any(class(tbl) %in% "data.frame")) tbl <- as.data.frame(tbl, stringsAsFactors = FALSE)

  # Set Default Page Attributes
  if (is.null(attr(tbl, "page"))) {
    tbl <- rtf_page(tbl)
  }

  # Get use_i18n from page attributes
  use_i18n <- attr(tbl, "page")$use_i18n %||% FALSE

  text <- obj_rtf_page_text(text,
    default_justification = "r",
    text_indent_reference = text_indent_reference,
    col_rel_width = col_rel_width,
    text_attr = list(
      text_font = text_font,
      text_format = text_format,
      text_font_size = text_font_size,
      text_color = text_color,
      text_background_color = text_background_color,
      text_justification = text_justification,
      text_indent_first = text_indent_first,
      text_indent_left = text_indent_left,
      text_indent_right = text_indent_right,
      text_space = text_space,
      text_space_before = text_space_before,
      text_space_after = text_space_after,
      text_convert = text_convert
    ),
    use_i18n = use_i18n
  )

  attr(tbl, "rtf_page_header") <- text

  # Register Color Use
  if (attr(text, "use_color")) attr(tbl, "page")$use_color <- TRUE

  tbl
}

#' Add RTF Page Footer Information
#'
#' @inheritParams rtf_page_header
#'
#' @export
rtf_page_footer <- function(tbl,
                            text,
                            text_font = 1,
                            text_format = NULL,
                            text_font_size = 12,
                            text_color = NULL,
                            text_background_color = NULL,
                            text_justification = NULL,
                            text_indent_first = 0,
                            text_indent_left = 0,
                            text_indent_right = 0,
                            text_space = 1,
                            text_space_before = 15,
                            text_space_after = 15,
                            text_convert = TRUE,
                            text_indent_reference = "page_margin",
                            col_rel_width = NULL) {
  # Convert tbl to a data frame, each column is a character
  if (any(class(tbl) %in% "data.frame")) tbl <- as.data.frame(tbl, stringsAsFactors = FALSE)

  # Set Default Page Attributes
  if (is.null(attr(tbl, "page"))) {
    tbl <- rtf_page(tbl)
  }

  # Get use_i18n from page attributes
  use_i18n <- attr(tbl, "page")$use_i18n %||% FALSE

  text <- obj_rtf_page_text(text,
    default_justification = "c",
    text_indent_reference = text_indent_reference,
    col_rel_width = col_rel_width,
    text_attr = list(
      text_font = text_font,
      text_format = text_format,
      text_font_size = text_font_size,
      text_color = text_color,
      text_background_color = text_background_color,
      text_justification = text_justification,
      text_indent_first = text_indent_first,
      text_indent_left = text_indent_left,
      text_indent_right = text_indent_right,
      text_space = text_space,
      text_space_before = text_space_before,
      text_space_after = text_space_after,
      text_convert = text_convert
    ),
    use_i18n = use_i18n
  )

  attr(tbl, "rtf_page_footer") <- text

  # Register Color Use
  if (attr(text, "use_color")) attr(tbl, "page")$use_color <- TRUE

  tbl
}

#' Separate Page Header or Footer Text into Cells
#'
#' @param text A character vector with one line for each element.
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Separate each line by "|" and remove blanks around the cells. Empty cells are kept.
#'    \item Do not change a line without "|".
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @return a list with a character vector of cells for each line
#'
#' @noRd
split_page_text <- function(text) {
  # split_column() drops the last empty string, so add a separator to keep an empty last cell
  cells <- split_column(paste0(text, "|"))

  lapply(cells, function(x) if (length(x) > 1) trimws(x) else x)
}

#' Create an RTF Page Header or Footer Text Object
#'
#' @param text_attr A named list of `text_*` arguments in `obj_rtf_text()`.
#' @param default_justification Default justification type of a line without "|".
#' @inheritParams rtf_page_header
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item If no line has "|", define text attributes using \code{obj_rtf_text()}.
#'    \item Otherwise, define a table row without borders for each line.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @return text with additional attributes, or a list of table rows if any line has "|"
#'
#' @noRd
obj_rtf_page_text <- function(text,
                              text_attr,
                              default_justification,
                              text_indent_reference,
                              col_rel_width,
                              use_i18n) {
  text_indent_reference <- match_arg(text_indent_reference, c("page_margin", "table"))
  check_args(col_rel_width, type = c("integer", "numeric"))
  stopifnot(is.finite(col_rel_width), col_rel_width > 0)

  cells <- if (is.character(text)) split_page_text(text) else list()
  n_col <- lengths(cells)

  if (!is.null(col_rel_width) && !setequal(c(1, n_col), c(1, length(col_rel_width)))) {
    stop("The length of `col_rel_width` must be the number of columns separated by \"|\" in `text`")
  }

  text_fixed <- list(text_new_page = NULL, text_hyphenation = NULL, use_i18n = use_i18n)

  # One paragraph for each line
  if (all(n_col <= 1)) {
    text_attr$text_justification <- text_attr$text_justification %||% default_justification
    text <- do.call(obj_rtf_text, c(list(text), text_attr, text_fixed))
    attr(text, "text_indent_reference") <- text_indent_reference

    return(text)
  }

  if (is.null(text_attr$text_justification)) {
    text_attr$text_justification <- unlist(lapply(n_col, function(n) {
      if (n == 1) default_justification else c("l", rep("c", n - 2), "r")
    }))
  }

  # Assign attributes to cells from left to right and by line
  line <- rep(seq_along(cells), n_col)
  n_valid <- unique(c(1, if (length(unique(n_col)) == 1) n_col[1], length(line)))

  for (name in names(Filter(Negate(is.null), text_attr))) {
    x <- text_attr[[name]]
    if (!is.null(dim(x))) x <- t(x)
    if (!length(x) %in% n_valid) {
      stop("The length of `", name, "` must be ", paste(n_valid, collapse = " or "))
    }
    text_attr[[name]] <- split(rep_len(x, length(line)), line)
  }

  # One table row for each line
  rows <- lapply(seq_along(cells), function(i) {
    row_attr <- lapply(text_attr, function(x) x[[i]])
    text <- do.call(obj_rtf_text, c(list(matrix(cells[[i]], nrow = 1)), row_attr, text_fixed))
    row <- obj_rtf_border(text, border_left = "", border_right = "", border_first = "", border_last = "")

    # No cell padding, so that text is aligned with paragraphs
    attr(row, "cell_height") <- 0
    attr(row, "use_color") <- attr(text, "use_color")
    attr(row, "col_rel_width") <- if (n_col[i] == 1) 1 else col_rel_width %||% rep(1, n_col[i])
    row
  })

  attr(rows, "use_color") <- any(vapply(rows, attr, logical(1), "use_color"))
  attr(rows, "text_indent_reference") <- text_indent_reference
  rows
}
