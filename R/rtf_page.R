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
#' @param text A character vector with one line for each element. Use `"|"` to separate a line
#'   into columns, e.g. `"left | right"`. See Details.
#' @param col_rel_width Relative width of the columns in a vector, e.g. `c(2, 1)` refers to 2:1.
#'   Default is `NULL` for equal column width.
#' @param text_justification Justification type for text. Default is `NULL` to align columns by
#'   position: left in the first column, right in the last column, and center in between.
#'   A line without `"|"` is right aligned by default.
#'   All possible input can be found in `r2rtf:::justification()$type`.
#' @inheritParams rtf_footnote
#'
#' @details
#' Each element of `text` is displayed on its own line. If any line contains `"|"`, `text` is
#' displayed in a borderless table with one row for each line. Lines can have a different number
#' of columns, and a line without `"|"` uses the full width. Use a blank for an empty cell,
#' e.g. `"left | "`.
#'
#' `col_rel_width` applies to all lines with more than one column, so these lines must have the
#' same number of columns if it is provided.
#'
#' With columns, the length of a `text_*` argument must be 1 (all cells), the number of columns if
#' it is the same in all lines (repeated in each line), or the total number of cells (from left to
#' right and by line).
#'
#' Text is displayed between the page margins by default. Use `text_indent_reference = "table"` to
#' align it with the table, whose width is `col_width` in [rtf_page()].
#'
#' Use `"\\'7c"` to display the character `|` in text. `"\\|"` is the double vertical bar symbol,
#' and it does not separate columns.
#'
#' @examples
#' library(dplyr) # required to run examples
#' data(r2rtf_tbl1)
#'
#' # Left and right aligned text on the same line
#' r2rtf_tbl1 %>%
#'   rtf_page_header(text = "Protocol: ABC-123 | Page \\pagenumber of \\pagefield") %>%
#'   attr("rtf_page_header")
#'
#' # Two lines, with more space for the left column
#' r2rtf_tbl1 %>%
#'   rtf_page_header(
#'     text = c(
#'       "Protocol: ABC-123 | Page \\pagenumber of \\pagefield",
#'       "Population: All Participants as Treated | Final"
#'     ),
#'     col_rel_width = c(2, 1)
#'   ) %>%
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
#' @param text A character vector with one line for each element. Use `"|"` to separate a line
#'   into columns, e.g. `"left | right"`. See Details.
#' @param col_rel_width Relative width of the columns in a vector, e.g. `c(2, 1)` refers to 2:1.
#'   Default is `NULL` for equal column width.
#' @param text_justification Justification type for text. Default is `NULL` to align columns by
#'   position: left in the first column, right in the last column, and center in between.
#'   A line without `"|"` is center aligned by default.
#'   All possible input can be found in `r2rtf:::justification()$type`.
#' @inheritParams rtf_footnote
#'
#' @details
#' Each element of `text` is displayed on its own line. If any line contains `"|"`, `text` is
#' displayed in a borderless table with one row for each line. Lines can have a different number
#' of columns, and a line without `"|"` uses the full width. Use a blank for an empty cell,
#' e.g. `"left | "`.
#'
#' `col_rel_width` applies to all lines with more than one column, so these lines must have the
#' same number of columns if it is provided.
#'
#' With columns, the length of a `text_*` argument must be 1 (all cells), the number of columns if
#' it is the same in all lines (repeated in each line), or the total number of cells (from left to
#' right and by line).
#'
#' Text is displayed between the page margins by default. Use `text_indent_reference = "table"` to
#' align it with the table, whose width is `col_width` in [rtf_page()].
#'
#' Use `"\\'7c"` to display the character `|` in text. `"\\|"` is the double vertical bar symbol,
#' and it does not separate columns.
#'
#' @examples
#' library(dplyr) # required to run examples
#' data(r2rtf_tbl1)
#'
#' # Left, center and right aligned text on the same line
#' r2rtf_tbl1 %>%
#'   rtf_page_footer(text = "Program: t-ae.R | Confidential | Draft") %>%
#'   attr("rtf_page_footer")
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
#'    \item Separate each line by "|", except for the double vertical bar symbol.
#'    \item Keep empty cells, including the last one.
#'    \item Remove leading and trailing blanks of each cell if a line has more than one cell.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @return a list with a character vector of cells for each line
#'
#' @noRd
split_page_text <- function(text) {
  # "\\|" is the LaTeX command of the double vertical bar symbol
  symbol <- "\001"
  text <- gsub("\\|", symbol, text, fixed = TRUE)

  # strsplit() drops the last empty string, so add a separator to keep an empty last cell
  cells <- strsplit(paste0(text, "|"), "|", fixed = TRUE)

  lapply(cells, function(x) {
    if (length(x) > 1) x <- trimws(x)
    gsub(symbol, "\\|", x, fixed = TRUE)
  })
}

#' Create an RTF Page Header or Footer Text Object
#'
#' @param text A character vector with one line for each element.
#' @param text_attr A named list of `text_*` arguments in `obj_rtf_text()`.
#' @param default_justification Justification type of a line with one column if
#'   `text_justification` is NULL.
#' @param text_indent_reference The reference of the text position. Accept `table` or `page_margin`.
#' @param col_rel_width Relative width of the columns, or NULL for equal width.
#' @param use_i18n A logical value to enable internationalization fonts.
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Check if text_indent_reference and col_rel_width are valid inputs.
#'    \item Separate each line of text into cells using \code{split_page_text()}.
#'    \item If all lines have one cell, define text attributes using \code{obj_rtf_text()}.
#'    \item Otherwise, define one table row for each line using \code{obj_rtf_text()} and \code{obj_rtf_border()}.
#'    \item If text_justification is NULL, use left, center and right justification by position.
#'    \item Register the use of color and text_indent_reference.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @return the same text with additional attributes if all lines have one cell. Otherwise, a list
#'   with a one-row matrix and additional attributes for each line.
#'
#' @noRd
obj_rtf_page_text <- function(text,
                              text_attr,
                              default_justification,
                              text_indent_reference = "page_margin",
                              col_rel_width = NULL,
                              use_i18n = FALSE) {
  # Check argument type and value
  check_args(text_indent_reference, type = "character", length = 1)
  text_indent_reference <- match_arg(text_indent_reference, c("page_margin", "table"))

  check_args(col_rel_width, type = c("integer", "numeric"))
  if (!is.null(col_rel_width)) {
    if (length(col_rel_width) == 0 || !all(is.finite(col_rel_width) & col_rel_width > 0)) {
      stop("`col_rel_width` must be a vector of positive and finite numbers")
    }
  }

  cells <- if (is.character(text)) split_page_text(text) else list()
  n_col <- lengths(cells)

  if (!is.null(col_rel_width)) {
    n_width <- length(col_rel_width)
    if (!n_width %in% n_col || !all(n_col %in% c(1, n_width))) {
      stop(
        "The length of `col_rel_width` (", n_width, ") must be the number of columns in `text` (",
        paste(unique(n_col), collapse = ", "), "). Use \"|\" to separate columns"
      )
    }
  }

  text_fixed <- list(text_new_page = NULL, text_hyphenation = NULL, use_i18n = use_i18n)

  # Display one paragraph for each line if there is only one column
  if (all(n_col <= 1)) {
    text_attr["text_justification"] <- list(text_attr$text_justification %||% default_justification)

    text <- do.call(obj_rtf_text, c(list(text = text), text_attr, text_fixed))
    attr(text, "text_indent_reference") <- text_indent_reference

    return(text)
  }

  if (is.null(text_attr$text_justification)) {
    text_attr$text_justification <- unlist(lapply(n_col, function(n) {
      if (n == 1) default_justification else c("l", rep("c", n - 2), "r")
    }))
  }

  # Assign attributes to cells from left to right and by line
  n_cell <- sum(n_col)
  line <- rep(seq_along(n_col), n_col)
  n_valid <- unique(c(1, if (length(unique(n_col)) == 1) n_col[1], n_cell))

  for (name in names(text_attr)) {
    x <- text_attr[[name]]
    if (is.null(x)) next
    if (!is.null(dim(x))) x <- as.vector(t(x))

    if (!length(x) %in% n_valid) {
      stop("The length of `", name, "` must be ", paste(n_valid, collapse = " or "))
    }
    text_attr[[name]] <- split(rep_len(x, n_cell), line)
  }

  # Define one table row for each line
  rows <- lapply(seq_along(cells), function(i) {
    row <- do.call(obj_rtf_text, c(
      list(text = matrix(cells[[i]], nrow = 1)),
      lapply(text_attr, function(x) x[[i]]),
      text_fixed
    ))
    use_color <- attr(row, "use_color")

    row <- obj_rtf_border(row, border_left = "", border_right = "", border_first = "", border_last = "")

    # No cell padding, so that text is aligned with paragraphs
    attr(row, "cell_height") <- 0
    attr(row, "use_color") <- use_color
    attr(row, "col_rel_width") <- if (n_col[i] == 1) 1 else col_rel_width %||% rep(1, n_col[i])

    row
  })

  attr(rows, "use_color") <- any(vapply(rows, attr, logical(1), "use_color"))
  attr(rows, "text_indent_reference") <- text_indent_reference

  rows
}
