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


#' Resolve Attributes that Depend on Other Components
#'
#' The functions that add a component, such as `rtf_title()`, can be called before
#' or after `rtf_page()`. This function is called at the start of the encoding, when
#' all components are known, so the output does not depend on the order of the calls.
#'
#' @param tbl A data frame.
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Update the attributes that depend on the values of the table, if values were changed after \code{rtf_body()}.
#'    \item Update the space beside the table in the indentation of page headers, page footers, titles, sublines, footnotes, and sources.
#'    \item Remove the automatic column header if there is a header from `rtf_colheader()`.
#'    \item Use the column widths of the body for column headers without widths.
#'    \item Set the page attribute use_color to TRUE if a component or its text has a color.
#'    \item Use the page attribute use_i18n for all components.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @noRd
resolve_attributes <- function(tbl) {
  tbl <- update_changed_value(tbl)

  for (name in c("rtf_page_header", "rtf_page_footer", "rtf_title", "rtf_subline", "rtf_footnote", "rtf_source")) {
    if (!is.null(attr(attr(tbl, name), "text_indent_reference"))) {
      attr(tbl, name) <- update_indent_space(attr(tbl, name), tbl)
    }
  }

  attr(tbl, "rtf_colheader") <- resolve_colheader(tbl)

  if (uses_color(tbl)) {
    attr(tbl, "page")$use_color <- TRUE
  }

  use_i18n <- attr(tbl, "page")$use_i18n %||% FALSE
  components <- c(
    "rtf_page_header", "rtf_page_footer", "rtf_title", "rtf_subline",
    "rtf_by_subline_row", "rtf_footnote", "rtf_source"
  )
  for (name in components) {
    if (!is.null(attr(tbl, name))) attr(attr(tbl, name), "use_i18n") <- use_i18n
  }
  for (i in seq_along(attr(tbl, "rtf_colheader"))) {
    attr(attr(tbl, "rtf_colheader")[[i]], "use_i18n") <- use_i18n
  }

  # The tables of page_by have a copy of the page attributes
  if (!is.null(attr(tbl, "rtf_pageby_table"))) {
    attr(attr(tbl, "rtf_pageby_table"), "page")$use_i18n <- use_i18n
  }
  for (i in seq_along(attr(tbl, "rtf_pageby_row"))) {
    attr(attr(tbl, "rtf_pageby_row")[[i]], "page")$use_i18n <- use_i18n
  }

  tbl
}

#' Update a Table with Values that Were Changed after `rtf_body()`
#'
#' `rtf_body()` measures the text, and copies the values for `page_by` and `subline_by`. If values
#' were changed after it, for example with `tbl$n[1] <- "11 (*)"`, these attributes are created again,
#' so the output is that of a table that has the values from the start. All other tables stay as they are.
#'
#' @param tbl A data frame.
#'
#' @noRd
update_changed_value <- function(tbl) {
  original <- attr(tbl, "rtf_body_value")
  # Figures, tables of an earlier version of r2rtf, and tables without rows have nothing to update
  if (is.null(original) || nrow(tbl) == 0 || identical(body_value(tbl), original$value)) {
    return(tbl)
  }

  pageby <- attr(tbl, "rtf_pageby")
  subline_by <- attr(tbl, "rtf_by_subline")$by_var
  group_by <- intersect(attr(tbl, "rtf_groupby"), names(tbl))
  pageby_row <- pageby$pageby_row %||% "column"

  check_column_type(tbl)
  tbl <- as_utf8(tbl)
  tbl <- restore_repeated_value(tbl, original, group_by = group_by, by = c(subline_by, pageby$by_var))
  tryCatch(
    check_by_value(tbl,
      subline_by = subline_by, page_by = pageby$by_var, group_by = group_by, pageby_row = pageby_row
    ),
    error = function(e) {
      stop(conditionMessage(e), ". The values were changed after `rtf_body()`; change them before `rtf_body()`", call. = FALSE)
    }
  )
  for (i in seq_len(ncol(tbl))) tbl[[i]] <- as.character(tbl[[i]])

  attr(tbl, "strwidth") <- rtf_strwidth(tbl)
  updated <- add_by_attributes(tbl,
    subline_by = subline_by,
    page_by = pageby$by_var,
    new_page = pageby$new_page,
    pageby_header = pageby$pageby_header,
    pageby_row = pageby_row,
    rows_per_page = original$rows_per_page
  )
  keep_copy_format(updated, tbl)
}

#' Restore Repeated Values of `group_by` that Were Removed after `rtf_body()`
#'
#' A repeated value is not displayed, so some users remove it from the table. It is still necessary to find
#' the groups. If the rows have another order now, a removed value is the value of the same row in
#' `rtf_body()`. If a `group_by` column has other changes too, the user has new groups for the rows in their
#' present order. Then, and if the rows have the same order, a removed value gets the value above it in its
#' group. Values that were empty in `rtf_body()` are values of their own, and stay empty.
#'
#' @param tbl A data frame.
#' @param original A list with the values, and the names of the columns and rows in `rtf_body()`.
#' @param group_by Columns of `group_by` in `tbl`.
#' @param by Columns of `subline_by` and `page_by`.
#'
#' @noRd
restore_repeated_value <- function(tbl, original, group_by, by) {
  before <- stats::setNames(original$value, original$name)
  row <- find_original_row(tbl, original)
  is_empty <- function(x) is.na(x) | x == ""
  group_of <- function(i) as.integer(group_id(before[c(by, group_by[1:i])], page_by = by))

  # Only repeated values were removed: the other values are those of the same rows, and the first row of
  # each group has its value, in the order of `rtf_body()` or in the present order
  is_only_removed <- function(i) {
    value <- as.character(tbl[[group_by[i]]])
    moved <- before[[group_by[i]]][row]
    kept <- !is_empty(value)
    has_first <- function(is_first) all(kept[is_first] | is_empty(moved[is_first]))
    !any(kept & is_empty(moved)) && all(value[kept] == moved[kept]) &&
      (has_first(!duplicated(group_of(i))[row]) || has_first(!duplicated(group_of(i)[row])))
  }
  use_same_row <- is.unsorted(row) && all(vapply(seq_along(group_by), is_only_removed, NA))
  if (!use_same_row) row <- seq_len(nrow(tbl))

  for (i in seq_along(group_by)) {
    name <- group_by[i]
    value <- as.character(tbl[[name]])
    group <- group_of(i)[row]
    was_empty <- is_empty(before[[name]][row])
    if (use_same_row) {
      removed <- is_empty(value) & !was_empty
      value[removed] <- before[[name]][row][removed]
    } else {
      # Position of the last value with text, up to each value
      above <- cummax(ifelse(is_empty(value), 0, seq_along(value)))
      removed <- which(is_empty(value) & !was_empty & above > 0)
      removed <- removed[group[above[removed]] == group[removed]]
      value[removed] <- value[above[removed]]
    }

    # NA can be replaced with "" if repeated values are removed
    empty <- which(was_empty & is_empty(value))
    value[empty] <- value[empty][match(group[empty], group[empty])]
    tbl[[name]] <- value
  }
  tbl
}

# Row of each row of a table in `rtf_body()`. The rows can have another order, or new row names
find_original_row <- function(tbl, original) {
  same <- seq_len(nrow(tbl))
  row <- match(rownames(tbl), original$row)
  if (anyNA(row) || !is.unsorted(row)) {
    return(same)
  }
  if (!identical(rownames(tbl), as.character(same))) {
    return(row)
  }

  # 1, 2, 3, ... can be new names if the rows had another order before `rtf_body()`
  n_same <- function(row) sum(unlist(lapply(original$value, `[`, row)) == unlist(body_value(tbl)), na.rm = TRUE)
  if (n_same(row) > n_same(same)) row else same
}

#' Keep the Attributes of the Copies If the Groups Are the Same
#'
#' The copies for `page_by` and `subline_by` can have formats that were changed after `rtf_body()`.
#'
#' @param tbl A data frame with new copies.
#' @param original The data frame with the copies of `rtf_body()`.
#'
#' @noRd
keep_copy_format <- function(tbl, original) {
  same_group <- function(name) {
    identical(as.integer(attr(tbl, name)$id), as.integer(attr(original, name)$id))
  }
  # With pageby_row = "first_row", the groups can be the same if other rows are the labels
  label_row <- function(tbl) lapply(attr(tbl, "rtf_pageby_row"), attr, "record")
  if (!same_group("rtf_pageby") || !same_group("rtf_by_subline") || !identical(label_row(tbl), label_row(original))) {
    return(tbl)
  }

  update <- function(new, old) {
    if (is.null(new) || !identical(dim(new), dim(old)) || !identical(attr(new, "row"), attr(old, "row"))) {
      return(new)
    }
    for (i in seq_along(new)) old[[i]] <- new[[i]]
    for (name in c("strwidth", "label")) attr(old, name) <- attr(new, name)
    old
  }
  for (name in c("rtf_by_subline_row", "rtf_pageby_table")) {
    attr(tbl, name) <- update(attr(tbl, name), attr(original, name))
  }
  for (name in names(attr(tbl, "rtf_pageby_row"))) {
    attr(tbl, "rtf_pageby_row")[[name]] <- update(
      attr(tbl, "rtf_pageby_row")[[name]], attr(original, "rtf_pageby_row")[[name]]
    )
  }
  tbl
}

#' Record the Reference of the Indentation
#'
#' @param text A text object.
#' @param tbl A data frame.
#' @param text_indent_reference The reference point of the indentation.
#'
#' @noRd
set_indent_reference <- function(text, tbl, text_indent_reference) {
  attr(text, "text_indent_reference") <- text_indent_reference
  attr(text, "text_indent_space") <- 0
  update_indent_space(text, tbl)
}

#' Update the Space Beside the Table in the Indentation
#'
#' The space is added on the side of the page that a line of text is aligned with.
#'
#' @inheritParams set_indent_reference
#'
#' @noRd
update_indent_space <- function(text, tbl) {
  space <- footnote_source_space(tbl, attr(text, "text_indent_reference"))
  change <- space - attr(text, "text_indent_space")

  left <- attr(text, "text_justification") == "l"
  right <- attr(text, "text_justification") == "r"
  attr(text, "text_indent_left")[left] <- attr(text, "text_indent_left")[left] + change
  attr(text, "text_indent_right")[right] <- attr(text, "text_indent_right")[right] + change
  attr(text, "text_indent_space") <- space
  text
}

#' Column Headers to be Displayed, with Their Column Widths
#'
#' @param tbl A data frame.
#'
#' @noRd
resolve_colheader <- function(tbl) {
  colheader <- attr(tbl, "rtf_colheader")
  colheader <- remove_automatic_colheader(colheader) %||% colheader

  # Columns of page_by and subline_by are not displayed
  hidden <- c(attr(tbl, "rtf_pageby")$by_var, attr(tbl, "rtf_by_subline")$by_var)
  width <- attr(tbl, "col_rel_width")[!names(tbl) %in% hidden]
  for (i in seq_along(colheader)) {
    if (isTRUE(attr(colheader[[i]], "default_width")) && ncol(colheader[[i]]) == length(width)) {
      attr(colheader[[i]], "col_rel_width") <- width
    }
  }
  colheader
}

# rtf_body() creates a header with the names of the columns. NULL if there is no other header
remove_automatic_colheader <- function(colheader) {
  is_automatic <- vapply(colheader, function(x) isTRUE(attr(x, "automatic")), logical(1))
  if (!all(is_automatic)) colheader[!is_automatic]
}

#' Check if Any Component of a Table Uses a Color
#'
#' @param tbl A data frame.
#'
#' @noRd
uses_color <- function(tbl) {
  color <- c(
    "text_color", "text_background_color",
    "border_color_left", "border_color_right", "border_color_top", "border_color_bottom",
    "border_color_first", "border_color_last"
  )
  color <- unlist(lapply(text_parts(tbl), function(x) attributes(x)[color]))
  # The border below the column header of a table without rows
  color <- c(color, attr(tbl, "border_no_row")$color_last)

  !all(color %in% c("black", "")) ||
    has_control_word(tbl, "\\\\(cf|cb|chcbpat|chcfpat|highlight)0*[1-9]")
}

# All parts of a table with text
text_parts <- function(tbl) {
  c(
    list(tbl),
    attr(tbl, "rtf_colheader"),
    lapply(
      c("rtf_page_header", "rtf_page_footer", "rtf_title", "rtf_subline", "rtf_footnote", "rtf_source"),
      function(x) attr(tbl, x)
    )
  )
}

# Check if the text of a table has an RTF control word, for example of `rtf_rich_text()`
has_control_word <- function(tbl, pattern) {
  # The data of a figure is not text
  is_text <- function(x) is.data.frame(x) || is.character(x)
  text <- unlist(Filter(is_text, text_parts(tbl)), use.names = FALSE)
  text <- text[grepl("\\", text, fixed = TRUE)]
  any(grepl(pattern, mask_backslash(text), perl = TRUE))
}
