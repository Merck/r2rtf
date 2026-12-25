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

#' Check Argument Types, Length or Dimension
#'
#' @param arg An argument to be checked.
#' @param type A character vector of candidate argument type.
#' @param length A numeric value of argument length or NULL
#' @param dim A numeric vector of argument dimension or NULL.
#' @param name The name of the argument that is displayed in the error message.
#'
#' @details if `type`, `length` or `dim` is NULL, the corresponding check will not be executed.
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Check if arg is NULL.
#'    \item Extract the type, length and dim information from arg.
#'    \item Compare with target values and report error message if it does not match.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @return Check failure detailed error message
#'
#' @examples
#' tbl <- as.data.frame(matrix(1:9, nrow = 3))
#' check_args(arg = tbl, type = c("data.frame"))
#'
#' vec <- c("a", "b", "c")
#' try(check_args(arg = vec, type = c("character"), length = c(2, 4)))
#'
#' @noRd
check_args <- function(arg, type, length = NULL, dim = NULL,
                       name = paste(deparse(substitute(arg)), collapse = " ")) {
  force(arg)
  force(name)

  if (is.null(arg)) {
    return(NULL)
  }

  if (any(class(arg) %in% "matrix")) arg <- as.vector(arg)

  check <- list()
  message <- list()

  if (!is.null(type)) {
    check[["type"]] <- any(class(arg) %in% type) & (!is.null(class(arg)))
    message[["type"]] <- paste0("The argument type did not match: ", paste(type, collapse = "/"), "; got ", class(arg)[1])
    if (is.atomic(arg)) {
      message[["type"]] <- paste(message[["type"]], show_values(arg))
    }
  }

  if (!is.null(length)) {
    check[["length"]] <- all(length(arg) %in% length) & (!is.null(length(arg)))
    message[["length"]] <- paste0("The argument length is not ", paste(length, collapse = ", "), "; got ", length(arg))
  }

  if (!is.null(dim)) {
    check[["dim"]] <- all(dim(arg) == dim) & (!is.null(dim(arg)))
    message[["dim"]] <- paste("The argument dimension is not", paste(dim, collapse = ","))
  }

  check <- unlist(check)
  message <- unlist(message)

  if (!all(unlist(check))) {
    stop(paste0("`", name, "`: ", message[!check], collapse = "\n"), call. = FALSE)
  } else {
    return(NULL)
  }
}

#' Check the Line Space
#'
#' @param text_space The line space.
#' @param several.ok A logical value to accept more than one value.
#'
#' @noRd
check_text_space <- function(text_space, several.ok = FALSE) {
  valid <- spacing()$type
  if (length(text_space) != 1 && !several.ok) {
    stop("`text_space` must have length 1; got length ", length(text_space), call. = FALSE)
  }
  if (!is.numeric(text_space) || !all(text_space %in% valid)) {
    stop("`text_space` must be one of ", paste(valid, collapse = ", "),
      "; got ", paste(text_space, collapse = ", "),
      call. = FALSE
    )
  }
}

#' Check the Number of Values of an Attribute
#'
#' An attribute of a table has one value, one value for each column, or one value for each
#' cell. The values of a vector are in the order of the rows. All other attributes have one
#' value, or one value for each unit, such as a line of text.
#'
#' @param arg An argument to be checked.
#' @param x A table, or a vector such as the lines of a text.
#' @param unit What one value belongs to.
#' @param name The name of the argument that is displayed in the error message.
#'
#' @noRd
check_size <- function(arg, x, unit = if (is.null(dim(x))) "line of text" else "column",
                       name = deparse(substitute(arg))) {
  force(name)
  # An empty text has no lines, so its attributes can have any length. See `text_value()`
  if (is.null(arg) || length(arg) == 1 || identical(as.vector(x), "")) {
    return(NULL)
  }

  n_row <- NROW(x)
  n <- if (unit == "column") ncol(x) else n_row
  valid <- length(arg) == n
  if (unit == "column") {
    valid <- if (is.null(dim(arg))) {
      length(arg) %in% c(n, n_row * n)
    } else {
      ncol(arg) == n && nrow(arg) %in% c(1, n_row)
    }
  }

  if (!valid) {
    stop("`", name, "` must have length 1",
      if (n > 1) paste0(" or ", n, " (one value for each ", unit, ")"),
      if (unit == "column" && n_row > 1) paste0(", or one value for each cell (", n_row, " x ", n, ")"),
      "; got ",
      if (is.null(dim(arg))) paste("length", length(arg)) else paste("a", paste(dim(arg), collapse = " x "), "matrix"),
      call. = FALSE
    )
  }
}

#' Expand an Attribute of a Table to a Matrix with One Value for Each Cell
#'
#' @param x An attribute that is checked by `check_size()`.
#' @param n_row,n_col The dimension of the table.
#'
#' @noRd
as_cell_matrix <- function(x, n_row, n_col) {
  if (is.null(x) || identical(dim(x), c(n_row, n_col))) {
    return(x)
  }
  # A table without rows has attributes without values
  if (n_row == 0) x <- x[0]
  matrix(x, nrow = n_row, ncol = n_col, byrow = TRUE)
}

#' Check the Number of Lines of the Rows
#'
#' @param cell_nrow The value of the argument `cell_nrow`.
#' @param n_row The number of rows.
#'
#' @noRd
check_cell_nrow <- function(cell_nrow, n_row = 1) {
  check_args(cell_nrow, type = c("integer", "numeric"))
  if (!all(is.finite(cell_nrow) & cell_nrow >= 1 & cell_nrow %% 1 == 0)) {
    stop("`cell_nrow` must be a positive whole number", call. = FALSE)
  }
  check_size(cell_nrow, numeric(n_row), unit = "row")
}

# The values of an attribute for the lines of a text. An empty text has the first value
text_value <- function(x, text) {
  if (length(x) > 1 && identical(as.vector(text), "")) x[1] else x
}

# Check that a number is not missing, because it is written in the RTF code
check_missing <- function(arg, name = deparse(substitute(arg))) {
  if (anyNA(arg)) stop("`", name, "` has missing values", call. = FALSE)
}

#' Check that an Argument is Not `NULL`, and Has No Missing Values
#'
#' @param arg An argument to be checked.
#' @param name The name of the argument in the error message.
#'
#' @noRd
check_value <- function(arg, name = deparse(substitute(arg))) {
  force(name)
  check_not_null(arg, name)
  check_missing(arg, name)
}

check_not_null <- function(arg, name = deparse(substitute(arg))) {
  if (is.null(arg)) stop("`", name, "` can not be NULL", call. = FALSE)
}

#' Check that a Number Can Be Written in the RTF Code
#'
#' `NULL`, missing values, and infinite numbers are always an error.
#'
#' @param arg An argument to be checked. Its type is checked by `check_args()`.
#' @param limit The numbers that are accepted: `"positive"`, `"zero"` for 0 and positive
#'   numbers, or `"finite"` for all numbers.
#' @param name The name of the argument in the error message.
#'
#' @noRd
check_number <- function(arg, limit = "positive", name = deparse(substitute(arg))) {
  force(name)
  check_value(arg, name)

  valid <- is.finite(arg) & switch(limit,
    positive = arg > 0,
    zero = arg >= 0,
    finite = TRUE
  )
  if (!all(valid)) {
    type <- switch(limit,
      positive = "a positive number",
      zero = "0 or a positive number",
      finite = "a finite number"
    )
    stop("`", name, "` must be ", type, "; got ", show_values(unique(arg[!valid])), call. = FALSE)
  }
}

#' Check a Text Format
#'
#' @param format A character vector. Each value has the letters of the formats, such as `"bi"`.
#' @param name The name of the argument in the error message.
#'
#' @noRd
check_format <- function(format, name = deparse(substitute(format))) {
  force(name)
  type <- font_format()$type
  valid <- vapply(strsplit(as.character(format), ""), function(x) all(x %in% type), logical(1))
  if (!all(valid)) {
    stop("`", name, "` must be one of ", show_values(type, max = 20),
      ", or several of these letters; got ", show_values(unique(format[!valid])),
      call. = FALSE
    )
  }
}

#' Check that All Columns of a Table Can Be Displayed as Text
#'
#' `as.character()` has one value for each row of an atomic vector. For a list, the values are
#' R code, and for a data frame, there is one value for each of its columns.
#'
#' @param tbl A data frame.
#'
#' @noRd
check_column_type <- function(tbl) {
  type <- vapply(tbl, function(x) {
    if (is.data.frame(x)) {
      return("a data frame")
    }
    # Lists and matrices that have one text for each value: date-times, version numbers, dates of the
    # package clock, and survival times
    if (inherits(x, c("POSIXlt", "numeric_version", "vctrs_rcrd", "Surv"))) {
      return("")
    }
    # A matrix with one column also has one value for each row, for example from scale()
    if (length(dim(x)) > 1 && prod(dim(x)[-1]) != 1) {
      return(if (is.matrix(x)) "a matrix" else "an array")
    }
    if (is.atomic(x)) {
      return("")
    }
    if (is.list(x)) "a list" else paste("of the type", typeof(x))
  }, character(1))

  invalid <- which(type != "")
  if (length(invalid) > 0) {
    stop(
      paste0("Column `", names(tbl)[invalid], "` of `tbl` is ", type[invalid],
        ", which can not be displayed. Convert the column to text first",
        collapse = "\n"
      ),
      call. = FALSE
    )
  }
}
