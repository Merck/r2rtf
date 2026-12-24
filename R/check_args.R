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

#' Check the Line Space of a Table
#'
#' @param text_space The line space.
#'
#' @noRd
check_text_space <- function(text_space) {
  valid <- spacing()$type
  if (!is.numeric(text_space) || length(text_space) != 1 || !text_space %in% valid) {
    stop("`text_space` must be one of ", paste(valid, collapse = ", "),
      "; got ", paste(text_space, collapse = ", "),
      call. = FALSE
    )
  }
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
  if (!is.null(cell_nrow) && !length(cell_nrow) %in% c(1, n_row)) {
    stop("`cell_nrow` must have length 1", if (n_row > 1) paste0(" or ", n_row, " (one value for each row)"),
      "; got length ", length(cell_nrow),
      call. = FALSE
    )
  }
}
