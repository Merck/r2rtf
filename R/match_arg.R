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

#' Argument Verification Using Exact Matching
#'
#' Similar to `match.arg()`, match_arg matches `arg` against a table of candidate values as specified by `choices`.
#' Unlike `match.arg()`, abbreviations are not accepted.
#'
#' @details This function resolves errors from `match.arg()` with '' as arg input.
#' @inheritParams base::match.arg
#' @param name The name of the argument that is displayed in the error message.
#' @param valid A description of the valid values that is displayed in the error message.
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Convert arg and choices inputs from numeric to characters.
#'    \item Input choices imputation if it is missing.
#'    \item Input arg imputation if it is NULL.
#'    \item Input several.ok check for arg length.
#'    \item Compare arg with choices values and report error message if it does not match.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @return The matched elements of arg or in case of match failure a detailed error message
#'
#' @examples
#' \dontrun{
#' match_arg(arg = c(2, 1), choices = c(4, 3, 1, 2), several.ok = TRUE)
#' match_arg(arg = c("c", "b"), choices = c("a", "b", "c", "d"), several.ok = TRUE)
#' }
#'
#' @noRd
match_arg <- function(arg, choices, several.ok = FALSE,
                      name = paste(deparse(substitute(arg)), collapse = " "),
                      valid = NULL) {
  force(name)
  value <- arg # As given, for the error message

  # following code are from match.arg with minor updates

  # update to enable arg and choices to accept numeric and character vectors
  if ("numeric" %in% class(arg)) {
    arg <- as.character(arg)
  }

  if (class(choices) == c("numeric")) {
    choices <- as.character(choices)
  }

  if (missing(choices)) {
    formal.args <- formals(sys.function(sysP <- sys.parent()))
    choices <- eval(formal.args[[as.character(substitute(arg))]],
      envir = sys.frame(sysP)
    )
  }
  if (is.null(arg) | length(arg) == 0L) {
    return(choices[1L])
  }

  if (!several.ok) {
    if (identical(arg, choices)) {
      return(arg[1L])
    }
    if (length(arg) > 1L) {
      stop("`", name, "` must be of length 1", call. = FALSE)
    }
  }

  # Exact matching, because the callers use the value as typed
  i <- match(arg, choices, nomatch = 0L)
  if (any(i == 0L)) {
    if (is.null(valid)) {
      valid <- paste("one of", show_values(choices, max = 20))
    }
    stop("`", name, "` must be ", valid, "; got ", show_values(unique(value[i == 0L])), call. = FALSE)
  }

  choices[i]
}

#' Show values in an error message
#'
#' @param x A vector of values.
#' @param max The number of values to show.
#'
#' @noRd
show_values <- function(x, max = 5) {
  n <- length(x)
  x <- utils::head(as.vector(x), max)
  if (is.character(x)) x <- ifelse(is.na(x), "NA", paste0("\"", x, "\""))
  paste0(paste(x, collapse = ", "), if (n > max) ", ...")
}

#' Check that values are names of colors
#'
#' @param arg An argument to be checked.
#' @param name The name of the argument that is displayed in the error message.
#'
#' @noRd
match_color <- function(arg, name = deparse(substitute(arg))) {
  # An empty string is no color, for example for some cells of a column
  match_arg(arg, c(grDevices::colors(), ""),
    several.ok = TRUE, name = name,
    valid = "a color name in `grDevices::colors()`, or \"\" for no color"
  )
}

#' Check that values are columns of a table
#'
#' @param arg An argument to be checked.
#' @param tbl A data frame.
#' @param name The name of the argument that is displayed in the error message.
#'
#' @noRd
check_columns <- function(arg, tbl, name = deparse(substitute(arg))) {
  force(name)
  if (!is.null(arg) && length(arg) == 0) {
    stop("`", name, "` must be NULL, or name columns of `tbl`; got length 0", call. = FALSE)
  }
  missing_columns <- setdiff(arg, names(tbl))
  if (length(missing_columns) > 0) {
    stop("`", name, "` must name columns of `tbl`; not found: ",
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }
}
