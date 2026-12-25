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

#' Render to RTF Encoding
#'
#' This function extracts table/figure attributes and render to RTF encoding that is ready to save
#'     to an RTF file.
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Input check for doc_type ("table" or "figure").
#'    \item Input check for title, footnote and source position ("all", "first" or "last").
#'    \item If doc_type is "table" and tbl is NULL then return an empty document with a warning.
#'    \item If doc_type is "table" and class is data.frame then run \code{rtf_encode_table(tbl)}.
#'    \item If doc_type is "table" and class is list then run \code{rtf_encode_list(tbl)}.
#'    \item If doc_type is "figure" then run \code{rtf_encode_figure(tbl)}.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @name rtf_encode
#' @param tbl A data frame for table, a list of data frames for tables below each other, or a list of
#'   binary string for figure. In a list of data frames, a table without title and subline has those of the table
#'   before it. The title and subline are displayed in each page, and above each table with a different title or
#'   subline. `NULL` as a table gives an empty document, with a warning.
#' @param doc_type The doc_type of input, default is table.
#' @param page_title A character of title displaying location.
#'                   Possible values are "first", "last" and "all".
#' @param page_footnote A character of footnote displaying location.
#'                   Possible values are "first", "last" and "all".
#' @param page_source A character of data source displaying location.
#'                   Possible values are "first", "last" and "all".
#' @param verbose a boolean value to return more details of RTF encoding.
#'
#' @return A list of character strings with RTF code: `start`, `body`, and `end`. For a table with
#'   `verbose = TRUE`, the list has more items for the parts of the document.
#'
#' @examples
#'
#' library(dplyr) # required to run examples
#'
#' # Example 1
#' head(iris) %>%
#'   rtf_body() %>%
#'   rtf_encode() %>%
#'   write_rtf(file = file.path(tempdir(), "table1.rtf"))
#'
#' # Example 2
#' \dontrun{
#' library(dplyr) # required to run examples
#' file <- file.path(tempdir(), "figure1.png")
#' png(file)
#' plot(1:10)
#' dev.off()
#'
#' # Read in PNG file in binary format
#' rtf_read_figure(file) %>%
#'   rtf_figure() %>%
#'   rtf_encode(doc_type = "figure") %>%
#'   write_rtf(file = file.path(tempdir(), "figure1.rtf"))
#' }
#' # Example 3
#'
#' ## convert tbl_1 to the table body. Add title, subtitle, two table
#' ## headers, and footnotes to the table body.
#' data(r2rtf_tbl2)
#' ## convert r2rtf_tbl2 to the table body. Add a table column header to table body.
#' t2 <- r2rtf_tbl2 %>%
#'   rtf_colheader(
#'     colheader = "Pairwise Comparison |
#'                    Difference in LS Mean(95% CI)\\dagger | p-Value",
#'     text_justification = c("l", "c", "c")
#'   ) %>%
#'   rtf_body(
#'     col_rel_width = c(8, 7, 5),
#'     text_justification = c("l", "c", "c")
#'   )
#' # concatenate a list of table and save to an RTF file
#' t2 %>%
#'   rtf_encode() %>%
#'   write_rtf(file.path(tempdir(), "table2.rtf"))
#' @rdname rtf_encode
#'
#' @export
rtf_encode <- function(tbl,
                       doc_type = "table",
                       page_title = "all",
                       page_footnote = "last",
                       page_source = "last",
                       verbose = FALSE) {
  match_arg(doc_type, c("table", "figure"))
  match_arg(page_title, c("all", "first", "last"))
  match_arg(page_footnote, c("all", "first", "last"))
  match_arg(page_source, c("all", "first", "last"))

  # match_arg() accepts NULL, and other values without the length 1
  for (arg in c("doc_type", "page_title", "page_footnote", "page_source")) {
    value <- get(arg, inherits = FALSE)
    check_not_null(value, name = arg)
    check_args(value, type = NULL, length = 1, name = arg)
  }
  check_value(verbose)

  if (doc_type == "table") {
    # Before r2rtf 1.4.0, this wrote an empty file. The tests of metalite.ae need the file. Without a
    # font table, assemble_rtf() does not accept it
    if (is.null(tbl)) {
      warning("`tbl` is NULL, so the RTF document is empty. Is the name of the table correct?", call. = FALSE)
      return(list(start = as_rtf_init(), body = "", end = as_rtf_end()))
    }

    if (!is.null(attr(tbl, "fig_format"))) {
      stop("`tbl` is a figure; use `doc_type = \"figure\"`", call. = FALSE)
    }

    if (any(class(tbl) %in% "list")) {
      if (length(tbl) == 0 || !all(vapply(tbl, is.data.frame, logical(1)))) {
        stop("`tbl` must be a data frame, or a list of data frames", call. = FALSE)
      }
      tbl <- lapply(tbl, remove_tibble_class)
      for (i in seq_along(tbl)) check_table_body(tbl[[i]], paste0("tbl[[", i, "]]"))
      tbl <- remove_empty_table(share_page_area(tbl))
      # A list with one table is the same as the table
      if (length(tbl) == 1) {
        return(rtf_encode(tbl[[1]],
          page_title = page_title, page_footnote = page_footnote, page_source = page_source,
          verbose = verbose
        ))
      }
      for (i in seq_along(tbl)) {
        tbl[[i]] <- remove_empty_footnote(tbl[[i]])
        attr(tbl[[i]], "page")$page_title <- page_title
        attr(tbl[[i]], "page")$page_footnote <- page_footnote
        attr(tbl[[i]], "page")$page_source <- page_source
      }
      return(rtf_encode_list(tbl))
    }

    if (any(class(tbl) %in% "data.frame")) {
      tbl <- remove_tibble_class(tbl)
      check_table_body(tbl, "tbl")
      tbl <- remove_empty_footnote(tbl)
      attr(tbl, "page")$page_title <- page_title
      attr(tbl, "page")$page_footnote <- page_footnote
      attr(tbl, "page")$page_source <- page_source

      return(rtf_encode_table(tbl, verbose = verbose))
    }
  }

  if (doc_type == "figure") {
    if (is.data.frame(tbl) || (is.list(tbl) && any(vapply(tbl, is.data.frame, logical(1))))) {
      stop("`tbl` is a table; use `doc_type = \"table\"`", call. = FALSE)
    }
    if (is.null(attr(tbl, "fig_format")) || is.null(attr(tbl, "fig_width"))) {
      stop("`tbl` is not a figure; call `rtf_read_figure()` and `rtf_figure()` before `rtf_encode()`", call. = FALSE)
    }

    tbl <- remove_empty_footnote(tbl)
    attr(tbl, "page")$page_title <- page_title
    attr(tbl, "page")$page_footnote <- page_footnote
    attr(tbl, "page")$page_source <- page_source
    return(rtf_encode_figure(tbl))
  }

  stop("`tbl` must be a data frame, or a list of data frames; got ", class(tbl)[1], call. = FALSE)
}

#' Check that a table has the attributes of rtf_body()
#'
#' The attributes have a value for each cell. A table that has lost all rows is displayed without rows.
#'
#' @param tbl A data frame.
#' @param name The name of the table that is displayed in the error message.
#'
#' @noRd
check_table_body <- function(tbl, name) {
  if (is.null(attr(tbl, "col_rel_width"))) {
    stop("`", name, "` has no table body; call `rtf_body()` before `rtf_encode()`", call. = FALSE)
  }

  n <- c(rows = nrow(tbl), columns = ncol(tbl))
  n_body <- dim(attr(tbl, "text_font"))
  changed <- which(n != n_body & c(n[["rows"]] > 0, TRUE))
  if (length(changed) > 0) {
    i <- changed[1]
    stop("The number of ", names(n)[i], " of `", name, "` was ", n_body[i], " in `rtf_body()`, and is ", n[i], " now. ",
      "Add or remove rows and columns before `rtf_body()`",
      call. = FALSE
    )
  }

  # The column header, the widths, and the formats have the order of rtf_body()
  name_body <- attr(tbl, "rtf_body_value")$name
  if (!is.null(name_body) && !identical(names(tbl), name_body) && identical(sort(names(tbl)), sort(name_body))) {
    stop("The columns of `", name, "` have another order than in `rtf_body()`. Change the order before `rtf_body()`",
      call. = FALSE
    )
  }
}

#' Remove a footnote or source without text
#'
#' An empty string is the default value of `rtf_footnote()` and `rtf_source()`. It would add an
#' empty row to the table, or an empty paragraph.
#'
#' @param tbl A data frame.
#'
#' @noRd
remove_empty_footnote <- function(tbl) {
  for (name in c("rtf_footnote", "rtf_source")) {
    if (identical(as.vector(attr(tbl, name)), "")) attr(tbl, name) <- NULL
  }
  tbl
}
