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

#' @title Calculate Number of Lines of a String Vector
#'
#' @description
#' Calculate number of lines that a string vector (e.g., title, subline, footnote, source) broken to given a specific cell size
#'
#' @param text a vector of string
#' @param strwidth a vector of string width in inches
#' @param size a vector of cell size in inches
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item \code{text} is a vector of string
#'    \item \code{strwidth} is a vector of string width in inches
#'    \item \code{size} is a vector of cell size in inches
#'    \item Return a vector of integer (number of lines)
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @return a vector of integer (number of lines)
#'
#' @examples
#' r2rtf:::rtf_nline_vector(
#'   text = c("title 1", "this is a sentence for title 2"),
#'   strwidth = c(0.4, 2),
#'   size = 0.5
#' )
#'
#' @noRd
rtf_nline_vector <- function(text, strwidth, size) {
  l <- length(text)
  text <- as.character(text)
  strwidth <- rep_len(strwidth, l)
  size <- rep_len(size, l)

  # Many cells have the same text
  value <- paste(text, strwidth, size, sep = "\r")
  first <- which(!duplicated(value))
  index <- match(value, value[first])
  text <- text[first]
  strwidth <- strwidth[first]
  size <- size[first]

  n_row <- rep(1, length(text))
  wrap <- which(strwidth / size > 1)
  n_row[wrap] <- count_line(text[wrap], strwidth[wrap], size[wrap])

  # Each part of a text with line breaks starts a new line
  for (i in which(has_line_break(text))) {
    part <- split_line_break(text[i])
    n_row[i] <- length(part)
    if (isTRUE(strwidth[i] > size[i])) {
      n_row[i] <- sum(count_line(part, part_width(part, strwidth[i]), size[i]))
    }
  }

  n_row[index]
}

# Line breaks in a text are "\n" or the RTF control word "\\line"
line_break <- "\n|\\\\line(?![a-zA-Z]) ?"

has_line_break <- function(text) {
  result <- grepl("\n", text, fixed = TRUE)
  index <- which(!result & grepl("\\line", text, fixed = TRUE))
  result[index] <- grepl(line_break, mask_backslash(text[index]), perl = TRUE)
  result
}

# Two backslashes are displayed as one, so the second one is not part of a control word.
# The replacement has the same number of characters
mask_backslash <- function(text) {
  gsub("\\\\\\\\", "xx", as.character(text))
}

# Lines of one text
split_line_break <- function(text) {
  text <- as.character(text)
  if (is.na(text)) {
    return(text)
  }
  regmatches(text, find_line_break(text), invert = TRUE)[[1]]
}

find_line_break <- function(text) {
  gregexpr(line_break, mask_backslash(text), perl = TRUE)
}

# Width of each line of a text, if the widest line has the width `strwidth`. Chinese,
# Japanese, and Korean characters are about two times as wide as other characters
part_width <- function(part, strwidth) {
  n <- nchar(part) + count_wide(part)
  n / max(1, n) * strwidth
}

# Number of lines of each text. The average width of the characters gives the number of
# characters in a line, and the text is divided like in strwrap()
count_line <- function(text, strwidth, size) {
  # Ignore rounding errors if a text exactly fills a line
  index <- which(strwidth / size - 1e-6 > 1)
  line <- rep(1, length(text))

  width <- floor((nchar(text) + count_wide(text)) / strwidth * size + 1e-6)
  is_divided <- count_character(text, function(x) is_wide(x) | is_halfwidth(x)) > 0
  line[index] <- as.numeric(unlist(Map(function(x, width, is_divided) {
    if (is_divided) count_line_wide(x, width) else max(1, length(strwrap(x, width = width)))
  }, text[index], width[index], is_divided[index])))
  line
}

# Like strwrap(), but a line can also end before and after each wide or half-width
# character. Wide characters count as two characters
count_line_wide <- function(text, width) {
  word <- strsplit(sub("[ \t]$", "", enc2utf8(text)), "[ \t]")[[1]]
  # strwrap() keeps an additional space at the end of a sentence
  is_end <- grepl("[.?!][)\"']?$", word)
  word <- word[nzchar(word) | c(FALSE, is_end[-length(word)])]

  # Parts of each word, with the space after them. A line of strwrap() has fewer characters
  # than its width, but a line can be filled with single characters
  part <- lapply(word, function(x) {
    code <- utf8ToInt(x)
    if (length(code) == 0) {
      return(cbind(length = 0, space = 1, limit = 1))
    }
    single <- is_wide(code) | is_halfwidth(code)
    id <- cumsum(single | c(FALSE, single[-length(code)]))
    length <- as.vector(tapply(1 + is_wide(code), id, sum))
    is_single <- single[!duplicated(id)]
    cbind(length = length, space = c(rep(0, length(length) - 1), 1), limit = 1 - is_single)
  })
  part <- do.call(rbind, part)

  line <- 0
  used <- 0
  for (i in seq_len(nrow(part))) {
    if (used > 0 && used + part[i, "length"] + part[i, "limit"] > width) {
      used <- 0
      if (part[i, "length"] == 0) next
    }
    if (used == 0) line <- line + 1
    used <- used + part[i, "length"] + part[i, "space"]
  }
  max(1, line)
}

# Text that is displayed, without the groups of `rtf_rich_text()` and `rtf_text()`, and
# with the characters of Unicode control words. "\n" is a space if the text is not converted.
# The formats of a group are not used to measure its text
displayed_text <- function(tbl, text = tbl) {
  convert <- attr(tbl, "text_convert")
  if (!is.null(convert) && !all(convert)) {
    if (is.data.frame(text)) text <- as.matrix(text)
    index <- !rep_len(as.vector(convert), length(text))
    text[index] <- gsub("\n", " ", text[index], fixed = TRUE)
  }

  if (is.data.frame(text)) {
    text[] <- lapply(text, function(x) strip_format(decode_unicode(x)))
    text
  } else {
    strip_format(decode_unicode(text))
  }
}

# Replace control words such as "\\uc1\\u8805*" by the character
decode_unicode <- function(text) {
  if (is.factor(text)) {
    levels(text) <- decode_unicode(levels(text))
    return(text)
  }

  # A character after U+FFFF has two control words
  pattern <- "(?:\\\\uc1\\\\u-?[0-9]+[*?])+"
  for (i in which(grepl("\\uc1\\u", text, fixed = TRUE, useBytes = TRUE))) {
    position <- gregexpr(pattern, text[i], perl = TRUE)
    value <- vapply(regmatches(text[i], position)[[1]], function(x) {
      unit <- regmatches(x, gregexpr("-?[0-9]+(?=[*?])", x, perl = TRUE))[[1]]
      unit <- as.integer(unit) %% 0x10000
      iconv(list(as.raw(rbind(unit %% 0x100, unit %/% 0x100))), "UTF-16LE", "UTF-8", sub = "n")
    }, character(1))
    regmatches(text[i], position) <- list(value)
  }
  text
}

# Remove RTF groups with formats, such as "{\\b text}", but not the text in them
strip_format <- function(text) {
  value <- if (is.factor(text)) levels(text) else text
  index <- which(grepl("{\\", value, fixed = TRUE, useBytes = TRUE))
  if (length(index) == 0) {
    return(text)
  }

  format <- "\\\\(?:b|i|ul|strike|sub|super|fs?[0-9]+|(?:cf|cb|chcbpat|chshdng|highlight)[0-9]+)(?![a-zA-Z0-9]) ?"
  # The text in a group can have escaped braces and other groups
  content <- "(?:[^{}\\\\]++|\\\\.|(\\{(?:[^{}\\\\]++|\\\\.|(?2))*+\\}))*+"
  pattern <- paste0("(?<!\\\\)\\{(?:", format, ")+(", content, ")\\}")

  if (is.factor(text)) text <- as.character(text)
  index <- which(grepl("{\\", text, fixed = TRUE, useBytes = TRUE))
  # The end of a group can also be the end of the control word for a line break
  position <- find_line_break(text[index])
  regmatches(text[index], position) <- lapply(position, function(x) rep("\n", sum(x > 0)))

  # Each step removes the outer groups
  while (any(grepl(pattern, text[index], perl = TRUE))) {
    text[index] <- gsub(pattern, "\\1", text[index], perl = TRUE)
  }
  text
}


#' @title Calculate Number of Lines of a String Matrix
#'
#' @description
#' Calculate each string matrix (e.g., table body in matrix format) row's maximum number of lines broken to given a specific cell size
#'
#' @param text a matrix of string
#' @param strwidth a matrix of string width in inches
#' @param size a matrix of cell size in inches
#'
#' #' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item \code{text} is a matrix of string
#'    \item \code{strwidth} is a matrix of string width in inches
#'    \item \code{size} is a matrix of cell size in inches
#'    \item Return a vector of integer (number of lines)
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @return a vector of integer (number of lines)
#'
#' @examples
#' text <- matrix("this is a sentence", nrow = 2, ncol = 2)
#' strwidth <- matrix(6:9, nrow = 2)
#' size <- matrix(1:4, nrow = 2)
#' r2rtf:::rtf_nline_matrix(text = text, strwidth = strwidth, size = size)
#'
#' @noRd
rtf_nline_matrix <- function(text, strwidth, size) {
  n_row <- matrix(1, nrow = nrow(text), ncol = ncol(text))
  for (i in 1:ncol(text)) {
    n_row[, i] <- rtf_nline_vector(text[, i], strwidth[, i], size[, i])
  }

  apply(n_row, 1, max)
}


#' @title Calculate Number of Rows for a Paragraph
#'
#' @description
#' Calculate number of rows for a paragraph like title, subline, footnote, source
#'
#' @param tbl A data frame's `rtf_title`, `rtf_subline`, `rtf_footnote`, or `rtf_source` attribute containing `strwidth` attribute
#' @param size Size of a line in inches
#' @param padding Cell padding in inches
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item \code{tbl} is a data frame's `rtf_title`, `rtf_subline`, `rtf_footnote`, or `rtf_source` attribute containing `strwidth` attribute.
#'    \item Return an integer (number of rows) for title, subline, footnote, or source
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @return an integer (number of rows) for title, subline, footnote, or source
#'
#' @examples
#' library(dplyr) # required for running example
#' tb <- head(iris) %>%
#'   rtf_title(title = "Iris example") %>%
#'   rtf_footnote(footnote = c("footnote 1", "footnote 2")) %>%
#'   rtf_body()
#'
#' r2rtf:::nrow_paragraph(attr(tb, "rtf_title"), 6.25)
#' r2rtf:::nrow_paragraph(attr(tb, "rtf_footnote"), 6.25)
#'
#' @noRd
nrow_paragraph <- function(tbl, size, padding = 0.2) {
  if (is.null(tbl)) {
    return(0)
  }

  size <- size - padding

  # An empty text is a line too
  strwidth <- attr(tbl, "strwidth")
  line <- pmax(1, ceiling(strwidth / size))
  text <- displayed_text(tbl)
  size <- rep_len(size, length(text))
  for (i in which(has_line_break(text))) {
    part <- part_width(split_line_break(text[i]), strwidth[i])
    line[i] <- sum(pmax(1, ceiling(part / size[i])))
  }

  sum(line)
}


#' @title Calculate Number of Lines Broken to for Each Table Row
#'
#' @description
#' Calculate number of lines broken to for each row of a table
#'
#' @param tbl A data frame with attributes or a data frame's `rtf_footnote` or `rtf_source` attributes
#' @param size Table size in inches
#' @param page_size Page size in inches
#' @param padding Cell padding in inches
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item \code{tbl} is a data frame.
#'    \item Size is table's  width in inches.
#'    \item Page_size is page's width in inches.
#'    \item Return to a numeric vector of number of maximum lines broken to for each row.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @return a numeric vector of number of maximum lines broken to for each row
#'
#' @examples
#' library(dplyr) # required for running example
#' tbl <- iris[c(1:4, 50:54), ] %>%
#'   rtf_title(title = "Iris example") %>%
#'   rtf_body()
#' r2rtf:::nrow_table(tbl, size = 2.55)
#'
#' @noRd
nrow_table <- function(tbl, size, page_size = size, padding = 0.2) {
  if (is.null(tbl)) {
    return(0)
  }

  # The number of lines of each row, if it is defined by the user
  if (!is.null(attr(tbl, "cell_nrow"))) {
    return(attr(tbl, "cell_nrow"))
  }

  padding <- (attr(tbl, "text_indent_left") + attr(tbl, "text_indent_right")) / 1440 + padding

  if (!is.null(attr(tbl, "as_table"))) {
    if (!attr(tbl, "as_table")) {
      return(nrow_paragraph(tbl, page_size, padding = padding))
    }
  }

  ## actual column width
  rel_width <- attr(tbl, "col_rel_width")
  width <- size * rel_width / sum(rel_width)
  if (!is.null(dim(tbl))) {
    width <- matrix(width, nrow = nrow(tbl), ncol = ncol(tbl), byrow = TRUE) - padding
    n_row <- rtf_nline_matrix(displayed_text(tbl), attr(tbl, "strwidth"), size = width)
    # The line space is a multiple of the height of a line
    n_row <- ceiling(pmax(n_row, 1) * max(1, attr(tbl, "text_space")))
  } else {
    width <- width - padding
    n_row <- rtf_nline_vector(displayed_text(tbl), attr(tbl, "strwidth"), size = width)
  }

  n_row <- ifelse(n_row < 1, 1, n_row)
  n_row
}


#' @title Add Number of Row Attributes for a Table
#'
#' @description
#' Add number of row attributes for a table
#'
#' @param tbl A data frame
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item \code{tbl} is a data frame.
#'    \item Return to a data frame with number of row attributes.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @return a data frame with number of row attributes
#'
#' @examples
#' library(dplyr) # required for running example
#' tbl <- iris[c(1:4, 50:54), ] %>%
#'   rtf_title(title = "Iris example") %>%
#'   rtf_body()
#' r2rtf:::rtf_nrow(tbl)
#'
#' @noRd
rtf_nrow <- function(tbl) {
  page <- attr(tbl, "page")
  page_size <- page$width - sum(page$margin[c(1, 2)])
  col_width <- page$col_width

  # Add nrow attributes for each meta component
  attr(tbl, "rtf_nrow_meta") <- data.frame(
    page = attr(tbl, "page")$nrow,
    title = sum(nrow_paragraph(attr(tbl, "rtf_title"), page_size)),
    subline = sum(nrow_paragraph(attr(tbl, "rtf_subline"), page_size)),
    col_header = sum(unlist(lapply(attr(tbl, "rtf_colheader"), nrow_table, size = col_width))),
    footnote = sum(nrow_table(attr(tbl, "rtf_footnote"), size = col_width, page_size = page_size)),
    source = sum(nrow_table(attr(tbl, "rtf_source"), size = col_width, page_size = page_size))
  )

  # Add nrow attributes for original table
  attr(tbl, "rtf_nrow") <- nrow_table(tbl, size = col_width)

  # Add nrow attributes for pageby table
  if (!is.null(attr(tbl, "rtf_pageby_table"))) {
    attr(attr(tbl, "rtf_pageby_table"), "rtf_nrow") <- nrow_table(attr(tbl, "rtf_pageby_table"), size = col_width)
  }

  # Add nrow attributes for pageby_row table
  if (!is.null(attr(tbl, "rtf_pageby_row"))) {
    attr(tbl, "rtf_pageby_row") <- lapply(attr(tbl, "rtf_pageby_row"), function(tbl) {
      attr(tbl, "rtf_nrow") <- nrow_table(tbl, size = col_width)
      tbl
    })
  }

  tbl
}

#' @title Calculate Number of Lines of the Paragraphs Displayed for `subline_by`
#'
#' @param tbl A data frame.
#'
#' @return the highest number of lines of all pages, or 0 if `subline_by` is not used
#'
#' @noRd
nrow_subline_by <- function(tbl) {
  subline <- attr(tbl, "rtf_by_subline_row")
  if (is.null(attr(tbl, "rtf_by_subline")$by_var) || is.null(subline)) {
    return(0)
  }

  # Each column is a paragraph
  page <- attr(tbl, "page")
  size <- page$width - sum(page$margin[c(1, 2)]) - 0.2
  width <- attr(subline, "strwidth")
  if (is.null(width)) width <- matrix(0, nrow(subline), ncol(subline))
  text <- displayed_text(subline)
  line <- vapply(seq_len(ncol(subline)), function(i) {
    rtf_nline_vector(text[, i], width[, i], size)
  }, numeric(nrow(subline)))

  max(rowSums(matrix(line, nrow = nrow(subline))))
}
