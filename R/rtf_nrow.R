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
#' @param line_width a list with the width of each line of a text with line breaks, see
#'   `rtf_strwidth()`. If it is `NULL`, the characters of all lines have the same average width.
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
rtf_nline_vector <- function(text, strwidth, size, line_width = NULL) {
  l <- length(text)
  text <- as.character(text)
  # A missing value is displayed as an empty cell
  text[is.na(text)] <- ""
  strwidth <- rep_len(strwidth, l)
  size <- rep_len(size, l)

  # Many cells have the same text
  value <- paste(text, strwidth, size, sep = "\r")
  if (!is.null(line_width)) value <- paste(value, vapply(line_width, paste, character(1), collapse = " "), sep = "\r")
  first <- which(!duplicated(value))
  index <- match(value, value[first])
  text <- text[first]
  strwidth <- strwidth[first]
  size <- size[first]
  line_width <- line_width[first]

  n_row <- rep(1, length(text))
  wrap <- which(strwidth / size > 1)
  n_row[wrap] <- count_line(text[wrap], strwidth[wrap], size[wrap])

  # Each part of a text with line breaks starts a new line
  for (i in which(has_line_break(text))) {
    part <- split_line_break(text[i])
    n_row[i] <- length(part)
    if (isTRUE(strwidth[i] > size[i])) {
      n_row[i] <- sum(count_line(part, part_width(part, strwidth[i], line_width[[i]]), size[i]))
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
  gsub("\\\\\\\\", "||", as.character(text))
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

# Width of each line of a text. If `line_width` is not known, the widest line has the width
# `strwidth`, and wide characters are two times as wide as other characters
part_width <- function(part, strwidth, line_width = NULL) {
  if (!is.null(line_width)) {
    return(c(line_width, rep(0, length(part) - length(line_width))))
  }

  n <- nchar(part) + count_wide(part)
  n / max(1, n) * strwidth
}

# Number of lines of each text. The average width of the characters gives the number of
# characters in a line, and the text is divided like in strwrap(), which does not divide long words
count_line <- function(text, strwidth, size) {
  # Ignore rounding errors if a text exactly fills a line
  index <- which(strwidth / size - 1e-6 > 1)
  line <- rep(1, length(text))

  n <- nchar(text) + count_wide(text)
  width <- pmax(1, floor(n / strwidth * size + 1e-6))
  # `size` is 0.05 inch smaller than the width between the cell margins, see `nrow_table()`. A word
  # that fits between the margins is not divided
  word_width <- pmax(width, floor(n / strwidth * (size + 0.05) + 1e-6))
  is_divided <- count_character(text, function(x) is_wide(x) | is_halfwidth(x)) > 0
  line[index] <- as.numeric(unlist(Map(function(x, width, word_width, is_divided) {
    if (is_divided || any(nchar(strsplit(x, "[ \t\n]")[[1]]) > word_width)) {
      count_line_word(x, width, word_width, is_divided)
    } else {
      # strwrap() uses the width of the locale for characters that are not ASCII. In Chinese,
      # Japanese, and Korean locales, symbols such as U+2265 are wide
      x <- gsub("[^\\x01-\\x7F]", "n", x, perl = TRUE)
      max(1, length(strwrap(x, width = width)))
    }
  }, text[index], width[index], word_width[index], is_divided[index])))
  line
}

# Like strwrap(), but a line can also end in a word with more than `word_width` characters, and
# before and after each wide or half-width character. Wide characters count as two characters
count_line_word <- function(text, width, word_width = width, is_divided = TRUE) {
  word <- strsplit(sub("[ \t]$", "", enc2utf8(text)), "[ \t]")[[1]]
  # strwrap() keeps an additional space at the end of a sentence
  is_end <- grepl("[.?!][)\"']?$", word)
  word <- word[nzchar(word) | c(FALSE, is_end[-length(word)])]

  # Parts of each word, with the space after them. A line of strwrap() has fewer characters
  # than its width, but a line can be filled with single characters
  part <- if (is_divided) {
    do.call(rbind, lapply(word, function(x) {
      code <- utf8ToInt(x)
      if (length(code) == 0) {
        return(cbind(length = 0, space = 1, limit = 1))
      }
      single <- is_wide(code) | is_halfwidth(code)
      id <- cumsum(single | c(FALSE, single[-length(code)]))
      length <- as.vector(tapply(1 + is_wide(code), id, sum))
      is_single <- single[!duplicated(id)]
      cbind(length = length, space = c(rep(0, length(length) - 1), 1), limit = 1 - is_single)
    }))
  } else {
    cbind(length = nchar(word), space = 1, limit = 1)
  }
  n <- part[, "length"]

  # A long word fills its lines. The next word continues on its last line
  full <- pmax(0, ceiling(n / word_width) - 1) * part[, "limit"]
  last <- n - full * word_width + part[, "space"]

  line <- 0
  used <- 0
  for (i in seq_along(n)) {
    if (used > 0 && used + n[i] + part[i, "limit"] > width) {
      used <- 0
      if (n[i] == 0) next
    }
    if (used == 0) line <- line + 1
    line <- line + full[i]
    used <- used + last[i]
  }
  max(1, line)
}

# Text that is displayed, without the groups of `rtf_rich_text()` and `rtf_text()`, and
# with the characters of LaTeX commands and Unicode control words
displayed_text <- function(tbl) {
  text <- converted_text(tbl)
  if (is.data.frame(text)) {
    text[] <- lapply(text, strip_format)
    text
  } else {
    strip_format(text)
  }
}

# Text with the characters of LaTeX commands and Unicode control words. If the text is not
# converted, LaTeX commands are displayed, and "\n" is a space
converted_text <- function(tbl, text = tbl) {
  convert <- attr(tbl, "text_convert")
  text <- replace_carriage_return(text)
  if (!is.null(convert) && !all(convert)) {
    if (is.data.frame(text)) text <- as.matrix(text)
    index <- rep_len(as.vector(convert), length(text))
    text[index] <- decode_unicode(text[index])
    text[!index] <- gsub("\n", " ", as_utf8(text[!index]), fixed = TRUE)
    text[!index] <- decode_unicode(text[!index], convert = FALSE)
    return(text)
  }

  if (is.data.frame(text)) {
    text[] <- lapply(text, decode_unicode)
    text
  } else {
    decode_unicode(text)
  }
}

# Replace control words such as "\\uc1\\u8805*", and LaTeX commands if `convert` is `TRUE`, by
# the character, and convert to UTF-8
decode_unicode <- function(text, convert = TRUE) {
  if (is.factor(text)) {
    levels(text) <- decode_unicode(levels(text), convert)
    return(text)
  }
  if (!is.character(text)) {
    return(text)
  }

  # Characters that are not ASCII, and commands
  index <- grep("[^\x01-\x7F]|\\\\", text, perl = TRUE, useBytes = TRUE)
  value <- unique(text[index])
  decoded <- as_utf8(value)
  if (convert) decoded <- decode_latex(decoded)

  # A character after U+FFFF has two control words
  pattern <- "(?:\\\\uc1\\\\u-?[0-9]+[*?])+"
  decoded <- replace_parts(decoded, pattern, function(part) {
    vapply(part, function(x) {
      unit <- regmatches(x, gregexpr("-?[0-9]+(?=[*?])", x, perl = TRUE))[[1]]
      unit <- as.numeric(unit) %% 0x10000
      unit <- unit[unit != 0]
      iconv(list(as.raw(rbind(unit %% 0x100, unit %/% 0x100))), "UTF-16LE", "UTF-8", sub = "n")
    }, character(1))
  })

  text[index] <- decoded[match(text[index], value)]
  text
}

# Replace LaTeX commands by their character. The commands are those that `match_shortcut()`
# finds, but it is slow to read each text from the start to the end
decode_latex <- function(text) {
  # Parts of a text that start with a backslash. Only the first one that matches is used, so
  # an escaped backslash, and control words such as "\\lang1033", are not the start of a command
  has_argument <- grep("[[{]", unicode_latex$latex, value = TRUE)
  pattern <- paste(c(
    paste0("\\\\(?:", paste(rtf_control_words_with_number, collapse = "|"), ")-?[0-9]"),
    paste0("\\Q", has_argument, "\\E"),
    micro_unit,
    "\\\\[A-Za-z]+",
    "\\\\."
  ), collapse = "|")
  replace_parts(text, pattern, function(part) {
    int <- unicode_latex$int[match(part, unicode_latex$latex)]
    is_latex <- !is.na(int)
    part[is_latex] <- intToUtf8(int[is_latex], multiple = TRUE)
    part
  })
}

# Remove RTF groups with formats, but not the text in them
strip_format <- function(text) {
  if (is.factor(text)) {
    if (!any(grepl("{\\", levels(text), fixed = TRUE))) {
      return(text)
    }
    text <- as.character(text)
  }

  index <- grep("{\\", text, fixed = TRUE)
  if (length(index) > 0) {
    value <- unique(text[index])
    part <- format_part(value)
    value <- vapply(split(part$text, part$id), paste, character(1), collapse = "")
    text[index] <- value[match(text[index], unique(text[index]))]
  }
  text
}

#' Parts of Texts With Formats
#'
#' @param text A character vector with RTF groups, such as `"a {\\b b {\\fs24 c}}"`.
#'
#' @return A data frame with one row for each part: `text`, the `id` of the text, the number of
#' its `line`, and the formats of its groups. A line break is a part of the line before it.
#' `font` and `size` are missing if no group defines them. Braces that do not have a format,
#' or that are not balanced, are part of the text.
#'
#' @noRd
format_part <- function(text) {
  # The end of a group can also be the end of the control word for a line break
  position <- find_line_break(text)
  regmatches(text, position) <- lapply(position, function(x) rep("\n", sum(x > 0)))

  # Escaped characters, the start of a group with its formats, braces, line breaks, and text
  format <- "\\\\(?:b|i|ul|strike|sub|super|uc1|fs?[0-9]+|(?:cf|cb|chcbpat|chshdng|highlight)[0-9]+)(?![a-zA-Z0-9]) ?"
  pattern <- paste0("\\\\[\\\\{}]|\\{(?:", format, ")+|[{}\n]|[^\\\\{}\n]+|\\\\")
  token <- regmatches(text, gregexpr(pattern, text, perl = TRUE))
  id <- rep(seq_along(token), lengths(token))
  token <- unlist(token)

  # Index of the token that closes each group
  is_open <- startsWith(token, "{")
  close <- numeric(length(token))
  open <- integer()
  current <- 0
  for (i in which(is_open | token == "}")) {
    if (id[i] != current) open <- integer()
    current <- id[i]
    if (is_open[i]) {
      open <- c(open, i)
    } else if (length(open) > 0) {
      close[open[length(open)]] <- i
      open <- open[-length(open)]
    }
  }
  group <- which(is_open & nchar(token) > 1 & close > 0)

  # The last value of a control word with a number in each group
  number <- function(control) {
    pattern <- paste0(".*\\\\", control, "([0-9]+).*")
    value <- rep(NA_real_, length(group))
    index <- grep(pattern, token[group])
    value[index] <- as.numeric(sub(pattern, "\\1", token[group][index]))
    value
  }
  bold <- grepl("\\\\b(?![a-z])", token[group], perl = TRUE)
  italic <- grepl("\\i", token[group], fixed = TRUE)
  group_font <- number("f") + 1
  # The width of a font that is not in font_type() is not known
  group_font[!group_font %in% font_type()$type] <- NA
  group_size <- number("fs") / 2

  # Inner groups are after the outer groups
  is_bold <- is_italic <- rep(FALSE, length(token))
  font <- size <- rep(NA_real_, length(token))
  for (i in seq_along(group)) {
    row <- group[i]:close[group[i]]
    if (bold[i]) is_bold[row] <- TRUE
    if (italic[i]) is_italic[row] <- TRUE
    if (!is.na(group_font[i])) font[row] <- group_font[i]
    if (!is.na(group_size[i])) size[row] <- group_size[i]
  }

  token[c(group, close[group])] <- ""
  is_break <- token == "\n"
  data.frame(
    id = id, line = cumsum(is_break) - is_break + 1, text = token,
    is_bold = is_bold, is_italic = is_italic, font = font, size = size,
    stringsAsFactors = FALSE
  )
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
rtf_nline_matrix <- function(text, strwidth, size, line_width = NULL) {
  n_row <- matrix(1, nrow = nrow(text), ncol = ncol(text))
  for (i in 1:ncol(text)) {
    row <- (i - 1) * nrow(text) + seq_len(nrow(text))
    n_row[, i] <- rtf_nline_vector(text[, i], strwidth[, i], size[, i], line_width = line_width[row])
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
  line_width <- rtf_strwidth(tbl, by_line = TRUE)
  for (i in which(has_line_break(text))) {
    part <- part_width(split_line_break(text[i]), strwidth[i], line_width[[i]])
    line[i] <- sum(pmax(1, ceiling(part / size[i])))
  }

  # The line space is a multiple of the height of a line
  ceiling(sum(line * line_space(tbl)))
}

# Line space of each text, at least 1
line_space <- function(tbl) {
  pmax(1, rep_len(attr(tbl, "text_space") %||% 1, length(tbl)))
}


#' @title Calculate Number of Lines Broken to for Each Table Row
#'
#' @description
#' Calculate number of lines broken to for each row of a table
#'
#' @param tbl A data frame with attributes or a data frame's `rtf_footnote` or `rtf_source` attributes
#' @param size Table size in inches
#' @param page_size Page size in inches
#' @param padding Cell padding in inches. It is larger if `cell_height` is larger than its default value.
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
  # A table without rows
  if (NROW(tbl) == 0) {
    return(numeric())
  }

  # The number of lines of each row, if it is defined by the user
  if (!is.null(attr(tbl, "cell_nrow"))) {
    return(attr(tbl, "cell_nrow"))
  }

  indent <- (attr(tbl, "text_indent_left") + attr(tbl, "text_indent_right")) / 1440

  if (!is.null(attr(tbl, "as_table"))) {
    if (!attr(tbl, "as_table")) {
      return(nrow_paragraph(tbl, page_size, padding = indent + padding))
    }
  }

  # `cell_height` is the space between the text of neighboring cells. Its default value is 0.15 inch.
  # The padding has 0.05 inch more, because the number of characters in a line is an estimate. If the
  # cell is not wider than `cell_height`, the lines are counted with the padding of the default value
  cell_padding <- pmax(padding, (attr(tbl, "cell_height") %||% 0) + 0.05)
  text_size <- function(width) {
    size <- width - (indent + cell_padding)
    ifelse(cell_padding > padding & size + 0.05 > 1e-6, pmax(size, 0.01), width - (indent + padding))
  }

  ## actual column width
  rel_width <- attr(tbl, "col_rel_width")
  width <- size * rel_width / sum(rel_width)
  line_width <- if (!is.null(attr(tbl, "text_font"))) rtf_strwidth(tbl, by_line = TRUE)
  if (!is.null(dim(tbl))) {
    width <- text_size(matrix(width, nrow = nrow(tbl), ncol = ncol(tbl), byrow = TRUE))
    n_row <- rtf_nline_matrix(displayed_text(tbl), attr(tbl, "strwidth"), size = width, line_width = line_width)
    n_row <- ceiling(pmax(n_row, 1) * max(1, attr(tbl, "text_space")))
  } else {
    width <- text_size(width)
    n_row <- rtf_nline_vector(displayed_text(tbl), attr(tbl, "strwidth"), size = width, line_width = line_width)
    # Only the sum of the texts is rounded, in `rtf_nrow()`
    n_row <- pmax(n_row, 1) * line_space(tbl)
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
    footnote = ceiling(sum(nrow_table(attr(tbl, "rtf_footnote"), size = col_width, page_size = page_size))),
    source = ceiling(sum(nrow_table(attr(tbl, "rtf_source"), size = col_width, page_size = page_size)))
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
  if (is.null(attr(tbl, "rtf_by_subline")$by_var) || is.null(subline) || nrow(subline) == 0) {
    return(0)
  }

  # Each column is a paragraph
  page <- attr(tbl, "page")
  size <- page$width - sum(page$margin[c(1, 2)]) - 0.2
  width <- attr(subline, "strwidth")
  if (is.null(width)) width <- matrix(0, nrow(subline), ncol(subline))
  text <- displayed_text(subline)
  line_width <- if (!is.null(attr(subline, "strwidth"))) rtf_strwidth(subline, by_line = TRUE)
  line <- vapply(seq_len(ncol(subline)), function(i) {
    row <- (i - 1) * nrow(subline) + seq_len(nrow(subline))
    rtf_nline_vector(text[, i], width[, i], size, line_width = line_width[row])
  }, numeric(nrow(subline)))

  max(ceiling(rowSums(matrix(line, nrow = nrow(subline))) * max(1, attr(subline, "text_space"))))
}
