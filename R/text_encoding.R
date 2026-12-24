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


# Encoding of text values. The rules are the same as in the Python package
# rtflite (src/rtflite/text_conversion/encoder.py), with two additions: a LaTeX
# command can be followed by letters, and tab stops are control words.

# RTF control words that are useful in a text value. Words that define the
# structure of a document or table are not included, because r2rtf writes those.
rtf_control_words <- strsplit(paste(
  # Characters
  "plain b i ul ulnone uld uldb ulw ulth uldash uldashd uldashdd ulwave strike",
  "striked super sub nosupersub caps scaps outl shad embo impr noproof",
  # Paragraphs
  "par pard intbl ql qr qc qj qd keep keepn hyphpar tqr tqc tqdec",
  # Breaks and special characters
  "line tab page column emdash endash emspace enspace qmspace bullet lquote rquote",
  "ldblquote rdblquote zwj zwnj ltrmark rtlmark",
  # Fields and page numbers
  "field fldinst fldrslt flddirty fldedit fldlock chpgn chdate chtime chdpl chdpa",
  "sectnum pgnhardcoding totalpage",
  # Pictures
  "pict pngblip jpegblip emfblip shppict nonshppict"
), " ")[[1]]

# RTF control words that need a number
rtf_control_words_with_number <- strsplit(paste(
  "u uc f fs cf cb highlight chshdng chcbpat chcfpat expnd expndtw kerning up dn",
  "charscalex lang fi li ri sb sa sl slmult tx",
  "picw pich picwgoal pichgoal picscalex picscaley"
), " ")[[1]]

# Shortcuts and page numbers, with the longest name first. The first four and the
# last one are at any position, the others are not followed by a letter.
text_shortcuts <- c(
  ">=" = "\\uc1\\u8805*",
  "<=" = "\\uc1\\u8804*",
  "^" = "\\super ",
  "_" = "\\sub ",
  "\\pagenumber_hardcoding" = "\\pgnhardcoding",
  "\\pagenumber" = "\\chpgn ",
  "\\totalpage" = "\\totalpage",
  "\\pagefield" = "{\\field{\\*\\fldinst NUMPAGES }} ",
  "\n" = "\\line "
)

#' Encode Text Values for an RTF Document
#'
#' These parts of a text value are markup:
#'
#' - RTF control words for characters, paragraphs, fields, and pictures, such as
#'   `\line` and `\fs18`, and the escaped characters `\\`, `\{`, and `\}`.
#' - With `text_convert`, LaTeX commands such as `\alpha`, the shortcuts `^`, `_`,
#'   `>=`, `<=`, and line breaks, and the page numbers. An underscore or caret is
#'   written as `\_` or `\^`.
#' - Balanced braces that start with markup, such as `{^a}`, that contain an RTF
#'   control word, or that follow markup, such as `x_{max}`.
#'
#' Other backslashes and braces are escaped, so `C:\data` and `{1, 2}` are
#' displayed as they are. The result only has ASCII characters, and its braces are
#' balanced.
#'
#' @param text A character vector or matrix.
#' @param text_convert A logical value, or one for each value of `text`, to convert
#'   LaTeX commands and shortcuts.
#'
#' @return `text` with encoded values.
#'
#' @noRd
encode_text <- function(text, text_convert = TRUE) {
  if (is.factor(text)) text <- as.character(text)
  text_convert <- rep_len(as.vector(text_convert), length(text))

  for (convert in unique(text_convert)) {
    index <- which(text_convert == convert & !is.na(text))
    value <- unique(as.character(text[index]))
    encoded <- value

    # Other values do not have a character that is encoded
    special <- grepl("[^\\x01-\\x7F]|[\\\\{}^_<>\\n]", value, perl = TRUE, useBytes = TRUE)
    encoded[special] <- vapply(value[special], encode_text_value, character(1), convert = convert)

    text[index] <- encoded[match(as.character(text[index]), value)]
  }

  text
}

# Convert text to UTF-8. A reader displays bytes that are not UTF-8 in the code page of the
# document
as_utf8 <- function(text) {
  # enc2utf8() replaces bytes such as "\xe9" by "<e9>" in the locale "C", and in R 3.5
  if (l10n_info()[["UTF-8"]] || Sys.getlocale("LC_CTYPE") %in% c("C", "POSIX")) {
    index <- which(Encoding(text) == "unknown")
    if (length(index) > 0) Encoding(text[index]) <- "UTF-8"
  }
  text <- enc2utf8(text)
  invalid <- !validUTF8(text)
  text[invalid] <- iconv(text[invalid], "CP1252", "UTF-8", sub = "byte")
  text
}

#' Encode One Text Value
#'
#' @param text A character string.
#' @param convert A logical value to convert LaTeX commands and shortcuts.
#'
#' @noRd
encode_text_value <- function(text, convert = TRUE) {
  text <- as_utf8(text)

  output <- character()
  brace <- integer() # Index of the open braces in the output
  group <- logical() # Whether the open braces are a group
  is_markup <- FALSE # Whether the last part of the text was markup

  while (nchar(text) > 0) {
    follows_markup <- is_markup
    is_markup <- FALSE
    starts_group <- FALSE
    i <- length(output) + 1
    n <- length(brace)
    first <- substr(text, 1, 1)

    if (first == "{") {
      brace <- c(brace, i)
      group <- c(group, follows_markup)
      output[i] <- "\\{"
      text <- substring(text, 2)
      next
    }

    if (first == "}") {
      is_group <- n > 0 && group[n]
      if (is_group) {
        start <- brace[n]
        output[start] <- "{"
        # The start of a group that programs ignore if they do not know it
        if (output[start + 1] %in% "\\\\*") output[start + 1] <- "\\*"
      }
      output[i] <- if (is_group) "}" else "\\}"
      if (n > 0) {
        brace <- brace[-n]
        group <- group[-n]
      }
      text <- substring(text, 2)
      next
    }

    if (convert && !is.null(token <- match_shortcut(text))) {
      is_markup <- grepl("^(\\^|_|\\\\[^_^])", text)
      starts_group <- n > 0 && brace[n] == i - 1
    } else if (startsWith(text, "\\*\\") && n > 0 && brace[n] == i - 1) {
      # This is only a control symbol if the brace is the start of a group
      token <- list(rtf = "\\\\*", length = 2)
    } else if (first == "\\" && !is.null(token <- match_control_symbol(text))) {
      # An escaped character is not markup
    } else if (first == "\\" && !is.null(token <- match_control_word(text))) {
      is_markup <- TRUE
      starts_group <- TRUE
    } else if (convert && !is.null(token <- match_latex_prefix(text))) {
      is_markup <- TRUE
      starts_group <- n > 0 && brace[n] == i - 1
    } else if (first == "\\") {
      token <- list(rtf = "\\\\", length = 1)
    } else {
      # Text until the next character that can start markup
      end <- regexpr("[\\\\{}^_<>\\n]", substring(text, 2), perl = TRUE)
      end <- if (end < 0) nchar(text) else as.integer(end)
      token <- list(rtf = escape_unicode(substr(text, 1, end)), length = end)
    }

    if (is_markup && starts_group && n > 0) group[n] <- TRUE
    output[i] <- token$rtf
    text <- substring(text, token$length + 1)
  }

  paste(output, collapse = "")
}

#' Find Markup at the Start of a Text
#'
#' @param text A character string.
#'
#' @return A list with the RTF code and the number of characters of the markup, or
#'   `NULL` if the text does not start with markup.
#'
#' @noRd
match_shortcut <- function(text) {
  if (grepl("^\\\\[_^]", text)) {
    return(list(rtf = substr(text, 2, 2), length = 2))
  }

  for (name in names(text_shortcuts)) {
    if (startsWith(text, name)) {
      is_word <- grepl("[a-z]$", name)
      if (!is_word || !grepl("^[A-Za-z]", substring(text, nchar(name) + 1))) {
        return(list(rtf = text_shortcuts[[name]], length = nchar(name)))
      }
    }
  }

  # Names of LaTeX commands can have an argument, as in \mathbb{R}
  command <- regmatches(text, regexpr("^\\\\([A-Za-z]+|[|:])(\\{[^{}]*\\}|\\[[^][]*\\])?", text))
  if (length(command) == 0) {
    return(NULL)
  }
  for (name in unique(c(command, sub("[[{].*$", "", command)))) {
    int <- unicode_latex$int[match(name, unicode_latex$latex)]

    # For example \lang1033, which is also the name of a symbol
    if (is_control_word_with_number(text)) int <- NA

    if (!is.na(int)) {
      return(list(rtf = unicode_to_rtf(int), length = nchar(name)))
    }
  }

  NULL
}

match_latex_prefix <- function(text) {
  name <- regmatches(text, regexpr("^\\\\[A-Za-z]+", text))
  if (length(name) == 0) {
    return(NULL)
  }

  index <- which(startsWith(name, unicode_latex$latex))
  if (length(index) == 0) {
    return(NULL)
  }

  index <- index[which.max(nchar(unicode_latex$latex[index]))]
  list(rtf = unicode_to_rtf(unicode_latex$int[index]), length = nchar(unicode_latex$latex[index]))
}

match_control_symbol <- function(text) {
  symbol <- regmatches(text, regexpr("^\\\\([\\\\{}~_-]|'[0-9A-Fa-f]{2})", text, perl = TRUE))
  if (length(symbol) > 0) list(rtf = symbol, length = nchar(symbol))
}

match_control_word <- function(text) {
  # A space after a control word is part of it, and not displayed
  word <- regmatches(text, regexpr("^\\\\[a-z]+(?![A-Za-z])(-?[0-9]+)? ?", text, perl = TRUE))
  if (length(word) == 0) {
    return(NULL)
  }

  name <- sub("^\\\\([a-z]+).*$", "\\1", word)
  if (name %in% rtf_control_words || is_control_word_with_number(text)) {
    if (name == "u") {
      # The character that is displayed by programs without Unicode
      word <- regmatches(text, regexpr("^\\\\u-?[0-9]+( |[*?])?", text))
    }
    list(rtf = word, length = nchar(word))
  }
}

is_control_word_with_number <- function(text) {
  name <- regmatches(text, regexpr("^\\\\[a-z]+(?=-?[0-9])", text, perl = TRUE))
  length(name) > 0 && substring(name, 2) %in% rtf_control_words_with_number
}

#' Unicode Characters as RTF Control Words
#'
#' The number is a signed 16-bit value. Characters after U+FFFF are written as two
#' values (a surrogate pair).
#'
#' @param x An integer value of a Unicode character.
#' @param fallback The character that is displayed by programs without Unicode.
#'
#' @noRd
unicode_to_rtf <- function(x, fallback = "*") {
  if (x > 65535) {
    x <- x - 65536
    x <- c(55296 + x %/% 1024, 56320 + x %% 1024)
  }
  x <- ifelse(x >= 32768, x - 65536, x)
  paste0("\\uc1\\u", format(x, scientific = FALSE, trim = TRUE), fallback, collapse = "")
}

#' Escape Characters that are not ASCII
#'
#' @param text A character string in UTF-8.
#' @inheritParams unicode_to_rtf
#'
#' @noRd
escape_unicode <- function(text, fallback = "?") {
  x <- utf8ToInt(text)
  index <- which(x > 127)
  if (length(index) == 0) {
    return(text)
  }

  char <- intToUtf8(x, multiple = TRUE)
  char[index] <- vapply(x[index], unicode_to_rtf, character(1), fallback = fallback)
  paste(char, collapse = "")
}
