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
# rtflite (src/rtflite/text_conversion/encoder.py).

# RTF control words that are useful in a text value. Words that define the
# structure of a document are not included, because r2rtf writes those.
rtf_control_words <- strsplit(paste(
  # Characters
  "plain b i ul ulnone uld uldb ulw ulth uldash uldashd uldashdd ulwave strike",
  "striked super sub nosupersub caps scaps outl shad embo impr noproof",
  # Paragraphs
  "par pard intbl ql qr qc qj qd keep keepn hyphpar tqr tqc tqdec",
  # Table rows, for example in a page header with text on the left and right side
  "trowd row cell trql trqr trqc clvertalt clvertalc clvertalb clbrdrt clbrdrl clbrdrb",
  "clbrdrr clvmgf clvmrg brdrs brdrdb brdrth brdrtriple brdrdot brdrdash brdrdashsm brdrdashd",
  "brdrdashdd brdrdashdotstr brdrwavy brdrwavydb brdremboss brdrengrave brdrframe",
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
  "charscalex lang fi li ri sb sa sl slmult tx cellx trgaph trleft trrh brdrw",
  "picw pich picwgoal pichgoal picscalex picscaley"
), " ")[[1]]

# RTF control words that are switched off with the number 0, as in `\\b0`
rtf_control_words_with_switch <- strsplit(paste(
  "b i ul uld uldb ulw ulth uldash uldashd uldashdd ulwave strike striked caps scaps outl",
  "shad embo impr hyphpar"
), " ")[[1]]

# The page numbers are not RTF
rtf_placeholder_words <- c("pgnhardcoding", "totalpage")

# RTF control words that change the display of the text after them
rtf_format_words <- c(setdiff(rtf_control_words_with_switch, "hyphpar"), strsplit(paste(
  "plain ulnone super sub nosupersub f fs cf cb highlight chshdng chcbpat chcfpat",
  "expnd expndtw kerning up dn charscalex"
), " ")[[1]])

# RTF control words that are displayed, or that start text
rtf_text_words <- strsplit(paste(
  "emdash endash bullet lquote rquote ldblquote rdblquote",
  "chpgn chdate chtime chdpl chdpa sectnum field u uc"
), " ")[[1]]

# Control words that switch a kind of format off. It is the number 0 for the others
rtf_format_off <- c(super = "\\nosupersub", ul = "\\ulnone", charscalex = "\\charscalex100")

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

# Units that can follow the micro sign without a space, as in `\\mug/mL`
micro_unit <- paste0(
  "\\\\mu(?=(?:g|[lL]|m|mol|M|s|U|IU|A|V|W|F|H|J|N|Pa|Gy|Sv|Bq|Ci|kat|[eE]q|[oO]sm)",
  "(?![A-Za-z]))"
)

# Parts of a text with markup. The text before and after a part does not change its RTF code, so
# `encode_text()` only encodes different parts, and not each text
markup_part <- paste0("(?s)", paste(c(
  # Braces depend on the markup before them and in them, so this part is the text from the first
  # character that can start markup to the last brace
  "^[^\\\\{}^_<>\\n]*+\\K(?:[^{}]*+[{}])++",
  "[<>]=|[\\^_\\n]",
  # A command. The first digit and the number after it are enough to find a control word with a
  # number, such as `\\fs18` and `\\sub0.5`
  "\\\\(?:[A-Za-z]+|[|:])(?:_hardcoding(?![A-Za-z])|-?[0-9](?:\\.?[0-9])?|-|\\[[^][]*\\])?",
  # An escaped character, or a backslash
  "\\\\(?:'[0-9A-Fa-f]{2}|[\\\\~^_-])?"
), collapse = "|"))

# Line ends between two words, which would be joined, because programs ignore line ends in RTF
# code. There is no word before them at the start of a group, and none after them at its end. The code
# of a picture and the end of a cell or row are left out, because their line ends are not text
line_end <- paste0(
  "(?:\\{\\\\pict(?![a-z])[^{}]*+|(?<!\\\\)\\\\(?:cell|row)(?![a-z]) ?\\}++[\\r\\n]++)(*SKIP)(*FAIL)",
  "|(?<=[^ \\t\\r\\n])(?<!(?<!\\\\)\\{)[\\r\\n]*\\n[\\r\\n]*(?=[^ \\t\\r\\n}])"
)

# A pattern for the control words `name`, with the number that is a part of them
word_pattern <- function(name) {
  number <- ifelse(name %in% c("super", "sub"), "0?", "")
  number[name %in% rtf_control_words_with_switch] <- "[0-9]*"
  number[name %in% rtf_control_words_with_number] <- "-?[0-9]+"
  paste0("\\\\(?:", paste0(name, number, collapse = "|"), ")(?![A-Za-z])")
}

# Carriage returns without a line feed between two words. The first part finds those without a word
# before them, which are left out. The second part finds the others, if there is a word after them.
# Groups in a picture or in the code of a field are only recognized without other groups in them
carriage_return <- local({
  name <- setdiff(c(rtf_control_words, rtf_control_words_with_number), rtf_placeholder_words)
  word <- word_pattern(name)
  # With the space that ends the control word
  format <- paste0(word_pattern(rtf_format_words), "(?: |(?! ))")
  other <- word_pattern(setdiff(name, c(rtf_format_words, rtf_text_words)))
  paste0(
    "(?:",
    # An escaped character does not start a group or a control word
    "\\\\[\\\\{}]",
    # The data of a picture, and the code of a field, which are not text
    "|\\{\\\\(?:\\*|(?:pict|fldinst)(?![a-z]))[^{}]*+(?:\\{[^{}]*+\\}[^{}]*+)*+(?:\\}\\r+)?",
    # A control word, also at the end of a group, or white space
    "|(?:", word, "\\}*|[ \\t\\n])\\r+",
    ")(*SKIP)(*FAIL)",
    "|(?<=[^ \\t\\r\\n])(?<!(?<!\\\\)\\{)\\r+(?=[^ \\t\\r\\n}])",
    # No text after a format, such as `\\b0` at the end, or RTF code, such as `\\par` or `{\\pard`
    "(?!(?:\\{*", format, ")+(?:[ \\t\\r\\n}]|$)|(?:\\{|", format, ")*(?:", other, "|\\\\\\*))"
  )
})

#' Replace Carriage Returns Between Two Words by Line Feeds
#'
#' Programs ignore a carriage return in RTF code, so they would join the words. All others stay as
#' they are. They are not displayed, for example at the end of a text that was divided at the line
#' feeds of a Windows file, or at the line ends of RTF code.
#'
#' This is called for the text that is encoded, and for the text that is measured, so the lines of a
#' page are those that are displayed.
#'
#' @param text A vector, a factor, or a data frame.
#'
#' @noRd
replace_carriage_return <- function(text) {
  if (is.data.frame(text)) {
    text[] <- lapply(text, replace_carriage_return)
  } else if (is.factor(text)) {
    levels(text) <- replace_carriage_return(levels(text))
  } else if (is.character(text)) {
    index <- grep("\r", text, fixed = TRUE, useBytes = TRUE)
    if (length(index) > 0) {
      text[index] <- gsub(carriage_return, "\n", as_utf8(text[index]), perl = TRUE)
    }
  }
  text
}

#' Convert Text to UTF-8
#'
#' Text that is read from a file often has no declared encoding. Its bytes are UTF-8 if
#' they are valid. Other bytes have the encoding of the session, or Windows-1252 if this is
#' not possible, for example in a UTF-8 or C locale, or gives control characters.
#'
#' This is called for the text of each component, because functions such as `gsub()` and
#' `strsplit()` stop if the text is not valid in the locale of the session.
#'
#' @param text A vector, a factor, or a data frame, which can have text in its columns and
#'   in their names.
#'
#' @return `text` with values that are ASCII, or UTF-8 with this declared encoding.
#'
#' @noRd
as_utf8 <- function(text) {
  if (is.data.frame(text)) {
    for (i in seq_along(text)) text[[i]] <- as_utf8(text[[i]])
    names(text) <- as_utf8(names(text))
    return(text)
  }

  if (is.factor(text)) {
    levels(text) <- as_utf8(levels(text))
    return(text)
  }

  if (!is.character(text)) {
    return(text)
  }

  index <- grep("[^\\x01-\\x7F]", text, perl = TRUE, useBytes = TRUE)
  if (length(index) == 0) {
    return(text)
  }

  # Without the class of the vector. Classes of the package vctrs, such as those of haven, only
  # accept some types in the assignments below. as.character() could change the text, for example
  # for the package formattable
  value <- unclass(text)[index]
  declared <- Encoding(value) == "latin1"
  value[declared] <- enc2utf8(value[declared])

  invalid <- which(!validUTF8(value))
  # In the C locale, iconv() of Windows removes the first bit of each byte
  native <- rep(NA_character_, length(invalid))
  if (!Sys.getlocale("LC_CTYPE") %in% c("C", "POSIX")) native <- iconv(value[invalid], "", "UTF-8")
  windows <- iconv(value[invalid], "CP1252", "UTF-8", sub = "byte")
  # In a Latin-1 session, all bytes are valid, but quotes and dashes of Windows-1252 are
  # control characters (U+0080 to U+009F)
  control <- grepl("\\xC2[\\x80-\\x9F]", native, perl = TRUE, useBytes = TRUE)
  value[invalid] <- ifelse(is.na(native) | control, windows, native)

  Encoding(value) <- "UTF-8"
  text[index] <- value
  text
}

#' Encode Text Values for an RTF Document
#'
#' These parts of a text value are markup:
#'
#' - RTF control words for characters, paragraphs, table rows, fields, and pictures, such
#'   as `\line` and `\fs18`, and the escaped characters `\\`, `\{`, and `\}`.
#' - With `text_convert`, LaTeX commands such as `\alpha`, the shortcuts `^`, `_`,
#'   `>=`, `<=`, and line breaks, and the page numbers. An underscore or caret is
#'   written as `\_` or `\^`. Without `text_convert`, a line break is a space.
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

    # This has the same result as encode_text_value() for each value, but is faster
    encoded <- replace_carriage_return(as_utf8(value))
    encoded <- replace_parts(encoded, markup_part, function(part) {
      vapply(part, encode_text_value, character(1), convert = convert)
    })
    encoded <- escape_unicode(encoded)
    if (!convert) encoded <- gsub(line_end, " ", encoded, perl = TRUE)

    text[index] <- encoded[match(as.character(text[index]), value)]
  }

  text
}

#' Replace Parts of Text Values
#'
#' This is fast for many values, because it reads all values at the same time, and replaces the
#' same part of several values only once.
#'
#' @param text A character vector in UTF-8, without missing values.
#' @param pattern A regular expression that does not match an empty text.
#' @param replace A function that returns the new text for a vector of parts.
#'
#' @noRd
replace_parts <- function(text, pattern, replace) {
  position <- gregexpr(pattern, text, perl = TRUE)

  # One value for each part. `id` is the index of the text of the part
  id <- rep(seq_along(text), lengths(position))
  start <- unlist(position)
  length <- unlist(lapply(position, attr, "match.length"))
  is_match <- start > 0
  if (!any(is_match)) {
    return(text)
  }
  id <- id[is_match]
  start <- start[is_match]
  end <- start + length[is_match]

  part <- substring(text[id], start, end - 1)
  value <- unique(part)

  # The text between the part before and this part
  before_start <- ifelse(duplicated(id), c(1, end[-length(end)]), 1)
  before <- substring(text[id], before_start, start - 1)
  new <- paste0(before, replace(value)[match(part, value)])

  index <- unique(id)
  if (length(index) < length(id)) {
    new <- vapply(split(new, id), paste, character(1), collapse = "")
  }
  text[index] <- paste0(new, substring_from(text[index], end[!duplicated(id, fromLast = TRUE)]))
  text
}

#' Encode One Text Value
#'
#' @param text A character string in UTF-8.
#' @param convert A logical value to convert LaTeX commands and shortcuts.
#'
#' @noRd
encode_text_value <- function(text, convert = TRUE) {
  output <- character()
  brace <- integer() # Index of the open braces in the output
  group <- logical() # Whether the open braces are a group
  is_markup <- FALSE # Whether the last part of the text was markup
  accent <- "" # Accent for the group that starts with the next brace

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
      text <- substring_from(text, 2)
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
      output[i] <- if (is_group) paste0(accent, "}") else "\\}"
      accent <- ""
      if (n > 0) {
        brace <- brace[-n]
        group <- group[-n]
      }
      text <- substring_from(text, 2)
      next
    }

    if (convert && !is.null(token <- match_shortcut(text))) {
      # The braces of `{<=}` and `{>=}` are a group, but those of `{<=5}` are displayed
      is_markup <- grepl("^(\\^|_|\\\\[^_^]|[<>]=\\})", text)
      starts_group <- n > 0 && brace[n] == i - 1
      if (is_accent(text)) {
        accent <- token$rtf
        token$rtf <- ""
      }
    } else if (startsWith(text, "\\*\\") && n > 0 && brace[n] == i - 1) {
      # This is only a control symbol if the brace is the start of a group
      token <- list(rtf = "\\\\*", length = 2)
    } else if (first == "\\" && !is.null(token <- match_control_symbol(text))) {
      # An escaped character is not markup
    } else if (first == "\\" && !is.null(token <- match_control_word(text))) {
      is_markup <- TRUE
      starts_group <- TRUE
    } else if (first == "\\") {
      token <- list(rtf = "\\\\", length = 1)
    } else {
      # Text until the next character that can start markup
      end <- regexpr("[\\\\{}^_<>\\n]", substring_from(text, 2), perl = TRUE)
      end <- if (end < 0) nchar(text) else as.integer(end)
      token <- list(rtf = escape_unicode(substr(text, 1, end)), length = end)
    }

    if (is_markup && starts_group && n > 0) group[n] <- TRUE
    output[i] <- token$rtf
    text <- substring_from(text, token$length + 1)
  }

  paste(output, collapse = "")
}

#' The Rest of a Text
#'
#' `substring()` stops after 1,000,000 characters if `last` is not set.
#'
#' @param x A character string.
#' @param first The position of the first character.
#'
#' @noRd
substring_from <- function(x, first) {
  substring(x, first, .Machine$integer.max)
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
  # Only complete names are converted, because a name can be part of a path, as in C:\input
  candidate <- c(
    command, sub("[[{].*$", "", command),
    if (grepl(paste0("^", micro_unit), text, perl = TRUE)) "\\mu"
  )
  for (name in unique(candidate)) {
    int <- unicode_latex$int[match(name, unicode_latex$latex)]

    # For example \lang1033, which is also the name of a symbol
    if (is_control_word_with_number(text)) int <- NA

    if (!is.na(int)) {
      return(list(rtf = unicode_to_rtf(int), length = nchar(name)))
    }
  }

  NULL
}

# Whether a text starts with a LaTeX accent and its argument, such as `\\bar{x}` and
# `\\hat{\\beta}`. An accent is a combining character, which is displayed on the character before it.
# The argument is one character or one LaTeX command
is_accent <- function(text) {
  if (!startsWith(text, "\\")) {
    return(FALSE)
  }
  pattern <- "^(\\\\[A-Za-z]+)\\{([^\\\\{}^_ \\t\\r\\n]|\\\\[A-Za-z]+)\\}"
  part <- regmatches(text, regexec(pattern, text, perl = TRUE))[[1]]
  if (length(part) == 0) {
    return(FALSE)
  }
  int <- unicode_latex$int[match(part[2:3], unicode_latex$latex)]
  is_combining <- int[1] %in% c(0x300:0x36F, 0x20D0:0x20FF)
  is_combining && (!startsWith(part[3], "\\") || !is.na(int[2]))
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
    if (is_text_after_word(name, substring(text, nchar(name) + 2))) {
      # Without the space, programs read the text as a part of the control word
      return(list(rtf = paste0("\\", name, " "), length = nchar(name) + 1))
    }
    if (name == "u") {
      # The character that is displayed by programs without Unicode
      word <- regmatches(text, regexpr("^\\\\u-?[0-9]+( |[*?])?", text))
    }
    list(rtf = word, length = nchar(word))
  }
}

# Whether the number or hyphen directly after a control word is text
is_text_after_word <- function(name, after) {
  if (!name %in% rtf_control_words || name %in% rtf_placeholder_words) {
    return(FALSE)
  }
  # Some programs switch these formats off with the number 0
  is_off <- name %in% c("super", "sub") && grepl("^0(?!\\.?[0-9])", after, perl = TRUE)
  # A hyphen is the start of a number for programs, also if there are no digits
  startsWith(after, "-") ||
    (grepl("^[0-9]", after) && !name %in% rtf_control_words_with_switch && !is_off)
}

is_control_word_with_number <- function(text) {
  name <- regmatches(text, regexpr("^\\\\[a-z]+(?=-?[0-9])", text, perl = TRUE))
  length(name) > 0 && substring(name, 2) %in% rtf_control_words_with_number
}

#' Join Encoded Lines With Line Breaks
#'
#' A format such as `\super` ends with its line, unless a line below switches it off, as in
#' `c("\\i a", "b\\i0")`.
#'
#' @param line A character vector with encoded lines.
#' @param start The RTF code before the first line.
#'
#' @noRd
join_lines <- function(line, start) {
  # The control word of each kind of format
  word <- function(format, kind, default = "") {
    x <- unname(format[kind])
    ifelse(is.na(x), default, x)
  }

  n <- length(line)
  before <- end_format(start)
  format <- before
  for (i in seq_along(line)[-n]) {
    format <- end_format(line[i], format)
    below <- first_format(paste(line[(i + 1):n], collapse = " "))

    kind <- names(format)
    old <- word(before, kind)
    first <- word(below, kind, default = word(below, "plain", default = NA))
    is_continued <- !is.na(first) & first != format & (first == "" | first == old)
    is_end <- format != old & !is_continued

    format[is_end] <- old[is_end]
    old <- ifelse(old == "", word(rtf_format_off, kind, default = paste0("\\", kind, "0")), old)
    line[i] <- paste(c(line[i], old[is_end]), collapse = "")
  }
  paste(line, collapse = "\\line ")
}

#' Formats in RTF Code
#'
#' @param code A character string.
#' @param format The formats before the code.
#'
#' @return Control words with the kind of each format as name. It is `""` if the format is switched
#'   off, as in `\b0`. `end_format()` returns the formats at the end of the code. The formats of a
#'   group end with it. `first_format()` returns the first control word of each kind that is not in a
#'   group.
#'
#' @noRd
end_format <- function(code, format = character()) {
  group <- list(format)
  for (x in format_token(code)) {
    n <- length(group)
    if (x == "{") {
      group[[n + 1]] <- group[[n]]
    } else if (x == "}") {
      group[[n]] <- NULL
    } else if (x == "\\plain") {
      group[[n]][] <- ""
    } else {
      group[[n]][format_kind(x)] <- format_word(x)
    }
  }
  group[[length(group)]]
}

first_format <- function(code) {
  token <- format_token(code)
  depth <- cumsum((token == "{") - (token == "}"))
  token <- token[depth == 0 & token != "}"]
  # `\plain` switches all formats off
  token <- token[cumsum(token == "\\plain") == 0 | (token == "\\plain" & !duplicated(token))]
  format <- format_word(token)
  names(format) <- format_kind(token)
  format[!duplicated(names(format))]
}

# Braces, and control words of formats
format_token <- function(code) {
  pattern <- "\\\\[^a-z]|[{}]|\\\\[a-z]+(-?[0-9]+)?"
  token <- regmatches(code, gregexpr(pattern, code, perl = TRUE))[[1]]
  token[token %in% c("{", "}") | format_name(token) %in% rtf_format_words]
}

format_name <- function(token) sub("^\\\\([a-z]+).*$", "\\1", token)

# These words replace each other
format_kind <- function(token) sub("^ul.*$", "ul", sub("^(nosuper)?sub$", "super", format_name(token)))

# Not all programs switch the format off for `\super0`
format_word <- function(token) {
  name <- format_name(token)
  is_off <- token == paste0("\\", name, "0") & !name %in% c("f", "super", "sub")
  ifelse(is_off | name %in% c("plain", "ulnone", "nosupersub"), "", token)
}

#' Unicode Characters as RTF Control Words
#'
#' The number is a signed 16-bit value. Characters after U+FFFF are written as two
#' values (a surrogate pair).
#'
#' @param x An integer value of a Unicode character.
#'
#' @noRd
unicode_to_rtf <- function(x) {
  if (x > 65535) {
    x <- x - 65536
    x <- c(55296 + x %/% 1024, 56320 + x %% 1024)
  }
  x <- ifelse(x >= 32768, x - 65536, x)
  # Programs without Unicode display the character at the end
  paste0("\\uc1\\u", format(x, scientific = FALSE, trim = TRUE), "*", collapse = "")
}

#' Escape Characters that are not ASCII
#'
#' @param text A character vector in UTF-8.
#'
#' @noRd
escape_unicode <- function(text) {
  index <- grep("[^\\x01-\\x7F]", text, perl = TRUE, useBytes = TRUE)
  if (length(index) == 0) {
    return(text)
  }

  # Characters of all texts
  x <- utf8ToInt(paste(text[index], collapse = ""))
  id <- rep(seq_along(index), nchar(text[index]))
  char <- intToUtf8(x, multiple = TRUE)

  special <- which(x > 127)
  value <- unique(x[special])
  char[special] <- vapply(value, unicode_to_rtf, character(1))[match(x[special], value)]
  text[index] <- vapply(split(char, id), paste, character(1), collapse = "")
  text
}

#' Insert Page Numbers
#'
#' @param pages The RTF code of each page of the document.
#'
#' @return `pages` with numbers instead of the control words that `encode_text()` writes for
#'   `\pagenumber_hardcoding` and `\totalpage`.
#'
#' @noRd
insert_page_numbers <- function(pages) {
  # The search for the names is faster than for the patterns
  index <- grep("\\\\(pgnhardcoding|totalpage)", pages, perl = TRUE)

  # Two backslashes are displayed as one, so the second one does not start a control word
  skip <- "\\\\\\\\(*SKIP)(*FAIL)|"
  name <- "\\\\(?:pgnhardcoding|totalpage)(?![A-Za-z])"

  # A number directly after a control word is a part of it, also with a hyphen before it, so there
  # is a space between them
  word <- paste0("(?!", name, ")(\\\\[a-z]+(?:-?[0-9]+)?)(?=-?", name, ")")
  pages[index] <- gsub(paste0(skip, word), "\\1 ", pages[index], perl = TRUE)

  for (i in index) {
    pages[i] <- gsub(paste0(skip, "\\\\pgnhardcoding(?![A-Za-z])"), i, pages[i], perl = TRUE)
  }
  pages[index] <- gsub(
    paste0(skip, "\\\\totalpage(?![A-Za-z])"), length(pages), pages[index],
    perl = TRUE
  )
  pages
}

# The number of the page in a page header or page footer, which is the same text for all pages
insert_page_field <- function(text) {
  gsub("\\\\\\\\(*SKIP)(*FAIL)|\\\\pgnhardcoding(?![A-Za-z])", "\\\\chpgn ", text, perl = TRUE)
}
