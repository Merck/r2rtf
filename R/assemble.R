#' Assemble Multiple RTF Table Listing and Figure Into One RTF Document
#'
#' The function assemble multiple RTF table, listing, and figures into
#' one document as RTF file. Each file is a section with its own page size,
#' orientation, margins, page header, and page footer. The files can be from r2rtf or from the
#' Python package rtflite.
#'
#' @param input Character vector of file path. All files must exist.
#' @param output Character string to the output file path, with the extension `.rtf`.
#' @param landscape Deprecated. Each file keeps its own page direction.
#'
#' @section Specification:
#' \if{latex}{
#'   \itemize{
#'     \item Read individual RTF files.
#'     \item Insert into one RTF file.
#'   }
#' }
#' \if{html}{
#' The contents of this section are shown in PDF user manual only.
#' }
#'
#' @return The path of the output file, invisibly.
#'
#' @examples
#'
#' library(magrittr)
#'
#' file <- replicate(2, tempfile(fileext = ".rtf"))
#' file1 <- head(iris) %>%
#'   rtf_body() %>%
#'   rtf_encode() %>%
#'   write_rtf(file[1])
#' file2 <- head(cars) %>%
#'   rtf_page(orientation = "landscape") %>%
#'   rtf_body() %>%
#'   rtf_encode() %>%
#'   write_rtf(file[2])
#' output <- tempfile(fileext = ".rtf")
#'
#' assemble_rtf(
#'   input = file,
#'   output = output
#' )
#'
#' @export
assemble_rtf <- function(input,
                         output,
                         landscape = FALSE) {
  # input checking
  check_assemble_files(input, output, extension = "rtf")
  check_args(landscape, "logical", length = 1)
  if (isTRUE(landscape)) {
    warning("`landscape` of `assemble_rtf()` is deprecated, because each file keeps its page direction",
      call. = FALSE
    )
  }

  # assemble RTF
  # Names of the files would be part of the names of the fonts
  rtf <- lapply(unname(input), function(x) read_rtf_parts(read_rtf_file(x), file = x))

  # Fonts of all files
  font <- unlist(lapply(rtf, `[[`, "font"))
  font <- font[!duplicated(names(font))]
  font <- font[order(as.integer(names(font)))]
  for (i in seq_along(rtf)) {
    x <- rtf[[i]]$font
    if (any(font_name(x) != font_name(font[names(x)]))) {
      stop("The fonts have different numbers in ", input[i], call. = FALSE)
    }
  }

  # r2rtf writes all colors, so its color tables are the same. A file of rtflite has its own colors
  color <- unique(unlist(lapply(rtf, `[[`, "color")))
  same_color <- length(color) == 0 || identical(color, rtf_color_table()) ||
    length(color) == 1 && !any(vapply(rtf, function(x) is.null(x$color), logical(1)))
  if (!same_color) {
    rtf <- combine_colors(rtf)
    color <- unique(unlist(lapply(rtf, `[[`, "color")))
  }

  # A file from assemble_rtf() can have more than one section. In long files, the search for the name
  # is much faster than for the pattern
  body <- vapply(rtf, `[[`, character(1), "body")
  section <- body
  other_section <- rep("", length(body))
  for (i in grep("\\sect", body, fixed = TRUE)) {
    end <- regexpr("\\\\\\\\(*SKIP)(*FAIL)|\\\\sect(?![a-z])", body[i], perl = TRUE)
    if (end < 0) next
    section[i] <- substr(body[i], 1, end - 1)
    other_section[i] <- substring_from(body[i], end)
  }

  # Each file starts on a new page. A word processor can write another type for its first section
  type <- "\\\\\\\\(*SKIP)(*FAIL)|\\\\sbk(none|col|even|odd)(?![a-z])"
  index <- setdiff(grep("\\sbk", section, fixed = TRUE), 1)
  section[index] <- gsub(type, "\\\\sbkpage", section[index], perl = TRUE)
  section[-1] <- vapply(section[-1], separate_table, character(1), USE.NAMES = FALSE)

  # A section without a page header has the header of the section before it. An empty paragraph is
  # as small as the one of the section break, because a page can be full
  for (name in c("footer", "header")) {
    in_file <- grepl(paste0("{\\", name), body, fixed = TRUE)
    in_section <- grepl(paste0("{\\", name), section, fixed = TRUE)
    empty <- !in_section & cumsum(in_file) - in_file > 0
    section[empty] <- paste0("{\\", name, "\\pard\\fs2\\par}\n", section[empty])
  }

  # The section break is in a small paragraph, so it does not need a new page
  body <- rbind("\\sectd", paste0(section, other_section), "{\\pard\\fs2\\sect}")

  rtf <- c(
    as_rtf_init(),
    "{\\fonttbl", font, "}",
    color,
    body[-length(body)],
    as_rtf_end()
  )

  write_rtf(rtf, output)
}

#' Check the Files of `assemble_rtf()` and `assemble_docx()`
#'
#' @param input Character vector of file path.
#' @param output Character string to the output file path.
#' @param extension The extension that the output file must have.
#'
#' @noRd
check_assemble_files <- function(input, output, extension) {
  check_args(input, type = "character")
  check_args(output, type = "character", length = 1)

  if (!isTRUE(tolower(tools::file_ext(output)) == extension)) {
    stop("`output` must have the extension \".", extension, "\"; got ", show_values(output), call. = FALSE)
  }

  if (length(input) == 0) stop("`input` has no files", call. = FALSE)
  missing_input <- input[!file.exists(input) | dir.exists(input)]
  if (length(missing_input) > 0) {
    stop("`input` has files that do not exist: ", paste(missing_input, collapse = ", "), call. = FALSE)
  }
}

# RTF code is ASCII. r2rtf 1.3.1 and earlier versions also wrote other characters, in the encoding of
# the R session
read_rtf_file <- function(file) {
  x <- paste(readLines(file, warn = FALSE), collapse = "\n")
  other <- "[^\\x01-\\x7F]"
  if (!grepl(other, x, perl = TRUE, useBytes = TRUE)) {
    return(x)
  }

  # Without UTF-8, each byte is one character here. Its meaning depends on the font
  is_utf8 <- validUTF8(x)
  x <- iconv(x, if (is_utf8) "UTF-8" else "ISO-8859-1", "UTF-8")
  # A single backslash before such a character would escape the one of the control word
  x <- gsub(paste0("(?<!\\\\)((?:\\\\\\\\)*\\\\)(?=", other, ")"), "\\1\\\\", x, perl = TRUE)
  if (is_utf8) {
    return(escape_unicode(x))
  }
  position <- gregexpr(other, x, perl = TRUE)
  byte <- utf8ToInt(paste(regmatches(x, position)[[1]], collapse = ""))
  regmatches(x, position) <- list(sprintf("\\'%02x", byte))
  x
}

#' Split an RTF Document into Parts
#'
#' @param x A character string with an RTF document that r2rtf or rtflite created.
#' @param file The path of the file, for the error message.
#'
#' @return A list with the fonts (with the numbers as names), the color table, and
#'   the body with the page setup as properties of a section.
#'
#' @noRd
read_rtf_parts <- function(x, file) {
  not_rtf <- paste0("`input` has a file that is not an RTF document of r2rtf or rtflite: ", file)
  if (!grepl("{\\fonttbl", x, fixed = TRUE)) stop(not_rtf, call. = FALSE)

  brace <- find_brace(x)
  end <- which(brace$depth == 0)[1]
  if (is.na(end)) {
    stop("`input` has a file with a group that is not complete. Is the end of the file missing? ", file, call. = FALSE)
  }
  if (end < length(brace$depth)) {
    stop("`input` has a file with braces after the end of the document. Is there a brace without a pair? ", file, call. = FALSE)
  }
  # Ignore other text after the document
  if (brace$position[end] < nchar(x)) x <- substr(x, 1, brace$position[end])
  font_table <- rtf_group(x, "{\\fonttbl", brace)
  # The table is only a displayed text, such as "\\{\\fonttbl"
  if (is.null(font_table)) stop(not_rtf, call. = FALSE)
  color_table <- rtf_group(x, "{\\colortbl", brace)

  font <- grep("^\\{\\\\f[0-9]", inner_groups(font_table), value = TRUE)
  names(font) <- sub("^\\{\\\\f([0-9]+).*$", "\\1", font)

  # The body is between the tables and the brace that closes the document
  body <- x
  for (table in c(font_table, color_table)) {
    # The table before can already be removed with this one
    start <- regexpr(table, body, fixed = TRUE)
    if (start > 0) body <- substring_from(body, start + nchar(table))
  }
  # With `(?<!\\s)`, the search does not start again at each one of many spaces
  body <- sub("(?<!\\s)\\s*\\}\\s*$", "", body, perl = TRUE)

  # Word processors write many fonts with a group in them, such as `{\*\falt Arial}`. The number of a
  # font that is not used can be another font in other files. Most programs, and LibreOffice for files
  # of r2rtf, repeat the font of a style in the text
  # If two fonts have the same number, this only looks at the first one. `assemble_rtf()` stops if they
  # have different names
  has_group <- grepl("^.+\\{", font[names(font)])
  if (any(has_group)) {
    text <- body
    for (name in c("{\\stylesheet", "{\\*\\listtable", "{\\*\\defchp")) {
      group <- rtf_group(x, name, brace)
      if (!is.null(group)) text <- sub(group, "", text, fixed = TRUE)
    }
    # A backslash that is displayed is written as "\\\\"
    use <- regmatches(text, gregexpr("\\\\\\\\(*SKIP)(*FAIL)|\\\\f[0-9]+", text, perl = TRUE))[[1]]
    font <- font[!has_group | paste0("\\f", names(font)) %in% use]
  }

  # A file from assemble_rtf() already starts with a section
  body <- sub("^\\s*(\\\\sectd\\s*)?", "", body, perl = TRUE)

  # Page setup of the document to page setup of a section. rtflite writes a space after `\landscape`,
  # and its assemble_rtf() writes the margins in the same line. Most lines are rows of a table, so only
  # the lines that start with the first word are compared with the pattern
  line <- strsplit(body, "\n", fixed = TRUE)[[1]]
  setup <- which(startsWith(line, "\\paperw") | startsWith(line, "\\margl"))
  setup <- setup[grepl("^\\\\paperw[0-9]+\\\\paperh[0-9]+(\\\\landscape)?(\\\\marg[lrtb][0-9]+)*\\s*$|^\\\\margl[0-9]+\\\\margr", line[setup])]
  section <- c(
    paperw = "pgwsxn", paperh = "pghsxn", landscape = "lndscpsxn",
    margl = "marglsxn", margr = "margrsxn", margt = "margtsxn", margb = "margbsxn"
  )
  for (name in names(section)) {
    line[setup] <- sub(paste0("\\\\", name, "(?![a-z])"), paste0("\\\\", section[[name]]), line[setup], perl = TRUE)
  }

  list(font = font, color = color_table, body = paste(line, collapse = "\n"))
}

#' Use One Color Table for All Files
#'
#' The table of the first file keeps its numbers. The colors that it does not have are added, and
#' the text of the other files has the new numbers.
#'
#' @param rtf A list with the parts of each file from `read_rtf_parts()`.
#'
#' @return The list with the same color table in each file that has one.
#'
#' @noRd
combine_colors <- function(rtf) {
  has_color <- !vapply(rtf, function(x) is.null(x$color), logical(1))
  # Without a color table, all numbers are the default color, which has the number 0
  rtf[!has_color] <- lapply(rtf[!has_color], function(x) {
    x$body <- renumber_colors(x$body, 0)
    x
  })

  index <- which(has_color)
  color <- lapply(rtf[index], function(x) {
    # Each color ends with a semicolon. The first one is empty, for the default color
    x <- strsplit(sub("^\\{\\\\colortbl", "", x$color), ";", fixed = TRUE)[[1]]
    trimws(x[-length(x)])
  })

  all_color <- color[[1]]
  for (i in seq_along(index)) {
    all_color <- c(all_color, setdiff(color[[i]], all_color))
    number <- match(color[[i]], all_color)
    # A color can be more than one time in the table of r2rtf, such as "gray" and "grey"
    same <- which(color[[i]] == all_color[seq_along(color[[i]])])
    number[same] <- same
    rtf[[index[i]]]$body <- renumber_colors(rtf[[index[i]]]$body, number - 1)
  }

  table <- paste0("{\\colortbl\n", paste0(all_color, ";", collapse = "\n"), "\n}")
  for (i in index) rtf[[i]]$color <- table
  rtf
}

#' Replace the Numbers of Colors in RTF Code
#'
#' @param x A character string with RTF code.
#' @param number The new numbers of the colors 0, 1, 2, and so on.
#'
#' @noRd
renumber_colors <- function(x, number) {
  # Escaped characters are also matched, because `\\cf1` is a backslash and the text "cf1"
  word <- c(
    "brdrcf", "cb", "cbpat", "cf", "cfpat", "chcbpat", "chcfpat", "clcbpat", "clcfpat", "highlight",
    "trcbpat", "trcfpat", "ulc"
  )
  position <- gregexpr(paste0("\\\\[^a-zA-Z]|\\\\(", paste(word, collapse = "|"), ")[0-9]+"), x, perl = TRUE)
  code <- regmatches(x, position)[[1]]
  is_color <- grepl("[a-z][0-9]+$", code)
  name <- sub("[0-9]+$", "", code[is_color])
  old <- as.integer(substring(code[is_color], nchar(name) + 1))
  new <- number[old + 1]
  # A number that is not in the table is the default color
  new[is.na(new)] <- 0
  code[is_color] <- paste0(name, rtf_number(new))
  regmatches(x, position) <- list(code)
  x
}

#' Separate a Table from the Section Break Before It
#'
#' LibreOffice ignores the section break if there is no text between it and a table. It needs
#' two paragraphs, which can be empty, for example from `rtf_title("")`.
#'
#' @param x A character string with the body of an RTF document.
#' @param brace The result of `find_brace(x)`. It is only calculated if a group is before the table.
#'
#' @return The body, with small paragraphs before the first table if they are required.
#'
#' @noRd
separate_table <- function(x, brace = find_brace(x)) {
  # The table, and groups that are not displayed between the section break and the table. Fields and
  # pictures also have groups that start with `\*`. Escaped characters are skipped
  code <- paste0(
    "\\\\[\\\\{}](*SKIP)(*FAIL)|\\\\trowd(?![a-z])|",
    "\\{\\\\(header|footer|stylesheet|info|\\*\\\\(?!fldinst|shppict))"
  )
  before <- ""
  start <- 1
  for (position in gregexpr(code, x, perl = TRUE)[[1]]) {
    # There is no match, or it is part of a group that is not displayed
    if (position < start) next

    before <- paste0(before, substr(x, start, position - 1))
    if (substr(x, position, position) == "{") {
      start <- group_end(position, brace) + 1
      next
    }

    n_line <- lengths(regmatches(before, gregexpr("\\\\par(?![a-z])", before, perl = TRUE)))
    is_empty <- !nzchar(gsub("\\\\[a-z]+-?[0-9]* ?|[{}[:space:]]", "", before))
    if (is_empty && n_line < 2) {
      line <- strrep("{\\pard\\fs2\\par}\n", 2 - n_line)
      x <- paste0(substr(x, 1, position - 1), line, substring_from(x, position))
    }
    break
  }
  x
}

#' Find a Group in an RTF Document
#'
#' @param x A character string with RTF code.
#' @param start The start of the group.
#' @param brace The result of `find_brace(x)`.
#'
#' @return The RTF code of the first group, or `NULL` if there is none.
#'
#' @noRd
rtf_group <- function(x, start, brace = find_brace(x)) {
  position <- gregexpr(start, x, fixed = TRUE)[[1]]
  if (position[1] < 0) {
    return(NULL)
  }
  # The brace of a displayed text, such as "\\{\\header", is not the start of a group
  first <- match(position, brace$position)
  first <- first[!is.na(first)][1]
  if (is.na(first)) {
    return(NULL)
  }
  substr(x, brace$position[first], group_end(brace$position[first], brace))
}

# Groups in the group `x`, such as the fonts of a font table
inner_groups <- function(x) {
  brace <- find_brace(x)
  start <- brace$position[brace$depth == 2 & c(0, brace$depth[-length(brace$depth)]) == 1]
  vapply(start, function(i) substr(x, i, group_end(i, brace)), character(1))
}

# Name of a font without the control words before it, and without groups such as `{\*\falt Arial}`. The
# name can start with the code of a character, such as `\u23435`
font_name <- function(x) {
  x <- substr(x, 2, nchar(x) - 1)
  while (any(grepl("\\{[^{}]*\\}", x))) x <- gsub("\\{[^{}]*\\}", " ", x)
  trimws(sub(";.*$", "", sub("^(\\\\(?!uc?-?[0-9])[a-z]+-?[0-9]*|\\s)+", "", x, perl = TRUE)))
}

# Position of the brace that ends the group with the brace at `start`
group_end <- function(start, brace) {
  first <- match(start, brace$position)
  last <- which(brace$depth < brace$depth[first] & seq_along(brace$depth) > first)[1]
  brace$position[last]
}

# Position of the braces that start and end groups, and the number of open groups after each one
find_brace <- function(x) {
  # Braces of the displayed text, such as "\\{", are not part of a group. Most files have no such
  # characters, and the search is much faster without them
  pattern <- "[{}]"
  is_escaped <- vapply(c("\\{", "\\}"), grepl, logical(1), x = x, fixed = TRUE)
  if (any(is_escaped)) pattern <- paste0("\\\\[\\\\{}](*SKIP)(*FAIL)|", pattern)
  position <- gregexpr(pattern, x, perl = TRUE)[[1]]
  position <- position[position > 0]
  # Each character is one byte, because RTF code is ASCII
  is_start <- charToRaw(x)[position] == charToRaw("{")
  list(position = position, depth = cumsum(ifelse(is_start, 1, -1)))
}

#' Assemble Multiple RTF Table Listing and Figure Into One Word Document
#'
#' The function assemble multiple RTF table, listing, and figures into
#' one document as Microsoft Word (i.e., `docx`). Each file is a section with its own page size.
#'
#' @param input Character vector of file path. All files must exist.
#' @param output Character string to the output file path, with the extension `.docx`.
#' @param landscape Logical vector to determine page direction, with one value or one value for
#'   each file. If a file has the other direction, the width and height of its page are swapped.
#'
#' @section Specification:
#' \if{latex}{
#'   \itemize{
#'     \item Transfer files to toggle fields format in Word
#'     \item Insert into Word file using officer
#'   }
#' }
#' \if{html}{
#' The contents of this section are shown in PDF user manual only.
#' }
#'
#' @return The path of the output file, invisibly.
#'
#' @examplesIf r2rtf:::is_installed("officer") && r2rtf:::is_installed("systemfonts")
#'
#' library(officer)
#' library(magrittr)
#'
#' file <- replicate(2, tempfile(fileext = ".rtf"))
#' file1 <- head(iris) %>%
#'   rtf_body() %>%
#'   rtf_encode() %>%
#'   write_rtf(file[1])
#' file2 <- head(cars) %>%
#'   rtf_page(orientation = "landscape") %>%
#'   rtf_body() %>%
#'   rtf_encode() %>%
#'   write_rtf(file[2])
#' output <- tempfile(fileext = ".docx")
#'
#' assemble_docx(
#'   input = file,
#'   output = output,
#'   landscape = c(FALSE, TRUE)
#' )
#'
#' @export
assemble_docx <- function(input,
                          output,
                          landscape = FALSE) {
  # input checking
  check_assemble_files(input, output, extension = "docx")
  check_args(landscape, "logical", length = c(1, length(input)))

  # define variables
  input <- normalizePath(input)
  landscape <- rep(landscape, length.out = length(input))

  # assemble RTF
  if (!requireNamespace("officer")) {
    stop("The officer package is required but not installed.")
  }

  field <- ifelse(grepl("/", input),
    paste0("INCLUDETEXT \"", gsub("/", "\\\\\\\\", input), "\""),
    paste0("INCLUDETEXT \"", gsub("\\", "\\\\", input, fixed = "TRUE"), "\"")
  )
  # officer writes the text of a field as XML code
  field <- gsub("&", "&amp;", field, fixed = TRUE)
  field <- gsub("<", "&lt;", field, fixed = TRUE)
  field <- gsub(">", "&gt;", field, fixed = TRUE)

  # Each file is a section with its own page size, and with the margins of the template of officer
  margin <- officer::page_mar(
    bottom = 1417 / 1440, top = 1417 / 1440, right = 1417 / 1440, left = 1417 / 1440,
    header = 708 / 1440, footer = 708 / 1440, gutter = 0
  )
  section <- lapply(seq_along(input), function(i) {
    size <- rtf_page_size(input[i]) / 1440
    size <- sort(size, decreasing = landscape[i])
    officer::prop_section(
      page_size = officer::page_size(size[1], size[2], orient = if (landscape[i]) "landscape" else "portrait"),
      page_margins = margin,
      type = "nextPage"
    )
  })

  docx <- officer::read_docx()

  for (i in seq_along(input)) {
    docx <- officer::body_add_fpar(
      docx,
      officer::fpar(
        officer::ftext("Table "),
        officer::run_word_field("SEQ Table \\* ARABIC"),
        officer::run_linebreak(),
        officer::run_word_field(field[i])
      )
    )
    # The last file uses the last section, which each Word document has
    if (i < length(input)) {
      docx <- officer::body_end_block_section(docx, officer::block_section(section[[i]]))
    } else {
      docx <- officer::body_set_default_section(docx, section[[i]])
    }
  }

  create_output_dir(output)
  print(docx, target = output)

  invisible(output)
}

#' Page Size of an RTF File
#'
#' @param file The path of the file.
#'
#' @return The width and the height of the first page in twips. It is the default page of
#'   `rtf_page()` (Letter), if the file does not have a page size.
#'
#' @noRd
rtf_page_size <- function(file) {
  x <- readLines(file, warn = FALSE, skipNul = TRUE)
  # The first value of a control word. Two backslashes are a displayed backslash. A pattern for
  # the whole line would reach the limit of PCRE for the line of a large picture
  first_value <- function(word) {
    pattern <- paste0("(?<!\\\\)(?:\\\\\\\\)*\\\\(?:", word, ")[0-9]+")
    code <- regmatches(x, regexpr(pattern, x, perl = TRUE, useBytes = TRUE))
    as.numeric(sub("^.*[a-z]", "", code[1]))
  }

  # assemble_rtf() writes the page size as a property of a section
  size <- c(first_value("paperw|pgwsxn"), first_value("paperh|pghsxn"))
  if (anyNA(size) || any(size == 0)) {
    return(c(12240, 15840))
  }
  size
}
