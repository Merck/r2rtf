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

#' Convert RTF file to Other Format
#'
#' This is an experimental function.
#'
#' Convert RTF files to PDF or DOCX files. Require `libreoffice`.
#'
#' @param input A vector of file paths for the input file to be converted.
#' @param output_file A vector of filename for the output file.
#' Default is the same filename for input.
#' @param output_dir The output directory for the converted `output_dir`.
#' @param format Converted file format extension. Currently support "pdf"
#'   or "docx" or "html"
#' @param overwrite logical; should existing destination files be overwritten?
#'
#' @return A vector of file paths for the converted files.
#'
#' @noRd
rtf_convert_format <- function(input,
                               output_file = NULL,
                               output_dir = ".",
                               format = "pdf",
                               overwrite = FALSE) {
  if (length(input) == 0) stop("`input` can't be null.")

  format <- tolower(format)
  match_arg(format, c("pdf", "docx", "html"))

  # Check libreoffice dependency
  sys_cmd <- find_libreoffice()

  # A new directory for each file, because the files can have the same name
  tmp_dir <- file.path(tempfile("rtf_convert"), seq_along(input))
  for (directory in tmp_dir) dir.create(directory, recursive = TRUE)
  on.exit(unlink(dirname(tmp_dir[1]), recursive = TRUE), add = TRUE)

  # The files that LibreOffice writes, and the files of the user
  tmp_file <- file.path(tmp_dir, paste0(sub("\\.[^.]*$", "", basename(input)), ".", format))
  output_path <- file.path(output_dir, if (is.null(output_file)) basename(tmp_file) else output_file)

  # A file must not replace the output of another file. The same file can be there several times
  for (path in unique(output_path[duplicated(output_path)])) {
    file <- input[output_path == path]
    if (length(unique(normalizePath(file, mustWork = FALSE))) > 1) {
      stop("`input` has different files with the output file ", path, ": ", paste(file, collapse = ", "), call. = FALSE)
    }
  }

  # Add blank cell for html output
  if (format == "html") {
    input_convert <- file.path(tmp_dir, basename(input))

    for (i in seq_along(input)) {
      x <- replace_page_fields(readLines(input[i]))
      x <- update_cellx(x)

      index <- grep("^\\{\\\\pard", x)
      # A figure has no cells
      max_twip <- attr(x, "max_twip")
      if (!is.null(max_twip)) max_twip <- rtf_number(max_twip)

      row_start <- paste0("\\trowd\\trgaph108\\trleft0\\trqc\\cellx", max_twip, "\n")
      row_end <- "\n\\intbl\\row\\pard"
      # Each paragraph is a cell. A `\par` in the text is a line break. An escaped backslash, as in
      # "C:\\\\params", is skipped
      skip <- "\\\\\\\\(*SKIP)(*FAIL)|"
      x_cell <- gsub(paste0(skip, "\\\\par\\}(?=$|\\\\page|\\{\\\\pard)"), "\\\\cell}", x[index], perl = TRUE)
      x_cell <- gsub(paste0(skip, "\\\\par(?![a-z])"), "\\\\line", x_cell, perl = TRUE)
      x_cell <- gsub(paste0(skip, "\\\\pard(?![a-z])"), "\\\\celld", x_cell, perl = TRUE)
      # Several paragraphs in one line are several rows
      x_cell <- gsub(
        "\\cell}{\\celld", paste0("\\cell}", row_end, "\n", row_start, "{\\celld"), x_cell,
        fixed = TRUE
      )
      x[index] <- paste0(row_start, x_cell, row_end)

      write_rtf(x, input_convert[i])
    }
  } else {
    input_convert <- input
  }

  # LibreOffice writes figures to other files, unless they are embedded. The rest is the
  # default filter for HTML files.
  convert_to <- if (format == "html") "html:HTML (StarWriter):EmbedImages" else format

  # LibreOffice cannot run twice with the same profile, for example if it is open. The processes of
  # parallel::mclapply() have the same tempdir(), so each call has its own profile
  profile <- file.path(normalizePath(dirname(tmp_dir[1])), "profile")
  profile <- paste0("file://", utils::URLencode(profile))

  # Convert RTF to PDF
  for (i in seq_along(input_convert)) {
    message <- suppressWarnings(system2(
      sys_cmd,
      c(
        shQuote(paste0("-env:UserInstallation=", profile)),
        "--headless", "--convert-to", shQuote(convert_to),
        "--outdir", shQuote(tmp_dir[i]), shQuote(path.expand(input_convert[i]))
      ),
      stdout = TRUE, stderr = TRUE, env = libreoffice_env
    ))

    # LibreOffice does not always report an error with its exit status
    status <- attr(message, "status")
    if (!is.null(status) || !file.exists(tmp_file[i])) {
      stop("File conversion error: ", input[i], "\n", paste(message, collapse = "\n"), call. = FALSE)
    }

    # Fix height for html
    if (format == "html") {
      # Read the file first, because old R versions open it for writing before they need the text
      html <- readLines(tmp_file[i], warn = FALSE)
      writeLines(gsub("line-height:.*;", "", html), tmp_file[i])
    }
  }

  for (i in seq_along(tmp_file)) {
    # Do not copy a file without difference
    if (!overwrite && file.exists(output_path[i]) && !dir.exists(output_path[i]) &&
      identical(file_content(output_path[i], format), file_content(tmp_file[i], format))) {
      next
    }

    # file.copy() would write into a directory
    if (dir.exists(output_path[i]) || !file.copy(tmp_file[i], output_path[i], overwrite = TRUE)) {
      stop("Can't write file: ", output_path[i], call. = FALSE)
    }
  }

  invisible(output_path)
}

# The bytes of a file without the time of the conversion. A PDF file has it at the end and in its
# metadata, and a DOCX file has it for each file in it
file_content <- function(path, format) {
  if (format == "docx") {
    directory <- tempfile("docx")
    on.exit(unlink(directory, recursive = TRUE), add = TRUE)
    # An invalid file does not have any content
    suppressWarnings(utils::unzip(path, exdir = directory))
    file <- list.files(directory, recursive = TRUE, all.files = TRUE)
    content <- lapply(file.path(directory, file), file_content, format = "")
    names(content) <- file
    return(content)
  }

  content <- readBin(path, "raw", file.size(path))
  if (format == "pdf") {
    end <- grepRaw("<</Creator", content, fixed = TRUE, all = TRUE)
    if (length(end) > 0) content <- content[seq_len(max(end))]

    # New versions of LibreOffice also have the time in the metadata, such as <xmp:CreateDate>
    date <- "<xmp:[A-Za-z]+Date>[^<]*"
    start <- grepRaw(date, content, all = TRUE)
    n <- lengths(grepRaw(date, content, all = TRUE, value = TRUE))
    if (length(start) > 0) content <- content[-(rep(start, n) + sequence(n) - 1)]
  }
  content
}

# R sets the variable for its own libraries. With this value, LibreOffice does not
# find its libraries on some systems, such as Ubuntu 24.04.
libreoffice_env <- "LD_LIBRARY_PATH="

#' Find LibreOffice
#'
#' The option `r2rtf.libreoffice` sets the path of the program. Otherwise, it is
#' searched in the `PATH`, and in the default directory on macOS.
#'
#' @return The path of the program.
#'
#' @noRd
find_libreoffice <- function() {
  if (.Platform$OS.type != "unix") {
    stop("Only Unix/Linux/macOS is currently supported.")
  }

  path <- getOption("r2rtf.libreoffice")
  if (!is.null(path)) {
    if (!nzchar(Sys.which(path))) {
      stop("Can't find libreoffice at option `r2rtf.libreoffice`: ", path)
    }
    return(path)
  }

  # Names with a version, such as libreoffice24.8, with the latest version first
  directory <- strsplit(Sys.getenv("PATH"), .Platform$path.sep, fixed = TRUE)[[1]]
  file <- unique(list.files(directory, "^libreoffice[0-9]+[.][0-9]+$"))
  version <- numeric_version(sub("libreoffice", "", file, fixed = TRUE))
  sys_cmd <- c(
    file[order(version, decreasing = TRUE)], "libreoffice", "soffice",
    "/Applications/LibreOffice.app/Contents/MacOS/soffice"
  )

  sys_cmd <- sys_cmd[nzchar(Sys.which(sys_cmd))]
  if (length(sys_cmd) == 0) stop("Can't find libreoffice.")

  # Libreoffice version require to be >= 7.1
  version <- suppressWarnings(system2(sys_cmd[1], "--version", stdout = TRUE, stderr = TRUE, env = libreoffice_env))
  # Other lines can be warnings that also have numbers
  version <- grep("LibreOffice [0-9]", version, value = TRUE)
  version <- unlist(regmatches(version, regexpr("[0-9]+[.][0-9]+", version)))
  if (length(version) > 0 && numeric_version(version[1]) < "7.1") {
    stop("libreoffice version must be >= 7.1.")
  }

  sys_cmd[1]
}

#' Replace the Fields for Page Numbers by Numbers
#'
#' An HTML file has no pages, so LibreOffice displays numbers without a meaning for these fields.
#'
#' @param x A character vector with the lines of an RTF document.
#'
#' @return `x` with the number of the page and the number of pages. The page header and page footer
#'   are before the first page break, so they have the number of the first page.
#'
#' @noRd
replace_page_fields <- function(x) {
  # An escaped backslash is skipped. The text can have bytes that are not valid
  code <- paste(c(
    "\\\\\\\\(*SKIP)(*FAIL)", "\\\\(?:page|sect|pgnrestart)(?![a-z])", "\\\\chpgn(?![a-z]) ?",
    "\\{\\\\field\\{\\\\\\*\\\\fldinst NUMPAGES \\}\\}"
  ), collapse = "|")
  text <- paste(x, collapse = "\n")
  position <- gregexpr(code, text, perl = TRUE, useBytes = TRUE)
  field <- regmatches(text, position)[[1]]
  is_page <- startsWith(field, "\\chpgn")
  is_total <- startsWith(field, "{")
  if (!any(is_page, is_total)) {
    return(x)
  }

  # Each file from assemble_rtf() is a section, and can start its page numbers again
  page <- 1 + cumsum(field %in% c("\\page", "\\sect"))
  number <- page - cummax(ifelse(field == "\\pgnrestart", page, 1)) + 1
  # The braces separate the number from a control word before it, such as `\tab`
  field[is_page] <- paste0("{", rtf_number(number[is_page]), "}")
  field[is_total] <- paste0("{", rtf_number(max(page)), "}")
  regmatches(text, position) <- list(field)
  x <- strsplit(text, "\n", fixed = TRUE, useBytes = TRUE)[[1]]
  Encoding(x) <- "unknown"
  x
}

#' Update RTF border twips
#'
#' @param x a character vector of RTF encoding.
#' @param tolerance tolerance of the difference for `\\cellx`.
#'
#' @return a character vector of RTF encoding.
#'
#' @keywords internal
#'
#' @noRd
update_cellx <- function(x, tolerance = 5) {
  cellx <- regmatches(x, gregexpr("cellx([0-9]+)", x))

  index <- sapply(cellx, function(x) length(x) > 0)

  cellx_num <- sort(as.numeric(gsub("cellx", "", unique(unlist(cellx)))))

  if (length(cellx_num) == 0) {
    return(x)
  }

  cellx_diff <- cumsum(c(tolerance + 1, diff(cellx_num)) > tolerance)

  cellx_update <- unlist(tapply(cellx_num, cellx_diff, function(x) rep(max(x), length(x))))

  origin <- paste0("\\\\cellx", rtf_number(cellx_num[cellx_num != cellx_update]))
  convert <- paste0("\\\\cellx", rtf_number(cellx_update[cellx_num != cellx_update]))

  for (i in seq_along(origin)) {
    x[index] <- gsub(origin[i], convert[i], x[index])
  }

  attr(x, "max_twip") <- max(cellx_num, na.rm = TRUE)

  x
}
