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

#' @title Write an RTF Table or Figure to an RTF File
#'
#' @description
#' The write_rtf function writes rtf encoding string to an .rtf file
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Export a single RTF string into an file using \code{write} function.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @param rtf The RTF code from `rtf_encode()`, or the lines of an RTF file. Other text
#'   is an error.
#' @param file A character string naming a file to save rtf file. The directory is
#'   created if it does not exist. As in `write()`, it can also be a connection, such
#'   as `stdout()`, or `""` to write to the console.
#'
#' @return The path of the file, invisibly.
#'
#' @export
write_rtf <- function(rtf, file) {
  check_rtf(rtf)
  # The result of rtf_encode(verbose = TRUE) has the parts of the document
  if (is.list(rtf) && "info" %in% names(rtf)) rtf <- combine_rtf_parts(rtf)

  if (is.character(file) || is.null(file) || is.logical(file)) check_output_file(file)
  # write() also accepts a connection, "" for the console, and "|command"
  if (is.character(file) && !grepl("^$|^[|]", file)) create_output_dir(file)
  write(paste(unlist(rtf), collapse = "\n"), file)

  invisible(file)
}

#' Check That an Object Is RTF Code
#'
#' @param rtf An object, as in `write_rtf()`.
#'
#' @noRd
check_rtf <- function(rtf) {
  text <- unlist(rtf)
  if (!is.character(text) || !isTRUE(startsWith(text[1], "{\\rtf"))) {
    stop("`rtf` must be RTF code that starts with \"{\\rtf\". Is `rtf_encode()` missing?", call. = FALSE)
  }
}

#' Check the Path of an Output File
#'
#' @param file The path of a file.
#'
#' @noRd
check_output_file <- function(file) {
  check_args(file, type = "character")
  check_value(file)
  if (length(file) != 1) {
    stop("`file` must be the path of one file; got ", length(file), " values", call. = FALSE)
  }
  # A command of write_rtf(), such as "|split - parts/", can end with a slash
  if (dir.exists(file) || grepl("^[^|].*/$", file)) {
    stop("Can't write file: ", file, " is a directory", call. = FALSE)
  }
}

#' Create the Directory of an Output File
#'
#' @param file The path of a file.
#'
#' @return The path of the directory.
#'
#' @noRd
create_output_dir <- function(file) {
  output_dir <- dirname(file)
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
  }
  output_dir
}

#' Write a Paragraph to an RTF File
#'
#' @param rtf rtf code for text paragraph, obtained using `rtf_paragraph(text,...)` function
#' @param file file name to save rtf text paragraph, eg. filename.rtf
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Define table color using \code{color_table()} and translate in RTF syntax.
#'    \item Initiate rtf using \code{as_rtf_init()} and \code{as_rtf_font()}.
#'    \item Combine the text with other components into a single RTF code string.
#'    \item Output the paragraph into a file.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @noRd
write_rtf_para <- function(rtf, file) {
  start_rtf <- paste(
    as_rtf_init(),
    as_rtf_font(),
    rtf_color_table(),
    sep = "\n"
  )

  rtf <- paste(start_rtf, "{\\pard \\par}", paste(rtf, collapse = ""), as_rtf_end(), sep = "\n")
  write(rtf, file)

  invisible(file)
}

#' Write an RTF Table or Figure to a DOCX File
#'
#' @description
#' The write_docx function writes an RTF encoding string to a .docx file
#' by first writing to a temporary RTF file and then converting it to DOCX
#' using LibreOffice.
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Write RTF encoding to a temporary RTF file.
#'    \item Convert RTF to DOCX using LibreOffice command-line tool via \code{rtf_convert_format()}.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @param rtf The RTF code from `rtf_encode()`, or the lines of an RTF file. Other text
#'   is an error.
#' @param file A character string naming a file to save docx file.
#'
#' @details
#' This function requires LibreOffice to be installed on the system.
#' The function uses the internal \code{rtf_convert_format()} function
#' to perform the conversion from RTF to DOCX format.
#' If LibreOffice is not found, set its path with `options(r2rtf.libreoffice = )`.
#'
#' Currently only Unix/Linux/macOS systems are supported.
#'
#' @return The path of the file, invisibly.
#'
#' @export
write_docx <- function(rtf, file) {
  write_converted(rtf, file, format = "docx")
}

#' Write an RTF Table or Figure to an HTML File
#'
#' @description
#' The write_html function writes an RTF encoding string to an .html file
#' by first writing to a temporary RTF file and then converting it to HTML
#' using LibreOffice. Figures are inside the HTML file. A PNG figure keeps the exact
#' picture. LibreOffice compresses a JPEG figure again, which can reduce its quality.
#' The page numbers are those of the page breaks in the RTF code, so a page that is too long
#' for the paper is one page. The page header and page footer are displayed once, with the
#' number of the first page.
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Write RTF encoding to a temporary RTF file.
#'    \item Convert RTF to HTML using LibreOffice command-line tool via \code{rtf_convert_format()}.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @param rtf The RTF code from `rtf_encode()`, or the lines of an RTF file. Other text
#'   is an error.
#' @param file A character string naming a file to save html file.
#'
#' @details
#' This function requires LibreOffice to be installed on the system.
#' The function uses the internal \code{rtf_convert_format()} function
#' to perform the conversion from RTF to HTML format.
#' If LibreOffice is not found, set its path with `options(r2rtf.libreoffice = )`.
#'
#' Currently only Unix/Linux/macOS systems are supported.
#'
#' @return The path of the file, invisibly.
#'
#' @export
write_html <- function(rtf, file) {
  write_converted(rtf, file, format = "html")
}

#' Write an RTF Table or Figure to a PDF File
#'
#' @description
#' The write_pdf function writes an RTF encoding string to a .pdf file
#' by first writing to a temporary RTF file and then converting it to PDF
#' using LibreOffice.
#'
#' @section Specification:
#' \if{latex}{
#'  \itemize{
#'    \item Write RTF encoding to a temporary RTF file.
#'    \item Convert RTF to PDF using LibreOffice command-line tool via \code{rtf_convert_format()}.
#'  }
#'  }
#' \if{html}{The contents of this section are shown in PDF user manual only.}
#'
#' @param rtf The RTF code from `rtf_encode()`, or the lines of an RTF file. Other text
#'   is an error.
#' @param file A character string naming a file to save pdf file.
#'
#' @details
#' This function requires LibreOffice to be installed on the system.
#' The function uses the internal \code{rtf_convert_format()} function
#' to perform the conversion from RTF to PDF format.
#' If LibreOffice is not found, set its path with `options(r2rtf.libreoffice = )`.
#'
#' Currently only Unix/Linux/macOS systems are supported.
#'
#' @return The path of the file, invisibly.
#'
#' @export
write_pdf <- function(rtf, file) {
  write_converted(rtf, file, format = "pdf")
}

#' Write an RTF Encoding String to a File in Another Format
#'
#' @param rtf The RTF code from `rtf_encode()`, or the lines of an RTF file. Other text
#'   is an error.
#' @param file The path of the file.
#' @param format The format of the file. See `rtf_convert_format()`.
#'
#' @return The path of the file, invisibly.
#'
#' @noRd
write_converted <- function(rtf, file, format) {
  check_rtf(rtf)
  check_output_file(file)
  if (file == "") stop("`file` must be the path of a file; got \"\"", call. = FALSE)

  # Create output directory if it doesn't exist
  output_dir <- create_output_dir(file)

  # Create a temporary RTF file
  tmpdir <- tempfile(pattern = "r2rtf_")
  dir.create(tmpdir)
  on.exit(unlink(tmpdir, recursive = TRUE), add = TRUE)

  file_basename <- tools::file_path_sans_ext(basename(file))
  rtf_path <- file.path(tmpdir, paste0(file_basename, ".rtf"))
  write_rtf(rtf, rtf_path)

  # Convert the RTF file using existing rtf_convert_format function
  rtf_convert_format(
    input = rtf_path,
    output_file = basename(file),
    output_dir = output_dir,
    format = format,
    overwrite = TRUE
  )

  invisible(file)
}
