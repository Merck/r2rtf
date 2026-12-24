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

  file_pattern <- paste0("\\.", format, "$")

  # A new directory does not have files of earlier conversions
  tmp_dir <- tempfile("rtf_convert")
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  # Add blank cell for html output
  if (format == "html") {
    input_convert <- file.path(tmp_dir, basename(input))

    for (i in seq_along(input)) {
      x <- readLines(input[i])
      x <- update_cellx(x)

      index <- grep("^\\{\\\\pard", x)

      x_cell <- gsub("\\\\par", "\\\\cell", x[index])
      x_cell <- paste0(
        "\\trowd\\trgaph108\\trleft0\\trqc\\cellx", attr(x, "max_twip"), "\n",
        x_cell, "\n\\intbl\\row\\pard"
      )

      x[index] <- x_cell

      write_rtf(x, input_convert[i])
    }
  } else {
    input_convert <- input
  }

  # LibreOffice writes figures to other files, unless they are embedded. The rest is the
  # default filter for HTML files.
  convert_to <- if (format == "html") "html:HTML (StarWriter):EmbedImages" else format

  # LibreOffice cannot run twice with the same profile, for example if it is open
  profile <- file.path(normalizePath(tempdir()), "libreoffice")
  profile <- paste0("file://", utils::URLencode(profile))

  # Convert RTF to PDF
  for (i in seq_along(input_convert)) {
    message <- suppressWarnings(system2(
      sys_cmd,
      c(
        shQuote(paste0("-env:UserInstallation=", profile)),
        "--headless", "--convert-to", shQuote(convert_to),
        "--outdir", shQuote(tmp_dir), shQuote(path.expand(input_convert[i]))
      ),
      stdout = TRUE, stderr = TRUE, env = libreoffice_env
    ))

    # LibreOffice does not always report an error with its exit status
    status <- attr(message, "status")
    file <- paste0(sub("\\.[^.]*$", "", basename(input_convert[i])), ".", format)
    if (!is.null(status) || !file.exists(file.path(tmp_dir, file))) {
      stop("File conversion error: ", input[i], "\n", paste(message, collapse = "\n"), call. = FALSE)
    }
  }

  if ((!overwrite)) {
    out_file <- list.files(output_dir)
    tmp_file <- list.files(tmp_dir, pattern = file_pattern)
    tmp_file <- tmp_file[tmp_file %in% out_file]

    for (i in seq_along(tmp_file)) {
      out_path <- file.path(output_dir, tmp_file[i])
      tmp_path <- file.path(tmp_dir, tmp_file[i])

      a <- readLines(out_path, encoding = "UTF-8", warn = FALSE)
      b <- readLines(tmp_path, encoding = "UTF-8", warn = FALSE)

      if (format == "pdf") {
        a_end <- max(grep("<</Creator", a))
        b_end <- max(grep("<</Creator", b))
      } else {
        a_end <- length(a)
        b_end <- length(b)
      }

      if (identical(a[1:a_end], b[1:b_end])) file.remove(file.path(tmp_dir, tmp_file[i]))
    }
  }

  # Copy file with difference
  tmp_file <- list.files(tmp_dir, pattern = file_pattern)
  copied <- file.copy(file.path(tmp_dir, tmp_file), file.path(output_dir, tmp_file), overwrite = TRUE)
  if (!all(copied)) {
    stop("Can't write file: ", paste(file.path(output_dir, tmp_file)[!copied], collapse = ", "), call. = FALSE)
  }

  # Output path
  output_path <- file.path(
    output_dir,
    paste0(sub("\\.[^.]*$", "", basename(input_convert)), ".", format)
  )

  # Rename file
  if (!is.null(output_file)) {
    renamed <- file.rename(from = output_path, to = file.path(output_dir, output_file))
    output_path <- file.path(output_dir, output_file)
    if (!all(renamed)) {
      stop("Can't write file: ", paste(output_path[!renamed], collapse = ", "), call. = FALSE)
    }
  }

  # Fix height for html
  if (format == "html") {
    # Read the file first, because old R versions open it for writing before they need the text
    html <- readLines(output_path, warn = FALSE)
    writeLines(gsub("line-height:.*;", "", html), output_path)
  }

  invisible(output_path)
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

  origin <- paste0("\\\\cellx", cellx_num[cellx_num != cellx_update])
  convert <- paste0("\\\\cellx", cellx_update[cellx_num != cellx_update])

  for (i in seq_along(origin)) {
    x[index] <- gsub(origin[i], convert[i], x[index])
  }

  attr(x, "max_twip") <- max(cellx_num, na.rm = TRUE)

  x
}
