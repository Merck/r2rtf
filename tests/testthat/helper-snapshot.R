#' Snapshot of RTF Code with One Row in Each Line
#'
#' `expect_snapshot_output()` displays a document as one long line, so a change in one cell is
#' difficult to find in the difference. This function writes each line of the RTF code in its
#' own line of the snapshot.
#'
#' @param x RTF code: a character vector, or a list as from `rtf_encode()`.
expect_snapshot_rtf <- function(x) {
  expect_snapshot_output(print_rtf(x))
}

print_rtf <- function(x, name = NULL) {
  if (is.list(x) && !is.data.frame(x)) {
    names <- if (is.null(names(x))) paste0("[[", seq_along(x), "]]") else paste0("$", names(x))
    for (i in seq_along(x)) print_rtf(x[[i]], name = paste0(name, names[i]))
    return(invisible(x))
  }

  if (!is.null(name)) cat(name, "\n", sep = "")
  if (is.character(x)) {
    for (i in seq_along(x)) {
      if (length(x) > 1) cat("[", i, "]\n", sep = "")
      # The line break at the end keeps empty lines at the end of the text
      text <- strsplit(paste0(x[i], "\n"), "\n", fixed = TRUE)[[1]]
      # The data of a figure is one long line
      text <- gsub("([0-9a-f]{100})(?=[0-9a-f])", "\\1\n", text, perl = TRUE)
      cat(text, sep = "\n")
      cat("\n")
    }
  } else {
    print(x)
    cat("\n")
  }

  for (i in setdiff(names(attributes(x)), c("names", "row.names", "class", "dim", "dimnames"))) {
    print_rtf(attr(x, i), name = paste0(name, "@", i))
  }
  invisible(x)
}
