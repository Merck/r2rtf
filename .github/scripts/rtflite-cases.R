# Write the arguments of all functions of r2rtf, and the output of the cases that rtflite
# compares with r2rtf. The workflow rtflite.yaml does this for two versions of r2rtf.
#
# Usage: Rscript rtflite-cases.R RTFLITE OUTPUT
# RTFLITE is a clone of rtflite, and OUTPUT a new directory

library(r2rtf)
rtflite <- commandArgs(TRUE)[1]
output <- commandArgs(TRUE)[2]
dir.create(file.path(output, "cases"), recursive = TRUE)

# One line for each argument, with its default value
arguments <- lapply(sort(getNamespaceExports("r2rtf"), method = "radix"), function(name) {
  default <- lapply(formals(getExportedValue("r2rtf", name)), deparse, width.cutoff = 500)
  default <- vapply(default, paste, character(1), collapse = " ")
  paste0(name, "(", names(default), ifelse(default == "", "", " = "), default, ")")
})
writeLines(unlist(arguments), file.path(output, "arguments.txt"))

# A case is a comment in a Python test that starts with ```{r, name} and ends with ```
error <- character()
for (file in list.files(file.path(rtflite, "tests"), "^test_.*[.]py$", full.names = TRUE)) {
  line <- sub("^ *# ?", "", readLines(file))
  for (start in grep("^```[{]r, .*[}]$", line)) {
    code <- line[-seq_len(start)]
    code <- code[seq_len(which(code == "```")[1] - 1)]
    name <- paste0(sub("[.]py$", "", basename(file)), "/", gsub("^.*, |[}]$", "", line[start]))

    # A new session for each case, as in rtflite
    result <- file.path(output, "cases", name)
    dir.create(dirname(result), showWarnings = FALSE)
    message <- tempfile()
    script <- tempfile(fileext = ".R")
    writeLines(code, script)
    if (system2("Rscript", shQuote(script), stdout = result, stderr = message) != 0) {
      file.remove(result)
      error <- c(error, paste0(name, ": ", paste(readLines(message), collapse = " ")))
    }
  }
}
writeLines(error, file.path(output, "errors.txt"))

n <- length(list.files(file.path(output, "cases"), recursive = TRUE))
cat(n, "cases with output,", length(error), "with an error\n")
if (n == 0) stop("No case has output, so the versions can not be compared")
