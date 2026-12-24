# Write the output of the articles again: render the articles, which write the RTF files, and
# convert each RTF file to the PDF file that the article displays.
#
# Run it in the root directory of the repository, if a change has an effect on the RTF code:
#
#   Rscript vignettes/update-output.R          # RTF and PDF files, needs LibreOffice
#   Rscript vignettes/update-output.R rtf      # only RTF files
#
# Files without a difference are not written again. Look at the changed files before the commit.

pkgload::load_all(quiet = TRUE)

for (article in list.files("vignettes", "[.]Rmd$", full.names = TRUE)) {
  message(article)
  rmarkdown::render(article, output_dir = tempfile(), quiet = TRUE, envir = new.env(parent = globalenv()))
}

if (!identical(commandArgs(TRUE), "rtf")) {
  convert <- function(name, format) {
    r2rtf:::rtf_convert_format(
      input = file.path("vignettes/rtf", name),
      output_dir = file.path("vignettes", format),
      format = format
    )
  }
  convert(list.files("vignettes/rtf", "[.]rtf$"), "pdf")
  # The only HTML file that an article displays
  convert("border-type.rtf", "html")
}
