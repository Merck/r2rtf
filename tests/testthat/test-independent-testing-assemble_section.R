create <- function(name, title, ..., header = NULL, color = NULL) {
  file <- file.path(tempdir(), name)
  tbl <- data.frame(a = "1", b = "x") |> rtf_page(...)
  if (!is.null(header)) tbl <- rtf_page_header(tbl, header)
  tbl |>
    rtf_title(title) |>
    rtf_body(text_color = color) |>
    rtf_encode() |>
    write_rtf(file)
}

assemble <- function(...) {
  output <- tempfile(fileext = ".rtf")
  assemble_rtf(c(...), output)
  paste(readLines(output), collapse = "\n")
}

sections <- function(x) strsplit(x, "\\sectd", fixed = TRUE)[[1]][-1]

# The width of each page in LibreOffice
page_width <- function(...) {
  output <- tempfile(fileext = ".rtf")
  assemble_rtf(c(...), output)
  pdf <- rtf_convert_format(output, output_dir = tempdir())
  on.exit(unlink(c(output, pdf)))
  box <- grepRaw("/MediaBox *\\[ *0 0 [0-9]+", readBin(pdf, "raw", file.size(pdf)), all = TRUE, value = TRUE)
  as.numeric(sub(".* ", "", vapply(box, rawToChar, character(1))))
}

is_closed_at_end <- function(x) {
  brace <- regmatches(x, gregexpr("[{}]", x))[[1]]
  depth <- cumsum(ifelse(brace == "{", 1, -1))
  which(depth == 0)[1] == length(depth) && grepl("}\\s*$", x)
}

test_that("each file keeps its page setup and header", {
  portrait <- create("portrait.rtf", "T1", header = "HEADER-ONE")
  landscape <- create("landscape.rtf", "T2", orientation = "landscape", header = "HEADER-TWO")

  x <- assemble(portrait, landscape, portrait)
  expect_true(is_closed_at_end(x))
  x <- sections(x)
  expect_length(x, 3)
  expect_equal(grepl("\\pgwsxn12240\\pghsxn15840", x, fixed = TRUE), c(TRUE, FALSE, TRUE))
  expect_equal(grepl("\\pgwsxn15840\\pghsxn12240\\lndscpsxn", x, fixed = TRUE), c(FALSE, TRUE, FALSE))
  expect_equal(grepl("HEADER-ONE", x), c(TRUE, FALSE, TRUE))
  expect_equal(grepl("HEADER-TWO", x), c(FALSE, TRUE, FALSE))
  expect_true(all(grepl("\\marglsxn", x, fixed = TRUE)))
  expect_false(any(grepl("\\\\paperw|\\\\margl[0-9]", x)))
})

test_that("a file without a header does not have the header of the file before it", {
  x <- sections(assemble(
    create("plain.rtf", "T1"), create("header.rtf", "T2", header = "HEADER"), create("plain.rtf", "T1")
  ))
  expect_equal(grepl("{\\header", x, fixed = TRUE), c(FALSE, TRUE, TRUE))
  expect_equal(grepl("{\\header\\pard\\fs2\\par}", x, fixed = TRUE), c(FALSE, FALSE, TRUE))

  # The second file has a header, but not in its first section
  assembled <- file.path(tempdir(), "assembled.rtf")
  assemble_rtf(c(create("plain.rtf", "T1"), create("header.rtf", "T2", header = "HEADER")), assembled)
  x <- sections(assemble(create("header.rtf", "T2", header = "HEADER"), assembled))
  expect_equal(grepl("HEADER", x), c(TRUE, FALSE, TRUE))
  expect_equal(grepl("{\\header\\pard\\fs2\\par}", x, fixed = TRUE), c(FALSE, TRUE, FALSE))
})

test_that("a figure that fits below its title stays on this page after a file with a page header", {
  skip_on_cran()
  skip_on_os("windows")
  skip_if(inherits(try(find_libreoffice(), silent = TRUE), "try-error"), "LibreOffice is not installed")

  none <- create("none.rtf", "T1")
  text <- data.frame(a = "x") |>
    rtf_page_header("Header") |>
    rtf_page_footer("Footer") |>
    rtf_body() |>
    rtf_encode() |>
    write_rtf(file.path(tempdir(), "text.rtf"))
  # The height is between the largest one alone, and the one below or above an empty line of 12 points
  figure <- function(orientation, width, height) {
    rtf_read_figure(test_path("fig", "fig2.png")) |>
      rtf_page(orientation = orientation) |>
      rtf_title("Figure") |>
      rtf_figure(fig_width = width, fig_height = height) |>
      rtf_encode(doc_type = "figure") |>
      write_rtf(file.path(tempdir(), paste0(orientation, ".rtf")))
  }
  landscape <- figure("landscape", 8, 4.56)
  portrait <- figure("portrait", 6, 7.31)

  expect_equal(page_width(landscape), 792)
  expect_equal(page_width(portrait), 612)
  for (first in c(none, text)) {
    expect_equal(page_width(first, landscape, portrait, landscape), c(612, 792, 612, 792))
  }
})

test_that("a section that starts with a table has the small paragraphs that LibreOffice needs", {
  file <- function(name, ...) {
    x <- data.frame(a = name) |> rtf_page()
    for (f in list(...)) x <- f(x)
    write_rtf(rtf_encode(rtf_body(x)), file.path(tempdir(), name))
  }
  line <- "{\\pard\\fs2\\par}\n"
  n_line <- function(x) lengths(regmatches(x, gregexpr(line, x, fixed = TRUE)))

  table <- file("table.rtf")
  header <- file("table_header.rtf", rtf_page_header, function(x) rtf_page_footer(x, "Footer"))
  title <- file("title.rtf", function(x) rtf_title(x, "Title"))
  subline <- file("subline.rtf", function(x) rtf_subline(x, "Subline"))
  empty <- file("empty.rtf", function(x) rtf_title(x, ""))
  empty_2 <- file("empty_2.rtf", function(x) rtf_subline(rtf_title(x, ""), ""))

  # Two paragraphs, which can be an empty title. The first file does not need them
  x <- sections(assemble(table, title, table, header, subline, empty, empty_2, table))
  expect_equal(n_line(x), c(0, 0, 2, 2, 0, 1, 0, 2))
  for (i in c(3, 4, 6, 8)) {
    start <- regexpr(line, x[i], fixed = TRUE)
    expect_lt(regexpr("\\headery", x[i], fixed = TRUE), start)
    after <- gsub(line, "", substring(x[i], start), fixed = TRUE)
    expect_true(startsWith(after, "\\trowd"))
  }

  # The section break is in a small paragraph
  expect_true(all(endsWith(x[-8], "\n{\\pard\\fs2\\sect}\n")))
  expect_false(grepl("\\sect}", x[8], fixed = TRUE))
  expect_false(grepl("\\fs2\\", assemble(table), fixed = TRUE))

  # Braces and backslashes in the page header are text
  for (text in c("Set { open", "Set } open", "D:\\trowdata\\t1.R", "\\\\trowd\\\\trgaph")) {
    special <- file("special.rtf", function(x) rtf_page_header(x, text))
    x <- sections(assemble(special, special))
    expect_equal(n_line(x), c(0, 2))
    expect_equal(sub(line, "", sub(line, "", x[2], fixed = TRUE), fixed = TRUE), sub("\n{\\pard\\fs2\\sect}\n", "\n}", x[1], fixed = TRUE))
  }
})

# A file with code of a word processor after the font table
saved_file <- function(...) {
  file <- tempfile("saved", fileext = ".rtf")
  writeLines(c("{\\rtf1\\ansi", "{\\fonttbl{\\f0\\froman Times;}}", ..., "}"), file)
  file
}

test_that("each file starts on a new page, also if a word processor saved it", {
  type <- c("none", "col", "even", "odd", "page")
  file <- vapply(type, function(x) {
    x <- paste0("\\sbk", x)
    saved_file(paste0("\\deftab720\\sectd", x, "\\pgndec \\\\sbknone\\par\\sect\\sectd", x, " B\\par"))
  }, character(1))
  x <- assemble(file[1], file)
  expect_equal(lengths(gregexpr("\\pgndec \\\\sbknone\\par\\sect\\sectd\\sbk", x, fixed = TRUE)), 6)
  # Sections in a file keep their type, and the first file does not change
  expect_equal(
    regmatches(x, gregexpr("(?<!\\\\)\\\\sbk[a-z]+", x, perl = TRUE))[[1]],
    paste0("\\sbk", c("none", "none", "page", "none", "page", "col", "page", "even", "page", "odd", "page", "page"))
  )
  # The space after the control word is not text
  file <- saved_file("\\deftab720\\sectd\\cols1\\sbknone 5 subjects\\par")
  expect_match(assemble(file, file), "\\cols1\\sbkpage 5 subjects\\par", fixed = TRUE)
})

test_that("fonts with a group in them are fonts of the output", {
  file <- function(font, text = "\\f4 Text") {
    file <- tempfile("saved", fileext = ".rtf")
    font <- paste0("{\\fonttbl{\\f0\\froman Times;}", font, "{\\f5\\fnil Symbol;}}")
    writeLines(c("{\\rtf1\\ansi", font, paste0("\\sectd", text, "\\par"), "}"), file)
    file
  }
  fonts <- function(...) inner_groups(rtf_group(assemble(...), "{\\fonttbl"))

  helvetica <- "{\\f4\\froman\\fprq2\\fcharset0 Helvetica{\\*\\falt Arial};}"
  expected <- c("{\\f0\\froman Times;}", helvetica, "{\\f5\\fnil Symbol;}")
  expect_equal(fonts(file(helvetica), file(helvetica)), expected)
  # The same font in the way that Word writes it, and without the other name
  word <- "{\\f4\\fbidi \\fswiss\\fcharset0\\fprq2{\\*\\panose 020b06}Helvetica;}"
  expect_equal(fonts(file(helvetica), file(word), file("{\\f4\\fswiss Helvetica;}")), expected)

  other <- file("{\\f4\\fmodern Courier New;}")
  expect_error(assemble(file(helvetica), other), "fonts have different numbers")
  expect_error(assemble(other, file(helvetica)), "fonts have different numbers")
  # The number does not matter if no text has the font
  expected[2] <- "{\\f4\\fmodern Courier New;}"
  style <- "{\\stylesheet{\\s1\\f4 Title;}}{\\*\\defchp\\f4}{\\*\\listtable{\\list{\\listlevel\\f4}}}"
  for (text in c("\\f0 Text\\f41 ", paste0(style, "\\f0 Text"), "\\f0 C:\\\\f4 folder")) {
    expect_equal(fonts(file(helvetica, text), other), expected)
  }
  expect_error(assemble(file(helvetica, paste0(style, "\\f0 C:\\\\\\f4 Text")), other), "fonts have different numbers")

  # Groups in a group, and names that start with the code of a character
  nested <- "{\\f4\\froman{\\*\\fontemb\\ftruetype{\\*\\fontfile a.ttf}00ff}Helvetica;}"
  expect_equal(fonts(file(helvetica), file(nested))[2], helvetica)
  chinese <- c("{\\f4\\fnil\\fcharset134 \\u23435?\\u20307?;}", "{\\f4\\fnil\\fcharset134 \\u40657?\\u20307?;}")
  expect_equal(fonts(file(chinese[1]), file(chinese[1]))[2], chinese[1])
  expect_error(assemble(file(chinese[1]), file(chinese[2])), "fonts have different numbers")

  # A font table without groups
  file <- tempfile("saved", fileext = ".rtf")
  writeLines("{\\rtf1{\\fonttbl\\f0 Arial;}\\sectd Text\\par}", file)
  expect_equal(fonts(file, file), character(0))
})

test_that("groups before a table that are not displayed are not text", {
  row <- "\\trowd\\cellx100 a\\cell\\row"
  n_line <- function(...) {
    file <- saved_file(paste0("\\deftab720\\sectd\\sbknone", ...), row)
    x <- sections(assemble(file, file))
    before <- strsplit(x[length(x)], row, fixed = TRUE)[[1]][1]
    lengths(regmatches(before, gregexpr("{\\pard\\fs2\\par}\n", before, fixed = TRUE)))
  }

  expect_equal(n_line("{\\*\\ftnsep\\chftnsep}"), 2)
  expect_equal(n_line("{\\*\\ftnsep\\pard\\chftnsep\\par}{\\*\\pnseclvl1{\\pntxta .}}"), 2)
  expect_equal(n_line("{\\stylesheet{\\s0 Normal;}}{\\info{\\title a}}"), 2)
  expect_equal(n_line("{\\header\\trowd\\cellx100 b\\cell\\row}"), 2)
  expect_equal(n_line("{\\*\\bkmkstart a}{\\*\\bkmkend a}\\pard\\par "), 1)
  expect_equal(n_line("{\\*\\ftnsep\\chftnsep}{\\pard Text\\par}"), 0)
  expect_equal(n_line("{\\pard \\{\\*\\\\ftnsep\\}\\par}"), 0)
  expect_equal(n_line("{\\pard{\\field{\\*\\fldinst PAGE}}\\par}"), 0)
  expect_equal(n_line("{\\pard{\\*\\shppict{\\pict\\pngblip 00}}\\par}"), 0)
})

test_that("a file that a word processor saved starts on a new page in LibreOffice", {
  skip_on_cran()
  skip_on_os("windows")
  skip_if(inherits(try(find_libreoffice(), silent = TRUE), "try-error"), "LibreOffice is not installed")

  # The code that LibreOffice writes at the start of the first section
  code <- "\\sectd\\sbknone\\sectunlocked1\\ftnbj{\\*\\ftnsep\\chftnsep}"
  save <- function(file) {
    x <- readLines(file)
    end <- which(x == "}")[1]
    file <- tempfile("saved", fileext = ".rtf")
    writeLines(append(x, code, end), file)
    file
  }
  title <- save(create("title.rtf", "Title"))
  table <- data.frame(a = "x") |>
    rtf_page(orientation = "landscape") |>
    rtf_body() |>
    rtf_encode() |>
    write_rtf(file.path(tempdir(), "table.rtf"))
  table <- save(table)
  expect_equal(page_width(title, title, table, table, title), c(612, 612, 792, 792, 612))
})

test_that("files with different fonts and colors are combined", {
  plain <- create("plain.rtf", "TITLE-ONE")
  i18n <- create("i18n.rtf", "TITLE-TWO", use_i18n = TRUE)
  color <- create("color.rtf", "TITLE-THREE", color = "red")

  for (file in list(c(plain, i18n, color), c(color, i18n, plain))) {
    x <- assemble(file)
    expect_true(is_closed_at_end(x))
    expect_equal(lengths(gregexpr("TITLE-", x)), 3)
    expect_equal(lengths(regmatches(x, gregexpr("{\\fonttbl", x, fixed = TRUE))), 1)
    expect_equal(lengths(regmatches(x, gregexpr("{\\colortbl", x, fixed = TRUE))), 1)
    expect_equal(lengths(regmatches(x, gregexpr("SimSun", x))), 1)
    expect_lt(regexpr("colortbl", x), regexpr("sectd", x))
  }
})

test_that("landscape of assemble_rtf() is deprecated", {
  file <- create("plain.rtf", "T1")
  expect_warning(assemble_rtf(file, tempfile(fileext = ".rtf"), landscape = TRUE), "deprecated")
  expect_silent(assemble_rtf(file, tempfile(fileext = ".rtf")))
})

test_that("missing input files are an error, and no file is written", {
  file <- create("plain.rtf", "T1")
  missing <- file.path(tempdir(), c("missing1.rtf", "missing2.rtf"))
  directory <- tempfile("output")
  output <- file.path(directory, c("all.rtf", "all.docx"))

  expect_silent(expect_error(assemble_rtf(c(file, missing, file), output[1]), "`input` .*missing1.rtf, .*missing2.rtf$"))
  expect_silent(expect_error(
    assemble_docx(c(file, missing, file), output[2], landscape = c(FALSE, TRUE, TRUE, FALSE)),
    "`input` .*missing1.rtf, .*missing2.rtf$"
  ))
  expect_error(assemble_docx(missing, output[2]), "missing1.rtf, .*missing2.rtf$")
  expect_error(assemble_rtf(character(0), output[1]), "`input` has no files")
  expect_error(assemble_docx(character(0), output[2]), "`input` has no files")
  expect_false(dir.exists(directory))
})

test_that("a directory is not an input file", {
  file <- create("plain.rtf", "T1")
  directory <- tempfile("input")
  dir.create(directory)
  output <- file.path(directory, c("all.rtf", "all.docx"))

  expect_silent(expect_error(assemble_rtf(c(file, directory), output[1]), paste0("`input` .*", basename(directory), "$")))
  expect_silent(expect_error(assemble_docx(c(file, directory), output[2]), paste0("`input` .*", basename(directory), "$")))
  expect_equal(list.files(directory), character(0))
})

test_that("names of the input files have no effect", {
  file <- c(create("plain.rtf", "T1"), create("i18n.rtf", "T2", use_i18n = TRUE))
  expected <- assemble(file)
  expect_silent(expect_equal(assemble(c(t1 = file[1], t2 = file[2])), expected))
  expect_silent(expect_equal(assemble(c(t1 = file[1], file[2])), expected))
})

test_that("the path of an input file of assemble_docx() can have special characters", {
  skip_if_not_installed("officer")
  skip_if_not_installed("systemfonts")

  # Windows does not allow < and > in the name of a file
  name <- if (.Platform$OS.type == "windows") "R&D &amp;" else "R&D &amp; <a>"
  directory <- file.path(tempfile("input"), name)
  dir.create(directory, recursive = TRUE)
  file <- file.path(directory, "t.rtf")
  file.copy(create("plain.rtf", "T1"), file)
  output <- tempfile(fileext = ".docx")
  assemble_docx(c(t1 = file), output)

  body <- officer::docx_body_xml(officer::read_docx(output))
  field <- xml2::xml_text(xml2::xml_find_all(body, "//w:instrText"))
  expect_match(field[2], paste0(name, "\\\\t.rtf\""), fixed = TRUE)
})

test_that("the extension of the output file is checked", {
  file <- create("plain.rtf", "T1")
  directory <- tempfile("output")

  for (name in c("all.docx", "all", "rtf")) {
    expect_error(assemble_rtf(file, file.path(directory, name)), "`output` must have the extension \"[.]rtf\"")
  }
  for (name in c("all.rtf", "all", "docx")) {
    expect_error(assemble_docx(file, file.path(directory, name)), "`output` must have the extension \"[.]docx\"")
  }
  expect_error(assemble_rtf(file, NULL), "`output` must have the extension")
  expect_error(assemble_docx(file, NA_character_), "`output` must have the extension")
  expect_false(dir.exists(directory))

  output <- file.path(directory, "ALL.RTF")
  expect_equal(assemble_rtf(file, output), output)
  expect_true(file.exists(output))
})

test_that("assemble_docx() creates the directory, and uses the page direction of each file", {
  skip_if_not_installed("officer")
  skip_if_not_installed("systemfonts")

  file <- create("plain.rtf", "T1")
  output <- file.path(tempfile("output"), "new", "all.docx")
  expect_equal(assemble_docx(c(file, file, file), output, landscape = c(FALSE, TRUE, FALSE)), output)
  size <- xml2::xml_find_all(officer::docx_body_xml(officer::read_docx(output)), "//w:pgSz")
  expect_equal(xml2::xml_attr(size, "orient"), c("portrait", "landscape", "portrait"))
})

test_that("each file is one section of assemble_docx() with its own page size", {
  skip_if_not_installed("officer")
  skip_if_not_installed("systemfonts")

  # Width, height, direction, and type of the sections
  section <- function(input, landscape) {
    output <- assemble_docx(input, tempfile(fileext = ".docx"), landscape = landscape)
    x <- officer::docx_body_xml(officer::read_docx(output))
    x <- xml2::xml_find_all(x, "//w:sectPr")
    value <- function(path) xml2::xml_text(xml2::xml_find_first(x, path))
    # There is space for the text and for the margins of 1417 twips (2.5 cm)
    for (side in c("left", "right", "top", "bottom")) {
      expect_equal(value(paste0("w:pgMar/@w:", side)), rep("1417", length(input)))
    }
    paste(value("w:pgSz/@w:w"), value("w:pgSz/@w:h"), value("w:pgSz/@w:orient"), value("w:type/@w:val"))
  }
  letter <- c(portrait = "12240 15840 portrait nextPage", landscape = "15840 12240 landscape nextPage")
  a4 <- c(portrait = "11909 16834 portrait nextPage", landscape = "16834 11909 landscape nextPage")

  portrait <- create("portrait.rtf", "T1")
  landscape <- create("landscape.rtf", "T1", orientation = "landscape")
  file_a4 <- create("a4.rtf", "T1", width = 8.27, height = 11.69)
  # The files of assemble_rtf() have the page size in another control word
  assembled <- file.path(tempdir(), "assembled.rtf")
  assemble_rtf(c(file_a4, landscape), assembled)
  other <- tempfile(fileext = ".rtf")
  writeLines("{\\rtf1 Text}", other)

  expect_equal(
    section(c(portrait, landscape, file_a4, assembled, other), c(FALSE, TRUE, FALSE, FALSE, FALSE)),
    unname(c(letter, a4["portrait"], a4["portrait"], letter["portrait"]))
  )
  # The last section is landscape
  expect_equal(section(c(portrait, landscape), c(FALSE, TRUE)), unname(letter))
  expect_equal(section(landscape, TRUE), unname(letter["landscape"]))
  # `landscape` is the direction, also if the file has the other direction
  expect_equal(section(c(landscape, file_a4), c(FALSE, TRUE)), unname(c(letter["portrait"], a4["landscape"])))
})

test_that("files of rtflite with other color tables are combined", {
  # A file with a color table that only has `rgb`, as rtflite writes it
  rtflite <- function(name, rgb, text = "Text") {
    x <- data.frame(x = text) |>
      rtf_body(text_color = "red", text_background_color = "blue", border_color_left = "red") |>
      rtf_encode()
    x$start <- sub("\\{\\\\colortbl[^}]*\\}", paste0("{\\\\colortbl;", gsub("\\", "\\\\", rgb, fixed = TRUE), "}"), x$start)
    x$body <- gsub("(brdrcf|\\\\cf)552", "\\11", x$body)
    x$body <- gsub("(cbpat|\\\\cb)26", "\\12", x$body)
    write_rtf(x, file.path(tempdir(), name))
  }
  red <- "\\red255\\green0\\blue0;"
  blue <- "\\red0\\green0\\blue255;"
  green <- "\\red0\\green255\\blue0;"

  # The colors of each control word, in the order of the document
  used_color <- function(x) {
    table <- regmatches(x, regexpr("\\{\\\\colortbl[^}]*\\}", x))
    table <- trimws(strsplit(sub("^\\{\\\\colortbl", "", table), ";", fixed = TRUE)[[1]])
    code <- regmatches(x, gregexpr("(?<!\\\\)\\\\(brdrcf|cf|cb|clcbpat|chcbpat)[0-9]+", x, perl = TRUE))[[1]]
    paste(sub("[0-9]+", "", code), table[as.numeric(sub("[^0-9]+", "", code)) + 1])
  }
  read <- function(file) paste(readLines(file), collapse = "\n")

  r2rtf <- create("color.rtf", "T1", color = "red")
  one <- rtflite("one.rtf", paste0(red, blue))
  expect_setequal(used_color(read(one)), paste(
    paste0("\\", c("brdrcf", "cf", "clcbpat", "chcbpat", "cb")),
    sub(";", "", c(red, red, blue, blue, blue))
  ))
  two <- rtflite("two.rtf", paste0(green, red), text = "\\\\cf1 \\{\\\\cf2\\}")
  plain <- create("plain.rtf", "T1")
  for (file in list(c(one, two), c(r2rtf, one, two), c(one, r2rtf), c(plain, two, plain, one, two))) {
    x <- assemble(file)
    expect_true(is_closed_at_end(x))
    expect_equal(lengths(regmatches(x, gregexpr("{\\colortbl", x, fixed = TRUE))), 1)
    expect_equal(used_color(x), unlist(lapply(file[file != plain], function(f) used_color(read(f)))))
  }

  # A displayed control word does not change, and the first table keeps its numbers
  x <- assemble(one, two)
  expect_match(x, "\\\\cf1 \\{\\\\cf2\\}", fixed = TRUE)
  expect_match(x, paste(c("{\\colortbl", ";", red, blue, paste0(green, "\n}")), collapse = "\n"), fixed = TRUE)

  # Files with the same table do not change
  same <- sections(assemble(two, two))
  expect_equal(lengths(gregexpr("\\cf1", same, fixed = TRUE)), rep(lengths(gregexpr("\\cf1", read(two), fixed = TRUE)), 2))
})

test_that("the page setup of a file can have spaces at the end", {
  file <- create("landscape.rtf", "T1", orientation = "landscape")
  x <- readLines(file)
  x <- sub("\\landscape", "\\landscape ", x, fixed = TRUE)
  writeLines(x, file)
  expect_equal(grepl("\\pgwsxn15840\\pghsxn12240\\lndscpsxn", sections(assemble(file, file)), fixed = TRUE), c(TRUE, TRUE))
})

test_that("a file of rtflite::assemble_rtf() has no page setup of the document in a section", {
  # It has the page size and the margins in one line, before the first section
  file <- create("plain.rtf", "T1")
  x <- readLines(file)
  setup <- "\\paperw15840\\paperh12240\\landscape\\margl1440\\margr1440\\margt2880\\margb1800"
  x <- append(x[!grepl("^\\\\margl", x)], "\\sectd\\pgwsxn15840\\pghsxn12240\\lndscpsxn", grep("^\\\\paperw", x))
  x[grep("^\\\\paperw", x)] <- setup
  assembled <- file.path(tempdir(), "assembled.rtf")
  writeLines(x, assembled)

  x <- assemble(file, assembled)
  expect_false(grepl("\\\\(paperw|paperh|landscape|marg[lrtb])[0-9\\\\ ]", x))
  expect_match(x, "\\sectd\\pgwsxn15840\\pghsxn12240\\lndscpsxn", fixed = TRUE)
})

test_that("color numbers of a file without a color table are the default color", {
  # Black does not need a color table. In another table, its number can be another color
  black <- create("black.rtf", "T1", color = "black")
  red <- create("red.rtf", "T1", color = "red")
  color <- function(...) unlist(regmatches(x <- assemble(...), gregexpr("\\\\cf[0-9]+", x)))
  expect_equal(unique(color(black, black)), "\\cf24")
  expect_equal(unique(color(red, black)), c("\\cf552", "\\cf24"))

  small <- tempfile(fileext = ".rtf")
  x <- paste(readLines(red), collapse = "\n")
  x <- sub("\\{\\\\colortbl[^}]*\\}", "{\\\\colortbl;\\\\red255\\\\green0\\\\blue0;}", x)
  writeLines(gsub("\\cf552", "\\cf1", x, fixed = TRUE), small)
  expect_equal(unique(color(small, black)), c("\\cf1", "\\cf0"))
  expect_equal(unique(color(black, small, red)), c("\\cf0", "\\cf1"))
})

test_that("a file with an incomplete group is an error", {
  file <- create("plain.rtf", "T1")
  x <- paste(readLines(file), collapse = "\n")
  change <- function(x) {
    path <- tempfile("changed", fileext = ".rtf")
    writeLines(x, path)
    path
  }

  cut <- change(sub("\\\\cell.*", "", x))
  expect_error(assemble(file, cut), paste0("not complete.*", basename(cut)))
  expect_error(assemble(change(sub("{\\fonttbl", "{\\fonttbl{", x, fixed = TRUE))), "not complete")
  # There are only braces of the displayed text
  expect_error(assemble(change("\\{\\fonttbl")), "not complete")
  expect_error(assemble(change(c(x, "{x}"))), "braces after the end")
  expect_error(assemble(change(sub("T1", "T1}", x, fixed = TRUE))), "braces after the end")
  # Text after the document is not displayed. Earlier versions wrote it for verbose = TRUE
  expect_equal(assemble(change(c(x, "1", "39")), file), assemble(file, file))
})

test_that("a file of an earlier version can have characters that are not ASCII", {
  x <- paste(readLines(create("plain.rtf", "T1")), collapse = "\n")
  file <- tempfile(fileext = ".rtf")
  # Replace the title by bytes, and return the title in the result
  title <- function(...) {
    part <- strsplit(x, "T1", fixed = TRUE)[[1]]
    writeBin(c(charToRaw(part[1]), as.raw(c(...)), charToRaw(part[2])), file)
    expect_silent(y <- strsplit(assemble(file, file), "\n")[[1]])
    y <- sub(".*\\{\\\\f0 (.*)\\}\\\\par\\}$", "\\1", grep("(u233|'e9|'c1)", y, value = TRUE))
    expect_equal(y[1], y[2])
    y[1]
  }
  expect_equal(title(0x61, 0xC3, 0xA9), "a\\uc1\\u233*")
  # A byte that is not UTF-8 has the character set of the font
  expect_equal(title(0x61, 0xE9), "a\\'e9")
  expect_equal(title(0xC1, 0xC3, 0xA9), "\\'c1\\'c3\\'a9")

  # A single backslash before the character is displayed
  for (n in 1:4) {
    backslash <- strrep("\\", n + n %% 2)
    expect_equal(title(rep(0x5C, n), 0xC3, 0xA9), paste0(backslash, "\\uc1\\u233*"))
    expect_equal(title(rep(0x5C, n), 0xE9), paste0(backslash, "\\'e9"))
  }

  # A byte order mark is not displayed
  writeBin(c(as.raw(c(0xEF, 0xBB, 0xBF)), charToRaw(x)), file)
  expect_equal(assemble(file, file), assemble(rep(create("plain.rtf", "T1"), 2)))
})

test_that("a displayed brace is not the start of a group", {
  x <- readLines(create("plain.rtf", "T1"))
  file <- tempfile(fileext = ".rtf")
  writeLines(sub("T1", "\\{\\header x\\}", x, fixed = TRUE), file)
  expect_match(assemble(file, file), "{\\f0 \\{\\header x\\}}", fixed = TRUE)
})

test_that("a file can have the color table before the font table", {
  file <- create("color.rtf", "T1", color = "red")
  x <- paste(readLines(file), collapse = "\n")
  color <- regmatches(x, regexpr("\\{\\\\colortbl[^}]*\\}\n", x))
  other <- tempfile(fileext = ".rtf")
  writeLines(sub("{\\fonttbl", paste0(color, "{\\fonttbl"), sub(color, "", x, fixed = TRUE), fixed = TRUE), other)
  expect_false(identical(readLines(other), readLines(file)))
  expect_equal(assemble(other, file), assemble(file, file))
})

test_that("only the page setup and the end of the text change", {
  file <- tempfile(fileext = ".rtf")
  code <- c("{\\rtf1", "{\\fonttbl{\\f0 A;}}", "\\paperw100\\paperh200", "\\paperw1 text", "\\margl1 text  ", " ", "}", "")
  writeLines(code, file)
  x <- sections(assemble(file, file))
  expect_equal(x[1], "\n\\pgwsxn100\\pghsxn200\n\\paperw1 text\n\\margl1 text\n{\\pard\\fs2\\sect}\n")
})

test_that("a file with more than 1,000,000 characters is complete", {
  file <- create("large.rtf", "T1", color = "red")
  x <- readLines(file)
  text <- sprintf("{\\pard Line %06d of the file with more than one million characters\\par}", 1:20000)
  writeLines(append(x, text, length(x) - 1), file)
  expect_gt(file.size(file), 1.3e6)

  x <- assemble(create("plain.rtf", "T1"), file, create("last.rtf", "T-LAST"))
  expect_true(is_closed_at_end(x))
  expect_equal(lengths(gregexpr("Line [0-9]{6} of", x)), 20000)
  expect_match(x, "T-LAST", fixed = TRUE)
})

test_that("files that cannot be combined are an error", {
  output <- tempfile(fileext = ".rtf")
  file <- create("plain.rtf", "T1")
  change <- function(from, to, ...) {
    x <- readLines(create("changed.rtf", "T2", ...))
    x <- sub(from, to, x, fixed = TRUE)
    changed <- tempfile(fileext = ".rtf")
    writeLines(x, changed)
    changed
  }

  # The last word of the name is the same
  other <- change("Times New Roman Greek;", "Arial Greek;")
  expect_error(assemble_rtf(c(file, other), output), "fonts have different numbers")
  # Two fonts have the same number, and the second one is not used
  other <- change("{\\fonttbl", "{\\fonttbl{\\f99 A;}{\\f99{\\*\\falt A} B;}")
  expect_error(assemble_rtf(other, output), "fonts have different numbers")

  text <- tempfile("text", fileext = ".rtf")
  writeLines("text", text)
  expect_error(assemble_rtf(c(file, text), output), paste0("not an RTF document of r2rtf or rtflite: .*", basename(text)))
  # The font table is a displayed text
  writeLines("{\\rtf1 \\{\\fonttbl\\}}", text)
  expect_error(assemble_rtf(c(file, text), output), paste0("not an RTF document of r2rtf or rtflite: .*", basename(text)))
})

test_that("the page size of an RTF file is the first width and height", {
  size <- function(...) {
    file <- tempfile(fileext = ".rtf")
    writeLines(c("{\\rtf1", ..., "}"), file)
    expect_silent(rtf_page_size(file))
  }
  a4 <- c(11906, 16838)
  letter <- c(12240, 15840)

  expect_equal(size("\\paperw11906\\paperh16838", "\\sectd\\pgwsxn12240\\pghsxn15840"), a4)
  # Other programs write the height first, or other control words between them
  expect_equal(size("\\pghsxn16838\\pgwsxn11906\\sbkpage"), a4)
  expect_equal(size("\\paperw11906 \\margl1440", "\\paperh16838"), a4)
  expect_equal(size("The text \\\\paperw1\\\\paperh1", "\\paperw11906\\paperh16838"), a4)

  expect_equal(size("Text"), letter)
  expect_equal(size("\\paperw11906"), letter)
  expect_equal(size("\\paperw0\\paperh0"), letter)

  # A line of a large picture
  expect_equal(size("\\paperw11906\\paperh16838", strrep("a", 1.1e7)), a4)
})
