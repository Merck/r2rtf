# r2rtf 1.4.0

This version writes the same RTF as the Python package
[rtflite](https://github.com/pharmaverse/rtflite) for the same table. Please read the first two
sections before you update r2rtf in a project with existing tables:

- Arguments that were ignored, repeated, or misunderstood before are an error now, and the
  message has the name of the argument.
- Page breaks can move. A page has at most `nrow` lines of `rtf_page()`, unless one row is higher
  than a page, or `rows_per_page` of `rtf_body()` defines the pages. The width of text is also
  measured more exactly.
- Backslashes and braces in text are displayed, unless they are part of a command or shortcut, such
  as `\alpha` or `{^a}`. Only complete names of LaTeX commands are converted. Characters that are not
  ASCII are displayed correctly in all fonts.
- A document has one page header and one page footer. Use `assemble_rtf()` for tables with different
  ones.

The differences between both packages that remain are listed in
[KNOWN_DIFFERENCES.md](https://github.com/Merck/r2rtf/blob/master/KNOWN_DIFFERENCES.md).

## Breaking changes

- Abbreviated option values, such as `page_footnote = "l"`, are an error. Before,
  they were accepted but not recognized, which removed footnotes or wrote `NA` in the
  RTF (pharmaverse/rtflite#258).
- `border_first`, `border_last`, `border_color_first`, and `border_color_last` are
  checked, and `cell_justification` only accepts `"l"`, `"c"`, and `"r"`
  (pharmaverse/rtflite#258, pharmaverse/rtflite#278).
- `rtf_encode()` stops if the input is not a table. Before, it returned `NULL`
  (pharmaverse/rtflite#258). If the input is `NULL`, there is a warning, and the document is
  empty. `assemble_rtf()` does not accept this file.
- Missing values in a `page_by` or `subline_by` column are an error that names the
  argument. Before, rows with a missing value at the end of `page_by` were displayed in the group
  above them, and the messages of the other cases were not clear (pharmaverse/rtflite#267).
- `rtf_encode()` stops if `nrow` of `rtf_page()` is too small for one row of the table
  between the title, column header, footnote, and source. The message has the number of lines
  that are required. Before, the message was not clear, or the page had more lines than `nrow`
  (pharmaverse/rtflite#266).
- An argument with a wrong number of values is an error that names the argument. Before, the
  values were repeated or dropped, so the format of a column could change from row to row
  (pharmaverse/rtflite#298).
  - An argument for the text or the borders of a table has one value, one value for each
    column, or one value for each cell. A matrix has one row, or the dimension of the table.
  - `cell_height` and `cell_justification` have one value, or one value for each row.
  - `col_rel_width` has positive values: one value, or one value for each column
    (pharmaverse/rtflite#271). In `rtf_body()`, it can be 0 for a column in `subline_by` or
    `page_by`. The rows above the groups of this `page_by` column are not displayed. Before, they
    were written with the RTF code `\cellxNaN`.
  - An argument for a title, subline, footnote, source, page header, or page footer has one
    value, or one value for each line of text.
  - `border_first`, `border_last`, `border_color_first`, and `border_color_last` of
    `rtf_page()` have one value.
- `fig_width` and `fig_height` of `rtf_figure()` must be numbers, with one value or one value
  for each figure. Before, the values were repeated (pharmaverse/rtflite#303).
- `rtf_encode(doc_type = "figure")` stops if the input is a table. Before, it wrote pictures
  that are not valid (pharmaverse/rtflite#303).
- `text_indent_reference` of a footnote or source is also checked if it is displayed as a table
  (pharmaverse/rtflite#296).
- `cell_nrow` must be a positive whole number: one value, or one value for each row in
  `rtf_body()` (pharmaverse/rtflite#296).
- `NULL` and missing values are an error if an argument needs a value, for example
  `border_width = NULL`, `cell_height = NULL`, `text_font = NULL`, `text_convert = NA`, or
  `page_title = NULL` of `rtf_encode()`. The message has the name of the argument. Before, the RTF
  was not valid, the text had another font or was `NA`, or the message was about the code of r2rtf
  (pharmaverse/rtflite#407).
- An infinite number, such as `text_indent_left = Inf` or `col_width = Inf`, is an error that names
  the argument. Before, it could be written in the RTF code, for example as `\cellxInf`.
  `nrow = Inf` is also an error. Before, it displayed the table in one page. Use a large number,
  such as `nrow = 1e6` (pharmaverse/rtflite#346).
- A `border_width` that is rounded to 0, such as 0.4, is an error. Before, the RTF was not valid.
- A missing value in the text of a title, subtitle, subline, footnote, source, page header, or
  page footer is an error. Before, the text `NA` was displayed (pharmaverse/rtflite#346).
- `rtf_body()` stops if a column of the table is a list, a data frame, or a matrix with several
  columns. The message has the name of the column. Before, a list with one value in each row was
  displayed, but other values were displayed as R code, such as `c("a", "b")`, or stopped with an
  error of R. Convert the column to text first, for example with `vapply(tbl$x, toString, "")` for a
  list (pharmaverse/rtflite#347).
- `rtf_read_figure()` stops if the extension of a file is not `.png`, `.jpg`, `.jpeg`, or `.emf`.
  Before, the picture in the RTF was not valid (pharmaverse/rtflite#259).
- `assemble_rtf()` and `assemble_docx()` stop if an input file does not exist, and do not
  write a file. The message has the names of the missing files. Before, they gave a warning,
  and the output did not have the missing tables. A directory is not an input file
  (pharmaverse/rtflite#302).
- `assemble_rtf()` stops if `output` does not have the extension `.rtf`. Before, a name without an
  extension was accepted.
- `assemble_rtf()` stops if the end of an input file is missing, for example because the program
  that wrote it was stopped, or if a brace has no pair. The message has the name of the file.
  Before, it wrote the output file without a message, and this file could be not valid
  (pharmaverse/rtflite#386).
- `assemble_rtf()` stops if the fonts of the input files have different numbers, for example if only
  some files were saved in LibreOffice, or if the saved files have different fonts. Before, text
  could have another font, or rows were missing (pharmaverse/rtflite#412, pharmaverse/rtflite#420).
- `rtf_encode()` stops if the table was changed after `rtf_body()` and is not valid any more, for
  example if the rows of a group are not together, or if the columns have another order. Before, the
  old values could be displayed. Change the table before `rtf_body()` (pharmaverse/rtflite#401).
- `rtf_encode()` stops if the tables of a list have different page headers or different page
  footers, also if only the format is different, because a document has one of each. Use
  `assemble_rtf()` for them. Before, LibreOffice displayed the first one on all pages
  (pharmaverse/rtflite#349).
- The internal function `rtf_convert_format()` stops if different input files have the same output
  file, for example `a/ae.rtf` and `b/ae.rtf`, and does not write a file. Before, only the output of
  the last file was kept (pharmaverse/rtflite#413).
- `write_rtf()`, `write_docx()`, and `write_html()` stop if the text does not start with
  `{\rtf`, for example because `rtf_encode()` is missing. Before, they wrote the values of the
  table as text (pharmaverse/rtflite#304).
- `rtf_rich_text()` stops if there is no space after a tag, as in `{.emph}` and
  `{.strong, a}`, or if a text with a tag has a brace without a pair. It also stops if
  `text` is not text, or if a name or value of `theme` is not valid. The values of a style
  need a name, so `list(.big = 10)` is an error. The message has the name of the argument or
  the style (pharmaverse/rtflite#313).

## Changes in output

- `rtf_footnote("")` and `rtf_source("")` do not add an empty row to the table, or an empty
  paragraph (pharmaverse/rtflite#272).
- A column header from `rtf_colheader()` without `col_rel_width` has the column widths of
  `rtf_body()`, if it has one cell for each column that is displayed. Before, its columns had
  the same width, so they were not aligned with the table. Use `col_rel_width = 1` for equal
  widths (pharmaverse/rtflite#300).
- `rtf_colheader()` after `rtf_body()` replaces the default column header with the names of the
  columns. Before, it added a row below it (pharmaverse/rtflite#300).
- `rtf_colheader()` without text uses its other arguments for the default column header, for
  example `rtf_colheader(text_format = "b")`. Before, they were ignored (pharmaverse/rtflite#385).
- The lines of `subline_by` with several columns are in the order of the argument. Before, they
  were in the order of the columns of the table (pharmaverse/rtflite#382).
- Each line of a footnote or source in the table is a row if the lines have different values of
  an argument, such as `text_format = c("b", "i")`. Before, all lines had the first value of
  each argument except `text_convert` (pharmaverse/rtflite#299).
- Each line of a title, subline, footnote, or source is a paragraph if the lines have different
  values of an indentation or space, or of `text_hyphenation`. Before, the first indentation was
  used for all lines, and the text was repeated for each value of a space or of
  `text_hyphenation`. For a title or subline, the table was repeated as well
  (pharmaverse/rtflite#272, pharmaverse/rtflite#299).
- `text_space_before`, `text_space_after`, `border_width`, and `cell_vertical_justification`
  with one value for each column are used for the columns. Before, the values were used in the
  wrong cells if the table had more than one row (pharmaverse/rtflite#298).
- The number of lines of a cell is planned with the width of the displayed text. This changes
  page breaks of tables with such text:
  - The width of a text is the sum of the widths of its characters. Before, a hyphen had the
    width of a minus sign, font sizes were rounded to whole points, and there was kerning,
    which Word does not use. Now, r2rtf and rtflite measure almost the same width.
  - An apostrophe and a grave accent have their own width. Before, they had the width of a
    typographic quote, so `Barrett's oesophagus` was too wide (pharmaverse/rtflite#384). The
    symbols U+00A4, U+00AF, U+00B1, U+00B5, U+00B7, and U+00F7, for example in `mean ± SD`, have
    the width of the fonts in Word.
  - `cell_height` is the space between the text of neighboring cells, and not the height of a row.
    Values larger than 0.15, the default, leave less space for the text. Before, a table could have
    more pages than planned (pharmaverse/rtflite#409).
  - A word that does not fit in its cell, such as a subject identifier in a narrow column, is
    counted with the lines that fill the width of the cell. Before, it was one line, so a page
    could have too many rows. `nrow` of `rtf_page()` can be too small now if the column header has
    such words (pharmaverse/rtflite#356).
  - The width does not depend on the operating system, an open graphics device, such as the plot
    pane of RStudio, and `getOption("device")`.
  - The width of characters that are not in Latin-1 does not depend on the R version and the
    locale. Before, R 4.5 counted Greek text with half of its width, and Chinese text with a
    quarter (pharmaverse/rtflite#288). In a Chinese, Japanese, or Korean locale, a line with
    symbols such as `≥` had fewer characters.
  - Chinese, Japanese, and Korean text without spaces can have more than one line
    (pharmaverse/rtflite#288).
  - Each line of a text with line breaks is counted with its own width, and `\line` is a line break
    for all fonts. Before, all lines had the average character width of the longest line and the
    indentation of the first line, and in Courier New the widths of all lines were added
    (pharmaverse/rtflite#290).
  - A tab character (`"\t"`) has no width. Before, it had the width of one character in Courier New.
  - The control words of `rtf_rich_text()` have no width, and its text is measured with its own
    font, font size, and bold and italic format. Control words such as `\uc1\u8805*` have the
    width of their character (pharmaverse/rtflite#291).
  - LaTeX commands, such as `\alpha`, have the width of their character if `text_convert` is
    `TRUE`. Before, their name was measured (pharmaverse/rtflite#291).
- In `pageby_row = "first_row"` with several `page_by` variables, each record is displayed
  once in a page and has the columns of the table. Before, the first record of a section had an
  additional cell with the value of the other `page_by` variable, and was displayed for each
  variable (pharmaverse/rtflite#295).
- A `page_by` group with the label `"-----"` does not use a line of the page
  (pharmaverse/rtflite#295).
- In a list of tables, a table without title and subline has those of the table before it, so
  they are displayed in each page. Before, they were only displayed in the pages of the table
  with the title. If the tables in a page have the same title, it is displayed once. Before, it
  was displayed above each table with the title. `rtf_encode()` also accepts a list with one
  table.
- `border_first` of `rtf_page()` is displayed above the first row of the table if there is no column
  header, also if this row is a label of `page_by`. Before, it was displayed below the first label. With
  `pageby_row = "first_row"`, it was not displayed (pharmaverse/rtflite#410).
- Empty lines of titles and of other text are lines of the page.
- Each letter of `text_format` is written once, in the order of its first occurrence. For example,
  `"bb"` writes `\b`, and not `\b\b` (pharmaverse/rtflite#351).
- A figure is written inside its centered paragraph. Before, it was in front of it, and
  LibreOffice displayed the figure on the left. rtflite has the same RTF.
- A page never has more lines than `nrow` of `rtf_page()`, unless one row is higher than a
  page, or `rows_per_page` of `rtf_body()` defines the pages. This changes page breaks of
  tables with rows of more than one line, with `subline_by`, or with a title, footnote, or
  source in the first page only. Page breaks of other tables only change if a page had more
  lines than `nrow` (pharmaverse/rtflite#266).
- `text_space` of titles, sublines, footnotes, and sources is counted for page breaks. Before, pages
  with 1.5 or double line space had more lines than `nrow`. `nrow` of `rtf_page()` can be too small
  now for these lines (pharmaverse/rtflite#421).
- Backslashes and braces in text are displayed, unless they are part of a LaTeX
  command, a shortcut such as `{^a}`, or a known RTF control word. These include the words
  of a table row, such as `\cell` and `\row`. Before, a value such as `BMI }25` removed the
  rest of the table, and the text after a backslash was hidden. Use `\\\\` in an R string for a backslash before a name that is a command
  (pharmaverse/rtflite#262).
- Characters that are not ASCII, such as `°`, `é`, and `≥`, are displayed correctly
  in all text without `rtf_page(use_i18n = TRUE)`, which now only adds the font SimSun
  (pharmaverse/rtflite#261).
- `>=` and `<=` do not add a space after the symbol (pharmaverse/rtflite#263).
- Only complete names of LaTeX commands are converted, so a path such as
  `C:\summary\input.sas` is displayed. Before, the start of a name was converted as well,
  for example `\sum` and `\in`. Write `"{\\dagger}a"` instead of `"\\daggera"` for a symbol
  before a letter. Units can still follow the micro sign, as in `"\\mug/mL"`
  (pharmaverse/rtflite#294).
- Characters that are not ASCII are written as `\uc1\u233*`. The `*` is only displayed by
  programs without Unicode. Before, it was `?` for characters and `*` for LaTeX commands.
  This also changes `utf8Tortf()` (pharmaverse/rtflite#293).
- The default column header, which has the names of the columns, uses the
  `col_rel_width` of `rtf_body()`. Before, all of its cells had the same width
  (pharmaverse/rtflite#271).
- Column positions are rounded in a different way, so the last column always ends at the
  width of the table. Positions can change by a few twips (pharmaverse/rtflite#271).
- `rtf_rich_text()` only writes the attributes of the theme. Font and font size are
  those of the text around it. Before, text in a table was always displayed in
  12 point (pharmaverse/rtflite#270).
- Color control words that are typed in a text, such as `{\cf1 text}`, are displayed in this
  color, because the document has a color table. Before, it only had one if an argument was a
  color, and the text was black. The number is the position in `grDevices::colors()`, so
  `\cf1` is white, and `\cf26` is blue (pharmaverse/rtflite#291).
- `rtf_rich_text()` only replaces the tags, and the component that displays the text converts
  LaTeX commands and shortcuts, if `text_convert` is `TRUE`. Before, `rtf_rich_text()` converted
  the text itself, also with `text_convert = FALSE`, and `{.emph SITE\_01}` was displayed as
  `SITE\sub 01` (pharmaverse/rtflite#291).
- `rtf_rich_text()` writes attributes in the same order as rtflite: font, font size, formats,
  text color, and background color. A style without attributes writes `{\uc1 text}`
  (pharmaverse/rtflite#313).
- The page header and page footer are written once for a document, and not for each page.
  `\pagenumber_hardcoding` is a field in them. Before, LibreOffice displayed the number of the
  first page on all pages, also in the files of `write_docx()` (pharmaverse/rtflite#349).
  - In `assemble_rtf()`, the page numbers start again at 1 in a file with this field, and
    `\pagenumber` in the next files continues from there.
  - With `verbose = TRUE`, `page` and `margin` of `rtf_encode()` have one value for each page.
- `assemble_rtf()` writes each file as a section with its own page size, orientation,
  margins, page header, and page footer. Before, all pages had the orientation of the
  last file and the page header of the first file (pharmaverse/rtflite#265). A section that
  starts with a table has empty lines of 1 point before it, because LibreOffice needs them to
  display the sections.
  - A file without a page header or page footer has an empty one of 1 point after a file that has one.
    Only a page that is completely full can still continue on another page (pharmaverse/rtflite#411).
- The width of text in Courier New, Georgia, and Symbol (`text_font` 9, 7, and 10) is
  close to the real width. Before, Courier New was measured 13% too narrow. This changes
  page breaks of tables with these fonts (pharmaverse/rtflite#269).

## New features

- More options have the same names as in rtflite (pharmaverse/rtflite#305):
  - Borders can be `"thick"`, `"triple"`, `"wavy"`, `"double-wavy"`, `"striped"`, `"embossed"`,
    `"engraved"`, and `"frame"`. LibreOffice 24.2 only displays `"embossed"` and `"engraved"` of
    them.
  - `fig_align` of `rtf_figure()` defines the alignment of the figures.
  - `text_hyphenation` is available in `rtf_body()`, `rtf_footnote()`, `rtf_source()`,
    `rtf_page_header()`, and `rtf_page_footer()`.
  - `text_indent_reference` is available in `rtf_page_header()` and `rtf_page_footer()`.
  - Colors can be `""` for no color, for example `text_color = c("red", "")` for two columns.
  - The output with default values does not change.
- `rtf_body()` accepts a table without rows. The document has one page with the column header,
  title, footnote, and source. In a list of tables, a table without rows and column header is not
  displayed. The next table has its title, unless it has another one, and if it is the first table,
  also its footnote, source, page header, and page footer.
- Add `write_pdf()`, which converts encoded RTF to a PDF file with LibreOffice, as
  `write_docx()` and `write_html()` do for their formats (pharmaverse/rtflite#280).
- Write `\\_` or `\\^` (for example, `"SITE\\_0011"`) to print a literal
  underscore or caret when `text_convert = TRUE`, while other conversions
  in the same text still apply (#299).
- Add `rows_per_page` in `rtf_body()` to define the number of table body rows
  in each page. For example, `rows_per_page = c(5, 6)` displays the first 5 rows
  in page 1 and the next 6 rows in page 2 (#290).
- Border types and vertical justification accept the names of the Python package
  rtflite, such as `"dashed"` and `"center"` (pharmaverse/rtflite#278).
- `cell_nrow` of `rtf_footnote()`, `rtf_source()`, and `rtf_colheader()` defines the number of
  lines that are used for page breaks. Before, it was an error or had no effect
  (pharmaverse/rtflite#297).
- The `page_by` label `"-----"` can be used in groups that are not next to each other.
- The widths of `subline_by` and `page_by` columns can be left out of `col_rel_width` in `rtf_body()`.
- `rtf_subline()`, `rtf_footnote()`, and `rtf_source()` accept one
  `text_justification` for each line (pharmaverse/rtflite#272).
- Arguments for the borders and cells of a footnote or source can have one value for each line
  (pharmaverse/rtflite#299).
- `border_color_first` and `border_color_last` of `rtf_body()` can be used without
  `border_color_top` and `border_color_bottom`. The borders of the other rows are black
  (pharmaverse/rtflite#296).
- `margin` of `rtf_page()` can have the value 0 (pharmaverse/rtflite#351).
- Convert `\times` and `\div` (pharmaverse/rtflite#263).
- `text_space` of `rtf_body()` and `rtf_colheader()`, and `text_hyphenation` of
  `rtf_colheader()` have an effect. Before, they were ignored. The default value of
  `text_hyphenation` is now `FALSE`, so the output with default values does not change.
  `text_space` of `rtf_body()` is also used for the labels of `subline_by`
  (pharmaverse/rtflite#268, pharmaverse/rtflite#421).
- `rtf_rich_text()` accepts a character vector, text without tags, and nested tags
  (pharmaverse/rtflite#270).
- `theme` of `rtf_rich_text()` is added to the default tags `.emph` and `.strong`. Before, it
  replaced them (pharmaverse/rtflite#313).
- `rtf_read_figure()` accepts files with the extension `.jpg` and extensions in upper
  case (pharmaverse/rtflite#259).
- Find LibreOffice with the name `soffice` or any version number. The option
  `r2rtf.libreoffice` sets its path (pharmaverse/rtflite#260).
- `write_rtf()` creates the directory of the file (pharmaverse/rtflite#260).
- `assemble_rtf()` displays characters that are not ASCII in files of earlier versions, for example
  `café`. Before, LibreOffice displayed `cafÃ©` in some fonts, such as Arial
  (pharmaverse/rtflite#386).
- `assemble_rtf()` combines files of rtflite, also if they have different color tables or landscape
  pages. If an input file is not an RTF document of r2rtf or rtflite, the message has its name
  (pharmaverse/rtflite#339). Before, files of rtflite could have the colors of
  the first file, and all pages had the same orientation.

## Deprecated

- `last_row` of `rtf_body()` has never had an effect, and gives a warning if it is
  `FALSE` (pharmaverse/rtflite#268).
- `landscape` of `assemble_rtf()` has never had an effect, and gives a warning if it is
  `TRUE` (pharmaverse/rtflite#265).

## Bug fixes

- A `page_by` column can have the name `subline`, `page`, `pageby`, `nrow`, `total`, or `index`. Before,
  if there were several `page_by` columns, the text `NA` was at the top of a page, in the place of the
  first label.
- `cell_nrow` of `rtf_body()` can be used with `page_by` and `subline_by`
  (pharmaverse/rtflite#297).
- Text of a file without a declared encoding, for example from `read.csv()`, is displayed
  correctly in every locale: as UTF-8 if it is valid, and in the encoding of the session or
  as Windows-1252 otherwise. Before, `Ã©` was displayed instead of `é`, and column headers with
  such text were an error or lost (pharmaverse/rtflite#289).
- Colors and the font SimSun of a `rtf_rich_text()` theme are displayed if no component has a
  color or font argument. Before, the document had no color table
  (pharmaverse/rtflite#291).
- `\totalpage` and `\pagenumber_hardcoding` are only replaced if they are page numbers.
  Before, displayed text such as `\\totalpage` and `\totalpages` lost its name. A number
  directly after a control word, as in `\tab\totalpage` and `\tab-\totalpage`, is displayed.
  Before, it was a part of the control word (pharmaverse/rtflite#292).
- A number or hyphen directly after a control word without a parameter is displayed, as in
  `LS mean\line-0.53`, `18\endash64`, and `10\super9/L`. Before, programs displayed only `.53`,
  because they read `-0` as a part of the control word. `\super0` and `\sub0` do not change, because
  some programs switch the format off (pharmaverse/rtflite#398).
- A format in one value of a footnote or source in the table, such as `^` in `"kg/m^2"`, or `\b`, ends
  with this value. Before, all lines below it had this format, and were small and raised. A format
  that is switched off in a later value continues, as in `c("\\i a", "b\\i0  c")`
  (pharmaverse/rtflite#396).
- A line break between two words is displayed as a space if `text_convert` is `FALSE`. Before, the
  words were joined. A carriage return (`"\r"`) without a line feed joined two words as well, as in
  `"Headache\rNausea"`, and is a line break now. Other carriage returns do not change, for example at
  the end of a text, next to a space, or directly after a control word (pharmaverse/rtflite#397).
- LaTeX accents with braces, such as `\bar{x}` and `\hat{\beta}`, are displayed on the text in the
  braces, if it is one character or command. Before, they were displayed on the character before it
  (pharmaverse/rtflite#400).
- `rtf_body()` has a clear error if `page_by` and `subline_by` contain all columns of the table
  (pharmaverse/rtflite#308).
- `rtf_encode()` for a list of tables works if several tables have more than one page, or if
  only some of them have `page_by`. Before, it stopped with an error such as "subscript out
  of bounds", did not end, or displayed rows more than once or not at all. The column header,
  title, footnote, and source of each table are now part of the lines of a page, and page
  numbers with `\pagenumber_hardcoding` are those of the document.
- `\pagenumber_hardcoding` is replaced by the page number in documents with figures.
- Line breaks in cells, titles, footnotes, and sources are used to define page breaks
  (pharmaverse/rtflite#266).
- `border_last` of `rtf_page()` is displayed below the last row of the table if the footnote
  or source is only in the first page (pharmaverse/rtflite#266).
- Values that are changed after `rtf_body()`, for example with `tbl$n[1] <- "11 (*)"`, are displayed
  in a table with `page_by`, and in the lines of `subline_by`. Before, the old value was displayed
  without a message. In all tables, the width of the new value is used for page breaks. The message is
  clear if rows or columns are added or removed after `rtf_body()` (pharmaverse/rtflite#401).
- A table that is converted to a tibble or grouped with `dplyr::group_by()` after `rtf_body()` has the
  output of the data frame. Before, the cells displayed R code, such as `c("Placebo", "Drug")`, unless
  the table had `page_by`.
- `dplyr::group_by()` between two functions, such as `rtf_title()` and `rtf_body()`, does not remove
  the title and other components that were already added. Before, they were missing without a
  message, or `rtf_encode()` stopped. Other functions of dplyr on the grouped table, such as
  `mutate()` and `ungroup()`, still remove them, so change the data before the first function of r2rtf.
- `page_by`, `subline_by`, and `group_by` do not mix up groups if their values have a hyphen,
  such as `"A-B"` and `"C"`, and `"A"` and `"B-C"` (pharmaverse/rtflite#267).
- `pageby_row = "first_row"` can be used with `group_by` (pharmaverse/rtflite#267).
- `group_by` can be used with `page_by` or `subline_by` if the table displays only one column.
  Before, it was an error (pharmaverse/rtflite#383).
- The value `"-----"` removes the row of its variable if there is more than one `page_by`
  variable (pharmaverse/rtflite#267).
- The first record of a group with the label `"-----"` is displayed if
  `pageby_row = "first_row"`. Before, it was removed from the table
  (pharmaverse/rtflite#267).
- All `page_by` rows are repeated in the next page if there are three or more `page_by`
  variables (pharmaverse/rtflite#267).
- LaTeX commands, such as `\alpha`, are converted to the correct character in R 3.5
  and 3.6. Before, another character was displayed, or `rtf_encode()` stopped with an error
  (pharmaverse/rtflite#257).
- `page_by` section rows are now always on the same page as their first data
  row. Making room for footnotes and data source on the last page no longer
  separates them, moves rows from earlier pages, or stops with the error
  "The page contain now table" (#298).
- The `page_by` header repeated in the next page is now from the correct section
  when `subline_by` is used and sublines have the same `page_by` values.
  Previously, the header of another section could be displayed.
- The outer `page_by` header is now repeated in the next page when
  `pageby_row = "first_row"` is used with multiple `page_by` variables.
- Tables can be created again on R versions before 4.4.0. r2rtf 1.2.0 to 1.3.1
  used the operator `%||%` without defining it, which stopped with
  `could not find function "%||%"` (pharmaverse/rtflite#257).
- Error messages for invalid arguments show the name of the argument, and the value if possible, for
  example "`text_font_size` must be a positive number; got 0" (pharmaverse/rtflite#272,
  pharmaverse/rtflite#346).
- `text_space`, `text_indent_first`, `text_indent_left`, `text_indent_right`, and `use_color` are
  checked when a function is called. Before, some invalid values were an error of
  `rtf_encode()` that did not name the argument (pharmaverse/rtflite#296).
- The error message for a table without `rtf_body()`, or for a figure without `rtf_figure()`,
  names the function that is missing (pharmaverse/rtflite#296, pharmaverse/rtflite#303).
- Values in twips, such as `text_space_before = 100.5`, are rounded. Before, `.5` was
  displayed in the document (pharmaverse/rtflite#272).
- The font SimSun (`text_font = 11`) is defined in the font table if it is used
  without `use_i18n = TRUE` (pharmaverse/rtflite#272).
- `rtf_title()` without a title returns the table (pharmaverse/rtflite#272).
- The text of `rtf_title()`, `rtf_subline()`, `rtf_footnote()`, `rtf_source()`,
  `rtf_page_header()`, and `rtf_page_footer()` can be `character()`, which displays nothing. Before,
  it was an error (pharmaverse/rtflite#346).
- Numbers in the RTF code do not have an exponent. Before, `text_indent_left = 100000` wrote
  `\li1e+05`, which is not valid (pharmaverse/rtflite#346).
- LaTeX commands that start with the name of another command, such as `\langle` and
  `\lneqq`, are converted to their own symbol, and RTF control words such as `\caps`
  are not changed (pharmaverse/rtflite#263).
- Text with characters such as Chinese ones does not stop with "conversion failure" in
  recent R versions (pharmaverse/rtflite#261).
- `utf8Tortf()` returns the correct value for U+8000 and for characters after U+FFFF,
  such as emoji (pharmaverse/rtflite#261).
- Fix the font family of Cambria in the font table, which is `\froman` and not `\ffroman`. The font
  table is in every RTF file, so update tests that compare whole files (pharmaverse/rtflite#279).
- The output does not depend on the order in which `rtf_page()`, `rtf_title()`,
  `rtf_body()`, `rtf_footnote()`, and the other functions are called. Before, colors
  were lost and text had another indentation if `rtf_page()` was called last
  (pharmaverse/rtflite#264).
- `border_color_first` of `rtf_page()` does not remove the color of the first row of
  `rtf_body()` if there is a column header.
- `group_by`, `page_by`, and `subline_by` of `rtf_body()` can be `character()`, which is the same
  as `NULL`. Before, it was an error, except for `group_by` with `page_by`.
- `border_first` and `border_last` of `rtf_body()` can be `NULL`, which is the same as `border_top`
  and `border_bottom`. Before, it could stop with "incorrect number of subscripts on matrix".
- `border_color_first` and `border_color_last` of `rtf_page()` do not write the invalid
  code `\brdrcfNA`, and do not remove border colors of `rtf_body()`
  (pharmaverse/rtflite#264).
- `rtf_footnote(as_table = FALSE)` and left-aligned sources can be added before the
  page attributes exist (pharmaverse/rtflite#264).
- A list of tables that all have colors has a color table (pharmaverse/rtflite#264).
- `write_docx()` and `write_html()` work with spaces, parentheses, and other special
  characters in the file name, and if LibreOffice is open. They stop if the file is not
  created (pharmaverse/rtflite#260).
- `assemble_rtf()` does not lose tables if a file was created with
  `rtf_page(use_i18n = TRUE)` (pharmaverse/rtflite#265).
- `write_rtf()`, `write_docx()`, `write_html()`, and `rtf_read_figure()` have clear error messages
  for a wrong `file`, for example a directory, a missing value, or a figure that does not exist. A
  figure file that is empty is also an error. Before, the document had no picture.
- `write_html()` writes figures into the HTML file. Before, each picture was another file
  next to it, and a figure without a title was missing (pharmaverse/rtflite#301).
- `write_html()` writes all lines of a title if they have different values of
  `text_justification`, and the text after a `\par` in a title, subline, footnote, or source that is
  not displayed as a table. Before, only the first line was in the HTML file.
- `write_html()` writes the number of the first page for `\pagenumber` in a page header or page
  footer, because an HTML file displays them only once. Before, the number was 0, for example
  `Page 0 of 2` (pharmaverse/rtflite#414).
- `write_html()` does not write an empty file in R 3.5 (pharmaverse/rtflite#301).
- `write_rtf()` writes a valid document for the result of `rtf_encode(verbose = TRUE)`
  (pharmaverse/rtflite#386).
- `write_docx()` and `write_html()` can run at the same time in the processes of
  `parallel::mclapply()`. Before, some files were missing (pharmaverse/rtflite#386).
- `write_docx()` and `write_html()` only write the output file. Before, `write_html(x, "a.htm")`
  deleted the file `a.html` in the same directory (pharmaverse/rtflite#301).
- `assemble_docx()` creates the directory of the output file, as `assemble_rtf()` does. It works
  if the path of an input file has the character `&` or `<`. Before, it stopped with an error
  (pharmaverse/rtflite#302).
- `assemble_docx()` uses the page size of each input file. Before, all pages were A4. Each file
  starts on the next page instead of the next odd page, and there is no empty page after the last
  file. The direction of the pages is still the value of `landscape` (pharmaverse/rtflite#340).
- `|` in the name of a column does not split the cell of the default column header
  (pharmaverse/rtflite#271).

## Documentation

- Correct default values and units in the help pages, and describe the return value of
  all functions (pharmaverse/rtflite#273).
- Correct the articles, such as the default width of a table and the directory of a converted
  file, and examples that stopped with an error (pharmaverse/rtflite#404).

# r2rtf 1.3.1

## What's Changed
* Update author and contributor roles in DESCRIPTION by @wangben718 in https://github.com/Merck/r2rtf/pull/293


# r2rtf 1.3.0

## New features

- Add `write_docx()` and `write_html()` to output encoded RTF to DOCX/HTML
  via LibreOffice (@elong0527, #281).
- Add `\\pagenumber_hardcoding` control word for table-relative page numbering
  in multi-page tables (@wangben718, #283).

## Bug fixes

- Remove trailing whitespace after `\\totalpage` to avoid emitting extra spaces
  and support page-aware substitution (@elong0527, #280).
- `strwidth()` and `par()` calls no longer leak a graphics device when no device
  is active, preventing unwanted `Rplots.pdf` output (@nanxstats, #285).

## Improvements

- Update vignette examples to avoid misleading footer/source labels (@wangben718, #286).

## Maintenance

- Include `tests/testthat/_snaps/` in the built package to satisfy testthat
  snapshot requirements and fix `R CMD check` with testthat >= 3.3.0
  (@elong0527, #282).

# r2rtf 1.2.0

## New features

- Add internationalization (i18n) support with `use_i18n` parameter in `rtf_page()`
  to enable SimSun font for Chinese character support in RTF documents (#256).
- Add `text_hyphenation` parameter to `rtf_title()`, `rtf_colheader()`, and
  `rtf_subline()` functions to control text hyphenation in RTF output (#235).

## Improvements

- Refactor font type table to use a data frame structure for better maintainability (#264).

# r2rtf 1.1.4

## Bug fixes

- Support setting text color properly when encoding figures into RTF
  (@elong0527, #252).

## Improvements

- Safeguard code examples and tests against a rare situation where officer
  could miss its underlying dependency systemfonts (@nanxstats, #249).

# r2rtf 1.1.3

## Bug fixes

- Fix `unlist()` usage in `as_rtf_footnote()` which could result in errors
  for downstream code under R >= 4.5.0 (@nanxstats, #245).

# r2rtf 1.1.2

## Improvements

* Fine-tune the symbol to ANSI and Unicode converter for faster, safer, and
  more robust conversion (thanks, @yihui, #217).
* Use code to generate the Unicode/LaTeX mapping table, to replace the previous
  `R/sysdata.rda` solution. Now the mapping table is directly accessible
  via `r2rtf:::unicode_latex` (thanks, @yihui, #218).

# r2rtf 1.1.1

## Bug fixes

* Fix bug when converting UTF-8 code >= 128 (#194).

## Improvements

* Add LibreOffice 7.6 support and improve error messages style (#198).
* Update `.docx` and `.html` artifacts in `vignettes/` (#206).

# r2rtf 1.1.0

## New features

* Add `r2rtf_ric_text()` to allow inline formatting (#184).

## Improvements

* Use the native pipe in unit testing (#179).

# r2rtf 1.0.4

## Bug fixes

* Page size of the first page is different from the other pages (#174).

# r2rtf 1.0.3

## Bug fixes

* Properly display cell height in HTML output (#66).
* Fix an issue when `group_by` and `page_by` are used together (#168).

# r2rtf 1.0.2

## Bug fixes

* Display proper indentation for footnote and data source (#141).
* Fix an issue when a column only contains missing value (#146).

## Improvements

* Improve grammar and style for the main vignette (@howardbaek, #144).
* Add LibreOffice 7.4 and 7.5 support (#156).
* Add citation details (#155).

# r2rtf 1.0.1

## New features

* Enable vertical alignment (#136).

## Improvements

* Add support for LibreOffice 7.3 (#92).

# r2rtf 1.0.0

## New features

* Add new functions: `assemble_docx()` and `assemble_rtf()`.

## Bug fixes

* `rtf_encode()` fails when data contains `NA` and fixed-width font is used (#118).
* Avoid error when `cell_nrow = 1` (#108, #109).

## Improvements

* Update copyright text.

# r2rtf 0.3.5

## Bug fixes

* Avoid warning messages on matrix dimension in R >= 4.2.0 (#101).
* Vectorized text justification for `rtf_title()`, `rtf_footnote()`, and other functions (#98).

# r2rtf 0.3.4

## Bug fixes

* `utf8Tortf()` provides additional "-".

## Improvements

* Update maintainer email.

# r2rtf 0.3.3

## Improvements

* `rtf_page()` now has a new argument `use_color`.

## Bug fixes

* Convert to proper RTF code.
* `rft_encode()` does not add footnote and source to all pages for `doc_type = "figure"` (#90).

# r2rtf 0.3.2

## New features

* The new function `rtf_read_figure()` supports `jpeg` and `emf` formats for reading figures (#65).

## Bug fixes

* Avoid using `as.vector` for `data.frame` (#74).
* Proper alignment to transfer `html` (#61).

## Improvements

* Avoid specific LibreOffice version (#68).

# r2rtf 0.3.1

## New features

* New argument `cell_vertical_alignment` in `rtf_*()` functions (#49, #52).
* New argument `verbose` in `rtf_encode_list()` and `rtf_encode_table()` (#38).

## Bug fixes

* `unicode_latex` not found (#50).
* Vertical align column headers (#49, #52).
* Vectorize text formatting arguments in `rtf_page_header()` and `rtf_page_footer()` (#47, #53).
* `text_format` issue with all value equal to `""` (#40).
* r2rtf needs to work properly with `group_by()` (#36).

# r2rtf 0.3.0

## New features

* New experimental internal function `rtf_convert_format()`.
* New argument `pageby_row` in `rtf_body()` to display first row instead of
  `page_by` variable when `pageby_row = "first_row"`.
* New argument `subline_by` in `rtf_body` to display subline by an variable.
* New argument `text_indent_reference` to allow user to control reference of
  indent from page margin or table border (#12).
* New internal function `rtf_subset()` to subset an RTF table object.

## Bug fixes

* `group_by` can be used when `page_by = NULL`.
* `page_by` cannot sort format style in `rtf_body()`.
* Ensure consistent font size with blank cell (#14).

## Improvements

* Rename datasets with prefix `r2rtf_` to avoid conflicts with other namespaces.
* Enable special place holder `"-----"` in `page_by` variable to suppress line
  displayed in the `page_by` variable. See example 2 in
  `vignettes/example-pageby-groupby.Rmd`.

# r2rtf 0.2.0

## New features

* Add `rtf_subline()`, `rtf_page_header()`, and `rtf_page_footer()`.
* Add `rtf_page()` to set page related attributes.
* Introduce argument `text_convert` to allow fixed string.
* Add argument `as_table` in `rtf_footnote()` and `rtf_source()` to allow
  footnote and data source inside or outside of a table.
* Refactor the `pageby` feature to enable the `group_by` feature.
  Add `vignettes/example-pageby.Rmd` to illustrate new `pageby` features.
* Define `obj_rtf_border` and `obj_rtf_text` objects to standardize
  border and text attributes.

## Improvements

* Add example ADaM datasets.
* Add validation tracker in `inst/` and test cases in `tests/`.

# r2rtf 0.1.1

* Standardize input from `gt_tbl` to `tbl`.
* Resolve UTF-8 encoding.

# r2rtf 0.1.0 (Unpublished)

* Added a `NEWS.md` file to track changes to the package.
* Initial version.
