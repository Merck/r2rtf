# Known differences between r2rtf and rtflite

[rtflite](https://github.com/pharmaverse/rtflite) is the Python version of r2rtf.
Both packages should write the same RTF for the same table. This file lists the
differences that are intended. Any other difference is a bug in one of the packages.

The list compares r2rtf 1.4.0 with rtflite 2.7.0.

rtflite describes the differences for its users in the article
[Coming from r2rtf](https://github.com/pharmaverse/rtflite/blob/main/docs/articles/r2rtf.md).
Its tests compare the RTF of both packages, and read the differences in the output from
[`known_differences.py`](https://github.com/pharmaverse/rtflite/blob/main/tests/known_differences.py).

## Functions and arguments

| Topic | r2rtf | rtflite | Reason |
| --- | --- | --- | --- |
| Names of the functions | `rtf_title()`, `rtf_body()`, and others | `RTFTitle`, `RTFBody`, and others. The article has a table of all names | A document is an object in rtflite |
| Names of the first arguments | `title`, `colheader`, `footnote`, `source`, `file`, `input`, `output` | `text`, `file_path` (`file_paths` of `rtf_read_figure()`), `input_files`, `output_file` | Each rtflite component has the same names |
| RTF code as an argument | `rtf` of `write_rtf()`, `write_docx()`, `write_html()`, and `write_pdf()` | not needed | These functions are methods of the document |
| `utf8Tortf()` | available | not available | All text is converted. The function is kept for programs that use it |
| `get_string_width()` | not available | available | |
| Location of titles, footnotes, and sources | `page_title`, `page_footnote`, and `page_source` of `rtf_encode()` | the same names in `RTFPage` | A document is an object in rtflite |
| `doc_type` and `verbose` of `rtf_encode()`, `fig_format` of `rtf_figure()`, `use_i18n` of `rtf_page()` | available | not needed | rtflite knows the type of the document and the files, and writes the font SimSun if it is used |
| `landscape` of `assemble_rtf()`, `last_row` of `rtf_body()` | deprecated, without effect | `last_row` without effect | Each file keeps its page direction |
| Title in several arguments | `title` and `subtitle` | one list of lines | The text of each rtflite component is one list |
| Path of LibreOffice | `options(r2rtf.libreoffice = )` | the argument `converter` | Usual way in each language |
| `concatenate_docx()` | not available | available | It joins DOCX files without Word fields |
| Search for LibreOffice | names with a version, such as `libreoffice24.8`, before `libreoffice` and `soffice`. The version is not checked for the path in the option | names with a version after `soffice` and `libreoffice`. The version is always checked | Behavior of earlier versions |
| Time limit of a conversion | no limit | 120 seconds. `LibreOfficeConverter(timeout=None)` has no limit | A conversion that does not end is an error in rtflite |
| File of `write_rtf()` | also a connection, or `""` for the console | the path of a file | Usual way in each language |
| Figures | `rtf_figure()` has the content of the files, which is the result of `rtf_read_figure()` | `RTFFigure` has the paths of the files | A document is one object in rtflite, which reads the files |

## Values of arguments

| Topic | r2rtf | rtflite | Reason |
| --- | --- | --- | --- |
| Values for each column of a table with `page_by` or `subline_by` | one value for each column of the data. Only `col_rel_width` can leave out the columns that are not displayed. A column header with text has one value for each of its cells | also one value for each displayed column | Vectors in r2rtf are matched to the columns of the data frame ([#298](https://github.com/pharmaverse/rtflite/issues/298)) |
| Text of a column header | one string with `\|` between the cells. A vector is an error | also a list with one value for each cell, which can contain `\|` | Interface of earlier versions |
| `NULL` in R, `None` in Python | an error for sizes, indentations, `text_space_before`, `text_space_after`, `text_space` of a table, and other arguments that need a value, such as `text_font`. No RTF code for `text_justification` (except in `rtf_body()`), `cell_justification`, `cell_vertical_justification`, the type of a border, such as `border_left`, and `text_hyphenation` of a paragraph. `border_first` and `border_last` keep the border of the first and last row (`""` removes it). The default value for the others | the default value | `None` is a value that is not set in rtflite |
| Several values for `cell_nrow`, `cell_height`, and `cell_justification` | one value for each row of the body. For the lines of a footnote or source, `cell_height` and `cell_justification` only | also one value for each cell, if the values of a row are the same. `cell_nrow` can have different values in a row, and the largest one is used | These arguments belong to a row in r2rtf ([#351](https://github.com/pharmaverse/rtflite/issues/351)) |
| `text_space` of a table | one value | also one value for each column, row, or cell | All cells of a row have the same height |
| Spaces, indentations, `border_width`, and `nrow` with a fraction, such as 100.5 | accepted, and rounded in the RTF code | an error | The type of a number in R |
| `""` for `text_justification`, `cell_justification`, and `cell_vertical_justification` | an error | accepted, for no RTF code | rtflite can write a paragraph or cell without this control word |
| `text_indent_reference = "page"` | an error | the same as `"page_margin"` | Earlier name in rtflite |
| Text and border attributes of a table, with a value for each row or cell | a matrix, or a vector with the values of all cells, row by row. There is no form with one value for each row | a list for each row, or a tuple with one value for each row | Python has lists and tuples |
| No `text` in `rtf_page_footer()` and `rtf_subline()` | an error | `RTFPageFooter()` and `RTFSubline()` display nothing | `None` is a value that is not set in rtflite |
| Two columns of the data with the same name | displayed | an error | Columns of polars data frames have different names |

## Text

| Topic | r2rtf | rtflite | Reason |
| --- | --- | --- | --- |
| Logical values | `TRUE`, `FALSE` | `True`, `False` | Text of the language |
| `NaN` and infinite numbers | `NaN`, `Inf` | an empty cell, `inf` | Text of the language |
| Large numbers | `1e+05` | `100000` | Text of the language. Format numbers before `rtf_body()` |
| Small numbers | `1e-04` | `0.0001` | Text of the language |
| Floating-point numbers with more than 18 digits | an exponent or all digits, such as `1234567890123456768` | always an exponent, such as `1.23456789012346e+18` | rtflite writes 15 digits of these numbers |
| Durations | a number without its unit, such as `1.5` | `1:30:00` | Text of the language |

## Output

| Topic | r2rtf | rtflite | Reason |
| --- | --- | --- | --- |
| Color table | all colors of `grDevices::colors()`, if the document has a color other than black, or with `rtf_page(use_color = TRUE)`. The number in `\cf` is the position of the color | the colors of the document, also if it only has black. All colors with `RTFPage(use_color=True)` | Size of the file |
| Font table: family of Cambria | `\ffroman`, which is not an RTF control word. It has no effect on the document | `\froman` | The font table is in every file, and tests of other packages compare whole files of r2rtf ([#279](https://github.com/pharmaverse/rtflite/issues/279)) |
| List of tables: page setup | written for each table of a page | once for each page | Each table of r2rtf has its own page attributes |
| List of tables: title, subline, footnote, and source | each table can have its own title and subline. The title is on all pages, the footnote and source are on the last page, and other locations are an error | one title, subline, footnote, and source for the document, in all locations | The components belong to the table in r2rtf, and to the document in rtflite |
| Footnote and source of a figure with `as_table = TRUE` | a paragraph for the footnote, and a table row for the source | an error | `as_table = TRUE` is the default of `rtf_footnote()` |
| `assemble_rtf()` | the page settings are before each page | the page settings are once for each file | The files are displayed in the same way |
| `assemble_rtf()` of files with different numbers for the same font, such as files of r2rtf and files that were saved in LibreOffice | an error | the fonts have new numbers | r2rtf does not change the numbers of fonts |
| `assemble_docx()` | the path `/a/b.rtf` is `\\a\\b.rtf` in the Word field. The page margins are 2.5 cm | the path is `/a/b.rtf`. The page margins are 1 inch, and 1.25 inch at the left and right | Path of earlier versions, and margins of the officer and python-docx packages |
| `rtf_colheader()` and `rtf_colheader("")` | the header with the names of the columns, if the table has no other header | `RTFColumnHeader()` is this header, also below another one. `RTFColumnHeader(text="")` displays no header | `rtf_body(as_colheader = FALSE)` displays no header in r2rtf |
| `rtf_colheader(character(0))` | the header with the names of the columns, if the table has no other header | `RTFColumnHeader(text=[])` displays no header | `rtf_body(as_colheader = FALSE)` displays no header in r2rtf |
| `write_html()` | titles, footnotes, page headers, and other paragraphs are rows of a table, and the height of lines is removed | the output of LibreOffice is not changed | Behavior of earlier versions |
| Width of Calibri, Georgia, and Cambria, which is used for page breaks | Calibri is measured with Times New Roman, the others with Arial | measured with fonts of the same width | R does not have the widths of these fonts |
| Width of symbols, such as `≥`, which is used for page breaks | the width of "n" | the width in the font, if it has the symbol | The width in r2rtf does not depend on the R version |

## How to change this list

Add a row, with a link to an issue, in the pull request that creates the difference.
Remove the row if the packages behave the same again. The template of pull requests
has a line for this file.
