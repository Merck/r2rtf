# Known differences between r2rtf and rtflite

[rtflite](https://github.com/pharmaverse/rtflite) is the Python version of r2rtf.
Both packages should write the same RTF for the same table. This file lists the
differences that are intended. Any other difference is a bug in one of the packages.

The list compares r2rtf 1.3.1 with the development version of rtflite after 2.6.0.

## Arguments

| Topic | r2rtf | rtflite | Reason |
| --- | --- | --- | --- |
| Location of titles, footnotes, and sources | `page_title`, `page_footnote`, and `page_source` of `rtf_encode()` | the same names in `RTFPage` | A document is an object in rtflite |
| Hyphenation of table cells | not available for `rtf_body()` | `text_hyphenation` of `RTFBody` | Each rtflite component has the same text attributes |
| Number of values for a table with `page_by` or `subline_by` | one value for each column of the data. Only `col_rel_width` can leave out the columns that are not displayed | also one value for each displayed column | Vectors in r2rtf are matched to the columns of the data frame ([#298](https://github.com/pharmaverse/rtflite/issues/298)) |
| Unknown arguments | an error of R | an error of the component | Design of the languages |

## Option values

| Topic | r2rtf | rtflite |
| --- | --- | --- |
| Names of borders | `dot`, `dash`, `small dash`, `dot dash`, `dot dot` | also accepts `dotted`, `dashed`, `small-dash`, `dash-dotted`, `dash-dot-dotted` |
| Vertical justification | `middle` | also accepts `center` |
| Other borders | not available | `thick`, `triple`, `wavy`, `double-wavy`, `striped`, `embossed`, `engraved`, `frame` |

## Text

| Topic | r2rtf | rtflite |
| --- | --- | --- |
| LaTeX command followed by letters, such as `\daggerText` | the command is converted | only complete names are converted, and units after `\mu`, such as `\mug` |

## How to change this list

Add a row, with a link to an issue, in the pull request that creates the difference.
Remove the row if the packages behave the same again.
