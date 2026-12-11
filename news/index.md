# Changelog

## affirm 0.2.1

- Added the `previous_file` argument to
  [`affirm_report_excel()`](https://pcctc.github.io/affirm/reference/affirm_report.md)
  to enable newly created Excel affirm reports to be updated with data
  from a previous report. This allows `assigned_to`, `status`, and
  `comment` columns to be preserved when regenerating reports.

- Updated
  [`affirm_report_excel()`](https://pcctc.github.io/affirm/reference/affirm_report.md)
  and applicable utility functions to now export affirmations
  alphabetically in the summary sheet and tabs of Excel report.

- Updated applicable utility functions to introduce small formatting
  changes in the Excel report output. This includes removing the ‘Notes’
  column from individual sheets and replacing it with the ‘Status’ and
  ‘Comment’ columns. The formatting of variable labels is changed to a
  bold black font in the Excel report output.

- Updated
  [`affirm_report_excel()`](https://pcctc.github.io/affirm/reference/affirm_report.md)
  to allow for affirmations with an `error_rate` of 0 to print in the
  summary tab of the Excel report output. The corresponding affirmation
  tab is also produced and displays the standard header with zero rows
  of data.

- Exported utility functions for
  [`affirm_report_excel()`](https://pcctc.github.io/affirm/reference/affirm_report.md).

- Updated
  [`affirm_report_excel()`](https://pcctc.github.io/affirm/reference/affirm_report.md)
  to depend on `openxlsx2`; now contains front summary sheet and
  specific formatting for individual affirmation sheets.

- Removed variable labels arguments and corresponding helper functions.

- Allowed for glue syntax in excel report sheet names.

- When no errors are found, return a data frame of zero rows instead of
  `NULL`.

- No longer re-exporting
  [`tibble()`](https://tibble.tidyverse.org/reference/tibble.html),
  [`as_tibble()`](https://tibble.tidyverse.org/reference/as_tibble.html),
  [`filter()`](https://dplyr.tidyverse.org/reference/filter.html),
  [`select()`](https://dplyr.tidyverse.org/reference/select.html), and
  [`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html) from
  {dplyr}.

- Added
  [`affirm_clean_join()`](https://pcctc.github.io/affirm/reference/affirm_na.md)
  function to check column names don’t end in `".x"` or `".y"`.

## affirm 0.2.0

- Changed function name `affirm_export_excel()` to
  [`affirm_report_excel()`](https://pcctc.github.io/affirm/reference/affirm_report.md).

- Added a `variable_labels=` argument to
  [`affirm_report_raw_data()`](https://pcctc.github.io/affirm/reference/affirm_report.md),
  [`affirm_report_gt()`](https://pcctc.github.io/affirm/reference/affirm_report.md)
  and
  [`affirm_report_excel()`](https://pcctc.github.io/affirm/reference/affirm_report.md),
  which adds a row on top with variable labels to the output.
  ([\#4](https://github.com/pcctc/affirm/issues/4))

- Added
  [`affirm_class()`](https://pcctc.github.io/affirm/reference/affirm_na.md)
  function to check column classes.

- Added
  [`affirm_na()`](https://pcctc.github.io/affirm/reference/affirm_na.md)
  and
  [`affirm_not_na()`](https://pcctc.github.io/affirm/reference/affirm_na.md)
  functions to check for NA values.

- Added
  [`affirm_no_dupes()`](https://pcctc.github.io/affirm/reference/affirm_no_dupes.md)
  function to check for duplicate rows.

- Added
  [`affirm_range()`](https://pcctc.github.io/affirm/reference/affirm_range.md)
  function to check ranges of numeric, date, and other types of columns.

- Added
  [`affirm_false()`](https://pcctc.github.io/affirm/reference/affirm_false.md)
  function to check conditions expected to be false.

- Updated package internals to use quosures instead of expressions for
  proper environment handling.
  ([\#5](https://github.com/pcctc/affirm/issues/5))

## affirm 0.1.0

- First release.
