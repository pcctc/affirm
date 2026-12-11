# Affirm Class

A wrapper for
[`affirm_true()`](https://pcctc.github.io/affirm/reference/affirm_true.md).
Reports `columns` that do not inherit `class`, e.g.
`dplyr::select(data, all_of(columns) && where(\(x) !inherits(x, class)))`

A wrapper for
[`affirm_true()`](https://pcctc.github.io/affirm/reference/affirm_true.md).
Reports `columns` whose names end with `".x"` or `".y"`, indicating a
sloppy merge.

A wrapper for
[`affirm_true()`](https://pcctc.github.io/affirm/reference/affirm_true.md).
The columns argument is used to construct the
`affirm_true(condition = is.na(column))` argument.

## Usage

``` r
affirm_class(
  data,
  label,
  columns,
  class,
  id = NA_integer_,
  priority = NA_integer_,
  data_frames = NA_character_,
  report_listing = NULL,
  data_action = NULL,
  error = getOption("affirm.error", default = FALSE)
)

affirm_clean_join(
  data,
  label,
  id = NA_integer_,
  priority = NA_integer_,
  data_frames = NA_character_,
  report_listing = NULL,
  data_action = NULL,
  error = getOption("affirm.error", default = FALSE)
)

affirm_na(
  data,
  label,
  column,
  id = NA_integer_,
  priority = NA_integer_,
  data_frames = NA_character_,
  report_listing = NULL,
  data_action = NULL,
  error = getOption("affirm.error", default = FALSE)
)

affirm_not_na(
  data,
  label,
  column,
  id = NA_integer_,
  priority = NA_integer_,
  data_frames = NA_character_,
  report_listing = NULL,
  data_action = NULL,
  error = getOption("affirm.error", default = FALSE)
)
```

## Arguments

- data:

  a data frame

- label:

  a string used to describe the affirmation

- columns:

  columns to check class

- class:

  character class to affirm

- id, priority, data_frames:

  Optional additional information that will be passed to affirmation
  report.

  - `id` must be an integer, e.g. `id = 1L`

  - `priority` must be an integer, e.g. `priority = 1L`

  - `data_frames` string of data frame names used in affirmation, e.g.
    `data_frames = "RAND, DM"`

- report_listing:

  an expression selecting/filtering rows from `data=` to return in the
  issue listing report. The default is to return the result from
  `create_report_listing()`, which are the rows that do *not* met in
  `condition=` and columns included in the `condition=` expression along
  with any columns set in `option('affirm.id_cols')`. The
  `'affirm.id_cols'` option must be a character vector of column names,
  where columns will be selected with
  `dplyr::select(any_of(getOption('affirm.id_cols')))`.

- data_action:

  this expression is executed at the end of the function call when
  supplied.

  - Default is NULL, and the passed data frame in `data=` is returned
    unaltered.

  - Perhaps you'll need to remove problematic rows:
    `data_action = dplyr::filter(., !(!!condition))`

- error:

  Logical indicating whether to throw an error when condition is not
  met. Default is `FALSE`.

- column:

  column to check NA values against

## Value

data frame

data frame

data frame

## See also

Other Data Affirmations:
[`affirm_false()`](https://pcctc.github.io/affirm/reference/affirm_false.md),
[`affirm_no_dupes()`](https://pcctc.github.io/affirm/reference/affirm_no_dupes.md),
[`affirm_range()`](https://pcctc.github.io/affirm/reference/affirm_range.md),
[`affirm_true()`](https://pcctc.github.io/affirm/reference/affirm_true.md),
[`affirm_values()`](https://pcctc.github.io/affirm/reference/affirm_values.md)

Other Data Affirmations:
[`affirm_false()`](https://pcctc.github.io/affirm/reference/affirm_false.md),
[`affirm_no_dupes()`](https://pcctc.github.io/affirm/reference/affirm_no_dupes.md),
[`affirm_range()`](https://pcctc.github.io/affirm/reference/affirm_range.md),
[`affirm_true()`](https://pcctc.github.io/affirm/reference/affirm_true.md),
[`affirm_values()`](https://pcctc.github.io/affirm/reference/affirm_values.md)

Other Data Affirmations:
[`affirm_false()`](https://pcctc.github.io/affirm/reference/affirm_false.md),
[`affirm_no_dupes()`](https://pcctc.github.io/affirm/reference/affirm_no_dupes.md),
[`affirm_range()`](https://pcctc.github.io/affirm/reference/affirm_range.md),
[`affirm_true()`](https://pcctc.github.io/affirm/reference/affirm_true.md),
[`affirm_values()`](https://pcctc.github.io/affirm/reference/affirm_values.md)

## Examples

``` r
affirm_init(replace = TRUE)
#> ✔ We're ready to make data affirmations...

affirm_class(
  dplyr::as_tibble(iris),
  label = "all cols are numeric (but Species really isn't)",
  columns = everything(),
  class = "numeric"
)
#> • all cols are numeric (but Species really isn't)
#>   1 issue identified.
#> # A tibble: 150 × 5
#>    Sepal.Length Sepal.Width Petal.Length Petal.Width Species
#>           <dbl>       <dbl>        <dbl>       <dbl> <fct>  
#>  1          5.1         3.5          1.4         0.2 setosa 
#>  2          4.9         3            1.4         0.2 setosa 
#>  3          4.7         3.2          1.3         0.2 setosa 
#>  4          4.6         3.1          1.5         0.2 setosa 
#>  5          5           3.6          1.4         0.2 setosa 
#>  6          5.4         3.9          1.7         0.4 setosa 
#>  7          4.6         3.4          1.4         0.3 setosa 
#>  8          5           3.4          1.5         0.2 setosa 
#>  9          4.4         2.9          1.4         0.2 setosa 
#> 10          4.9         3.1          1.5         0.1 setosa 
#> # ℹ 140 more rows

affirm_close()
affirm_init(replace = TRUE)
#> ✔ We're ready to make data affirmations...

df <-
  dplyr::tibble(lgl = c(NA, TRUE, NA, FALSE, NA)) |>
  dplyr::mutate(id = dplyr::row_number())

affirm_clean_join(
  dplyr::full_join(df, df, by = "id"),
  label = "Checking for clean merge"
)
#> • Checking for clean merge
#>   1 issue identified.
#> # A tibble: 5 × 3
#>   lgl.x    id lgl.y
#>   <lgl> <int> <lgl>
#> 1 NA        1 NA   
#> 2 TRUE      2 TRUE 
#> 3 NA        3 NA   
#> 4 FALSE     4 FALSE
#> 5 NA        5 NA   

affirm_close()
affirm_init(replace = TRUE)
#> ✔ We're ready to make data affirmations...
```
