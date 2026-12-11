# Begin Affirmations

Run this function to initialize a new affirmation report

## Usage

``` r
affirm_init(replace = NA)

affirm_close()
```

## Arguments

- replace:

  logical indicating whether to replace/delete an existing or
  in-progress affirmation report. Default is `NA`, and user will
  interactively be asked whether to replace a report if it exists.

## Examples

``` r
affirm_init()
#> ✔ We're ready to make data affirmations...

affirm_close()
```
