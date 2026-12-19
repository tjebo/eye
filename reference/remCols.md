# Remove cols from selected cols

Helper for [`blink()`](http://tjebo.github.io/eye/reference/blink.md).
Removes columns that only contain values fct_levels or binary from
selected columns (currently for both automatically and manually selected
columns). fct_levels are removed because they are likely categorical
codes.

## Usage

``` r
remCols(x, cols, fct_level)
```

## Arguments

- x:

  data frame

- cols:

  cols

- fct_level:

  Remove columns for reveal and va when all unique values fall into the
  range of fct_level

## Value

logical vector
