# Tidy NA entries to actual NA values

Creates tidy NA entries - NA equivalent strings are tidied to actual NA
values

## Usage

``` r
tidyNA(x, ...)

tidyNA_low(x, ...)

isNAstring(x, string = NULL, defaultstrings = TRUE)
```

## Arguments

- x:

  Vector

- ...:

  passed to isNAstring

- string:

  vector of full strings to be replaced by NA

- defaultstrings:

  by default (TRUE), the following strings will be replaced by NA
  values: c("\\+", "", "\s+", "n/a", "na", "null", "^-\$").

## Value

character vector

## Details

tidyNA_low is an internal function used for VA cleaning returning a
lower case vector.

## Examples

``` r
x <- c("a", "   ", ".", "-", "NULL")
tidyNA(x)
#> [1] "a" NA  NA  NA  NA 

# in addition to the default strings, a new string can be added
tidyNA(x, string = "a")
#> [1] NA NA NA NA NA

# or just remove the strings you want
tidyNA(x, string = "a", defaultstrings = FALSE)
#> [1] NA     "   "  "."    "-"    "NULL"
```
