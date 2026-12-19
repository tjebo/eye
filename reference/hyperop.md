# Hyperopic eye data

Pivot eye-related variables to two columns

## Usage

``` r
hyperop(x, cols, eye = NULL)
```

## Arguments

- x:

  data frame

- cols:

  columns which should be made "wide". Tidyselection supported

- eye:

  eye column (default looking for "eye" or "eyes", all cases)

## Value

A tibble, see also
[tibble::tibble](https://tibble.tidyverse.org/reference/tibble.html)

## Details

Basically the opposite of
[`myop()`](http://tjebo.github.io/eye/reference/myop.md) - a slightly
intelligent wrapper around
[`tidyr::pivot_longer()`](https://tidyr.tidyverse.org/reference/pivot_longer.html)
and
[`tidyr::pivot_wider()`](https://tidyr.tidyverse.org/reference/pivot_wider.html)
Will find the eye column, unify the codes for the eyes (all to "r" and
"l") and pivot the columns wide, that have been specified in "cols".

**Good names and tidy data always help!**

For more information about shaping data and good names, see
[`vignette("eye")`](http://tjebo.github.io/eye/articles/eye.md), or
[`?blink`](http://tjebo.github.io/eye/reference/blink.md) or
[`?myop`](http://tjebo.github.io/eye/reference/myop.md)

## See also

[About
tidyselection](https://tidyselect.r-lib.org/reference/language.html)

## Examples

``` r
# Example to clean a bit messy data frame

iopva <- data.frame(
  id = c("a", "e", "j", "h"),
  va_r = c(37L, 36L, 33L, 38L),
  iop_r = c(38L, 40L, 33L, 34L),
  va_l = c(30L, 39L, 37L, 40L),
  iop_l = c(31L, 34L, 33L, 31L)
)
myop_iop <- myop(iopva)
hyperop(myop_iop, cols = matches("va|iop"))
#> # A tibble: 4 × 5
#>   id    r_va  r_iop l_va  l_iop
#>   <chr> <chr> <chr> <chr> <chr>
#> 1 a     37    38    30    31   
#> 2 e     36    40    39    34   
#> 3 j     33    33    37    33   
#> 4 h     38    34    40    31   

```
