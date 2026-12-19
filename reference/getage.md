# getage

calculates age in years, as durations or periods

## Usage

``` r
getage(from_date, to_date = lubridate::now(), period = FALSE, dec = 1)
```

## Arguments

- from_date:

  start date

- to_date:

  end date

- period:

  Calculating period (TRUE) or duration (FALSE- default)

- dec:

  How many decimals are displayed

## Value

Numeric vector

## See also

[OP on stackoverflow](https://stackoverflow.com/a/47529507/7941188) from
which this function was inspired. [Read about periods and
durations](https://lubridate.tidyverse.org/articles/lubridate.html#time-intervals)

## Author

Antoine Fabri and Tjebo Heeren

## Examples

``` r
getage("1984-10-16")
#> [1] 42.2

dob <-  c("1984-10-16", "2000-01-01")
test_date <-  as.Date(dob) + c(15000, 20000)
getage(dob, test_date)
#> [1] 41.1 54.8
```
