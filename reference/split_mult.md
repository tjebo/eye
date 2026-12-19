# split columns in multiple by regex

Reveal helper. cuts column into multiple in reveal

## Usage

``` r
split_mult(x, col, pattern = "_", into = NULL, prefix = "var", sep = "")
```

## Arguments

- x:

  data frame

- col:

  character

- pattern:

  regex by which to split

- into:

  names of columns - character vector of length of n splits

- prefix:

  if into not specified, names created "prefix(sep)index"

- sep:

  separator of prefix and index

## See also

modified from [this thread on
stackoverflow](https://stackoverflow.com/a/47060452/7941188)
