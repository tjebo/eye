# Recode eyes

recoding eyes to "r" and "l"

## Usage

``` r
recodeye(x, to = NULL, eyestrings = NULL, dropunknown = TRUE)
```

## Arguments

- x:

  vector of strings

- to:

  named vector to which eye codes. If unnamed, this order: c(r, l, b)

- eyestrings:

  named list of substrings which should be converted to right and left
  eyes - if passed unnamed, this order: list(r, l, b)

- dropunknown:

  introduces NA for values that are not part of eyestrings

## Value

Character vector

## string detection

recodeye will automatically detect the following strings: right = c("r",
"re", "od", "right"), left = c("l", "le", "os", "left"), both =
c("b","both","ou")

You can change this with
[set_eye_strings](http://tjebo.github.io/eye/reference/set_eye_strings.md)

## to and eyecode arguments

If passed, should ideally be of same length, and have the respective
eyes at the same index (or with the same name!). If the lengths are not
equal, e.g., if only "to" is passed with n elements, the shorter
argument will be will be cut down to the first n elements of the longer
argument.

Note that all unique strings which are part of the column should be
contained in the "eyecode" argument.

## numeric coding

Currently numeric coding only accepts binary coding (right and left
eye). In order to use numeric coding for "both eyes" as well, a
workaround using the eyestrings argument is suggested.

## See also

Other string matching functions:
[`getElem`](http://tjebo.github.io/eye/reference/getElem.md),
[`sort_substr()`](http://tjebo.github.io/eye/reference/sort_substr.md),
[`str_search`](http://tjebo.github.io/eye/reference/str_search.md)

## Examples

``` r
x <- c("r", "re", "od", "right", "l", "le", "os", "left", "both", "ou")
recodeye(x)
#>  [1] "r" "r" "r" "r" "l" "l" "l" "l" "b" "b"

## chose the resulting codes
recodeye(x, to = c("od", "os", "ou"))
#>  [1] "od" "od" "od" "od" "os" "os" "os" "os" "ou" "ou"

x <- 1:2
recodeye(x)
#> Eyes coded 1:2. Interpreting r = 1
#> [1] "r" "l"

## If you code your eyes with different strings,
## e.g., because you are using a different language,
## you can change this either with the eyestrings argument,
french <- c("OD", "droit", "gauche", "OG")
recodeye(french, eyestrings = list(r = c("droit", "od"), l = c("gauche", "og")))
#> [1] "r" "r" "l" "l"

## or change it more globally with `set_eye_strings`
set_eye_strings(right = c("droit", "od"), left = c("gauche", "og"))
recodeye(french)
#> [1] "r" "r" "l" "l"

## restore defaults with
set_eye_strings()
```
