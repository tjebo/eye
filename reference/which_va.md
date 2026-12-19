# Guessing the VA class

Guessing the VA notation (VA class). Requires x that was prepared with
[clean_va](http://tjebo.github.io/eye/reference/clean_va.md)

- `which_va`: guessing VA class for entire vector

## Usage

``` r
which_va(x, quali = c("nlp", "npl", "pl", "lp", "hm", "cf"))
```

## Arguments

- x:

  Vector with VA entries

- quali:

  strings for qualitative visual acuity entries

## Value

character vector indicating guessed VA notation

## See also

Other VA converter:
[`VAwrapper`](http://tjebo.github.io/eye/reference/VAwrapper.md),
[`plausibility_methods`](http://tjebo.github.io/eye/reference/plausibility_methods.md),
[`snellen_steps`](http://tjebo.github.io/eye/reference/snellen_steps.md),
[`va()`](http://tjebo.github.io/eye/reference/va.md),
[`va_methods`](http://tjebo.github.io/eye/reference/va_methods.md),
[`va_mixed()`](http://tjebo.github.io/eye/reference/va_mixed.md)
