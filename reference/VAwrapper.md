# VA conversion wrapper

Simple convenience wrapper around
[va](http://tjebo.github.io/eye/reference/va.md) to get desired VA class

## Usage

``` r
to_logmar(x, ...)

to_etdrs(x, ...)

to_snellen(x, ...)

as_logmar(x, ...)

as_etdrs(x, ...)

as_snellen(x, ...)
```

## Arguments

- x:

  vector of visual acuities

- ...:

  parameters passed to [va](http://tjebo.github.io/eye/reference/va.md)

## Value

vector with visual acuity of class as\_(...) or to\_(...) See also
[convertVA](http://tjebo.github.io/eye/reference/va_methods.md): "VA
classes"

## VA conversion

For details see [va](http://tjebo.github.io/eye/reference/va.md) and
[convertVA](http://tjebo.github.io/eye/reference/va_methods.md)

## See also

Other VA converter:
[`plausibility_methods`](http://tjebo.github.io/eye/reference/plausibility_methods.md),
[`snellen_steps`](http://tjebo.github.io/eye/reference/snellen_steps.md),
[`va()`](http://tjebo.github.io/eye/reference/va.md),
[`va_methods`](http://tjebo.github.io/eye/reference/va_methods.md),
[`va_mixed()`](http://tjebo.github.io/eye/reference/va_mixed.md),
[`which_va()`](http://tjebo.github.io/eye/reference/which_va.md)

## Examples

``` r
x <- c(23, 56, 74, 58) ## ETDRS letters
to_logmar(x)
#> From etdrs
#> [1] 1.24 0.58 0.22 0.54
to_snellen(x)
#> From etdrs
#> [1] "20/320" "20/80"  "20/32"  "20/70" 
to_snellen(x, type = "dec")
#> From etdrs
#> [1] "0.062" "0.25"  "0.625" "0.3"  

x <- c("NLP", "0.8", "34", "3/60", "2/200", "20/50", "  ", ".", "-", "NULL")
to_snellen(x, from = "snellendec")
#> 8x NA introduced for: 34, 3/60, 2/200, 20/50,   , ., -, NULL
#>  [1] "20/20000" "20/25"    NA         NA         NA         NA        
#>  [7] NA         NA         NA         NA        
to_snellen(x, from = "etdrs")
#> 8x NA introduced for: 0.8, 3/60, 2/200, 20/50,   , ., -, NULL
#>  [1] "20/20000" NA         "20/200"   NA         NA         NA        
#>  [7] NA         NA         NA         NA        
to_snellen(x, from = "logmar")
#> 8x NA introduced for: 34, 3/60, 2/200, 20/50,   , ., -, NULL
#>  [1] "20/20000" "20/125"   NA         NA         NA         NA        
#>  [7] NA         NA         NA         NA        
```
