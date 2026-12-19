# Cleaning up Visual acuity entries

VA cleaning:

1.  [tidyNA](http://tjebo.github.io/eye/reference/tidyNA.md): Replacing
    empty placeholders (".","", "(any number of empty space)", "NULL",
    "NA", "N/A" , "-") - any cases - with NA

2.  Simplifying the notation for qualitative VA notation (NPL becomes
    NLP, PL becomes LP)

3.  Removing non-Snellen character strings

## Usage

``` r
clean_va(x, message = TRUE)

cleanVA(x, message = TRUE)
```

## Arguments

- x:

  Vector with VA entries

- message:

  message for replaced NA values

## Value

character vector

## See also

Other VA cleaner: [`va()`](http://tjebo.github.io/eye/reference/va.md)
