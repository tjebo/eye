# String search helper

**whole_str** finds haystack with "whole needles" with any non character
as boundaries

**part_str** finds haystacks that match any of the needles

**both_str** will find haystacks that contain both needles

## Usage

``` r
whole_str(haystack, needle)

part_str(haystack, needle)

both_str(haystack, needle)
```

## Arguments

- haystack:

  object in which to look for the needle

- needle:

  vector of strings to look for - accepts regular expressions

## See also

Other string matching functions:
[`getElem`](http://tjebo.github.io/eye/reference/getElem.md),
[`recodeye()`](http://tjebo.github.io/eye/reference/recodeye.md),
[`sort_substr()`](http://tjebo.github.io/eye/reference/sort_substr.md)
