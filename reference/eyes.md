# Count patients and eyes

Counts number of subjects and right and left eyes. Columns are guessed.

## Usage

``` r
eyes(x, id_col = NULL, eye_col = NULL, dropunknown = TRUE, details = FALSE)

eyestr(x, ..., english = "small", caps = FALSE)
```

## Arguments

- x:

  required. (data frame)

- id_col:

  Subject identifying column, passed as (quoted) character Can also be
  abbreviated to "id" as per partial matching

- eye_col:

  Eye identifying column, passed as (quoted) character. Can also be
  abbreviated to "eye" as per partial matching

- dropunknown:

  introduces NA for values not recognized by
  [recodeye](http://tjebo.github.io/eye/reference/recodeye.md)

- details:

  if TRUE, will add information about which and how many subjects have
  only one eye or both included, and provide a list of subject IDs for
  each

- ...:

  passed to eyes

- english:

  Which numbers to be written in plain english: choose "small" for
  numbers till 12, "all" (all numbers), or "none" (or any other string!)
  for none

- caps:

  if TRUE, first number will have capital first letter

## Value

List (of class "eyes" with count of patients and eyes if "details =
TRUE", an list of class "eyes_details" will be returned

`eyestr`: Character string - can be directly pasted into reports

## Column guessing

**id_col** and **eye_col** arguments overrule the name guessing for the
respective columns (here, cases need to match). Both arguments can be
abbreviated (*id* or *eye*) as per partial argument name matching.

For any below, **cases are always ignored** (column names can be in
upper or lower case, as you please)

**patient ID columns**:

- First, `eyes` is looking for names that contain both strings "pat" and
  "id" (the order doesn't matter) - you can change this with
  [set_eye_strings](http://tjebo.github.io/eye/reference/set_eye_strings.md)

- Next, it will look for columns that are plainly called "ID"

- Last, it will search for all names that contain either "pat" or "id"

**eye column**:

- `eyes` primarily looks for columns called either "eye" or "eyes", (you
  can change this with
  [set_eye_strings](http://tjebo.github.io/eye/reference/set_eye_strings.md))
  and if they are not present, columns containing string "eye" (e.g.,
  EyeName will be recognized)

## Eye coding

The following codes are recognized: (change this with
[set_eye_strings](http://tjebo.github.io/eye/reference/set_eye_strings.md))

- integer coding 0:1 and 1:2, right eye being the lower number.

- right eyes: c("r", "re", "od", "right") and

- left eyes: c("l", "le", "os", "left") and

- both eyes: c("b", "both", "ou")

If your eye column contains other values, they will be dropped to NA
(dropunknown) or kept (and then only patients will be counted, because
coding remains unclear). Recommend then to recode with
[recodeye](http://tjebo.github.io/eye/reference/recodeye.md)

## eyestr

eyestr creates a string which can be pasted into reports. It currently
only supports "x eyes of n patient(s)" This is a limitation, but I guess
in the vast majority of cases will be "correct". To use for other
categories (e.g., "people" or "participants"), use `eyes(...)[1]`

## Examples

``` r
library(eyedata)
eyes(amd2)
#> ══ Counts ═══════════════
#>    id  eyes right  left 
#>  3357  3357  1681  1676 

## If you code your eyes with different strings,
## e.g., because you are using a different language,
## you can change this either with `set_eye_strings`
set_eye_strings(right = c("droit", "od"), left = c("gauche", "og"))

## restore defaults with
set_eye_strings()
# Examples for the usage of eyestr
eyestr(amd2)
#> [1] "3357 eyes of 3357 patients"

set.seed(1)
ls_dat <-
  lapply(c(1, 12, 13),
    function(x) data.frame(id = as.character(1:x),
                           eye = sample(c("r", "l"), x, replace = TRUE)))

lapply(ls_dat, eyestr, english = "small")
#> [[1]]
#> [1] "one eye of one patient"
#> 
#> [[2]]
#> [1] "twelve eyes of twelve patients"
#> 
#> [[3]]
#> [1] "13 eyes of 13 patients"
#> 
lapply(ls_dat, eyestr, english = "all")
#> [[1]]
#> [1] "one eye of one patient"
#> 
#> [[2]]
#> [1] "twelve eyes of twelve patients"
#> 
#> [[3]]
#> [1] "thirteen eyes of thirteen patients"
#> 
lapply(ls_dat, eyestr, english = "all", caps = TRUE)
#> [[1]]
#> [1] "One eye of one patient"
#> 
#> [[2]]
#> [1] "Twelve eyes of twelve patients"
#> 
#> [[3]]
#> [1] "Thirteen eyes of thirteen patients"
#> 
lapply(ls_dat, eyestr, english = "none")
#> [[1]]
#> [1] "1 eye of 1 patient"
#> 
#> [[2]]
#> [1] "12 eyes of 12 patients"
#> 
#> [[3]]
#> [1] "13 eyes of 13 patients"
#> 
lapply(ls_dat, eyestr, english = "none")
#> [[1]]
#> [1] "1 eye of 1 patient"
#> 
#> [[2]]
#> [1] "12 eyes of 12 patients"
#> 
#> [[3]]
#> [1] "13 eyes of 13 patients"
#> 
```
