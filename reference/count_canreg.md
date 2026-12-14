# Count and classify `canreg` data

The `count_canreg()` function is a generic method used to summarize
population-based cancer registry data. It supports both single
(`canreg`) and multiple (`canregs`) registry objects. The function
aggregates cancer cases by age group and classifies cancer types using
standardized coding systems.

## Usage

``` r
count_canreg(
  x,
  age_breaks = c(0, 1, seq(5, 85, 5)),
  label_tail = NULL,
  cancer_type = "big",
  strategy = c("batch", "registry"),
  drop_missing_pop = FALSE,
  quiet = TRUE,
  by_regicode = FALSE,
  sum_regicode = TRUE,
  drop_invalid_pop = FALSE
)

# S3 method for class 'canregs'
count_canreg(
  x,
  ...,
  strategy = c("batch", "registry"),
  drop_missing_pop = FALSE,
  quiet = TRUE,
  by_regicode = FALSE,
  sum_regicode = TRUE,
  drop_invalid_pop = FALSE
)

# S3 method for class 'canreg'
count_canreg(
  x,
  age_breaks = c(0, 1, seq(5, 85, 5)),
  label_tail = NULL,
  cancer_type = "big",
  strategy = c("batch", "registry"),
  drop_missing_pop = FALSE,
  quiet = TRUE,
  by_regicode = FALSE,
  sum_regicode = TRUE,
  drop_invalid_pop = FALSE
)
```

## Arguments

- x:

  Object with class of 'canreg' or 'canregs'.

- age_breaks:

  A numeric vector specifying the breakpoints for age grouping. Defaults
  to `c(0, 1, seq(5, 85, 5))`.

- label_tail:

  Optional. A string to append to age group labels (e.g., `"+"` for
  open-ended intervals). Defaults to `NULL`.

- cancer_type:

  A character string specifying the classification method used to
  categorize ICD-10 codes. This determines how ICD-10 codes are
  classified. Options include `"big"` (classify ICD-10 codes into 26
  cancer categories), `"small"` (classify ICD-10 codes into 59 cancer
  categories, more specific categories), `"system"` (classify ICD-10
  codes into organ system), and `"gco"` (classify ICD-10 code into
  cancer categories same as classification published by the Global
  Cancer Observatory), and `"ci5"` (classify ICD-10 codes using the
  63-category CI5-XII classification, with shared aggregate codes `60`
  and `61`). This parameter is only available when the input data is a
  vector of ICD-10 codes, or object with class of `'canreg'` or
  `'canregs'`.

- strategy:

  Counting strategy for a canregs object. The default, "batch", cleans
  and aggregates all registry case tables together. Use "registry" for
  the original one-registry-at-a-time path.

- drop_missing_pop:

  Logical. If `TRUE`, exclude years absent from each registry's
  population table from all summary components. The default `FALSE`
  retains their counts. Years with incomplete age-group population
  remain in either mode.

- quiet:

  Logical. Defaults to `TRUE` to suppress progress and messages. Set to
  `FALSE` to display progress. Warnings and errors are retained.

- by_regicode:

  Logical. If `TRUE`, split source registries inside every input member
  and return a flat `fbswicds` list named by source code. The default
  `FALSE` retains the input object's counting units.

- sum_regicode:

  Logical. With `by_regicode = TRUE`, sum repeated sources across
  members by default. `FALSE` errors on repeated source codes. Summation
  adds cases and population without deduplicating records. Ignored when
  `by_regicode = FALSE`.

- drop_invalid_pop:

  Logical. Default `FALSE`. If `TRUE`, remove whole source-registry
  years with absent population, incomplete or duplicate standard age
  schedules, incomplete sex coverage, or missing, non-finite or
  non-positive `rks`. Filtering precedes counting and source summation.
  Exclusions are reported in one warning grouped by reason and year.

- ...:

  Additional arguments passed to the method for individual `canreg`
  objects.

## Value

Object with class of 'fbswicd' or 'fbswicds'.

## Details

Missing population counts (`rks`, including blank values) are retained
without emitting per-record diagnostic messages. Case counting continues
and affected population groups retain `NA`, including after age
aggregation or interpolation. Other invalid population counts still
error. Missing rows in a standard population age schedule are completed
with `NA` population counts so case counting can continue. If input
population contains `regicode`, source codes are retained in summary,
population, and site/morphology tables. A single `canreg` still returns
one `fbswicd`; use `regicode` as a grouping variable in rate and quality
calculations to obtain source-specific results. Omitting it pools
sources at calculation time. `by_regicode = TRUE` instead returns a
list.

## See also

[`cr_clean()`](https://gigu003.github.io/canregtools/reference/cr_clean.md),
[`classify_icd10()`](https://gigu003.github.io/canregtools/reference/classify_icd10.md),
[`create_asr()`](https://gigu003.github.io/canregtools/reference/create_asr.md)

## Examples

``` r
data("canregs")
fbsw <- count_canreg(canregs, age_breaks = c(0, 15, 65), cancer_type = "big")
fbsw <- count_canreg(canregs, cancer_type = "gco")
fbsw <- count_canreg(canregs, cancer_type = "ci5")

# Count object with class of `canregs`
fbsw <- count_canreg(canregs, cancer_type = "small")

# Count object with class of `canreg`
fbsw <- count_canreg(canregs[[1]], cancer_type = "big")
```
