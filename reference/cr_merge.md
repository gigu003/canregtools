# Merge elements from objects of class `canregs`, `fbswicds`, or `asrs`

Merge elements from object with class of `canregs`, `fbswicds`, `asrs`,
`qualities`, `age_rates`, or `summaries` into object with class of
`canreg`, `fbswicd`, `asr`, `quality`, `age_rate`, or `summary`.

## Usage

``` r
cr_merge(data, ...)

# S3 method for class 'canregs'
cr_merge(data, regicode = NULL, ...)

# S3 method for class 'fbswicds'
cr_merge(data, regicode = NULL, ...)

# S3 method for class 'asrs'
cr_merge(data, ...)

# S3 method for class 'qualities'
cr_merge(data, ...)

# S3 method for class 'age_rates'
cr_merge(data, ...)

# S3 method for class 'site_morps'
cr_merge(data, ...)

# S3 method for class 'checks'
cr_merge(data, ...)

# S3 method for class 'summaries'
cr_merge(data, ...)
```

## Arguments

- data:

  An object with class of `canregs`, `fbswicds`, `asrs`, `qualities`,
  `age_rates`, or `summaries`.

- ...:

  Arguments passed to methods.

- regicode:

  Optional scalar identifier for a merged `canreg` or `fbswicd`. By
  default, six-digit source codes use their common city (first four
  digits plus `00`) or province (first two plus `0000`). Other
  combinations use `merged:` plus URL-encoded source identifiers.

## Value

An object with merged elements.

## Details

Registry data retain a source `regicode` column in every component. Raw
population retains its original age structure. Counted population is
completed separately for each input before combining like source strata;
missing values are retained. `source_regicodes` records original
sources. An inferred administrative code denotes a common parent, not
complete coverage of that area. Nested merges retain original source
identifiers. Counted summary group identifiers are recorded in
`group_regicodes` when they differ from original sources and the
top-level identifier. Repeated raw sources are added without
deduplication; their populations are completed on the default 19-group
schedule before addition. ASR event metadata is retained for compatible
inputs; mixing incidence and mortality ASR inputs causes an error.

## Examples

``` r
data("canregs")
canreg <- cr_merge(canregs)
class(canreg)
#> [1] "canreg" "list"  

# Merge obejct with class of `fbswicds` into obejct with class of `fbswicd`
fbsws <- count_canreg(canregs)
fbsw <- cr_merge(fbsws)

# Merge obejct with class of `asrs` into object with class of `asr`
asrs <- create_asr(canregs, year, sex, cancer, collapse = FALSE)
asr <- cr_merge(asrs)

# Merge obejct with class of `qualities` into object with class of `quality`
quas <- create_quality(canregs, year, sex, cancer, collapse = FALSE)
qua <- cr_merge(quas)

# Merge obejct with class of `age_rates` into object with class of `age_rate`
agerates <- create_age_rate(canregs, year, sex, cancer, collapse = FALSE)
agerate <- cr_merge(agerates)

# Merge obejct with class of `summaries` into object with class of `summary`
summs <- summary(canregs, collapse = FALSE)
summ <- cr_merge(summs)
```
