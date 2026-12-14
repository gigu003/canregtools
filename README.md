
<!-- README.md is generated from README.Rmd. Please edit that file -->

# canregtools <img src="man/figures/logo.png" align="right" height="139" alt="" />

<!-- badges: start -->

[![CRAN
status](https://www.r-pkg.org/badges/version/canregtools)](https://CRAN.R-project.org/package=canregtools)
[![R-CMD-check](https://github.com/gigu003/canregtools/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/gigu003/canregtools/actions/workflows/R-CMD-check.yaml)
[![codecov](https://codecov.io/gh/gigu003/canregtools/branch/main/graph/badge.svg)](https://codecov.io/gh/gigu003/canregtools)
<!-- badges: end -->

## Overview

Canregtools is an R package designed to streamline the analysis workflow
for Population-Based Cancer Registry (PBCR) data. It aims to improve the
efficiency, accuracy, and reproducibility of cancer registry data
processing, thereby supporting standardized, and routine PBCR analytical
workflows.

## Install

Currently, the package is not available on CRAN, but you can install the
development version of canregtools from
<https://gigu003.r-universe.dev/>.

``` r
install.packages('canregtools', repos = c('https://gigu003.r-universe.dev', 'https://cloud.r-project.org'))
```

## View the vignette

After installing `canregtools`, list the available vignettes or open the
main user guide directly:

``` r
browseVignettes("canregtools")
vignette("using-canregtools", package = "canregtools")
```

The vignette explains the `canreg` and `fbswicd` objects,
data-management functions such as `cr_select()` and `cr_filter()`, and
the workflow for calculating rates and quality indicators. It is also
available in the package website at
[`articles/using-canregtools.html`](https://gigu003.github.io/canregtools/articles/using-canregtools.html).

## Usage

``` r
library(canregtools)
data("canregs")
registry <- canregs[[1]]
checks <- check_canregs(registry)  # tables, population, coverage, issues
# checks$coverage
# check_canregs(registry, format = "table", compact = FALSE)  # population rows
summary_object <- count_canreg(registry, cancer_type = "big",
                               drop_missing_pop = FALSE)

asr <- create_asr(summary_object, year, sex, cancer)
quality <- create_quality(summary_object, cancer)
age_rate <- create_age_rate(summary_object)
```

`check_canregs()` checks table availability, POP population/death counts,
and population coverage of incidence/mortality years. It does not inspect
case coding fields or individual missing case values. Use `validate_cases()` or `validate_canreg()`
for individual case validity and relationships between variables.

Rate and quality calculations share population coverage rules. Missing
population retains counts and yields `NA` rates. Population sums retain
missing values. Set `drop_missing_pop = TRUE` to remove years absent
from population.
Use `count_canreg(..., drop_invalid_pop = TRUE)` to also remove years with
incomplete age/sex coverage or missing, non-finite or non-positive population.
Counting reports exclusions in one warning grouped by reason and year.


Merged objects retain source codes in their component tables, including
population. The default identifier is the common city or province code when
possible; this indicates a common parent, not complete area coverage.

``` r
merged <- cr_merge(canregs)  # or cr_merge(canregs, regicode = "selected")
counted <- count_canreg(merged)  # one fbswicd retaining source columns
asr_by_source <- create_asr(counted, regicode, year, sex, cancer)
quality_by_source <- create_quality(counted, regicode, year, sex, cancer)
age_rates_by_source <- create_age_rate(counted, regicode, year, sex, cancer)
asr_pooled <- create_asr(counted, year, sex, cancer)
by_source <- count_canreg(merged, by_regicode = TRUE)  # fbswicds
# For repeated sources across input members, cases and population are added.
# Use sum_regicode = FALSE to reject repeated sources instead.
by_source <- count_canreg(canregs, by_regicode = TRUE, sum_regicode = FALSE)
```


For multiple indicators by registry, count once and merge the counted list
once. Include `regicode` in each calculation to keep registry results separate.

``` r
counted <- cr_merge(count_canreg(canregs))
asr <- create_asr(counted, regicode, year, sex, cancer)
quality <- create_quality(counted, regicode, year, sex, cancer)
age_rate <- create_age_rate(counted, regicode, year, sex, cancer)
```

Multiple summary levels remain distinct when reframing counted registries:

``` r
fbsw <- count_canreg(canregs)
fbsw2 <- cr_reframe(fbsw, strat = c("province", "area_type", "registry"))
fbsw3 <- cr_merge(fbsw2)
quality <- create_quality(fbsw3, regicode, year, sex, cancer)
```

Registry dictionaries can be isolated by project. User overrides are
combined with built-in defaults and take effect immediately:

``` r
options(canregtools.dict_dir = file.path("config", "canregtools"))
mapping <- data.frame(
  regicode = c("410103", "410307"),
  area_type = c("910000", "920000"),
  hdi = c("high", "low")
)
cr_map(mapping, attr = c("area_type", "hdi"))
ls_dict("hdi")
```

Use `write_regicode()` for multilingual registry labels and
`reset_dict()` to clear overrides with a backup. Legacy files are backed
up on their next update; see the vignette for migration details.

The main workflow is:

``` text
Excel/data frames -> canreg(s) -> fbswicd(s)
                  -> rates, quality indicators, and statistical comparisons
```

For detailed input requirements, data-management functions, validation,
and reproducible analysis options, see the [`using-canregtools`
vignette](https://gigu003.github.io/canregtools/articles/using-canregtools.html).
