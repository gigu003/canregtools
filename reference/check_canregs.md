# Check registry data completeness before counting

Inspect all registries without changing the input or stopping at the
first data problem. Checks table availability, population schedules and
counts, and population coverage of case years. Case records are not
validated.

## Usage

``` r
check_canregs(
  x,
  type = c("completeness", "all"),
  compact = TRUE,
  format = c("list", "table")
)
```

## Arguments

- x:

  A `canreg` or `canregs` object.

- type:

  `"completeness"` (default), or the compatibility alias `"all"`.

- compact:

  Logical. Default `TRUE` groups repeated issues by registry, year,
  component, variable, severity and rule. Set `FALSE` for row-level
  details. Compact results include the original diagnostic count
  `n_issues` and a `rows` list-column of original record indices.

- format:

  Output format: `"list"` (default) returns table availability,
  population issues, case-year coverage, and all issues. `"table"`
  returns only the issue table, as a `canreg_validation` object.

## Value

A `canreg_check` list with `tables`, `population`, `coverage`, and
`issues`, or an issue table when `format = "table"`. `tables` records
existence and row counts for FBcases, SWcases, SFcases and POP.
`coverage` records each source/year observed in FBcases or SWcases,
whether POP has that year, `strata_complete` for both sexes and complete
standard age schedules, and `rks_complete`/`death_complete` for finite
non-negative counts across those complete strata.

## Details

Case tables are checked only for existence and availability of years for
population matching. No case coding fields (including `icd10` and
`morp`), individual missing values, or case-variable relationships are
checked. Missing SFcases is reported as a warning because survival data
are optional for counting. Missing FBcases, SWcases or POP is an error.
POP must contain year, sex, agegrp and rks. An absent death column or
missing death values are warnings. Non-numeric, infinite and negative
population counts, duplicate strata and incomplete age schedules are
reported. Whole-year population outages are summarized once in compact
mode. `compact = FALSE` retains original population-row locations.

## Examples

``` r
issues <- check_canregs(canregs)
print(issues, n = Inf)
#> Registry table and population completeness
#> Tables: 12 checked; 3 missing; 0 malformed.
#> Source-years: 3 checked; 0 without population.
#> Cancer registry validation
#> - Error groups: 0
#> - Warning groups: 6
#>  regicode year component variable severity n_issues
#>    410103 <NA>       POP    death  warning        1
#>    410103 <NA>    canreg  SFcases  warning        1
#>    410307 <NA>       POP    death  warning        1
#>    410307 <NA>    canreg  SFcases  warning        1
#>    411721 <NA>       POP    death  warning        1
#>    411721 <NA>    canreg  SFcases  warning        1
#>                                message
#>       Missing required columns: death.
#>  Missing required components: SFcases.
#>       Missing required columns: death.
#>  Missing required components: SFcases.
#>       Missing required columns: death.
#>  Missing required components: SFcases.
issues$tables
#>    registry regicode component exists is_data_frame n_records
#> 1    410103   410103   FBcases   TRUE          TRUE      2800
#> 2    410103   410103   SWcases   TRUE          TRUE      1087
#> 3    410103   410103   SFcases  FALSE         FALSE        NA
#> 4    410103   410103       POP   TRUE          TRUE        38
#> 5    410307   410307   FBcases   TRUE          TRUE      1480
#> 6    410307   410307   SWcases   TRUE          TRUE       718
#> 7    410307   410307   SFcases  FALSE         FALSE        NA
#> 8    410307   410307       POP   TRUE          TRUE        38
#> 9    411721   411721   FBcases   TRUE          TRUE      2200
#> 10   411721   411721   SWcases   TRUE          TRUE      1470
#> 11   411721   411721   SFcases  FALSE         FALSE        NA
#> 12   411721   411721       POP   TRUE          TRUE        38
issues$coverage
#> # A tibble: 3 × 9
#>   registry regicode year  FBcases SWcases pop_present strata_complete
#>   <chr>    <chr>    <chr> <lgl>   <lgl>   <lgl>       <lgl>          
#> 1 410103   410103   2021  TRUE    TRUE    TRUE        TRUE           
#> 2 410307   410307   2021  TRUE    TRUE    TRUE        TRUE           
#> 3 411721   411721   2016  TRUE    TRUE    TRUE        TRUE           
#> # ℹ 2 more variables: rks_complete <lgl>, death_complete <lgl>
check_canregs(canregs, format = "table")
#> Cancer registry validation
#> - Error groups: 0
#> - Warning groups: 6
#>  regicode year component variable severity n_issues
#>    410103 <NA>       POP    death  warning        1
#>    410103 <NA>    canreg  SFcases  warning        1
#>    410307 <NA>       POP    death  warning        1
#>    410307 <NA>    canreg  SFcases  warning        1
#>    411721 <NA>       POP    death  warning        1
#>    411721 <NA>    canreg  SFcases  warning        1
#>                                message
#>       Missing required columns: death.
#>  Missing required components: SFcases.
#>       Missing required columns: death.
#>  Missing required components: SFcases.
#>       Missing required columns: death.
#>  Missing required components: SFcases.
check_canregs(canregs, type = "completeness")
#> Registry table and population completeness
#> Tables: 12 checked; 3 missing; 0 malformed.
#> Source-years: 3 checked; 0 without population.
#> Cancer registry validation
#> - Error groups: 0
#> - Warning groups: 6
#>  regicode year component variable severity n_issues
#>    410103 <NA>       POP    death  warning        1
#>    410103 <NA>    canreg  SFcases  warning        1
#>    410307 <NA>       POP    death  warning        1
#>    410307 <NA>    canreg  SFcases  warning        1
#>    411721 <NA>       POP    death  warning        1
#>    411721 <NA>    canreg  SFcases  warning        1
#>                                message
#>       Missing required columns: death.
#>  Missing required components: SFcases.
#>       Missing required columns: death.
#>  Missing required components: SFcases.
#>       Missing required columns: death.
#>  Missing required components: SFcases.
check_canregs(canregs, compact = FALSE)
#> Registry table and population completeness
#> Tables: 12 checked; 3 missing; 0 malformed.
#> Source-years: 3 checked; 0 without population.
#> Cancer registry validation
#> - Errors: 0
#> - Warnings: 6
#>  registry component row variable severity               rule
#>    410103       POP  NA    death  warning    required_column
#>    410103    canreg  NA  SFcases  warning required_component
#>    410307       POP  NA    death  warning    required_column
#>    410307    canreg  NA  SFcases  warning required_component
#>    411721       POP  NA    death  warning    required_column
#>    411721    canreg  NA  SFcases  warning required_component
#>                                          message   check_type regicode value
#>  Missing population death counts column `death`. completeness   410103  <NA>
#>                         Missing table `SFcases`. completeness   410103  <NA>
#>  Missing population death counts column `death`. completeness   410307  <NA>
#>                         Missing table `SFcases`. completeness   410307  <NA>
#>  Missing population death counts column `death`. completeness   411721  <NA>
#>                         Missing table `SFcases`. completeness   411721  <NA>
#>  year  sex agegrp
#>  <NA> <NA>   <NA>
#>  <NA> <NA>   <NA>
#>  <NA> <NA>   <NA>
#>  <NA> <NA>   <NA>
#>  <NA> <NA>   <NA>
#>  <NA> <NA>   <NA>
```
