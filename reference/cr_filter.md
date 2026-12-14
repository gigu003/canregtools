# Filter rows from canregtools objects

Filter rows from canregtools objects

## Usage

``` r
cr_filter(
  .data,
  ...,
  drop = c("none"),
  part = "all",
  drop_missing_pop = FALSE,
  drop_invalid_pop = FALSE,
  years = NULL
)

# S3 method for class 'canregs'
cr_filter(
  .data,
  ...,
  drop = c("none"),
  part = "all",
  drop_missing_pop = FALSE,
  drop_invalid_pop = FALSE,
  years = NULL
)

# S3 method for class 'canreg'
cr_filter(
  .data,
  ...,
  drop = c("none"),
  part = "all",
  drop_missing_pop = FALSE,
  drop_invalid_pop = FALSE,
  years = NULL
)

# S3 method for class 'fbswicds'
cr_filter(
  .data,
  ...,
  drop = c("none"),
  part = "all",
  drop_missing_pop = FALSE,
  drop_invalid_pop = FALSE,
  years = NULL
)

# S3 method for class 'fbswicd'
cr_filter(
  .data,
  ...,
  drop = c("none"),
  part = "all",
  drop_missing_pop = FALSE,
  drop_invalid_pop = FALSE,
  years = NULL
)

# S3 method for class 'asrs'
cr_filter(
  .data,
  ...,
  drop = c("none"),
  drop_missing_pop = FALSE,
  drop_invalid_pop = FALSE,
  years = NULL
)

# S3 method for class 'age_rates'
cr_filter(
  .data,
  ...,
  drop = c("none"),
  drop_missing_pop = FALSE,
  drop_invalid_pop = FALSE,
  years = NULL
)

# S3 method for class 'qualities'
cr_filter(
  .data,
  ...,
  drop = c("none"),
  drop_missing_pop = FALSE,
  drop_invalid_pop = FALSE,
  years = NULL
)

# Default S3 method
cr_filter(
  .data,
  ...,
  drop = c("none"),
  drop_missing_pop = FALSE,
  drop_invalid_pop = FALSE,
  years = NULL
)
```

## Arguments

- .data:

  An object with class of `canreg`, `canregs`, `fbswicd`, `fbswicds`, or
  a data frame-like object.

- ...:

  Filtering conditions passed to
  [`dplyr::filter()`](https://dplyr.tidyverse.org/reference/filter.html).
  These conditions are applied to selected components when all variables
  in the expressions are available in that component. Direct comparisons
  of `year` with numeric values (including `%in%`) temporarily interpret
  single-year labels as integers. Character comparisons retain character
  semantics. Period or invalid labels become missing with a warning in
  numeric comparisons. The stored `year` column is not changed.

- drop:

  Drop specific cancer categories. Use `"total"` to remove total cancer
  categories and `"others"` to remove other/non-specific cancer
  categories when a selected component has a `cancer` column.

- part:

  A character vector specifying which components of `.data` to filter.
  For `canreg` objects, use one or more of `"FBcases"`, `"SWcases"`,
  `"SFcases"`, `"SF"`, or `"POP"`. For `fbswicd` objects, use one or
  more of `"fbswicd"`, `"sitemorp"`, `"pop"`, or `"exclude"`. Use
  `"all"` to filter all available components.

- drop_missing_pop:

  Logical. The default `FALSE` keeps years absent from the population
  table. If `TRUE`, after applying other conditions, filter selected
  case/summary components to the years in the resulting `POP` or `pop`
  table of each registry. `part` controls affected components. Use
  incidence year for `FBcases`, `SFcases` and `SF`, and death year for
  `SWcases`. Source dates `inciden` and `deathda` take precedence over
  an existing `year` column for population coverage, matching
  [`count_canreg()`](https://gigu003.github.io/canregtools/reference/count_canreg.md).
  A `year` column is used when the relevant source date is unavailable.
  Rows with missing years are excluded. An empty population table
  removes all selected case/summary rows. Years with incomplete age
  groups remain.

- drop_invalid_pop:

  Logical, default `FALSE`. After other filters, remove entire years
  with absent, incomplete, non-finite, or non-positive age-specific
  population. Raw population must have a complete standard 18- or
  19-age-group schedule for each sex. Counted population is checked
  against its declared age levels. If male or female rows are present,
  both sexes are required. All year-bearing components are filtered,
  regardless of `part`, to keep cases and denominators aligned. Years
  absent from the population table are also removed. Other invalid
  population schemas error.

- years:

  Optional calendar-year vector applied to every registry, or a uniquely
  named list of year vectors keyed by `regicode`. Registries absent from
  the list are unchanged by this argument. An empty vector removes all
  years for the matching registry. Applied before `...` and population
  checks, only to components selected by `part`. Source incidence/death
  dates take precedence over existing year columns. Only single calendar
  years are supported, not pooled period labels. Supported for
  `canreg(s)` and `fbswicd(s)` objects. Additional expressions are
  combined with this filter.

## Value

An object of the same class as `.data` (`canreg` or `canregs`) with the
specified components filtered accordingly. The structure and component
order are preserved.

## Examples

``` r
# Apply the same years to every registry
cr_filter(canregs, years = 2020:2021)
#> $`410103`
#> $regicode
#> [1] "410103"
#> 
#> $FBcases
#> # A tibble: 2,800 × 12
#>    registr       sex   birthda    inciden    topo  morp  beha  grad  basi  icd10
#>    <chr>         <chr> <date>     <date>     <chr> <chr> <chr> <chr> <chr> <chr>
#>  1 204101001090… 2     1956-03-02 2021-12-10 C42.4 9590  3     9     7     C85.9
#>  2 204101001090… 2     1956-03-02 2021-12-10 C42.4 9590  3     9     7     C85.9
#>  3 214110811221… 1     1962-06-01 2021-03-14 C34.1 8140  3     3     7     C34.1
#>  4 214107811243… 2     1981-10-20 2021-02-25 C72.0 9391  3     2     7     C72.0
#>  5 214107811454… 1     1955-04-05 2021-06-25 C24.0 8160  3     9     7     C24.0
#>  6 214110021401… 2     1955-03-18 2021-05-01 C53.9 8001  3     9     7     C53.9
#>  7 214110021600… 2     1948-04-23 2021-09-20 C24.0 8140  3     9     7     C24.0
#>  8 214113001545… 2     1982-11-21 2021-07-13 C73.9 8010  3     2     7     C73  
#>  9 214113021523… 2     1970-02-06 2021-08-31 C20.9 8140  3     9     7     C20  
#> 10 224108211040… 1     1980-10-27 2021-12-24 C76.0 8001  3     3     7     C76.0
#> # ℹ 2,790 more rows
#> # ℹ 2 more variables: autoicd10 <chr>, deathda <date>
#> 
#> $SWcases
#> # A tibble: 1,087 × 12
#>    registr       sex   birthda    inciden    topo  morp  beha  grad  basi  icd10
#>    <chr>         <chr> <date>     <date>     <chr> <chr> <chr> <chr> <chr> <chr>
#>  1 174101001228… 2     1934-09-22 2015-11-02 C25.9 8010  3     9     7     C25.9
#>  2 164101031262… 1     1955-04-20 2013-12-04 C18.9 8010  3     9     7     C18.9
#>  3 164101031431… 1     1935-10-06 2016-05-26 C77.9 9591  3     9     7     C85.9
#>  4 174101031633… 1     1951-01-11 2016-03-15 C77.9 9591  3     9     7     C83  
#>  5 174101031632… 1     1935-09-02 2016-11-04 C34.9 8000  3     9     4     C34.9
#>  6 184101021139… 2     1952-09-30 2015-01-04 C15.4 8010  3     9     7     C15.4
#>  7 184101041076… 2     1930-09-12 2016-02-26 C22.0 8170  3     9     7     C22.0
#>  8 194100001181… 1     1932-07-26 2014-06-24 C22.0 8170  3     9     7     C22.0
#>  9 194100001181… 1     1933-10-17 2013-08-10 C34.9 8000  3     9     1     C34.9
#> 10 204101031808… 2     1969-06-13 2016-01-15 C50.9 8500  3     2     7     C50.9
#> # ℹ 1,077 more rows
#> # ℹ 2 more variables: autoicd10 <chr>, deathda <date>
#> 
#> $POP
#> # A tibble: 38 × 4
#>    year  sex   agegrp   rks
#>    <chr> <chr> <fct>  <int>
#>  1 2021  1     0       3575
#>  2 2021  1     1      19832
#>  3 2021  1     5      28744
#>  4 2021  1     10     21277
#>  5 2021  1     15     16109
#>  6 2021  1     20     15393
#>  7 2021  1     25     18171
#>  8 2021  1     30     28362
#>  9 2021  1     35     24401
#> 10 2021  1     40     22083
#> # ℹ 28 more rows
#> 
#> attr(,"class")
#> [1] "canreg" "list"  
#> 
#> $`410307`
#> $regicode
#> [1] "410307"
#> 
#> $FBcases
#> # A tibble: 1,480 × 12
#>    registr       sex   birthda    inciden    topo  morp  beha  grad  basi  icd10
#>    <chr>         <chr> <date>     <date>     <chr> <chr> <chr> <chr> <chr> <chr>
#>  1 194103071333… 2     1959-11-09 2021-10-19 C73.9 8050  3     1     7     C73.9
#>  2 214103031448… 1     1967-12-12 2021-05-11 C25.9 8140  3     3     7     C25.9
#>  3 214103031448… 2     1951-04-07 2021-06-13 C56.9 8441  3     3     7     C56.9
#>  4 214103031531… 1     1934-02-01 2021-09-17 C15.9 8070  3     3     7     C15.9
#>  5 214103031513… 2     1964-09-02 2021-08-16 C53.9 8070  3     3     7     C53.9
#>  6 214103031530… 2     1945-11-29 2021-07-28 C77.9 9591  3     7     5     C85.7
#>  7 214103031534… 2     1978-08-15 2021-08-23 C50.8 8502  3     2     7     C50.8
#>  8 214103031448… 1     1997-07-03 2021-07-27 C73.9 8260  3     3     7     C73.9
#>  9 214103031448… 2     1959-11-03 2021-06-05 C20.9 8140  3     3     7     C20.9
#> 10 214103041402… 1     1949-11-10 2021-06-28 C15.9 8140  3     1     7     C15.9
#> # ℹ 1,470 more rows
#> # ℹ 2 more variables: autoicd10 <chr>, deathda <date>
#> 
#> $SWcases
#> # A tibble: 718 × 12
#>    registr       sex   birthda    inciden    topo  morp  beha  grad  basi  icd10
#>    <chr>         <chr> <date>     <date>     <chr> <chr> <chr> <chr> <chr> <chr>
#>  1 164103071130… 1     1956-01-01 2015-01-03 C34.9 8000  3     9     2     C34.9
#>  2 164103051139… 1     1937-07-15 2009-04-05 C15.9 8001  3     3     7     C15.9
#>  3 164103051380… 1     1972-10-17 2016-08-13 C22.0 8010  3     3     7     C22.0
#>  4 174103811609… 1     1949-11-24 2017-12-02 C34.9 8070  3     9     7     C34.9
#>  5 164103071119… 1     1930-02-02 2016-03-01 C06.9 8000  3     9     2     C06.9
#>  6 164103071130… 2     1942-02-03 2015-06-20 C15.9 8000  3     9     2     C15.9
#>  7 184103031120… 1     1941-11-12 2018-02-03 C18.9 8140  3     3     7     C18.9
#>  8 164103001317… 1     1959-09-16 2016-09-27 C22.0 8170  3     9     4     C22.0
#>  9 184103031120… 1     1940-06-01 2018-01-19 C25.9 8140  3     3     7     C25.9
#> 10 184103031097… 2     1938-12-25 2017-11-29 C15.9 8140  3     3     7     C15.9
#> # ℹ 708 more rows
#> # ℹ 2 more variables: autoicd10 <chr>, deathda <date>
#> 
#> $POP
#> # A tibble: 38 × 4
#>    year  sex   agegrp   rks
#>    <chr> <chr> <fct>  <int>
#>  1 2021  1     0       2040
#>  2 2021  1     1      16184
#>  3 2021  1     5      17569
#>  4 2021  1     10     18286
#>  5 2021  1     15     14254
#>  6 2021  1     20     10963
#>  7 2021  1     25     11106
#>  8 2021  1     30     20840
#>  9 2021  1     35     21487
#> 10 2021  1     40     16946
#> # ℹ 28 more rows
#> 
#> attr(,"class")
#> [1] "canreg" "list"  
#> 
#> attr(,"class")
#> [1] "canregs" "list"   
# Apply different years by registry code; unlisted registries are retained
cr_filter(canregs, years = list("410103" = 2020:2021, "410307" = 2021))
#> $`410103`
#> $regicode
#> [1] "410103"
#> 
#> $FBcases
#> # A tibble: 2,800 × 12
#>    registr       sex   birthda    inciden    topo  morp  beha  grad  basi  icd10
#>    <chr>         <chr> <date>     <date>     <chr> <chr> <chr> <chr> <chr> <chr>
#>  1 204101001090… 2     1956-03-02 2021-12-10 C42.4 9590  3     9     7     C85.9
#>  2 204101001090… 2     1956-03-02 2021-12-10 C42.4 9590  3     9     7     C85.9
#>  3 214110811221… 1     1962-06-01 2021-03-14 C34.1 8140  3     3     7     C34.1
#>  4 214107811243… 2     1981-10-20 2021-02-25 C72.0 9391  3     2     7     C72.0
#>  5 214107811454… 1     1955-04-05 2021-06-25 C24.0 8160  3     9     7     C24.0
#>  6 214110021401… 2     1955-03-18 2021-05-01 C53.9 8001  3     9     7     C53.9
#>  7 214110021600… 2     1948-04-23 2021-09-20 C24.0 8140  3     9     7     C24.0
#>  8 214113001545… 2     1982-11-21 2021-07-13 C73.9 8010  3     2     7     C73  
#>  9 214113021523… 2     1970-02-06 2021-08-31 C20.9 8140  3     9     7     C20  
#> 10 224108211040… 1     1980-10-27 2021-12-24 C76.0 8001  3     3     7     C76.0
#> # ℹ 2,790 more rows
#> # ℹ 2 more variables: autoicd10 <chr>, deathda <date>
#> 
#> $SWcases
#> # A tibble: 1,087 × 12
#>    registr       sex   birthda    inciden    topo  morp  beha  grad  basi  icd10
#>    <chr>         <chr> <date>     <date>     <chr> <chr> <chr> <chr> <chr> <chr>
#>  1 174101001228… 2     1934-09-22 2015-11-02 C25.9 8010  3     9     7     C25.9
#>  2 164101031262… 1     1955-04-20 2013-12-04 C18.9 8010  3     9     7     C18.9
#>  3 164101031431… 1     1935-10-06 2016-05-26 C77.9 9591  3     9     7     C85.9
#>  4 174101031633… 1     1951-01-11 2016-03-15 C77.9 9591  3     9     7     C83  
#>  5 174101031632… 1     1935-09-02 2016-11-04 C34.9 8000  3     9     4     C34.9
#>  6 184101021139… 2     1952-09-30 2015-01-04 C15.4 8010  3     9     7     C15.4
#>  7 184101041076… 2     1930-09-12 2016-02-26 C22.0 8170  3     9     7     C22.0
#>  8 194100001181… 1     1932-07-26 2014-06-24 C22.0 8170  3     9     7     C22.0
#>  9 194100001181… 1     1933-10-17 2013-08-10 C34.9 8000  3     9     1     C34.9
#> 10 204101031808… 2     1969-06-13 2016-01-15 C50.9 8500  3     2     7     C50.9
#> # ℹ 1,077 more rows
#> # ℹ 2 more variables: autoicd10 <chr>, deathda <date>
#> 
#> $POP
#> # A tibble: 38 × 4
#>    year  sex   agegrp   rks
#>    <chr> <chr> <fct>  <int>
#>  1 2021  1     0       3575
#>  2 2021  1     1      19832
#>  3 2021  1     5      28744
#>  4 2021  1     10     21277
#>  5 2021  1     15     16109
#>  6 2021  1     20     15393
#>  7 2021  1     25     18171
#>  8 2021  1     30     28362
#>  9 2021  1     35     24401
#> 10 2021  1     40     22083
#> # ℹ 28 more rows
#> 
#> attr(,"class")
#> [1] "canreg" "list"  
#> 
#> $`410307`
#> $regicode
#> [1] "410307"
#> 
#> $FBcases
#> # A tibble: 1,480 × 12
#>    registr       sex   birthda    inciden    topo  morp  beha  grad  basi  icd10
#>    <chr>         <chr> <date>     <date>     <chr> <chr> <chr> <chr> <chr> <chr>
#>  1 194103071333… 2     1959-11-09 2021-10-19 C73.9 8050  3     1     7     C73.9
#>  2 214103031448… 1     1967-12-12 2021-05-11 C25.9 8140  3     3     7     C25.9
#>  3 214103031448… 2     1951-04-07 2021-06-13 C56.9 8441  3     3     7     C56.9
#>  4 214103031531… 1     1934-02-01 2021-09-17 C15.9 8070  3     3     7     C15.9
#>  5 214103031513… 2     1964-09-02 2021-08-16 C53.9 8070  3     3     7     C53.9
#>  6 214103031530… 2     1945-11-29 2021-07-28 C77.9 9591  3     7     5     C85.7
#>  7 214103031534… 2     1978-08-15 2021-08-23 C50.8 8502  3     2     7     C50.8
#>  8 214103031448… 1     1997-07-03 2021-07-27 C73.9 8260  3     3     7     C73.9
#>  9 214103031448… 2     1959-11-03 2021-06-05 C20.9 8140  3     3     7     C20.9
#> 10 214103041402… 1     1949-11-10 2021-06-28 C15.9 8140  3     1     7     C15.9
#> # ℹ 1,470 more rows
#> # ℹ 2 more variables: autoicd10 <chr>, deathda <date>
#> 
#> $SWcases
#> # A tibble: 718 × 12
#>    registr       sex   birthda    inciden    topo  morp  beha  grad  basi  icd10
#>    <chr>         <chr> <date>     <date>     <chr> <chr> <chr> <chr> <chr> <chr>
#>  1 164103071130… 1     1956-01-01 2015-01-03 C34.9 8000  3     9     2     C34.9
#>  2 164103051139… 1     1937-07-15 2009-04-05 C15.9 8001  3     3     7     C15.9
#>  3 164103051380… 1     1972-10-17 2016-08-13 C22.0 8010  3     3     7     C22.0
#>  4 174103811609… 1     1949-11-24 2017-12-02 C34.9 8070  3     9     7     C34.9
#>  5 164103071119… 1     1930-02-02 2016-03-01 C06.9 8000  3     9     2     C06.9
#>  6 164103071130… 2     1942-02-03 2015-06-20 C15.9 8000  3     9     2     C15.9
#>  7 184103031120… 1     1941-11-12 2018-02-03 C18.9 8140  3     3     7     C18.9
#>  8 164103001317… 1     1959-09-16 2016-09-27 C22.0 8170  3     9     4     C22.0
#>  9 184103031120… 1     1940-06-01 2018-01-19 C25.9 8140  3     3     7     C25.9
#> 10 184103031097… 2     1938-12-25 2017-11-29 C15.9 8140  3     3     7     C15.9
#> # ℹ 708 more rows
#> # ℹ 2 more variables: autoicd10 <chr>, deathda <date>
#> 
#> $POP
#> # A tibble: 38 × 4
#>    year  sex   agegrp   rks
#>    <chr> <chr> <fct>  <int>
#>  1 2021  1     0       2040
#>  2 2021  1     1      16184
#>  3 2021  1     5      17569
#>  4 2021  1     10     18286
#>  5 2021  1     15     14254
#>  6 2021  1     20     10963
#>  7 2021  1     25     11106
#>  8 2021  1     30     20840
#>  9 2021  1     35     21487
#> 10 2021  1     40     16946
#> # ℹ 28 more rows
#> 
#> attr(,"class")
#> [1] "canreg" "list"  
#> 
#> $`411721`
#> $regicode
#> [1] "411721"
#> 
#> $FBcases
#> # A tibble: 2,200 × 12
#>    registr       sex   age   birthda    inciden    topo  morp  beha  grad  basi 
#>    <chr>         <chr> <chr> <date>     <date>     <chr> <chr> <chr> <chr> <chr>
#>  1 174117211198… 2     72    1943-10-04 2016-04-11 C00.9 8070  3     9     7    
#>  2 184117211052… 1     91    1925-02-02 2016-09-13 C01.9 8070  3     9     7    
#>  3 184117001021… 1     74    1941-09-16 2016-04-14 C01.9 8070  3     9     7    
#>  4 194117211173… 1     61    1954-08-13 2016-06-15 C02.9 8070  3     9     7    
#>  5 174117211015… 2     8     2008-03-31 2016-05-05 C02.9 9591  3     9     7    
#>  6 164117211244… 1     60    1955-11-22 2016-07-04 C03.9 8070  3     9     7    
#>  7 184117211053… 1     80    1935-08-12 2016-04-03 C03.9 8070  3     9     7    
#>  8 204117211112… 1     71    1944-06-13 2016-03-02 C05.1 8070  3     9     7    
#>  9 174117211153… 1     65    1951-03-25 2016-12-28 C05.9 8010  3     3     7    
#> 10 174117211019… 1     63    1953-01-08 2016-05-10 C05.9 8070  3     9     7    
#> # ℹ 2,190 more rows
#> # ℹ 2 more variables: deathda <date>, icd10 <chr>
#> 
#> $SWcases
#> # A tibble: 1,470 × 10
#>    registr  sex   age   birthda    topo  morp  beha  inciden    deathda    icd10
#>    <chr>    <chr> <chr> <date>     <chr> <chr> <chr> <date>     <date>     <chr>
#>  1 1641172… 1     65    1951-05-28 C02.9 8052  3     2012-09-03 2016-07-13 C02.9
#>  2 1741170… 1     75    1941-10-01 C02.9 8070  3     2014-04-28 2016-12-10 C02.9
#>  3 1741170… 1     67    1949-11-04 C03.0 8070  3     2015-10-04 2016-12-15 C03.0
#>  4 1741170… 1     68    1948-01-15 C04.9 8070  3     2015-09-11 2016-07-29 C04.9
#>  5 1741170… 1     63    1953-04-08 C06.0 8050  3     2012-11-08 2016-11-09 C06.0
#>  6 1741170… 1     67    1948-12-12 C06.9 8070  3     2015-05-06 2016-07-23 C06.9
#>  7 1741170… 1     66    1950-10-10 C06.9 8070  3     2015-04-08 2016-11-10 C06.9
#>  8 1741170… 1     67    1949-03-10 C07.9 8430  3     2014-06-10 2016-06-06 C07  
#>  9 1741170… 1     65    1950-07-07 C07.9 8562  3     2015-10-02 2016-03-14 C07  
#> 10 1741170… 2     84    1931-12-02 C09.9 8070  3     2016-05-16 2016-12-22 C09.9
#> # ℹ 1,460 more rows
#> 
#> $POP
#> # A tibble: 38 × 4
#>    year  sex   agegrp   rks
#>    <chr> <chr> <fct>  <int>
#>  1 2016  1     0       5053
#>  2 2016  1     1      17743
#>  3 2016  1     5      25541
#>  4 2016  1     10     32509
#>  5 2016  1     15     30530
#>  6 2016  1     20     34806
#>  7 2016  1     25     36846
#>  8 2016  1     30     38691
#>  9 2016  1     35     40056
#> 10 2016  1     40     39252
#> # ℹ 28 more rows
#> 
#> attr(,"class")
#> [1] "canreg" "list"  
#> 
#> attr(,"class")
#> [1] "canregs" "list"   
# Remove whole years with unusable age-specific population before ASR
filtered <- cr_filter(canregs, drop_invalid_pop = TRUE)
counts <- count_canreg(filtered)
create_asr(counts, year, sex, cancer)
#> # A tibble: 252 × 13
#>    regicode year  sex   cancer no_cases    cr asr_cn2000 asr_wld85 truncr_cn2000
#>    <chr>    <chr> <chr> <chr>     <dbl> <dbl>      <dbl>     <dbl>         <dbl>
#>  1 410103   2021  0     101          38  5.53       3.74      3.79          5.6 
#>  2 410103   2021  0     102           5  0.73       0.71      0.71          1.29
#>  3 410103   2021  0     103          59  8.58       4.53      4.85          6.13
#>  4 410103   2021  0     104         123 17.9       11.1      11.2          13.7 
#>  5 410103   2021  0     105         236 34.3       20.6      20.2          28.4 
#>  6 410103   2021  0     106         128 18.6       11.5      11.4          17.1 
#>  7 410103   2021  0     107          48  6.98       3.96      3.82          3.15
#>  8 410103   2021  0     108          51  7.42       4.29      4.32          5.36
#>  9 410103   2021  0     109          13  1.89       1.07      1.19          1.52
#> 10 410103   2021  0     110         511 74.3       47.1      46.3          69.2 
#> # ℹ 242 more rows
#> # ℹ 4 more variables: truncr_wld85 <dbl>, cumur <dbl>, prop <dbl>, rank <int>
```
