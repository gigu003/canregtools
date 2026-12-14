# Select elements from objects with class `"canregs"`, or `"fbswicds"`

This function allows you to select specific elements from objects of
class 'canregs', 'fbswicds', or 'asrs' based on provided indices,
logical conditions, or expressions. The selected elements are returned
while preserving the class of the input object.

## Usage

``` r
cr_select(
  data,
  ...,
  subset = NULL,
  exclude = NULL,
  years = NULL,
  by_year = FALSE,
  year_rule = c("all", "any"),
  index = NULL,
  year_match = NULL
)

# S3 method for class 'canregs'
cr_select(
  data,
  ...,
  subset = NULL,
  exclude = NULL,
  years = NULL,
  by_year = FALSE,
  year_rule = c("all", "any"),
  index = NULL,
  year_match = NULL
)

# S3 method for class 'asrs'
cr_select(
  data,
  ...,
  subset = NULL,
  exclude = NULL,
  years = NULL,
  by_year = FALSE,
  year_rule = c("all", "any"),
  index = NULL,
  year_match = NULL
)

# S3 method for class 'age_rates'
cr_select(
  data,
  ...,
  subset = NULL,
  exclude = NULL,
  years = NULL,
  by_year = FALSE,
  year_rule = c("all", "any"),
  index = NULL,
  year_match = NULL
)

# S3 method for class 'fbswicds'
cr_select(
  data,
  ...,
  subset = NULL,
  exclude = NULL,
  years = NULL,
  by_year = FALSE,
  year_rule = c("all", "any"),
  index = NULL,
  year_match = NULL
)

# S3 method for class 'summaries'
cr_select(
  data,
  ...,
  subset = NULL,
  exclude = NULL,
  years = NULL,
  by_year = FALSE,
  year_rule = c("all", "any"),
  index = NULL,
  year_match = NULL
)
```

## Arguments

- data:

  An object of class 'canregs', 'fbswicds', or 'asrs' from which
  elements will be selected.

- ...:

  Optional conditions or expressions used to filter elements within the
  list or data frame. Conditions are evaluated for each element of the
  input object. Population expressions for `canregs` and `fbswicds` use
  four built-in variables: `pop` (the original population table),
  `pop_years` (sorted unique non-missing year labels), `n_pop_years`
  (number of those labels), and `pop_year_range` (minimum and maximum
  calendar-year bounds). Use `pop_year_range[1]` and `[2]` for the lower
  and upper bounds. Period labels such as `"2003-2007"` contribute 2003
  and 2007 to the bounds but count as one label. For example, use
  `all(pop_years %in% as.character(2018:2022))` to require all
  population year labels to fall within 2018–2022.

- subset:

  A vector of indices specifying the elements to select. This can be a
  character vector (matching element names), a numeric vector
  (specifying positions), or a logical vector (indicating inclusion).
  `NULL` selects all elements. Character values match list names,
  whereas `exclude` matches registry codes.

- exclude:

  Registry codes to exclude, supplied as a character or numeric vector.
  Exclusion is applied after `subset` and before conditions. Codes match
  each element's `regicode` when available, otherwise its list name. If
  a table contains multiple registry codes, any match excludes that
  entire element. Unknown codes are ignored. Defaults to `NULL`.

- years:

  Optional vector of four-digit calendar years used to calculate
  selection metrics. Non-consecutive years are allowed. The returned
  registries retain all their original data. Supported for `canregs` and
  `fbswicds`; pooled period labels cannot be evaluated as individual
  years.

- by_year:

  Calculate metrics separately for each year. Defaults to `FALSE`, which
  pools the selected years before calculating metrics.

- year_rule:

  In annual mode, require all years (`"all"`, the default) or at least
  one year (`"any"`) to meet every metric condition on the same annual
  summary. Missing requested years and non-finite metrics fail. With
  `years = NULL`, use each registry's available years. Ignored when
  `by_year = FALSE`. Population coverage expressions refer to original
  data.

- index:

  Legacy alias for `subset`. Supply only one of these arguments.

- year_match:

  Legacy alias for `year_rule`. Supply only one of these.

## Value

An object of the same class as the input object, containing only the
selected elements that meet the specified indices or conditions.

## Details

Selection keeps entire registry elements, including all their original
years. Use
[`cr_filter()`](https://gigu003.github.io/canregtools/reference/cr_filter.md)
to remove rows inside each registry. `subset` and `exclude` are applied
before expression evaluation.

Without year-based evaluation, each comma-separated condition must have
at least one non-missing match; different rows may satisfy different
conditions. Combine conditions with `&` to require a match on the same
row.

Supplying `years` restricts the data used to calculate selection
metrics. With `by_year = FALSE`, metrics are recalculated from the
pooled records, not averaged from annual rates. With `by_year = TRUE`,
every metric expression must hold on the same annual summary, then
`year_rule` combines the annual results. Only `canregs` and `fbswicds`
support year evaluation. Write registry-attribute, population-coverage,
and metric conditions as separate comma-separated expressions.
Year-based metric expressions must return one logical value per summary.

A requested year absent from the registry fails; a missing or non-finite
metric comparison does not count as a match. No evaluable years means no
match. With `years = NULL`, each registry uses its own available years,
which may differ between registries.

Population variables always describe the original population table,
independently of `years`. `pop_years` is an expression variable, not a
function argument. Use membership,
[`setequal()`](https://rdrr.io/r/base/sets.html), or range expressions
to specify population coverage. Removed aliases `POP`, `pop_n_years`,
`pop_year_min`, and `pop_year_max` are not provided.

## Examples

``` r
data("canregs")
# Select registries with M/I greater than 0.5
canregs_mi <- cr_select(canregs, mi > 0.5)
# Exclude one or several registry codes
cr_select(canregs, exclude = "410103")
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
cr_select(canregs, exclude = c("410103", "410307"))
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
# Select registries with population data for exactly three years
canregs_three_years <- cr_select(canregs, n_pop_years == 3)
# Require population to cover every specified year (extra years allowed)
cr_select(canregs, all(as.character(2018:2022) %in% pop_years))
#> named list()
#> attr(,"class")
#> [1] "canregs" "list"   
# Require exactly these population year labels
cr_select(canregs, setequal(pop_years, as.character(2018:2022)))
#> named list()
#> attr(,"class")
#> [1] "canregs" "list"   
# Select registries whose population years are all within 2018--2022
canregs_period <- cr_select(
  canregs,
  all(pop_years %in% as.character(2018:2022))
)
# Select by position or list name
cr_select(canregs, subset = 1:2)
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
# Population bounds include the endpoints of pooled period labels
cr_select(canregs, pop_year_range[1] >= 2018, pop_year_range[2] <= 2022)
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
# Recalculate pooled metrics using only the specified years
cr_select(canregs, mi > 0.5, years = 2020:2021)
#> named list()
#> attr(,"class")
#> [1] "canregs" "list"   
# Require all specified years to satisfy both annual conditions
cr_select(canregs, inci > 250, mort < 200,
  years = 2020:2021, by_year = TRUE, year_rule = "all")
#> named list()
#> attr(,"class")
#> [1] "canregs" "list"   
# Keep a registry if at least one year satisfies all conditions
cr_select(canregs, mi > 0.5, mv > 70,
  years = 2020:2021, by_year = TRUE, year_rule = "any")
#> named list()
#> attr(,"class")
#> [1] "canregs" "list"   
# The original population data can also be used directly
canregs_three_years <- cr_select(
  canregs,
  length(unique(pop$year)) == 3
)

# Select elements from obejct with class of `fbswicds`
fbsws <- count_canreg(canregs)
# Select elements which `inci` greater than 250 per 100000 population
fbsws_inci <- cr_select(fbsws, inci > 250)

# Select elements from object with class of `summaries`
summ <- summary(canregs, collapse = FALSE)
# Select elements for whcih `mi` greater than 0.5
summ_mi <- cr_select(summ, mi > 0.5)
names(summ_mi)
#> [1] "411721"
```
