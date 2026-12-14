# Split registry data by registry code

Split registry data by registry code

## Usage

``` r
cr_split(x)
```

## Arguments

- x:

  A `canreg` or `fbswicd` object.

## Value

A named `canregs` or `fbswicds` list, respectively, even for a single
group. Each member's identifier matches its list name.

## Details

Splitting follows the identifiers stored in the component tables.
Summary groups produced by
[`cr_reframe()`](https://gigu003.github.io/canregtools/reference/cr_reframe.md)
are returned at their current level of aggregation. A nonempty component
without a registry column can only be assigned when there is one group.
For multiple summary groups, exclusions are assigned by matching their
row codes to group codes. Exclusions without a matching group are
omitted with a warning.

## See also

[`cr_merge()`](https://gigu003.github.io/canregtools/reference/cr_merge.md)

## Examples

``` r
cr_split(cr_merge(canregs))
#> $`410103`
#> $regicode
#> [1] "410103"
#> 
#> $FBcases
#> # A tibble: 2,800 × 14
#>    regicode registr    sex   birthda    inciden    topo  morp  beha  grad  basi 
#>    <chr>    <chr>      <chr> <date>     <date>     <chr> <chr> <chr> <chr> <chr>
#>  1 410103   204101001… 2     1956-03-02 2021-12-10 C42.4 9590  3     9     7    
#>  2 410103   204101001… 2     1956-03-02 2021-12-10 C42.4 9590  3     9     7    
#>  3 410103   214110811… 1     1962-06-01 2021-03-14 C34.1 8140  3     3     7    
#>  4 410103   214107811… 2     1981-10-20 2021-02-25 C72.0 9391  3     2     7    
#>  5 410103   214107811… 1     1955-04-05 2021-06-25 C24.0 8160  3     9     7    
#>  6 410103   214110021… 2     1955-03-18 2021-05-01 C53.9 8001  3     9     7    
#>  7 410103   214110021… 2     1948-04-23 2021-09-20 C24.0 8140  3     9     7    
#>  8 410103   214113001… 2     1982-11-21 2021-07-13 C73.9 8010  3     2     7    
#>  9 410103   214113021… 2     1970-02-06 2021-08-31 C20.9 8140  3     9     7    
#> 10 410103   224108211… 1     1980-10-27 2021-12-24 C76.0 8001  3     3     7    
#> # ℹ 2,790 more rows
#> # ℹ 4 more variables: icd10 <chr>, autoicd10 <chr>, deathda <date>, age <chr>
#> 
#> $SWcases
#> # A tibble: 1,087 × 14
#>    regicode registr    sex   birthda    inciden    topo  morp  beha  grad  basi 
#>    <chr>    <chr>      <chr> <date>     <date>     <chr> <chr> <chr> <chr> <chr>
#>  1 410103   174101001… 2     1934-09-22 2015-11-02 C25.9 8010  3     9     7    
#>  2 410103   164101031… 1     1955-04-20 2013-12-04 C18.9 8010  3     9     7    
#>  3 410103   164101031… 1     1935-10-06 2016-05-26 C77.9 9591  3     9     7    
#>  4 410103   174101031… 1     1951-01-11 2016-03-15 C77.9 9591  3     9     7    
#>  5 410103   174101031… 1     1935-09-02 2016-11-04 C34.9 8000  3     9     4    
#>  6 410103   184101021… 2     1952-09-30 2015-01-04 C15.4 8010  3     9     7    
#>  7 410103   184101041… 2     1930-09-12 2016-02-26 C22.0 8170  3     9     7    
#>  8 410103   194100001… 1     1932-07-26 2014-06-24 C22.0 8170  3     9     7    
#>  9 410103   194100001… 1     1933-10-17 2013-08-10 C34.9 8000  3     9     1    
#> 10 410103   204101031… 2     1969-06-13 2016-01-15 C50.9 8500  3     2     7    
#> # ℹ 1,077 more rows
#> # ℹ 4 more variables: icd10 <chr>, autoicd10 <chr>, deathda <date>, age <chr>
#> 
#> $POP
#> # A tibble: 38 × 5
#>    regicode year  sex   agegrp   rks
#>    <chr>    <chr> <chr> <fct>  <int>
#>  1 410103   2021  1     0       3575
#>  2 410103   2021  1     1      19832
#>  3 410103   2021  1     5      28744
#>  4 410103   2021  1     10     21277
#>  5 410103   2021  1     15     16109
#>  6 410103   2021  1     20     15393
#>  7 410103   2021  1     25     18171
#>  8 410103   2021  1     30     28362
#>  9 410103   2021  1     35     24401
#> 10 410103   2021  1     40     22083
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
#> # A tibble: 1,480 × 14
#>    regicode registr    sex   birthda    inciden    topo  morp  beha  grad  basi 
#>    <chr>    <chr>      <chr> <date>     <date>     <chr> <chr> <chr> <chr> <chr>
#>  1 410307   194103071… 2     1959-11-09 2021-10-19 C73.9 8050  3     1     7    
#>  2 410307   214103031… 1     1967-12-12 2021-05-11 C25.9 8140  3     3     7    
#>  3 410307   214103031… 2     1951-04-07 2021-06-13 C56.9 8441  3     3     7    
#>  4 410307   214103031… 1     1934-02-01 2021-09-17 C15.9 8070  3     3     7    
#>  5 410307   214103031… 2     1964-09-02 2021-08-16 C53.9 8070  3     3     7    
#>  6 410307   214103031… 2     1945-11-29 2021-07-28 C77.9 9591  3     7     5    
#>  7 410307   214103031… 2     1978-08-15 2021-08-23 C50.8 8502  3     2     7    
#>  8 410307   214103031… 1     1997-07-03 2021-07-27 C73.9 8260  3     3     7    
#>  9 410307   214103031… 2     1959-11-03 2021-06-05 C20.9 8140  3     3     7    
#> 10 410307   214103041… 1     1949-11-10 2021-06-28 C15.9 8140  3     1     7    
#> # ℹ 1,470 more rows
#> # ℹ 4 more variables: icd10 <chr>, autoicd10 <chr>, deathda <date>, age <chr>
#> 
#> $SWcases
#> # A tibble: 718 × 14
#>    regicode registr    sex   birthda    inciden    topo  morp  beha  grad  basi 
#>    <chr>    <chr>      <chr> <date>     <date>     <chr> <chr> <chr> <chr> <chr>
#>  1 410307   164103071… 1     1956-01-01 2015-01-03 C34.9 8000  3     9     2    
#>  2 410307   164103051… 1     1937-07-15 2009-04-05 C15.9 8001  3     3     7    
#>  3 410307   164103051… 1     1972-10-17 2016-08-13 C22.0 8010  3     3     7    
#>  4 410307   174103811… 1     1949-11-24 2017-12-02 C34.9 8070  3     9     7    
#>  5 410307   164103071… 1     1930-02-02 2016-03-01 C06.9 8000  3     9     2    
#>  6 410307   164103071… 2     1942-02-03 2015-06-20 C15.9 8000  3     9     2    
#>  7 410307   184103031… 1     1941-11-12 2018-02-03 C18.9 8140  3     3     7    
#>  8 410307   164103001… 1     1959-09-16 2016-09-27 C22.0 8170  3     9     4    
#>  9 410307   184103031… 1     1940-06-01 2018-01-19 C25.9 8140  3     3     7    
#> 10 410307   184103031… 2     1938-12-25 2017-11-29 C15.9 8140  3     3     7    
#> # ℹ 708 more rows
#> # ℹ 4 more variables: icd10 <chr>, autoicd10 <chr>, deathda <date>, age <chr>
#> 
#> $POP
#> # A tibble: 38 × 5
#>    regicode year  sex   agegrp   rks
#>    <chr>    <chr> <chr> <fct>  <int>
#>  1 410307   2021  1     0       2040
#>  2 410307   2021  1     1      16184
#>  3 410307   2021  1     5      17569
#>  4 410307   2021  1     10     18286
#>  5 410307   2021  1     15     14254
#>  6 410307   2021  1     20     10963
#>  7 410307   2021  1     25     11106
#>  8 410307   2021  1     30     20840
#>  9 410307   2021  1     35     21487
#> 10 410307   2021  1     40     16946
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
#> # A tibble: 2,200 × 14
#>    regicode registr    sex   birthda    inciden    topo  morp  beha  grad  basi 
#>    <chr>    <chr>      <chr> <date>     <date>     <chr> <chr> <chr> <chr> <chr>
#>  1 411721   174117211… 2     1943-10-04 2016-04-11 C00.9 8070  3     9     7    
#>  2 411721   184117211… 1     1925-02-02 2016-09-13 C01.9 8070  3     9     7    
#>  3 411721   184117001… 1     1941-09-16 2016-04-14 C01.9 8070  3     9     7    
#>  4 411721   194117211… 1     1954-08-13 2016-06-15 C02.9 8070  3     9     7    
#>  5 411721   174117211… 2     2008-03-31 2016-05-05 C02.9 9591  3     9     7    
#>  6 411721   164117211… 1     1955-11-22 2016-07-04 C03.9 8070  3     9     7    
#>  7 411721   184117211… 1     1935-08-12 2016-04-03 C03.9 8070  3     9     7    
#>  8 411721   204117211… 1     1944-06-13 2016-03-02 C05.1 8070  3     9     7    
#>  9 411721   174117211… 1     1951-03-25 2016-12-28 C05.9 8010  3     3     7    
#> 10 411721   174117211… 1     1953-01-08 2016-05-10 C05.9 8070  3     9     7    
#> # ℹ 2,190 more rows
#> # ℹ 4 more variables: icd10 <chr>, autoicd10 <chr>, deathda <date>, age <chr>
#> 
#> $SWcases
#> # A tibble: 1,470 × 14
#>    regicode registr    sex   birthda    inciden    topo  morp  beha  grad  basi 
#>    <chr>    <chr>      <chr> <date>     <date>     <chr> <chr> <chr> <chr> <chr>
#>  1 411721   164117211… 1     1951-05-28 2012-09-03 C02.9 8052  3     NA    NA   
#>  2 411721   174117001… 1     1941-10-01 2014-04-28 C02.9 8070  3     NA    NA   
#>  3 411721   174117001… 1     1949-11-04 2015-10-04 C03.0 8070  3     NA    NA   
#>  4 411721   174117001… 1     1948-01-15 2015-09-11 C04.9 8070  3     NA    NA   
#>  5 411721   174117001… 1     1953-04-08 2012-11-08 C06.0 8050  3     NA    NA   
#>  6 411721   174117001… 1     1948-12-12 2015-05-06 C06.9 8070  3     NA    NA   
#>  7 411721   174117001… 1     1950-10-10 2015-04-08 C06.9 8070  3     NA    NA   
#>  8 411721   174117001… 1     1949-03-10 2014-06-10 C07.9 8430  3     NA    NA   
#>  9 411721   174117001… 1     1950-07-07 2015-10-02 C07.9 8562  3     NA    NA   
#> 10 411721   174117001… 2     1931-12-02 2016-05-16 C09.9 8070  3     NA    NA   
#> # ℹ 1,460 more rows
#> # ℹ 4 more variables: icd10 <chr>, autoicd10 <chr>, deathda <date>, age <chr>
#> 
#> $POP
#> # A tibble: 38 × 5
#>    regicode year  sex   agegrp   rks
#>    <chr>    <chr> <chr> <fct>  <int>
#>  1 411721   2016  1     0       5053
#>  2 411721   2016  1     1      17743
#>  3 411721   2016  1     5      25541
#>  4 411721   2016  1     10     32509
#>  5 411721   2016  1     15     30530
#>  6 411721   2016  1     20     34806
#>  7 411721   2016  1     25     36846
#>  8 411721   2016  1     30     38691
#>  9 411721   2016  1     35     40056
#> 10 411721   2016  1     40     39252
#> # ℹ 28 more rows
#> 
#> attr(,"class")
#> [1] "canreg" "list"  
#> 
#> attr(,"class")
#> [1] "canregs" "list"   
```
