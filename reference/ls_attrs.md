# List available grouping attributes used in `cr_reframe()`

List available grouping attributes used in
[`cr_reframe()`](https://gigu003.github.io/canregtools/reference/cr_reframe.md)

## Usage

``` r
ls_attrs()
```

## Value

A character vector of the same grouping codes listed by
`ls_vars("reframe")`, including valid custom dictionaries.

## Examples

``` r
ls_attrs()
#> [1] "regicode"  "registry"  "province"  "city"      "area_type" "region"   
```
