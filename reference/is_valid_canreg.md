# Test whether a validation result contains no errors

Test whether a validation result contains no errors

## Usage

``` r
is_valid_canreg(x)
```

## Arguments

- x:

  A `canreg` or `canregs` object, a `canreg_check` list returned by
  [`check_canregs()`](https://gigu003.github.io/canregtools/reference/check_canregs.md),
  or a `canreg_validation` result.

## Value

A single logical value. Warnings do not make a result invalid.

## Examples

``` r
data("canregs")
is_valid_canreg(canregs[[1]])
#> [1] FALSE
```
