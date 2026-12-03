# Substitute "(xxx)" by \*\_xxx"

Substitute "(xxx)" by \*\_xxx" in case the user give names with
parenthesis while they are transformed by R in \_

## Usage

``` r
subst_parenth(var_names)
```

## Arguments

- var_names:

  Vector of strings to transform

## Value

Vector of transformed strings

## Examples

``` r
var_names <- c("var1", "var2(n)")
CroPlotR:::subst_parenth(var_names)
#> [1] "var1"   "var2_n"
```
