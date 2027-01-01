# SAS variable metadata class

S7 class extending `haven::meta_var_sas` for variable metadata stored in
the `haven_meta` attribute of a column. It adds no properties to
`haven`.

## Usage

``` r
sas_var_meta(...)
```

## Arguments

  - ...:
    
    Properties of `haven::meta_var_sas` (`format`, `informat`, `width`),
    all optional and `NULL` by default.

## Value

An S7 object of class `sas_var_meta`.

## Examples

``` r
v <- sas_var_meta(format = "DATE9.", width = 8L)
v@format
#> [1] "DATE9."
```
