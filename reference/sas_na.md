# SAS missing-value literal

`.` is `NA_real_`; special missing values `.A`-`.Z` and `._` are encoded
as NaN payloads so that they keep the SAS sort order `._ < . < .A < ...
< .Z`.

## Usage

``` r
sas_na(code = ".")
```

## Arguments

  - code:
    
    A single SAS missing-value literal: `"."`, `"._"`, or `".A"`-`".Z"`.
    The leading dot is required; `sas_na("A")` is refused.

## Value

A numeric missing value, `NA_real_` for `.`.

## Examples

``` r
sas_na() # .  (NA_real_)
#> [1] NA
a <- sas_na(".A")
is.na(a)
#> [1] TRUE
sas_fn_missing(a) # SAS MISSING(.A) is 1
#> [1] 1
sas_fn_max(a, 1) # missing values are ignored by MAX
#> [1] 1
```
