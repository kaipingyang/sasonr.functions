# Dictionary table rows from data frames or descriptors

Pure function (no session) returning rows in the dictionary table schema
of core `R/sql_dictionary.R`. Observation counts come from rows when
data frames are given and are missing (`NA_real_`) for a descriptor
without data. Host, security and file fields without a source in
metadata are missing or empty strings in raw rows.

## Usage

``` r
sas_dictionary_tables(x)
```

## Arguments

  - x:
    
    A data frame, a named list of data frames or descriptors, or a
    `sas_descriptor` object.

## Value

A tibble with one row per member and the dictionary table columns.

## Examples

``` r
tabs <- sas_dictionary_tables(list("WORK.A" = data.frame(x = 1:2)))
tabs[, c("libname", "memname", "memtype", "nobs", "nvar")]
#> # A tibble: 1 × 5
#>   libname memname memtype  nobs  nvar
#>   <chr>   <chr>   <chr>   <dbl> <dbl>
#> 1 WORK    A       DATA        2     1
```
