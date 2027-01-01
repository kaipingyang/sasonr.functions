# Dictionary column rows from data frames or descriptors

Pure function (no session) returning rows in the dictionary column
schema of core `R/sql_dictionary.R`. Member names come from list names
(`LIB.MEM` or `MEM`, with library default `WORK`) or from the frame
`table_name` metadata (or `""` when unknown), with library `"WORK"` for
a single frame. Format and informat strings are upper case as in the
core rows. Character fields with no stored source default to `""` and
numeric fields without a known value to `NA_real_`.

## Usage

``` r
sas_dictionary_columns(x)
```

## Arguments

  - x:
    
    A data frame, a named list of data frames or descriptors, or a
    `sas_descriptor` object.

## Value

A tibble with one row per variable and the dictionary column names.

## Examples

``` r
cols <- sas_dictionary_columns(list("WORK.A" = data.frame(x = 1:2)))
cols[, c("libname", "memname", "name", "type", "length", "varnum")]
#> # A tibble: 1 × 6
#>   libname memname name  type  length varnum
#>   <chr>   <chr>   <chr> <chr>  <dbl>  <dbl>
#> 1 WORK    A       x     num        8      1
```
