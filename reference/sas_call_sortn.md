# CALL SORTN / SORTC / MISSING on whole columns

`sas_call_sortn()` sorts the columns `...` per row in the numeric SAS
order (`._ < . < .A < ... < .Z < numbers`; missing values first).
`sas_call_sortc()` sorts them per row in the character order (trailing
blanks ignored, byte order); all-numeric columns are sorted in the
numeric order; a mix of numeric and character columns is an error.
`sas_call_missing()` sets them to missing (`NA_real_` or `""`). The
columns of the result are named as the arguments (unnamed arguments are
`..1`, `..2`, ...), for use inside `dplyr::mutate()`.

## Usage

``` r
sas_call_sortn(..., .at = NULL, .rows = NULL)

sas_call_sortc(..., .at = NULL, .rows = NULL)

sas_call_missing(..., .at = NULL, .rows = NULL)
```

## Arguments

  - ...:
    
    the columns; all of the same length

  - .at:
    
    the SAS place of the call (unused)

  - .rows:
    
    optional logical mask: only the rows where it is `TRUE` are sorted
    (or set to missing); the other rows keep their values

## Value

A tibble with one column per argument

## Examples

``` r
# SORTN sorts each row in numeric SAS order.
sas_call_sortn(a = c(3, 1), b = c(2, 4))
#> # A tibble: 2 × 2
#>       a     b
#>   <dbl> <dbl>
#> 1     2     3
#> 2     1     4
# SORTC sorts character columns per row; MISSING sets them to missing.
sas_call_sortc(a = c("b", "a"), b = c("a", "b"))
#> # A tibble: 2 × 2
#>   a     b    
#>   <chr> <chr>
#> 1 a     b    
#> 2 a     b    
sas_call_missing(a = c(1, 2), b = c("x", "y"))
#> # A tibble: 2 × 2
#>       a b    
#>   <dbl> <chr>
#> 1    NA ""   
#> 2    NA ""   
```
