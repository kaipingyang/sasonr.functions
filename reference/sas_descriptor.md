# Data set descriptor

The shape of a data frame without its rows: the variables, types,
lengths, formats, informats and labels, assembled from the `haven_meta`
metadata (`sas_var_meta` or `haven::meta_var_sas` on each column and
`sas_df_meta` or `haven::meta_df_sas` on the frame) and `label`
attributes. Length in bytes comes from variable `width` metadata:
character length is `width` (default: longest value in bytes, at least
1) and numeric storage length is `width` when between 3 and 8 (default:
8). Legacy `sasonr.*` and `format.sas` attributes are not read.

## Usage

``` r
sas_descriptor(data)
```

## Arguments

  - data:
    
    A data frame.

## Value

A `sas_descriptor` S7 object.

## Examples

``` r
df <- data.frame(USUBJID = c("01", "02"), AGE = c(30, 41))
sas_descriptor(df)
#> <sasonr.functions::sas_descriptor>
#>  @ names         : chr [1:2] "usubjid" "age"
#>  @ disp          : chr [1:2] "USUBJID" "AGE"
#>  @ types         : chr [1:2] "char" "num"
#>  @ lengths       : int [1:2] 2 8
#>  @ formats       : List of 2
#>  .. $ : NULL
#>  .. $ : NULL
#>  @ informats     : List of 2
#>  .. $ : NULL
#>  .. $ : NULL
#>  @ labels        : List of 2
#>  .. $ : NULL
#>  .. $ : NULL
#>  @ memlabel      : chr ""
#>  @ typemem       : chr ""
#>  @ sortedby      : NULL
#>  @ sort_known    : logi TRUE
#>  @ sort_validated: logi FALSE
```
