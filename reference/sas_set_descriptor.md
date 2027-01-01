# Write descriptor metadata onto a data frame

Writes `sas_var_meta` objects into each column's `haven_meta` attribute
and a `sas_df_meta` object into the frame's `haven_meta` attribute, sets
the `label` attributes, and removes legacy descriptor attributes.
Existing haven timestamps, `table_name`, `xpt_version` and `encoding` on
the frame's `haven_meta`, and `xattrs` on `sas_df_meta`, are kept (other
fields from `desc`).

## Usage

``` r
sas_set_descriptor(data, desc)
```

## Arguments

  - data:
    
    A data frame whose columns correspond to the descriptor variables.

  - desc:
    
    A `sas_descriptor` S7 object.

## Value

A data frame carrying the metadata in `haven_meta`.

## Examples

``` r
df <- data.frame(A = c("x", "y"), B = c(1, 2))
d <- sas_descriptor(df)
out <- sas_set_descriptor(df, d)
identical(sas_descriptor(out)@lengths, d@lengths)
#> [1] TRUE
```
