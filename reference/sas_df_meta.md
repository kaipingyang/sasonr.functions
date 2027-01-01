# SAS data frame metadata class

S7 class extending `haven::meta_df_sas` for data set metadata stored in
the `haven_meta` attribute of a data frame. It adds five properties: the
sort state, the SAS data set type (`TYPE=`) and extended attributes.
Encoding and the timestamps are inherited from `haven::meta_df_sas`.

## Usage

``` r
sas_df_meta(
  ...,
  sortedby = NULL,
  sort_known = TRUE,
  sort_validated = FALSE,
  typemem = "",
  xattrs = data.frame()
)
```

## Arguments

  - ...:
    
    Properties of `haven::meta_df_sas` (`created`, `modified`,
    `table_name`, `xpt_version`, `encoding`), all optional.

  - sortedby:
    
    `NULL` or a sort specification list with `vars` (character sort
    keys) and `descending` (logical, one value per key), plus optional
    `nodupkey` and `noduprec`.

  - sort\_known:
    
    One non-missing logical; `FALSE` is the explicit unknown sort state
    and requires `sortedby` to be `NULL`.

  - sort\_validated:
    
    One non-missing logical; `TRUE` requires a non-`NULL` `sortedby` (a
    sort merely claimed on a frame is not validated).

  - typemem:
    
    One non-missing character string: the SAS `TYPE=` data set type
    attribute (`""` when none), distinct from member type `DATA` or
    `VIEW`.

  - xattrs:
    
    A data frame (or tibble) of extended attribute rows.

## Value

An S7 object of class `sas_df_meta`.

## Examples

``` r
m <- sas_df_meta(typemem = "DATA", encoding = "UTF-8")
m@encoding
#> [1] "UTF-8"
```
