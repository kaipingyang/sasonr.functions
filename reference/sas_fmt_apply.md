# Apply a SAS format to values

Numeric formats return right-justified fields of width `w`; character
formats return left-justified fields (no width: the value unchanged).

## Usage

``` r
sas_fmt_apply(x, fmt = NULL)
```

## Arguments

  - fmt:
    
    Format spec (see `sas_fmt()`); `NULL` means BEST12. for numbers and
    the value unchanged for text. A number is a BEST width.
