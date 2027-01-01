# The running total of a vectorised sum statement, checked

An addition that overflows (a data error in a SAS program: its NOTE,
`_ERROR_`, a missing result) is not supported and fails loud.

## Usage

``` r
sas_rt_sum_total(x, .at = NULL)
```

## Arguments

  - x:
    
    The result of collapse::fcumsum() over `sas_rt_sum_incr()`.

  - .at:
    
    Source position `c(line, column)` of the sum statement.
