# Running total of a sum statement

`sas_cumsum(x)` is the value of the accumulator of the SAS sum statement
`total + x;` after each row:

## Usage

``` r
sas_cumsum(x, init = 0, .by = NULL, .when = NULL, .at = NULL)
```

## Arguments

  - x:
    
    A numeric vector: the values added, in row order.

  - init:
    
    The value of the accumulator before the first row (one number); it
    may be missing (`NA`), like a RETAIN with a missing initial value.

  - .by:
    
    `NULL` or a run-start flag with one value per row: a logical vector
    or numeric 0/1. The first row is always a run start, and every run
    start resets the total to `init`. A missing flag or a vector of the
    wrong length fails with an error (no recycling).

  - .when:
    
    `NULL` or a logical vector: the rows where the sum statement runs,
    with the same meaning as `.when` of `sas_fn_lag()`. Only `TRUE`
    counts; on the other rows the total is kept. A shorter vector is
    recycled to the length of `x`, as for `sas_fn_lag()`.

  - .at:
    
    Source position `c(line, column)` of the call, used in log NOTEs.
    Set by translated code; leave `NULL` when writing code by hand.

## Value

A numeric vector as long as `x`.

## Details

  - The accumulator starts at `init` (0, its documented initial value,
    unless a RETAIN statement gives another one or a run start resets
    it) and keeps its value from row to row.

  - A missing value of `x` adds 0. With `init` missing, the total stays
    missing until the first non-missing `x`, as the documented
    equivalent `retain total .; total = sum(total, x);` does.

  - With `.by`, every run start (and the first row) resets the total to
    `init`; `.by` is the FIRST. flag or another run-start flag of
    `length(x)`. With `.when`, the sum statement runs only on the rows
    where the condition is TRUE; the other rows add nothing and keep the
    total. A run start still resets the total when `.when` is FALSE
    there.

  - The additions are made one row after the other in double precision,
    as the sum statement makes them (`collapse::fcumsum()`); R's
    `cumsum()` adds in extended precision and can differ in the last
    bits.

  - A total too large for a number (overflow) fails.

## See also

Other SAS operators and values: `sas_add()`, `sas_as_char()`,
`sas_concat()`, `sas_eq()`, `sas_first()`, `sas_fn_lag()`,
`sas_if_else()`, `sas_in()`, `sas_retain()`, `sas_true()`

## Examples

``` r
# a missing value adds 0
sas_cumsum(c(1, NA, 2))
#> [1] 1 1 3
# 1 1 3
# RETAIN total 10;
sas_cumsum(c(1, 2), init = 10)
#> [1] 11 13
# 11 13
# RETAIN total .; total = sum(total, x);
sas_cumsum(c(NA, 2, NA), init = NA)
#> [1] NA  2  2
# NA 2 2
# first.g is the FIRST. flag of a BY group
sas_cumsum(c(1, 2), init = 10, .by = c(TRUE, FALSE))
#> [1] 11 13
# 11 13
# if c then total + x;
sas_cumsum(c(1, 2, 3), .when = c(TRUE, FALSE, TRUE))
#> [1] 1 1 4
# 1 1 4
# one addition per row in double precision
sas_cumsum(c(1e16, 1, -1e16))
#> [1] 1e+16 1e+16 0e+00
# 1e16 1e16 0
```
