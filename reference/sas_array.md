# SAS array

Holds the element vectors of a SAS array (columns of a data set or
scalar values), its dimensions and its lower bounds. `x[i]` or `x[i, j]`
takes one subscript per dimension; each subscript is a scalar or a
per-row vector. The subscripts are truncated toward zero, and a missing
or out-of-range subscript is an error. The result is the value of the
element selected on each row.

## Usage

``` r
sas_array(..., .dim = NULL, .lower = 1L)

# S3 method for class 'sas_array'
x[...]
```

## Arguments

  - ...:
    
    The element vectors: columns of one length or scalars, all numeric
    or all character.

  - .dim:
    
    The size of each dimension. `NULL` is a one-dimensional array with
    one element per argument.

  - .lower:
    
    The lower bound of each dimension: one value for every dimension, or
    a single value for all of them.

  - x:
    
    A `sas_array`.

## Value

An object of class `sas_array`.

## Examples

``` r
a <- sas_array(10, 20, 30)
a[c(1, 3)]
#> [1] 10 30
b <- sas_array(c(1, 2), c(3, 4), c(5, 6), c(7, 8), .dim = c(2, 2))
b[c(1, 2), c(2, 1)]
#> [1] 3 6
```
