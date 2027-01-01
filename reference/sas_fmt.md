# Format object for a format or informat name

`sas_fmt()` turns a SAS format or informat name into the format object
used by `sas_fn_put()` and the format arguments of the function-layer
API. The name is also accepted by the step verbs and `sas_attrs()`.

## Usage

``` r
sas_fmt(text)
```

## Arguments

  - text:
    
    A SAS format or informat name such as `"date9."` or `"$char10."`;
    the dot may be omitted.

## Value

A format object.

## See also

`sas_fn_put()`

## Examples

``` r
sas_fmt("date9.")
#> $name
#> [1] "date"
#> 
#> $w
#> [1] 9
#> 
#> $d
#> [1] NA
#> 
#> $char
#> [1] FALSE
#> 
#> $text
#> [1] "date9."
#> 
sas_fmt("$char10.")
#> $name
#> [1] "char"
#> 
#> $w
#> [1] 10
#> 
#> $d
#> [1] NA
#> 
#> $char
#> [1] TRUE
#> 
#> $text
#> [1] "$char10."
#> 
```
