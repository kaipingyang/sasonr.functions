# sasonr.functions

`sasonr.functions` is the function layer of
[sasonr](https://kaipingyang.github.io/sasonr/): SAS value semantics and
missing values, the `sas_fn_*` functions, formats and informats,
rounding, and the registries used by the engine.

Inspired by the public SAS 9.4 documentation, sasonr.functions
implements similar functions in R to help SAS programmers work in R more
easily. Features it does not support fail loud instead of being
approximated. Compatibility with SAS is not guaranteed. sasonr.functions
is not affiliated with, endorsed by, or sponsored by SAS Institute
Inc. SAS is a registered trademark of SAS Institute Inc.

## Installation

Install from GitHub:

``` r
remotes::install_github("kaipingyang/sasonr.functions")
```

## Examples

SAS dates are day counts from 1 January 1960.

``` r
library(sasonr.functions)
sas_fn_mdy(1, 1, 1960)
#> [1] 0
```

Format a date value with a SAS format.

``` r
sas_fn_put(c(0, 3653, 23453), sas_fmt("date9."))
#> [1] "01JAN1960" "01JAN1970" "18MAR2024"
```

SAS character functions work over vectors.

``` r
sas_fn_scan("alpha beta gamma", 2)
#> [1] "beta"
```
