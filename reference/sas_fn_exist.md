# SAS `EXIST(member-name <, member-type>)`

Whether a SAS library member exists (1) or not (0). See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - name:
    
    Name.

  - type:
    
    Argument `type` of the SAS function.

  - members:
    
    Existing members: a character vector of `LIB.MEMBER` names (upper
    case), or a function(name, type) returning TRUE/FALSE. A member name
    without a library is in WORK.

  - .at:
    
    Source position `c(line, column)` of the call, used in log NOTEs.
    Set by translated code; leave `NULL` when writing code by hand.

## Value

A vector with one result per element (arguments are recycled), as the
SAS function returns per observation.

## Differences from R

Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which
base R has no counterpart for.

## Character NA

A character `NA` counts as the blank value `" "`: sasonr has no
character missing value apart from blank, so `NA_character_` gives the
result of a blank argument, element by element. A numeric `NA` is the
numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is
the blank value in a character argument and the numeric missing value in
a numeric one; in an argument that takes either type it gives the result
both readings agree on, and fails loud where they differ.

## See also

Other special functions: `sas_fn_band()`, `sas_fn_blshift()`,
`sas_fn_bnot()`, `sas_fn_bor()`, `sas_fn_brshift()`, `sas_fn_bxor()`,
`sas_fn_input()`, `sas_fn_inputc()`, `sas_fn_inputn()`,
`sas_fn_missing()`, `sas_fn_nvalid()`, `sas_fn_prxchange()`,
`sas_fn_prxmatch()`, `sas_fn_prxparse()`, `sas_fn_put()`,
`sas_fn_putc()`, `sas_fn_putn()`

## Examples

``` r
# EXIST() asks the membership source the caller supplies. The member names
# are LIB.MEMBER, upper case.
members <- c("WORK.MYDATA")
sas_fn_exist("mydata", members = members)
#> [1] 1
sas_fn_exist("missing", members = members)
#> [1] 0

# The membership source can also be a function(name, type) returning TRUE/FALSE.
sas_fn_exist("work.mydata", members = function(name, type) name == "WORK.MYDATA")
#> [1] 1
```
