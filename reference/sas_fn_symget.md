# SAS `SYMGET(argument)`

Value of a macro variable at run time. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - name:
    
    Character name of the macro variable, not case sensitive; trailing
    blanks are ignored. A blank or invalid name gives a blank result
    with a note in the log.

  - symtab:
    
    Macro variable values: a named character vector, a list or an
    environment. The caller resolves the scope (local before global);
    the names may be any case.

  - .at:
    
    Source position `c(line, column)` of the call, used in log NOTEs.
    Set by translated code; leave `NULL` when writing code by hand.

## Value

A vector with one result per element (arguments are recycled), as the
SAS function returns per observation.

## Differences from R

Reads macro variable values the caller supplies; the caller resolves the
scope.

## Character NA

A character `NA` counts as the blank value `" "`: sasonr has no
character missing value apart from blank, so `NA_character_` gives the
result of a blank argument, element by element. A numeric `NA` is the
numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is
the blank value in a character argument and the numeric missing value in
a numeric one; in an argument that takes either type it gives the result
both readings agree on, and fails loud where they differ.

## Examples

``` r
# SYMGET: each call is explained above it and followed by its result

# SYMGET returns the value of the macro variable mv, supplied by the caller.
sas_fn_symget("mv", c(mv = "hello")) # symget('mv') = "hello"
#> [1] "hello"

# Macro variable names are not case sensitive.
sas_fn_symget("MV", list(mv = "hello")) # symget('MV') = "hello"
#> [1] "hello"

# The caller resolves the scope: an environment of values works as well.
values <- new.env(parent = emptyenv())
values$mv <- "hello"
sas_fn_symget("mv", values) # symget('mv') = "hello"
#> [1] "hello"

# A name with a leading blank is invalid, so the result is blank (with a note
# in the log).
sas_fn_symget(" mv ", c(mv = "hello")) # symget(' mv ') = ""
#> Warning: Invalid argument to function SYMGET(' mv ').
#> [1] ""
```
