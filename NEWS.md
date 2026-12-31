# sasonr.functions (development version)

## sasonr.functions 0.0.0.9006

### Breaking changes

* `sas_fn_symget()` and `sas_fn_exist()` take their data explicitly:
  `sas_fn_symget(name, symtab)` reads a named character vector, list or
  environment of macro values; `sas_fn_exist(name, type, members)` reads a
  character vector of `LIB.MEMBER` names or a `function(name, type)`.

### New features

* `sas_descriptor`, the S7 class of the descriptor information of a data set
  (variable names, types, lengths, formats, informats, labels and sort
  information), with the `descriptor_*()` helpers to build, convert and check
  it.
* Conversions of numeric and hexadecimal constants (`sas_num_literal()`,
  `hex_to_str()`) and the constant nodes of expressions
  (`constant_operand()`).
* The PROC statistics registry and its check (`proc_stat_check()`).
* The stable sort kernel used by PROC SORT and PROC SQL
  (`sort_heap_exact()`, `sort_heap_perm_ranks()`).

## sasonr.functions 0.0.0.9002

* Broader function-layer test coverage for functions, formats and rounding.

## sasonr.functions 0.0.0.9001

* The articles are listed in the Articles menu of the site.

## sasonr.functions 0.0.0.9000

* First development version of the function layer of sasonr.
* SAS value semantics and missing values, the `sas_fn_*` functions, formats
  and informats, rounding and user-defined formats.
* The function, format and feature registries used by the engine, strict-mode
  helpers and the function policy table.
