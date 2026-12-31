# sasonr.functions (development version)

## sasonr.functions 0.0.0.9007

* Documentation: the NEWS entry of 0.0.0.9006 marks its additions as internal API.

## sasonr.functions 0.0.0.9006

### Breaking changes

* `sas_fn_symget()` and `sas_fn_exist()` take their data explicitly:
  `sas_fn_symget(name, symtab)` reads a named character vector, list or
  environment of macro values; `sas_fn_exist(name, type, members)` reads a
  character vector of `LIB.MEMBER` names or a `function(name, type)`.

### Internal

* The internal API that sasonr imports gains the descriptor class
  `sas_descriptor` with its `descriptor_*()` helpers, the constant
  conversions (`sas_num_literal()`, `hex_to_str()`, `constant_operand()`), the
  PROC statistics check (`proc_stat_check()`) and the stable sort kernel
  (`sort_heap_exact()`, `sort_heap_perm_ranks()`). These are exported for
  sasonr only and are not meant to be called directly.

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
