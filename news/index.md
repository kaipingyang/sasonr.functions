# Changelog

## sasonr.functions (development version)

  - Internal: `log_wrap()` joins the internal API for log and condition
    line wrapping (0.0.0.9016).

  - Internal: `fmt_check()` joins the internal API so callers outside
    the package can run the format name, width and registry check
    (0.0.0.9015).

  - Breaking: `sas_descriptor(data)` reads variable and data set
    metadata from `haven_meta` (`sas_var_meta` / `sas_df_meta` or plain
    `haven` SAS metadata classes) and `label` attributes, instead of
    `sasonr.*` and `format.sas` attributes. New `sas_var_meta` and
    `sas_df_meta` S7 classes extend `haven::meta_var_sas` and
    `haven::meta_df_sas` (using haven `>= 2.6.1` so `encoding` is
    inherited). New `sas_set_descriptor()`, `sas_dictionary_columns()`
    and `sas_dictionary_tables()` (0.0.0.9014).

  - Internal: export `chr_buf_kind()`, `check_format_width()` and shared
    `fn_exist_work_members()` (used by DATA step `sas_rt_exist()` and
    PROC SQL), and make `fn_result_type()` fail with a
    `sasonr_syntax_error` on missing first argument type when `len` is
    `"arg"` (version 0.0.0.9013).

  - Internal: `fn_result_type(name, arg_types)` exported on the internal
    API as the shared function return type and length table of
    `expr_type()` and SQL type inference (0.0.0.9013).

  - Internal: descriptor field lookups (`descriptor_value`,
    `descriptor_lookup`) and the variable-level data set option plan
    (`ds_in_plan` with its item helpers) join the internal API from the
    core package (0.0.0.9012).

  - Internal: `sas_settings` (an S7 settings value object with typed
    properties and a validator) and `err_message_lines` and the default
    settings helpers join the internal API from the core package (spec
    29 phase A7).

  - `sas_descriptor` now carries the data set attributes `memlabel` and
    `typemem` and the sort state (`sortedby`, `sort_known`,
    `sort_validated`); `sas_descriptor(data)` reads label and type
    attributes from the data frame. A sort claimed by its
    `sasonr.sortedby` attribute is not validated (`sort_validated` is
    FALSE).

### sasonr.functions 0.0.0.9008

#### Breaking changes

  - `sas_descriptor(data)` returns the descriptor of a data frame:
    labels and formats from the column attributes, lengths from their
    attributes or the defaults (character: the longest value in bytes;
    numeric: 8). The property-wise constructor is internal.

#### Internal

  - `sas_num_literal()` is now `literal_to_num()` and `as_sas_chr()` is
    now `auto_num_to_chr()`: internal exports carry no `sas_` prefix.

### sasonr.functions 0.0.0.9007

  - Documentation: the NEWS entry of 0.0.0.9006 marks its additions as
    internal API.

### sasonr.functions 0.0.0.9006

#### Breaking changes

  - `sas_fn_symget()` and `sas_fn_exist()` take their data explicitly:
    `sas_fn_symget(name, symtab)` reads a named character vector, list
    or environment of macro values; `sas_fn_exist(name, type, members)`
    reads a character vector of `LIB.MEMBER` names or a `function(name,
    type)`.

#### Internal

  - The internal API that sasonr imports gains the descriptor class
    `sas_descriptor` with its `descriptor_*()` helpers, the constant
    conversions (`sas_num_literal()`, `hex_to_str()`,
    `constant_operand()`), the PROC statistics check
    (`proc_stat_check()`) and the stable sort kernel
    (`sort_heap_exact()`, `sort_heap_perm_ranks()`). These are exported
    for sasonr only and are not meant to be called directly.

### sasonr.functions 0.0.0.9002

  - Broader function-layer test coverage for functions, formats and
    rounding.

### sasonr.functions 0.0.0.9001

  - The articles are listed in the Articles menu of the site.

### sasonr.functions 0.0.0.9000

  - First development version of the function layer of sasonr.
  - SAS value semantics and missing values, the `sas_fn_*` functions,
    formats and informats, rounding and user-defined formats.
  - The function, format and feature registries used by the engine,
    strict-mode helpers and the function policy table.
