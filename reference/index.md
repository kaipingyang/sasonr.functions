# Package index

## SAS functions, formats and informats

One R function per SAS function; each page gives the SAS syntax and the
differences from base R.

### Character

<!-- end list -->

  - `sas_fn_anyalnum` :
    
    SAS `ANYALNUM(string <, start>)`

  - `sas_fn_anyalpha` :
    
    SAS `ANYALPHA(string <, start>)`

  - `sas_fn_anydigit` :
    
    SAS `ANYDIGIT(string <, start>)`

  - `sas_fn_anylower` :
    
    SAS `ANYLOWER(string <, start>)`

  - `sas_fn_anyprint` :
    
    SAS `ANYPRINT(string <, start>)`

  - `sas_fn_anypunct` :
    
    SAS `ANYPUNCT(string <, start>)`

  - `sas_fn_anyspace` :
    
    SAS `ANYSPACE(string <, start>)`

  - `sas_fn_anyupper` :
    
    SAS `ANYUPPER(string <, start>)`

  - `sas_fn_byte` :
    
    SAS `BYTE(n)`

  - `sas_fn_cat` :
    
    SAS `CAT(item-1 <, ..., item-n>)`

  - `sas_fn_cats` :
    
    SAS `CATS(item-1 <, ..., item-n>)`

  - `sas_fn_catt` :
    
    SAS `CATT(item-1 <, ..., item-n>)`

  - `sas_fn_catx` :
    
    SAS `CATX(delimiter, item-1 <, ..., item-n>)`

  - `sas_fn_char` :
    
    SAS `CHAR(string, position)`

  - `sas_fn_choosec` :
    
    SAS `CHOOSEC(index, value-1 <, ..., value-n>)`

  - `sas_fn_coalescec` :
    
    SAS `COALESCEC(argument-1 <, ..., argument-n>)`

  - `sas_fn_collate` :
    
    SAS `COLLATE(start-position <, end-position> | <, , length>)`

  - `sas_fn_compare` :
    
    SAS `COMPARE(string-1, string-2 <, modifiers>)`

  - `sas_fn_compbl` :
    
    SAS `COMPBL(source)`

  - `sas_fn_compress` :
    
    SAS `COMPRESS(source <, characters> <, modifiers>)`

  - `sas_fn_count` :
    
    SAS `COUNT(string, substring <, modifiers>)`

  - `sas_fn_countc` :
    
    SAS `COUNTC(string, characters <, modifiers>)`

  - `sas_fn_countw` :
    
    SAS `COUNTW(string <, delimiters> <, modifiers>)`

  - `sas_fn_dequote` :
    
    SAS `DEQUOTE(string)`

  - `sas_fn_find` :
    
    SAS `FIND(string, substring <, modifiers> <, start>)`

  - `sas_fn_findc` :
    
    SAS `FINDC(string <, characters> <, modifiers> <, start>)`

  - `sas_fn_findw` :
    
    SAS `FINDW(string, word <, delimiters> <, modifiers> <, start>)`

  - `sas_fn_first` :
    
    SAS `FIRST(string)`

  - `sas_fn_ifc` :
    
    SAS `IFC(condition, true, false <, missing>)`

  - `sas_fn_index` :
    
    SAS `INDEX(source, excerpt)`

  - `sas_fn_indexc` :
    
    SAS `INDEXC(source, excerpt-1 <, ..., excerpt-n>)`

  - `sas_fn_indexw` :
    
    SAS `INDEXW(source, excerpt <, delimiters>)`

  - `sas_fn_klength` :
    
    SAS `KLENGTH(string)`

  - `sas_fn_ksubstr` :
    
    SAS `KSUBSTR(string, position <, length>)`

  - `sas_fn_left` :
    
    SAS `LEFT(string)`

  - `sas_fn_length` :
    
    SAS `LENGTH(string)`

  - `sas_fn_lengthc` :
    
    SAS `LENGTHC(string)`

  - `sas_fn_lengthm` :
    
    SAS `LENGTHM(string)`

  - `sas_fn_lengthn` :
    
    SAS `LENGTHN(string)`

  - `sas_fn_lowcase` :
    
    SAS `LOWCASE(argument)`

  - `sas_fn_notalnum` :
    
    SAS `NOTALNUM(string <, start>)`

  - `sas_fn_notalpha` :
    
    SAS `NOTALPHA(string <, start>)`

  - `sas_fn_notdigit` :
    
    SAS `NOTDIGIT(string <, start>)`

  - `sas_fn_notlower` :
    
    SAS `NOTLOWER(string <, start>)`

  - `sas_fn_notprint` :
    
    SAS `NOTPRINT(string <, start>)`

  - `sas_fn_notpunct` :
    
    SAS `NOTPUNCT(string <, start>)`

  - `sas_fn_notspace` :
    
    SAS `NOTSPACE(string <, start>)`

  - `sas_fn_notupper` :
    
    SAS `NOTUPPER(string <, start>)`

  - `sas_fn_propcase` :
    
    SAS `PROPCASE(argument <, delimiters>)`

  - `sas_fn_quote` :
    
    SAS `QUOTE(argument <, character>)`

  - `sas_fn_rank` :
    
    SAS `RANK(x)`

  - `sas_fn_repeat` :
    
    SAS `REPEAT(argument, n)`

  - `sas_fn_reverse` :
    
    SAS `REVERSE(argument)`

  - `sas_fn_right` :
    
    SAS `RIGHT(argument)`

  - `sas_fn_scan` :
    
    SAS `SCAN(string, count <, character-list <, modifiers>>)`

  - `sas_fn_strip` :
    
    SAS `STRIP(string)`

  - `` `sas_fn_substr<-`() `` :
    
    SAS `SUBSTR(string, position <, length>)`

  - `sas_fn_substrn` :
    
    SAS `SUBSTRN(string, position <, length>)`

  - `sas_fn_translate` :
    
    SAS `TRANSLATE(source, to-1, from-1 <, ..., to-n, from-n>)`

  - `sas_fn_transtrn` :
    
    SAS `TRANSTRN(source, target, replacement)`

  - `sas_fn_tranwrd` :
    
    SAS `TRANWRD(source, target, replacement)`

  - `sas_fn_trim` :
    
    SAS `TRIM(argument)`

  - `sas_fn_trimn` :
    
    SAS `TRIMN(argument)`

  - `sas_fn_upcase` :
    
    SAS `UPCASE(argument)`

  - `sas_fn_verify` :
    
    SAS `VERIFY(source, excerpt-1 <, ..., excerpt-n>)`

  - `sas_fn_whichc` :
    
    SAS `WHICHC(string, value-1 <, ..., value-n>)`

### Numeric, truncation and rounding

<!-- end list -->

  - `sas_fn_abs` :
    
    SAS `ABS(argument)`

  - `sas_fn_arcos` :
    
    SAS `ARCOS(argument)`

  - `sas_fn_arsin` :
    
    SAS `ARSIN(argument)`

  - `sas_fn_atan` :
    
    SAS `ATAN(argument)`

  - `sas_fn_atan2` :
    
    SAS `ATAN2(argument-1, argument-2)`

  - `sas_fn_beta` :
    
    SAS `BETA(a, b)`

  - `sas_fn_ceil` :
    
    SAS `CEIL(argument)`

  - `sas_fn_ceilz` :
    
    SAS `CEILZ(argument)`

  - `sas_fn_choosen` :
    
    SAS `CHOOSEN(index, value-1 <, ..., value-n>)`

  - `sas_fn_coalesce` :
    
    SAS `COALESCE(argument-1 <, ..., argument-n>)`

  - `sas_fn_comb` :
    
    SAS `COMB(n, r)`

  - `sas_fn_constant` :
    
    SAS `CONSTANT(constant <, parameter>)`

  - `sas_fn_cos` :
    
    SAS `COS(argument)`

  - `sas_fn_cosh` :
    
    SAS `COSH(argument)`

  - `sas_fn_divide` :
    
    SAS `DIVIDE(x, y)`

  - `sas_fn_exp` :
    
    SAS `EXP(argument)`

  - `sas_fn_fact` :
    
    SAS `FACT(n)`

  - `sas_fn_floor` :
    
    SAS `FLOOR(argument)`

  - `sas_fn_floorz` :
    
    SAS `FLOORZ(argument)`

  - `sas_fn_gamma` :
    
    SAS `GAMMA(argument)`

  - `sas_fn_gcd` :
    
    SAS `GCD(x-1 <, ..., x-n>)`

  - `sas_fn_ifn` :
    
    SAS `IFN(condition, true, false <, missing>)`

  - `sas_fn_int` :
    
    SAS `INT(argument)`

  - `sas_fn_intz` :
    
    SAS `INTZ(argument)`

  - `sas_fn_lcm` :
    
    SAS `LCM(x-1 <, ..., x-n>)`

  - `sas_fn_lgamma` :
    
    SAS `LGAMMA(argument)`

  - `sas_fn_log` :
    
    SAS `LOG(argument)`

  - `sas_fn_log10` :
    
    SAS `LOG10(argument)`

  - `sas_fn_log2` :
    
    SAS `LOG2(argument)`

  - `sas_fn_logbeta` :
    
    SAS `LOGBETA(a, b)`

  - `sas_fn_mod` :
    
    SAS `MOD(dividend, divisor)`

  - `sas_fn_modz` :
    
    SAS `MODZ(dividend, divisor)`

  - `sas_fn_perm` :
    
    SAS `PERM(n <, r>)`

  - `sas_fn_round` :
    
    SAS `ROUND(argument <, rounding-unit>)`

  - `sas_fn_rounde` :
    
    SAS `ROUNDE(argument <, rounding-unit>)`

  - `sas_fn_roundz` :
    
    SAS `ROUNDZ(argument <, rounding-unit>)`

  - `sas_fn_sign` :
    
    SAS `SIGN(argument)`

  - `sas_fn_sin` :
    
    SAS `SIN(argument)`

  - `sas_fn_sinh` :
    
    SAS `SINH(argument)`

  - `sas_fn_sqrt` :
    
    SAS `SQRT(argument)`

  - `sas_fn_tan` :
    
    SAS `TAN(argument)`

  - `sas_fn_tanh` :
    
    SAS `TANH(argument)`

  - `sas_fn_whichn` :
    
    SAS `WHICHN(argument, value-1 <, ..., value-n>)`

### Descriptive statistics

<!-- end list -->

  - `sas_fn_cmiss` :
    
    SAS `CMISS(argument-1 <, ..., argument-n>)`

  - `sas_fn_css` :
    
    SAS `CSS(argument-1 <, ..., argument-n>)`

  - `sas_fn_cv` :
    
    SAS `CV(argument-1 <, ..., argument-n>)`

  - `sas_fn_geomean` :
    
    SAS `GEOMEAN(argument-1 <, ..., argument-n>)`

  - `sas_fn_harmean` :
    
    SAS `HARMEAN(argument-1 <, ..., argument-n>)`

  - `sas_fn_kurtosis` :
    
    SAS `KURTOSIS(argument-1, ..., argument-n)`

  - `sas_fn_largest` :
    
    SAS `LARGEST(k, value-1 <, ..., value-n>)`

  - `sas_fn_max` :
    
    SAS `MAX(argument-1 <, ..., argument-n>)`

  - `sas_fn_mean` :
    
    SAS `MEAN(argument-1 <, ..., argument-n>)`

  - `sas_fn_median` :
    
    SAS `MEDIAN(value-1 <, ..., value-n>)`

  - `sas_fn_min` :
    
    SAS `MIN(argument-1 <, ..., argument-n>)`

  - `sas_fn_n` :
    
    SAS `N(argument-1 <, ..., argument-n>)`

  - `sas_fn_nmiss` :
    
    SAS `NMISS(argument-1 <, ..., argument-n>)`

  - `sas_fn_ordinal` :
    
    SAS `ORDINAL(k, argument-1 <, ..., argument-n>)`

  - `sas_fn_pctl` :
    
    SAS `PCTL(percentage, value-1 <, ..., value-n>)`

  - `sas_fn_range` :
    
    SAS `RANGE(argument-1 <, ..., argument-n>)`

  - `sas_fn_skewness` :
    
    SAS `SKEWNESS(argument-1, argument-2, argument-3 <, ...,
    argument-n>)`

  - `sas_fn_smallest` :
    
    SAS `SMALLEST(k, value-1 <, ..., value-n>)`

  - `sas_fn_std` :
    
    SAS `STD(argument-1, argument-2 <, ..., argument-n>)`

  - `sas_fn_stderr` :
    
    SAS `STDERR(argument-1, argument-2 <, ..., argument-n>)`

  - `sas_fn_sum` :
    
    SAS `SUM(argument-1 <, ..., argument-n>)`

  - `sas_fn_uss` :
    
    SAS `USS(argument-1 <, ..., argument-n>)`

  - `sas_fn_var` :
    
    SAS `VAR(argument-1, argument-2 <, ..., argument-n>)`

### Probability and distributions

<!-- end list -->

  - `sas_fn_cdf` :
    
    SAS `CDF(distribution, quantile <, parameters>)`

  - `sas_fn_cinv` :
    
    SAS `CINV(p, df <, nc>)`

  - `sas_fn_finv` :
    
    SAS `FINV(p, ndf, ddf <, nc>)`

  - `sas_fn_logcdf` :
    
    SAS `LOGCDF(distribution, quantile <, parameters>)`

  - `sas_fn_logpdf` :
    
    SAS `LOGPDF(distribution, quantile <, parameters>)`

  - `sas_fn_logsdf` :
    
    SAS `LOGSDF(distribution, quantile <, parameters>)`

  - `sas_fn_pdf` :
    
    SAS `PDF(distribution, quantile <, parameters>)`

  - `sas_fn_poisson` :
    
    SAS `POISSON(m, n)`

  - `sas_fn_probbnml` :
    
    SAS `PROBBNML(p, n, m)`

  - `sas_fn_probchi` :
    
    SAS `PROBCHI(x, df <, nc>)`

  - `sas_fn_probf` :
    
    SAS `PROBF(x, ndf, ddf <, nc>)`

  - `sas_fn_probit` :
    
    SAS `PROBIT(p)`

  - `sas_fn_probnorm` :
    
    SAS `PROBNORM(x)`

  - `sas_fn_probt` :
    
    SAS `PROBT(x, df <, nc>)`

  - `sas_fn_quantile` :
    
    SAS `QUANTILE(distribution, probability <, parameters>)`

  - `sas_fn_sdf` :
    
    SAS `SDF(distribution, quantile <, parameters>)`

  - `sas_fn_tinv` :
    
    SAS `TINV(p, df <, nc>)`

### Date and time

<!-- end list -->

  - `sas_fn_datdif` :
    
    SAS `DATDIF(sdate, edate, basis)`

  - `sas_fn_date` :
    
    SAS `DATE()`

  - `sas_fn_datejul` :
    
    SAS `DATEJUL(julian-date)`

  - `sas_fn_datepart` :
    
    SAS `DATEPART(datetime)`

  - `sas_fn_datetime` :
    
    SAS `DATETIME()`

  - `sas_fn_day` :
    
    SAS `DAY(date)`

  - `sas_fn_dhms` :
    
    SAS `DHMS(date, hour, minute, second)`

  - `sas_fn_hms` :
    
    SAS `HMS(hour, minute, second)`

  - `sas_fn_hour` :
    
    SAS `HOUR(time | datetime)`

  - `sas_fn_intck` :
    
    SAS `INTCK(interval, start, end <, method>)`

  - `sas_fn_intnx` :
    
    SAS `INTNX(interval, start, increment <, alignment>)`

  - `sas_fn_juldate` :
    
    SAS `JULDATE(date)`

  - `sas_fn_juldate7` :
    
    SAS `JULDATE7(date)`

  - `sas_fn_mdy` :
    
    SAS `MDY(month, day, year)`

  - `sas_fn_minute` :
    
    SAS `MINUTE(time | datetime)`

  - `sas_fn_month` :
    
    SAS `MONTH(date)`

  - `sas_fn_qtr` :
    
    SAS `QTR(date)`

  - `sas_fn_second` :
    
    SAS `SECOND(time | datetime)`

  - `sas_fn_time` :
    
    SAS `TIME()`

  - `sas_fn_timepart` :
    
    SAS `TIMEPART(datetime)`

  - `sas_fn_today` :
    
    SAS `TODAY()`

  - `sas_fn_week` :
    
    SAS `WEEK(<date <, descriptor>>)`

  - `sas_fn_weekday` :
    
    SAS `WEEKDAY(date)`

  - `sas_fn_year` :
    
    SAS `YEAR(date)`

  - `sas_fn_yrdif` :
    
    SAS `YRDIF(sdate, edate <, basis>)`

### Special (PRX, bitwise, MISSING)

<!-- end list -->

  - `sas_fn_band` :
    
    SAS `BAND(argument-1, argument-2)`

  - `sas_fn_blshift` :
    
    SAS `BLSHIFT(argument-1, argument-2)`

  - `sas_fn_bnot` :
    
    SAS `BNOT(argument)`

  - `sas_fn_bor` :
    
    SAS `BOR(argument-1, argument-2)`

  - `sas_fn_brshift` :
    
    SAS `BRSHIFT(argument-1, argument-2)`

  - `sas_fn_bxor` :
    
    SAS `BXOR(argument-1, argument-2)`

  - `sas_fn_missing` :
    
    SAS `MISSING(numeric-expression | character-expression)`

  - `sas_fn_nvalid` :
    
    SAS `NVALID(string <, validvarname>)`

  - `sas_fn_prxchange` :
    
    SAS `PRXCHANGE(perl-regular-expression, times, source)`

  - `sas_fn_prxmatch` :
    
    SAS `PRXMATCH(regular-expression-id | perl-regular-expression,
    source)`

  - `sas_fn_prxparse` :
    
    SAS `PRXPARSE(perl-regular-expression)`

  - `sas_call_sortn()` `sas_call_sortc()` `sas_call_missing()` : CALL
    SORTN / SORTC / MISSING on whole columns

### Macro variables and files

<!-- end list -->

  - `sas_fn_symget` :
    
    SAS `SYMGET(argument)`

  - `sas_fn_exist` :
    
    SAS `EXIST(member-name <, member-type>)`

### Formats and informats

<!-- end list -->

  - `sas_fmt()` : Format object for a format or informat name

  - `sas_fn_put` :
    
    SAS `PUT(source, format.)`

  - `sas_fn_putc` :
    
    SAS `PUTC(source, format <, w>)`

  - `sas_fn_putn` :
    
    SAS `PUTN(source, format <, w <, d>>)`

  - `sas_fn_input` :
    
    SAS `INPUT(source, <? | ??> informat.)`

  - `sas_fn_inputc` :
    
    SAS `INPUTC(source, informat <, w>)`

  - `sas_fn_inputn` :
    
    SAS `INPUTN(source, informat <, w <, d>>)`

## Operators and values

<!-- end list -->

  - `sas_na()` : SAS missing-value literal
  - `sas_eq()` `sas_ne()` `sas_lt()` `sas_le()` `sas_gt()` `sas_ge()` :
    SAS comparison operators
  - `sas_in()` `sas_between()` : SAS IN and BETWEEN-AND operators
  - `sas_true()` `sas_not()` `sas_and()` `sas_or()` : SAS logical
    operators and truth values
  - `sas_add()` `sas_sub()` `sas_mul()` `sas_div()` `sas_pow()`
    `sas_neg()` : SAS arithmetic operators
  - `sas_concat()` `sas_max_op()` `sas_min_op()` : SAS concatenation,
    MIN and MAX operators
  - `sas_as_char()` : The value of a character variable of a given
    length

## Data set descriptors

<!-- end list -->

  - `sas_descriptor()` : Data set descriptor
  - `sas_set_descriptor()` : Write descriptor metadata onto a data frame
  - `sas_var_meta()` : SAS variable metadata class
  - `sas_df_meta()` : SAS data frame metadata class
  - `sas_dictionary_columns()` : Dictionary column rows from data frames
    or descriptors
  - `sas_dictionary_tables()` : Dictionary table rows from data frames
    or descriptors

## IF-THEN/ELSE, BY groups, RETAIN and LAG

<!-- end list -->

  - `sas_if_else()` `sas_select()` : IF-THEN/ELSE and SELECT groups that
    run each branch only on its rows
  - `sas_first()` `sas_last()` : FIRST. and LAST. flags of BY groups
  - `sas_retain()` : A RETAIN variable carried forward over the rows
  - `sas_fn_lag()` `sas_fn_dif()` : LAG and DIF over a whole vector
  - `sas_cumsum()` : Running total of a sum statement

## Arrays and DO loops

<!-- end list -->

  - `sas_array()` `` `[`(<sas_array>) `` : SAS array

## Strict mode

<!-- end list -->

  - `sasonr_strict` `sasonr.strict` `sasonr.precision` : Strict mode:
    approximate and unsupported features fail loud

## Function calls

<!-- end list -->

  - `fn_call()` : Call a SAS function with SAS's handling of missing and
    invalid arguments

## Internal

<!-- end list -->

  - `sas_cmp()` : Three-way SAS comparison (missing sorts lowest)

  - `sas_feature_registry()` : Feature registry (functions, formats and
    informats) with the status of each feature

  - `sas_fmt_apply()` : Apply a SAS format to values

  - `sas_informat_read()` : Read text with an informat (one value)

  - `sas_miss_code()` : Rank of SAS missing values

  - `sas_parse_dt_literal()` : Convert a date/time/datetime literal body
    to its SAS numeric value

  - `sas_proc_stat_registry()` : PROC statistics registry

  - `sas_rt_chain()` :
    
    Comparison chain `a < b < c`: every operand is evaluated once

  - `sas_rt_chr_arg()` : Check a character argument of a SAS function
    for bytes outside ASCII

  - `sas_rt_cumsum()` :
    
    Running total for a vectorised sum statement (`n + x;`)

  - `sas_rt_cvt_c2n` : Runtime helper: Implicit character-to-numeric
    conversion of a function argument.

  - `sas_rt_cvt_n2c` : Runtime helper: Implicit numeric-to-character
    conversion of a function argument.

  - `sas_rt_dif()` : DIF for row-wise code

  - `sas_rt_lag()` : LAG queue for row-wise (L3) code; one queue per
    call site

  - `sas_rt_num()` : Normalise an arithmetic result: special missing
    values and overflow (infinite results) become the ordinary missing
    value; each overflow is a data error ("A number has become too
    large").

  - `sas_rt_recur_add()` :
    
    A retained running value over the rows: `t = t + e;`

  - `sas_rt_runs()` : Run numbers of a FIRST. flag (the groups of
    collapse::fcumsum())

  - `sas_rt_sum_incr()` : Increments of a sum statement for
    collapse::fcumsum()

  - `sas_rt_sum_total()` : The running total of a vectorised sum
    statement, checked

  - `sasonr.functions-internal-api` `.fn_sink` `.fn_state`
    `STD_CUT_KEEP` `abort_subnormal` `ascii_lower` `ascii_upper`
    `fn_result_type` `chr_buf_kind` `check_format_width`
    `fn_exist_work_members` `descriptor_lookup` `descriptor_value`
    `ds_in_plan` `resolve_ds_items` `ds_item_text`
    `expand_numbered_range` `err_message_lines` `log_wrap`
    `sas_settings` `settings_default_center` `settings_default_formdlim`
    `settings_default_titles` `auto_num_to_chr` `best_values`
    `bits_identical` `by_keys_change` `case_col` `case_scope`
    `char_fmt_names` `char_informats` `char_pad_ascii` `char_value`
    `chars_of` `chr_any_wide` `chr_blank_na` `chr_bytes` `chr_bytes_set`
    `chr_distinct` `chr_distinct_map` `chr_rtrim` `chr_rtrim_cols`
    `chr_wide` `chr_wide_data_fns` `chr_wide_gate` `chr_wide_ok_fns`
    `class_chars` `cond_arg_names` `cond_helper_names` `cond_keeps`
    `construct_fns` `display_fixed` `display_round_text`
    `display_round_v` `constant_operand` `eft_two_prod` `eft_two_sum`
    `err_fns` `feature_check` `feature_contexts` `feature_gated`
    `feature_precision` `feature_status` `feature_status_text`
    `fixed_body` `fma_bad` `fma_raw` `fmt17` `fmt_base_name`
    `fmt_catalog` `fmt_check` `fmt_d` `fmt_d_column` `fmt_known`
    `fmt_pvalue` `fmt_registry_name` `fmt_spec` `fmt_width`
    `fn_arg_types` `fn_dd_map` `fn_dd_restore` `fn_dd_state`
    `fn_layer_fmt_parse` `fn_layer_impl` `fn_layer_info` `fn_layer_ok`
    `fn_max_exact` `fn_message_body` `fn_message_record`
    `fn_message_require_at` `fn_policy` `fn_r_name` `fn_register`
    `fn_sink_use` `fn_table` `has_subnormal` `haven_tagged_missing`
    `infmt_default_w` `fn_sashelp_has` `hex_to_str` `infmt_known`
    `interval_narrow` `interval_or_fail` `just_right` `just_right_each`
    `key_change` `miss_label` `miss_text` `note_math`
    `num_fmt_width_range` `num_informats` `op_arith` `op_div` `op_neg`
    `op_pow` `precision_level` `precision_option` `putn_check`
    `putn_spec` `raise_first` `read_char_field` `read_std_num`
    `recycled_n` `registry_arg_counts` `registry_arg_types`
    `registry_arg_types_raw` `registry_cache` `registry_defw`
    `registry_row` `same_value` `sas_double_min` `sas_is_missing`
    `sas_known_format` `sas_known_function` `sas_missing_vec`
    `sas_order` `literal_to_num` `scan_default_dlm` `src_utf8`
    `stats_finite_check` `stats_fma_range_ok` `stats_moments`
    `stats_order_free` `stats_order_free_grouped` `stats_seq_sum`
    `stats_sql_moment` `stats_sql_moment_grouped` `strict_gate`
    `strip_both` `text_pad_left` `text_pad_right` `truth` `unit_decimal`
    `user_fmt` `var_info_fns` `with_fmt_catalog` `work_stage`
    `work_view_names` `call_sort_cells` `proc_stat_check`
    `sort_heap_exact` `sort_heap_perm_ranks` `sort_heap_small_max`
    `descriptor_abort` `descriptor_assert` `descriptor_default`
    `descriptor_from_df` `descriptor_from_meta` `descriptor_known`
    `descriptor_meta` `new_descriptor` : Internal function-layer API
    used by sasonr

  - `signal_error()` `resignal()` `sasonr_abort()` `abort_unsupported()`
    `abort_unsupported_construct()` `abort_syntax()` `abort_runtime()`
    `` `%||%` `` `split_trailing_digits()` `` `%|NA|%` ``
    `pkg_installed()` `env_append()` : Internal helpers shared with
    sasonr

  - `sasonr.functions` `sasonr.functions-package` : sasonr.functions:
    SAS Value Semantics and Functions for 'sasonr'
