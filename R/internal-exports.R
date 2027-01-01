# The internal function-layer API imported by sasonr (split step 2).
# Every name below is an alias of this topic, which carries
# @keywords internal; no internal export is documented on a public topic.
#
#' Internal function-layer API used by sasonr
#'
#' These internal functions and objects are exported only because the
#' core package imports them. They are not a stable user interface.
#'
#' @name sasonr.functions-internal-api
#' @aliases .fn_sink .fn_state STD_CUT_KEEP abort_subnormal ascii_lower ascii_upper
#' @aliases fn_result_type
#' @aliases chr_buf_kind check_format_width fn_exist_work_members
#' @aliases descriptor_lookup descriptor_value ds_in_plan resolve_ds_items ds_item_text expand_numbered_range
#' @aliases err_message_lines log_wrap sas_settings
#' @aliases settings_default_center settings_default_formdlim settings_default_titles
#' @aliases auto_num_to_chr
#' @aliases best_values bits_identical by_keys_change case_col case_scope char_fmt_names
#' @aliases char_informats char_pad_ascii char_value chars_of chr_any_wide chr_blank_na
#' @aliases chr_bytes chr_bytes_set chr_distinct chr_distinct_map chr_rtrim chr_rtrim_cols
#' @aliases chr_wide chr_wide_data_fns chr_wide_gate chr_wide_ok_fns class_chars cond_arg_names
#' @aliases cond_helper_names cond_keeps construct_fns display_fixed display_round_text display_round_v
#' @aliases constant_operand
#' @aliases eft_two_prod eft_two_sum err_fns feature_check feature_contexts feature_gated
#' @aliases feature_precision feature_status feature_status_text fixed_body fma_bad fma_raw
#' @aliases fmt17 fmt_base_name fmt_catalog fmt_check fmt_d fmt_d_column fmt_known
#' @aliases fmt_pvalue fmt_registry_name fmt_spec fmt_width fn_arg_types fn_dd_map
#' @aliases fn_dd_restore fn_dd_state fn_layer_fmt_parse fn_layer_impl fn_layer_info fn_layer_ok
#' @aliases fn_max_exact fn_message_body fn_message_record fn_message_require_at fn_policy fn_r_name
#' @aliases fn_register fn_sink_use fn_table has_subnormal haven_tagged_missing infmt_default_w
#' @aliases fn_sashelp_has
#' @aliases hex_to_str
#' @aliases infmt_known interval_narrow interval_or_fail just_right just_right_each key_change
#' @aliases miss_label miss_text note_math num_fmt_width_range num_informats op_arith
#' @aliases op_div op_neg op_pow precision_level precision_option putn_check
#' @aliases putn_spec raise_first read_char_field read_std_num recycled_n registry_arg_counts
#' @aliases registry_arg_types registry_arg_types_raw registry_cache registry_defw registry_row same_value
#' @aliases sas_double_min sas_is_missing sas_known_format sas_known_function sas_missing_vec sas_order
#' @aliases literal_to_num
#' @aliases scan_default_dlm src_utf8 stats_finite_check stats_fma_range_ok stats_moments stats_order_free
#' @aliases stats_order_free_grouped stats_seq_sum stats_sql_moment stats_sql_moment_grouped strict_gate strip_both
#' @aliases text_pad_left text_pad_right truth unit_decimal user_fmt var_info_fns
#' @aliases with_fmt_catalog work_stage
#' @aliases work_view_names
#' @aliases call_sort_cells
#' @aliases proc_stat_check sort_heap_exact sort_heap_perm_ranks sort_heap_small_max
#' @aliases descriptor_abort descriptor_assert descriptor_default descriptor_from_df
#' @aliases descriptor_from_meta descriptor_known descriptor_meta new_descriptor
#' @keywords internal
#' @export descriptor_lookup
#' @export descriptor_value
#' @export ds_in_plan
#' @export resolve_ds_items
#' @export ds_item_text
#' @export expand_numbered_range
#' @export fn_result_type
NULL

#' @export call_sort_cells
#' @export .fn_sink
#' @export .fn_state
#' @export STD_CUT_KEEP
#' @export abort_subnormal
#' @export ascii_lower
#' @export ascii_upper
#' @export auto_num_to_chr
#' @export best_values
#' @export bits_identical
#' @export by_keys_change
#' @export case_col
#' @export case_scope
#' @export char_fmt_names
#' @export char_informats
#' @export char_pad_ascii
#' @export char_value
#' @export chars_of
#' @export chr_any_wide
#' @export chr_blank_na
#' @export chr_bytes
#' @export chr_bytes_set
#' @export chr_distinct
#' @export chr_distinct_map
#' @export chr_rtrim
#' @export chr_rtrim_cols
#' @export chr_wide
#' @export chr_wide_data_fns
#' @export chr_wide_gate
#' @export chr_wide_ok_fns
#' @export class_chars
#' @export cond_arg_names
#' @export cond_helper_names
#' @export cond_keeps
#' @export construct_fns
#' @export display_fixed
#' @export display_round_text
#' @export display_round_v
#' @export constant_operand
#' @export eft_two_prod
#' @export eft_two_sum
#' @export err_fns
#' @export feature_check
#' @export feature_contexts
#' @export feature_gated
#' @export feature_precision
#' @export feature_status
#' @export feature_status_text
#' @export fixed_body
#' @export fma_bad
#' @export fma_raw
#' @export fmt17
#' @export fmt_base_name
#' @export fmt_catalog
#' @export fmt_check
#' @export fmt_d
#' @export fmt_d_column
#' @export fmt_known
#' @export fmt_pvalue
#' @export fmt_registry_name
#' @export fmt_spec
#' @export fmt_width
#' @export fn_arg_types
#' @export fn_dd_map
#' @export fn_dd_restore
#' @export fn_dd_state
#' @export fn_layer_fmt_parse
#' @export fn_layer_impl
#' @export fn_layer_info
#' @export fn_layer_ok
#' @export fn_max_exact
#' @export fn_message_body
#' @export fn_message_record
#' @export fn_message_require_at
#' @export fn_policy
#' @export fn_r_name
#' @export fn_register
#' @export fn_sink_use
#' @export fn_table
#' @export fn_sashelp_has
#' @export has_subnormal
#' @export hex_to_str
#' @export haven_tagged_missing
#' @export infmt_default_w
#' @export infmt_known
#' @export interval_narrow
#' @export interval_or_fail
#' @export just_right
#' @export just_right_each
#' @export key_change
#' @export miss_label
#' @export miss_text
#' @export note_math
#' @export num_fmt_width_range
#' @export num_informats
#' @export op_arith
#' @export op_div
#' @export op_neg
#' @export op_pow
#' @export precision_level
#' @export precision_option
#' @export putn_check
#' @export putn_spec
#' @export raise_first
#' @export read_char_field
#' @export read_std_num
#' @export recycled_n
#' @export registry_arg_counts
#' @export registry_arg_types
#' @export registry_arg_types_raw
#' @export registry_cache
#' @export registry_defw
#' @export registry_row
#' @export same_value
#' @export sas_cmp
#' @export sas_double_min
#' @export sas_feature_registry
#' @export sas_fmt_apply
#' @export sas_informat_read
#' @export sas_is_missing
#' @export sas_known_format
#' @export sas_known_function
#' @export sas_miss_code
#' @export sas_missing_vec
#' @export sas_order
#' @export literal_to_num
#' @export sas_parse_dt_literal
#' @export sas_rt_chr_arg
#' @export scan_default_dlm
#' @export src_utf8
#' @export stats_finite_check
#' @export stats_fma_range_ok
#' @export stats_moments
#' @export stats_order_free
#' @export stats_order_free_grouped
#' @export stats_seq_sum
#' @export stats_sql_moment
#' @export stats_sql_moment_grouped
#' @export strict_gate
#' @export strip_both
#' @export text_pad_left
#' @export text_pad_right
#' @export truth
#' @export unit_decimal
#' @export user_fmt
#' @export var_info_fns
#' @export with_fmt_catalog
#' @export work_stage
#' @export work_view_names
#' @export proc_stat_check
#' @export sort_heap_exact
#' @export sort_heap_perm_ranks
#' @export sort_heap_small_max
#' @export descriptor_abort
#' @export descriptor_assert
#' @export descriptor_default
#' @export descriptor_from_df
#' @export descriptor_from_meta
#' @export descriptor_known
#' @export descriptor_meta
#' @export new_descriptor
#' @export err_message_lines
#' @export log_wrap
#' @export sas_settings
#' @export settings_default_center
#' @export settings_default_titles
#' @export settings_default_formdlim
#' @export chr_buf_kind
#' @export check_format_width
#' @export fn_exist_work_members
NULL
