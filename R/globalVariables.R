# Column names evaluated in data frames and imports for the package.

utils::globalVariables(
  c("config", "messages", "config_label",
    "message_label", "repetition",
    ".param_name_sweep", ".param_value_sweep",
    "user_prompt", "system_prompt",
    "user_prompt_label", "system_prompt_label",
    ":=",
    "structured_ok", "structured_data",
    "structured_valid", "structured_error",
    "tags_ok", "tags_data",
    "model", "success", "duration", "total_tokens",
    "finish_reason", "judge_res")
)
#' @importFrom utils head tail modifyList
#' @importFrom vctrs vec_ptype_common vec_cast vec_c
#' @importFrom rlang `:=` `%||%` .data
#' @importFrom stats setNames runif
#' @importFrom purrr map map2 compact detect list_transpose
#' @noRd
NULL
