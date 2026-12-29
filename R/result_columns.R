# Typed diagnostics and column names for model results.

# Keep the original spelling of mixed values when a common type is unavailable.
.llmr_scalar_column <- function(values, original = values) {
  nonnull <- values[!vapply(values, is.null, logical(1))]
  if (!length(nonnull)) return(rep(NA_character_, length(values)))
  tryCatch({
    type <- vctrs::vec_ptype_common(!!!nonnull)
    missing <- vctrs::vec_cast(NA, type)
    cast <- lapply(values, function(x) if (is.null(x)) missing else vctrs::vec_cast(x, type))
    vctrs::vec_c(!!!cast)
  }, error = function(e) {
    vapply(original, function(x) if (is.null(x)) NA_character_ else as.character(x), "")
  })
}

.llmr_result_columns <- function(n) {
  fields <- list(
    response_text = NA_character_, raw_response_json = NA_character_,
    success = NA, error_message = NA_character_, finish_reason = NA_character_,
    sent_tokens = NA_integer_, rec_tokens = NA_integer_, total_tokens = NA_integer_,
    reasoning_tokens = NA_integer_, cached_tokens = NA_integer_,
    response_id = NA_character_, duration = NA_real_, status_code = NA_integer_,
    error_code = NA_character_, bad_param = NA_character_, response = list(NULL)
  )
  lapply(fields, rep, times = n)
}

.llm_field_name <- function(prefix, field, existing, reserved, kind) {
  name <- paste0(prefix, field)
  taken <- union(existing, reserved)
  if (!name %in% taken) return(name)
  dest <- tail(make.unique(c(taken, name), sep = "_"), 1L)
  warning(sprintf(
    "Column '%s' already exists; writing the %s to '%s' instead. Use `prefix=` to control naming.",
    name, kind, dest))
  dest
}

.assemble_mutate_columns <- function(.data, res, out_sym, before_name, after_name,
                                     value = ifelse(res$success, res$response_text, NA_character_),
                                     raw = NULL) {
  nm <- rlang::as_name(out_sym)
  added <- tibble::tibble(
    !!nm                      := value,
    !!paste0(nm, "_finish")   := res$finish_reason,
    !!paste0(nm, "_sent")     := res$sent_tokens,
    !!paste0(nm, "_rec")      := res$rec_tokens,
    !!paste0(nm, "_tot")      := res$total_tokens,
    !!paste0(nm, "_reason")   := res$reasoning_tokens,
    !!paste0(nm, "_cached")   := if ("cached_tokens" %in% names(res)) res$cached_tokens else rep(NA_integer_, nrow(res)),
    !!paste0(nm, "_ok")       := res$success,
    !!paste0(nm, "_err")      := res$error_message,
    !!paste0(nm, "_id")       := res$response_id,
    !!paste0(nm, "_status")   := res$status_code,
    !!paste0(nm, "_ecode")    := res$error_code,
    !!paste0(nm, "_param")    := res$bad_param,
    !!paste0(nm, "_t")        := res$duration
  )
  if (all(c("rowpack_id", "rows_per_prompt", "rowpack_row") %in% names(res))) {
    added[[paste0(nm, "_rowpack")]] <- res$rowpack_id
    added[[paste0(nm, "_rpn")]]    <- res$rows_per_prompt
    added[[paste0(nm, "_rpi")]]    <- res$rowpack_row
  }
  if (!is.null(raw)) added[[paste0(nm, "_raw")]] <- raw
  res_df <- dplyr::bind_cols(
    .llm_drop_clobbered(.data, names(added), context = "llm_mutate()"),
    added
  )
  .llm_relocate_added(res_df, names(added), before_name, after_name)
}
