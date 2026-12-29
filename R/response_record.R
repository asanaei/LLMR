# Flatten a response or failure into a provenance row.

#' Record one LLM response in a row
#'
#' `llm_response_record()` converts one [llmr_response] or a caught error to a
#' one-row tibble with the columns `response_text`, `response_id`, `provider`,
#' `model`, `model_version`, `finish_reason`, `sent_tokens`, `rec_tokens`,
#' `total_tokens`, `reasoning_tokens`, `cached_tokens`, `success`,
#' `error_message`, `duration_s` and `created_at`.
#'
#' Pass a caught condition or another non-response object as `error` or `x`
#' to record a failed call. The row contains `success = FALSE` and the message
#' in `error_message`.
#'
#' @param x An [llmr_response] or a condition (a caught error). A condition
#'   produces a failed row. Other objects produce a failed row with their
#'   class in the message.
#' @param config An optional [llm_config()]. It supplies the provider and model
#'   when the reply lacks them or the call failed.
#' @param error Optional caught condition or error message. When you supply it,
#'   the row records a failed call with this message.
#' @param started_at,ended_at Optional timestamps accepted by `as.POSIXct()`.
#'   If the response has no duration, `duration_s` gives the time between
#'   these timestamps in seconds. `created_at` gives `ended_at` as text
#'   when supplied.
#' @return A one-row tibble with the columns listed above.
#' @seealso [llmr_response], [llm_usage()]
#' @examples
#' r <- structure(
#'   list(text = "Hello!", provider = "openai", model = "demo",
#'        model_version = NA_character_, finish_reason = "stop",
#'        usage = list(sent = 12L, rec = 5L, total = 17L,
#'                     reasoning = NA_integer_, cached = NA_integer_),
#'        response_id = "resp_123", duration_s = 0.012),
#'   class = "llmr_response")
#' llm_response_record(r)
#' # a caught error is a row too:
#' llm_response_record(simpleError("boom"))
#' @export
llm_response_record <- function(x, config = NULL, error = NULL,
                                started_at = NULL, ended_at = NULL) {
  created_at <- if (!is.null(ended_at)) {
    format(as.POSIXct(ended_at), "%Y-%m-%dT%H:%M:%S%z")
  } else {
    NA_character_
  }
  dur_from_stamps <- if (!is.null(started_at) && !is.null(ended_at)) {
    as.numeric(as.POSIXct(ended_at)) - as.numeric(as.POSIXct(started_at))
  } else {
    NA_real_
  }

  # An error, given as `error` or as `x`, is a failed row.
  if (is.null(error) && inherits(x, "condition")) error <- x
  success <- is.null(error) && inherits(x, "llmr_response")
  msg <- if (success) NA_character_ else if (inherits(error, "condition")) conditionMessage(error) else
    if (is.character(error) && length(error)) paste(error, collapse = " ") else
      sprintf("Expected an llmr_response; got <%s>.", paste(class(error %||% x), collapse = ", "))
  if (!success) x <- NULL
  known <- function(value, declared) {
    if (length(value) == 1L && !is.na(value)) return(as.character(value))
    as.character(declared %||% NA_character_)
  }
  u <- tokens(x)
  dur <- x[["duration_s"]] %||% NA_real_
  if (is.na(dur)) dur <- dur_from_stamps

  tibble::tibble(
    response_text    = as.character(x[["text"]] %||% NA_character_),
    response_id      = as.character(x[["response_id"]] %||% NA_character_),
    provider         = known(x[["provider"]], config$provider),
    model            = known(x[["model"]], config$model),
    model_version    = as.character(x[["model_version"]] %||% NA_character_),
    finish_reason    = as.character(finish_reason(x) %||% NA_character_),
    sent_tokens      = .as_int1(u[["sent"]]),
    rec_tokens       = .as_int1(u[["rec"]]),
    total_tokens     = .as_int1(u[["total"]]),
    reasoning_tokens = .as_int1(u[["reasoning"]]),
    cached_tokens    = .as_int1(u[["cached"]]),
    success          = success,
    error_message    = msg,
    duration_s       = as.numeric(dur),
    created_at       = created_at
  )
}

.as_int1 <- function(v) {
  if (!is.atomic(v) || length(v) != 1L) return(NA_integer_)
  suppressWarnings(as.integer(v))
}
