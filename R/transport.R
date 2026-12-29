# Request hooks, time limits and HTTP transport.

# Both transports apply the request hook before setting the timeout.
.llmr_apply_req_hooks <- function(req, config, stream = FALSE) {
  if (!is.null(attr(config, "tool_prefix")) && .llmr_has_literal(req$body$data))
    req <- httr2::req_body_json(req, req$body$data, json_verbatim = TRUE)
  if (!is.null(config) && is.function(config$model_params$req_builder)) {
    before <- req$body$data
    req <- config$model_params$req_builder(req)
    .llmr_body_changes(before, req$body$data, "req_builder", config)
  }
  # This check runs after request preparation on every attempt, including
  # the fallback request for a rejected output cap.
  before_send <- attr(config, "before_send", exact = TRUE)
  if (!is.null(before_send)) before_send()
  if (stream) return(httr2::req_options(req, timeout = NULL, timeout_ms = NULL))
  .llmr_set_timeout(req, .llmr_request_timeout(config))
}

.llmr_body_changes <- function(before, after, reason, config) {
  if (!is.list(before) || !is.list(after)) {
    if (!identical(before, after)) .llmr_adjust("body", "added", before, after, reason, config)
    return(invisible(NULL))
  }
  if ("generationConfig" %in% union(names(before), names(after))) {
    .llmr_body_changes(before$generationConfig %||% list(), after$generationConfig %||% list(),
                       reason, config)
    before$generationConfig <- after$generationConfig <- NULL
  }
  for (key in union(names(before), names(after))) {
    if (identical(before[[key]], after[[key]])) next
    action <- if (is.null(after[[key]])) "dropped" else "added"
    .llmr_adjust(key, action, before[[key]], after[[key]], reason, config)
  }
}

# A saved configuration or the session option can bypass llm_config().
.llmr_request_timeout <- function(config = NULL) {
  from_config <- if (!is.null(config)) config$model_params$timeout else NULL
  if (!is.null(from_config)) return(.llmr_check_timeout(from_config, "timeout"))
  .llmr_check_timeout(getOption("llmr.timeout", 600), "options(llmr.timeout)")
}

.llmr_set_timeout <- function(req, seconds) {
  if (is.finite(seconds)) httr2::req_timeout(req, seconds) else req
}

.llmr_timeout_message <- function(seconds, stream = FALSE) {
  limit <- if (stream) "call_llm_stream() reached its silence limit" else "The request reached its time limit"
  paste0(limit, " of ", seconds, if (seconds == 1) " second." else " seconds.",
         " Increase `timeout` in llm_config(). ",
         if (!stream) "For long replies, try call_llm_stream(). ",
         "You can also submit a batch with llm_batch_submit() and collect it with llm_batch_fetch().")
}

# Curl uses the same error code for connection and transfer timeouts.
# Only an operation timeout indicates that the request may have been billed.
.llmr_send <- function(req, provider, model) {
  req <- httr2::req_error(req, is_error = \(resp) FALSE)
  tryCatch(.llmr_preserve_seed(httr2::req_perform(req)), error = function(e) {
    detail <- conditionMessage(e$parent %||% e)
    if (is.null(req$options$timeout_ms) ||
        !grepl("operation timed out|operation timeout", detail, ignore.case = TRUE)) {
      .llmr_connection_error(e)
    }
    .llmr_error(.llmr_timeout_message(req$options$timeout_ms / 1000),
                category = "timeout", provider = provider %||% NA_character_,
                model = model %||% NA_character_)
  })
}

.llmr_connection_error <- function(e) {
  message <- conditionMessage(e)
  safe <- .llmr_log_diagnostic(message)
  if (!identical(safe, message)) {
    e$message <- safe
    e$parent <- NULL
  }
  stop(e)
}

.llmr_check_timeout <- function(x, what = "timeout") {
  ok <- is.numeric(x) && length(x) == 1L && !is.na(x) && x > 0
  if (!ok) {
    shown <- tryCatch(paste(utils::capture.output(dput(x)), collapse = " "),
                      error = function(e) class(x)[1])
    stop(sprintf(paste0("`%s` must be one positive number of seconds (Inf for ",
                        "no limit), not %s."), what, shown), call. = FALSE)
  }
  as.numeric(x)
}

# A busy server can answer 200 with an empty body or with an error message.
# Return the error and the status that describes it, or NULL for a reply.
.llmr_no_reply <- function(raw_json) {
  if (grepl("^\\s*(null|\"\"|\\{\\s*\\}|\\[\\s*\\])?\\s*$", raw_json))
    return(list(status = 503L, body = list(error = list(message = "The provider sent an empty reply."))))
  if (!grepl('"error"\\s*:\\s*["{]', raw_json)) return(NULL)
  body <- tryCatch(jsonlite::parse_json(raw_json), error = function(e) NULL)
  if (!is.list(body) || is.null(body[["error"]])) return(NULL)
  parts <- c("choices", "content", "candidates", "output", "data", "embeddings", "embedding")
  if (any(lengths(body[intersect(parts, names(body))]) > 0L)) return(NULL)
  status <- if (is.list(body[["error"]])) suppressWarnings(as.integer(body[["error"]][["code"]]))
  list(status = if (length(status) == 1L && status %in% 400:599) status else 500L, body = body)
}

.llmr_http_failure <- function(code, err, raw_err, resp, req, provider, model,
                               start_time, status = code, call = rlang::caller_env()) {
  raw_tail <- if (!is.na(raw_err) && nzchar(trimws(raw_err))) substr(trimws(raw_err), 1L, 2000L) else NULL
  fields <- .llmr_error_fields(err, raw_tail)
  err_reason <- fields$reason
  bad_param  <- fields$param
  category   <- .llmr_classify_error(provider, status, fields$code, err_reason, bad_param)
  header <- httr2::resp_header(resp, "retry-after") %||% NA_character_
  retry_after <- suppressWarnings(as.numeric(header))
  if (is.na(retry_after) && !is.na(header)) {
    # Use the server's clock when available to avoid clock skew.
    date <- curl::parse_date(httr2::resp_header(resp, "date") %||% NA_character_)
    if (is.na(date)) date <- Sys.time()
    retry_after <- max(0, as.numeric(difftime(curl::parse_date(header), date, units = "secs")))
  }
  msg_lines <- c(
    "LLM API request failed.",
    paste0("HTTP status: ", code),
    paste0("Reason: ", .llmr_log_diagnostic(err_reason)),
    if (!is.na(bad_param)) paste0("Provider flagged parameter: ", bad_param)
    else if (category == "billing")
      "The account is blocked by billing or a spend limit, not by this request."
    else if (category == "param")
      "Tip: check model params for provider/API version."
  )
  .llmr_log_event(
    kind = "error", provider = provider, model = model, status = code,
    request = req, error_message = err_reason,
    # A server can repeat the headers of a request that it refuses.
    raw_json = if (!is.na(raw_err)) .llmr_log_diagnostic(raw_err),
    duration_s = as.numeric(difftime(Sys.time(), start_time, units = "secs"))
  )
  .llmr_error(
    message     = paste(msg_lines, collapse = "\n"),
    category    = category,
    status_code = code,
    provider    = provider %||% NA_character_,
    model       = model %||% NA_character_,
    param       = bad_param,
    code        = fields$code,
    request_id  = httr2::resp_header(resp, "x-request-id") %||%
      httr2::resp_header(resp, "request-id"),
    retry_after = retry_after,
    response_body = if (!inherits(err, "try-error")) err
                    else if (!is.null(raw_tail)) list(raw = raw_tail) else NULL,
    call = call
  )
}

#' @noRd
#' @importFrom httr2 req_perform resp_body_raw resp_body_json req_error resp_status resp_header
perform_request <- function(req, verbose, provider = NULL, model = NULL, config = NULL,
                            embedding = FALSE) {
  start_time <- Sys.time()

  req <- .llmr_apply_req_hooks(req, config)
  attempt <- .llmr_context()$attempt
  if (!is.null(attempt)) attempt$sent <- TRUE
  resp <- withCallingHandlers(.llmr_send(req, provider, model), error = function(e) {
    .llmr_log_event("error", provider, model, request = req, error_message = conditionMessage(e),
      duration_s = as.numeric(difftime(Sys.time(), start_time, units = "secs")))
  })
  arrived <- Sys.time()
  code <- httr2::resp_status(resp)

  if (code >= 400) {
    # Some providers send a JSON error with the application/octet-stream media type.
    err <- try(httr2::resp_body_json(resp, check_type = FALSE), silent = TRUE)
    raw_err <- try(httr2::resp_body_string(resp), silent = TRUE)
    if (inherits(raw_err, "try-error")) raw_err <- NA_character_
    .llmr_http_failure(code, err, raw_err, resp, req, provider, model, start_time)
  }

  duration <- as.numeric(difftime(arrived, start_time, units = "secs"))
  bytes <- if (httr2::resp_has_body(resp)) httr2::resp_body_raw(resp) else raw()
  raw_json <- if (!any(bytes == as.raw(0))) rawToChar(bytes)
  if (is.null(raw_json) || !validUTF8(raw_json)) {
    reason <- "The provider returned invalid text."
    .llmr_log_event("error", provider, model, code, req, error_message = reason,
                    duration_s = duration, raw_json = bytes)
    stop(reason, call. = FALSE)
  }
  Encoding(raw_json) <- "UTF-8"
  failure <- .llmr_no_reply(raw_json)
  if (!is.null(failure))
    .llmr_http_failure(code, failure$body, raw_json, resp, req, provider, model, start_time, failure$status)
  modifier <- config$model_params$response_modifier
  changes <- .llmr_adjustments()
  tool <- .llmr_context()$schema_tool
  read_reply <- function(modifier, verbose) {
    httr2::resp_check_content_type(resp, valid_types = "application/json", valid_suffix = "json")
    out <- .llmr_parse_response(raw_json, provider, model, response_modifier = modifier,
                                verbose = verbose, duration_s = duration,
                                adjustments = changes, ts = arrived,
                                schema_tool = tool, embedding = embedding)
    if (!is.null(attempt) && inherits(out, "llmr_response"))
      attr(out$adjustments, "settings") <- .llmr_settings(req$body$data, out$adjustments)
    if (embedding && identical(provider, "llamacpp")) {
      out$data <- .llmr_local_vectors(out, length(req$body$data$input), isTRUE(config$managed),
                                      config$model_params$dimensions, config$local_entry$center)
    }
    if (isTRUE(config$managed)) .llmr_local_record(out, config$local) else out
  }

  # Log the provider's own fields even if the caller changes the response
  # shape or stops while processing it.
  if (!is.null(getOption("llmr.log_file"))) {
    original <- tryCatch(read_reply(NULL, verbose && !is.function(modifier)), error = identity)
    # A gateway can return a body that only the caller's modifier understands.
    failed <- inherits(original, "error")
    .llmr_log_event(if (embedding) "embedding" else "call", provider, model, code, req,
      response = if (!failed) original, raw_json = raw_json, duration_s = duration,
      error_message = if (failed && !is.function(modifier)) conditionMessage(original))
    if (!is.function(modifier)) {
      if (failed) stop(original)
      return(original)
    }
  }
  read_reply(modifier, verbose)
}
