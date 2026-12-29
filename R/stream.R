# Collect text and usage from server-sent events.

#' Stream a chat completion token by token
#'
#' Calls the model like [call_llm()], passing each text chunk to `callback` as
#' it arrives. Returns the complete [llmr_response] at the end.
#'
#' The `timeout` in [llm_config()] limits the wait between events, including the
#' wait for the first event. It defaults to 600 seconds; set `timeout = Inf`
#' to remove the limit. The stream can run for as long as events keep arriving.
#' A timeout raises an `llmr_api_timeout_error` with the text received so far
#' in `partial_text`.
#'
#' The function streams chat replies from compatible providers, including
#' managed local models. It applies `request_modifier` and `req_builder`, skips
#' `response_modifier`, and sends visible text to `callback`. Use [call_llm()]
#' to read structured replies that use a schema tool.
#'
#' The provider must signal completion for the stream to count as complete. An
#' error event in the stream or a connection that ends before this signal raises
#' a typed `llmr_api_*_error` with class `llmr_stream_error`. The condition's
#' `partial_text` field contains the text received before the failure. The call
#' is not retried. An HTTP error status returned before any text arrives raises
#' the same typed `llmr_api_*_error` as [call_llm()], without the
#' `llmr_stream_error` class. Events that cannot be parsed are skipped with a
#' warning that says how many. Errors from `callback` pass through unchanged.
#'
#' @param config An [llm_config] for a generative model.
#' @param messages Messages as in [call_llm()].
#' @param callback Function called with each text chunk (a character string)
#'   as it arrives. The default prints chunks to the console with `cat()`.
#'   The function collects separately streamed reasoning in the result's
#'   `thinking` field without passing it to `callback`.
#' @param verbose Print the assembled response object at the end.
#' @return An [llmr_response] assembled from the stream, returned invisibly. Its
#'   `usage` list uses `NA` for unknown token counts.
#' @examples
#' \dontrun{
#' cfg <- llm_config("groq", "openai/gpt-oss-20b")
#' r <- call_llm_stream(cfg, "Tell a 100-word story about a lighthouse.")
#' tokens(r)
#' }
#' @inheritSection call_llm_par Workers and memory
#' @seealso [call_llm()], [chat_session()]
#' @export
call_llm_stream <- function(config, messages,
                            callback = function(chunk) cat(chunk),
                            verbose = FALSE) {
  stopifnot(inherits(config, "llm_config"), is.function(callback))
  if (!missing(messages)) force(messages)
  .llmr_call_context <- .llmr_new_context(config)
  config <- .llmr_local_config(config)
  notify <- attr(config, "on_adjustments", exact = TRUE)
  if (is.function(notify)) on.exit(.llmr_notify_adjustments(notify, returnValue()), add = TRUE)
  if (.is_embedding_config(config)) {
    stop("call_llm_stream() is for generative models; embeddings do not stream.",
         call. = FALSE)
  }
  log <- llm_log_active()
  if (log$active && !missing(messages)) {
    nested <- isTRUE(.llmr_call_context$worker)
    .llmr_call_context$record <- .llmr_identify(config, messages, stream = TRUE, nested = nested)
    if (!nested) {
      counts <- .llmr_log_state$session$counts
      on.exit(if (is.null(returnValue())) .llmr_release_draw(counts, .llmr_call_context$record), add = TRUE)
    }
    id <- .llmr_call_context$record
    if (!is.null(id$position)) {
      reply <- .llmr_read_reply(config, id$position, FALSE, callback)
      if (!is.null(reply)) {
        if (verbose) print(reply)
        return(invisible(reply))
      }
    }
  }
  if (identical(log$reuse, "only")) .llmr_reuse_miss(config, .llmr_call_context$record)
  prov <- config$provider %||% "openai"
  if (identical(prov, "llamacpp")) {
    if (!length(messages)) stop("Supply at least one message.", call. = FALSE)
    messages <- .normalize_messages(messages)
    config <- .llmr_local_bind(config, "/v1/chat/completions")$config
  }
  spec <- .llmr_provider(prov)
  req <- switch(spec$wire,
    anthropic = .anthropic_chat_request(config, messages, extra_body = list(stream = TRUE)),
    gemini = .gemini_chat_request(config, messages, suffix = "streamGenerateContent",
                                  query = list(alt = "sse")),
    {
      extra <- list(stream = TRUE)
      adapted <- .llmr_prepare(config)
      if (spec$usage_opt && adapted$route == "chat" && !isTRUE(config$no_change) &&
          (is.null(config$model_params$api_url) || isTRUE(config$managed))) {
        extra$stream_options <- list(include_usage = TRUE)
      }
      .compat_chat_request(config, messages, extra_body = extra, adapted = adapted)
    })
  req <- .llmr_apply_req_hooks(req, config, stream = TRUE)
  resp <- .stream_events(req, config, callback, route = .llmr_call_context$endpoint,
                         call = rlang::current_env())
  if (verbose) print(resp)
  invisible(resp)
}

# Keep the bytes before parsing. A callback can stop the call midway through a read.
.stream_events <- function(req, config, callback, route, call = rlang::caller_env(),
                           replay = NULL, ts = NULL, duration = NULL, changes = NULL) {
  prov <- config$provider %||% "openai"
  responses <- identical(route, "responses")
  handle <- switch(route %||% "chat", anthropic = .stream_anthropic,
                   gemini = .stream_gemini, responses = .stream_responses, .stream_openai_compat)
  acc <- new.env(parent = emptyenv())
  acc$text <- acc$thinking <- character()
  acc$emit <- function(text) {
    acc$text <- c(acc$text, text)
    if (!is.null(callback)) callback(text)
  }
  start_time <- Sys.time()
  status <- NA_integer_
  live <- is.null(replay)
  if (live) {
    log <- llm_log_active()
    if (log$active && log$include_messages) {
      bytes <- rawConnection(raw(), "wb")
      on.exit(close(bytes))
    } else bytes <- NULL
    if (log$active) on.exit({
      result <- returnValue()
      if (!isTRUE(.llmr_context()$logged)) {
        raw <- if (!is.null(bytes)) rawConnectionValue(bytes)
        .llmr_log_event("stream", prov, config$model, status, req, result,
          error_message = if (is.null(result)) acc$error %||% "Stream interrupted",
          duration_s = as.numeric(difftime(Sys.time(), start_time, units = "secs")),
          raw_json = raw)
      }
    }, add = TRUE, after = FALSE)
    req <- httr2::req_error(req, is_error = function(resp) FALSE)
    timeout <- .llmr_request_timeout(config)
    timed_out <- function() {
      .llmr_stream_fail(.llmr_timeout_message(timeout, stream = TRUE),
                        acc, config, category = "timeout", call = call)
    }

    # Opening the connection blocks until the first bytes arrive. Curl's
    # low-speed check averages several seconds of traffic, including the
    # upload, so also time the wait for the first byte after the upload.
    expired <- FALSE
    if (is.finite(timeout)) {
      req <- httr2::req_options(req, low_speed_limit = 1L, low_speed_time = ceiling(timeout),
                                connecttimeout_ms = timeout * 1000)
      if (is.null(req$options$xferinfofunction) && is.null(req$options$progressfunction)) {
        start <- proc.time()[["elapsed"]]
        req <- httr2::req_options(req, xferinfofunction = function(down, up) {
          if (down[[2]] > 0) return(TRUE)
          if (up[[2]] == 0 || up[[2]] < up[[1]]) start <<- proc.time()[["elapsed"]]
          expired <<- proc.time()[["elapsed"]] - start >= timeout
          !expired
        })
      }
    }
    con <- tryCatch(httr2::req_perform_connection(req, blocking = FALSE),
                    error = function(e) {
                      if (expired) timed_out()
                      .llmr_connection_error(e)
                    })
    on.exit(close(con), add = TRUE)
    status <- httr2::resp_status(con)

  }
  # Buffer incomplete events as bytes. A read can split a UTF-8 character.
  buffer <- raw()
  events <- list()
  read <- function() {
    start <- proc.time()[["elapsed"]]
    repeat {
      if (!live) {
        chunk <- charToRaw(enc2utf8(replay))
        replay <<- ""
      } else {
        chunk <- tryCatch(httr2::resp_stream_raw(con, kb = 64),
                          curl_error_operation_timedout = function(e) timed_out())
        if (!is.null(bytes)) writeBin(chunk, bytes)
        if (!length(chunk) && !httr2::resp_stream_is_complete(con)) {
          if (proc.time()[["elapsed"]] - start >= timeout) timed_out()
          Sys.sleep(0.01)
          next
        }
      }
      if (!length(chunk)) {
        if (isTRUE(status >= 400)) {
          raw_err <- rawToChar(buffer)
          if (!validUTF8(raw_err)) .llmr_stream_fail("Invalid error body.", acc, config, call = call)
          err <- try(jsonlite::parse_json(raw_err, simplifyVector = FALSE), silent = TRUE)
          .llmr_http_failure(status, err, raw_err, con, req, prov, config$model, start_time, call = call)
        }
        if (length(buffer)) warning("Premature end of input; ignoring final partial chunk", call. = FALSE)
        return(NULL)
      }
      # R strings cannot hold a zero byte. Flag it in the parser's copy
      # and leave the captured bytes intact for the failure record.
      chunk[chunk == as.raw(0)] <- as.raw(255)
      buffer <<- c(buffer, chunk)
      if (isTRUE(status >= 400)) next
      text <- rawToChar(buffer)
      ends <- gregexpr("\r\n\r\n|\n\n|\r\r", text, useBytes = TRUE)[[1]]
      if (ends[1] < 0) next
      last <- tail(ends + attr(ends, "match.length"), 1L) - 1L
      block <- rawToChar(buffer[seq_len(last)])
      buffer <<- buffer[-seq_len(last)]
      events <- strsplit(block, "\r\n\r\n|\n\n|\r\r", useBytes = TRUE)[[1]]
      Encoding(events) <- "UTF-8"
      return(events)
    }
  }
  skipped <- 0L
  i <- 1L
  repeat {
    if (i > length(events)) {
      events <- read()
      if (is.null(events)) break
      i <- 1L
    }
    if (!validUTF8(events[[i]]))
      .llmr_stream_fail("The stream contains invalid text.", acc, config, call = call)
    lines <- strsplit(events[[i]], "\r\n|\n|\r")[[1]]
    i <- i + 1L
    data <- grep("^data(:|$)", lines, value = TRUE)
    dat <- paste(sub("^data:? ?", "", data), collapse = "\n")
    if (!nzchar(dat)) next
    if (identical(trimws(dat), "[DONE]")) {
      if (!responses) acc$done <- TRUE
      break
    }
    j <- tryCatch(jsonlite::parse_json(dat, simplifyVector = FALSE),
                  error = function(e) NULL)
    if (!is.list(j) || is.null(names(j))) {
      skipped <- skipped + 1L
      next
    }
    if (!is.null(j[["error"]]) || identical(j[["type"]], "error") || identical(j[["type"]], "response.failed")) {
      fields <- .llmr_error_fields(j[["response"]] %||% j)
      .llmr_stream_fail(fields$reason, acc, config,
                        code = fields$code, response_body = j, call = call, param = fields$param)
    }
    if (responses && isTRUE(j[["type"]] %in% c("response.completed", "response.incomplete"))) {
      if (is.list(j[["response"]]) && identical(j[["response"]][["object"]], "response")) {
        acc$final <- j[["response"]]
        acc$done <- TRUE
      }
      break
    }
    acc$last <- j
    handle(j, acc)
  }
  if (is.null(acc$finish) && !isTRUE(acc$done)) {
    .llmr_stream_fail("The stream ended before the provider signalled completion.",
                      acc, config, call = call)
  }
  if (skipped > 0L) {
    warning(.llmr_count(skipped, "streamed event"), " could not be parsed. ",
            "LLMR skipped ", if (skipped == 1L) "it." else "them.",
            " The returned text may be incomplete.", call. = FALSE)
  }
  ts <- ts %||% Sys.time()
  duration <- duration %||% as.numeric(difftime(ts, start_time, units = "secs"))
  if (live) changes <- .llmr_adjustments()
  if (responses) {
    return(.llmr_parse_response(
      jsonlite::toJSON(acc$final, auto_unbox = TRUE, null = "null", digits = NA),
      prov, config$model, adjustments = changes, ts = ts, duration_s = duration))
  }
  text <- paste(acc$text, collapse = "")
  if (!length(acc$text) && identical(route, "gemini")) text <- NA_character_
  resp <- new_llmr_response(text, prov, config$model, .map_stream_finish(acc$finish),
    usage = acc$usage %||% .llmr_token_usage(acc$sent, acc$rec, cached = acc$cached),
    response_id = acc$id %||% NA_character_, duration_s = duration,
    raw = acc$last, raw_json = NA_character_, ts = ts, adjustments = changes,
    model_version = acc$model_version %||% NA_character_,
    thinking = if (length(acc$thinking)) paste(acc$thinking, collapse = "") else NA_character_)
  if (isTRUE(config$managed)) .llmr_local_record(resp, config$local) else resp
}

# The text received before the failure travels as `partial_text`.
.llmr_stream_fail <- function(reason, acc, config,
                              code = NA_character_, response_body = NULL,
                              call = rlang::caller_env(), category = NULL, param = NA_character_) {
  provider <- config$provider %||% "openai"
  partial <- paste(acc$text, collapse = "")
  if (is.null(category)) category <- .llmr_classify_error(provider, NA_integer_, code, reason, param)
  acc$error <- reason
  .llmr_error(
    message = paste(c(
      "LLM stream failed.",
      paste0("Reason: ", reason),
      if (nzchar(partial))
        paste(.llmr_count(nchar(partial), "character"),
              "arrived before the failure. See the condition's `partial_text`.")
    ), collapse = "\n"),
    category = category,
    provider = provider,
    model = config$model %||% NA_character_,
    code = code,
    param = param,
    response_body = response_body,
    class = "llmr_stream_error",
    call = call,
    partial_text = partial
  )
}

.stream_responses <- function(j, acc) {
  if (identical(j[["type"]], "response.output_text.delta") && is.character(j[["delta"]]))
    acc$emit(j[["delta"]])
}

.stream_openai_compat <- function(j, acc) {
  acc$id <- acc$id %||% j[["id"]]
  acc$model_version <- acc$model_version %||% j[["model"]]
  ch <- tryCatch(j[["choices"]][[1]], error = function(e) NULL)
  if (!is.null(ch)) {
    d <- ch[["delta"]]
    text <- d[["content"]]
    if (is.character(text) && nzchar(text)) acc$emit(text)
    rc <- d[["reasoning_content"]] %||% d[["reasoning"]] %||% d[["thinking"]]
    if (!is.null(rc) && is.character(rc) && nzchar(rc)) {
      acc$thinking <- c(acc$thinking, rc)
    }
    if (!is.null(ch[["finish_reason"]])) acc$finish <- ch[["finish_reason"]]
  }
  if (!is.null(j[["usage"]])) acc$usage <- .llmr_usage(j)
}

.stream_anthropic <- function(j, acc) {
  type <- j[["type"]] %||% ""
  if (identical(type, "message_start")) {
    msg <- j[["message"]]
    acc$id <- msg[["id"]] %||% acc$id
    acc$model_version <- msg[["model"]] %||% acc$model_version
    acc$sent <- .llmr_integer_count(msg[["usage"]][["input_tokens"]])
    acc$cached <- .llmr_integer_count(msg[["usage"]][["cache_read_input_tokens"]])
  } else if (identical(type, "content_block_delta")) {
    d <- j[["delta"]]
    if (identical(d[["type"]], "text_delta") && is.character(d[["text"]]) && nzchar(d[["text"]])) {
      acc$emit(d[["text"]])
    } else if (identical(d[["type"]], "thinking_delta") && is.character(d[["thinking"]])) {
      acc$thinking <- c(acc$thinking, d[["thinking"]])
    }
  } else if (identical(type, "message_delta")) {
    acc$finish <- j[["delta"]][["stop_reason"]] %||% acc$finish
    output <- j[["usage"]][["output_tokens"]]
    if (!is.null(output)) acc$rec <- .llmr_integer_count(output)
  } else if (identical(type, "message_stop")) {
    acc$done <- TRUE
  }
}

.stream_gemini <- function(j, acc) {
  acc$id <- acc$id %||% j[["responseId"]]
  acc$model_version <- acc$model_version %||% j[["modelVersion"]]
  cand <- tryCatch(j[["candidates"]][[1]], error = function(e) NULL)
  if (!is.null(cand)) {
    parts <- tryCatch(cand[["content"]][["parts"]], error = function(e) NULL)
    if (is.list(parts)) {
      for (p in parts) {
        text <- p[["text"]]
        if (is.character(text) && nzchar(text)) {
          if (isTRUE(p[["thought"]])) {
            acc$thinking <- c(acc$thinking, text)
          } else {
            acc$emit(text)
          }
        }
      }
    }
    if (!is.null(cand[["finishReason"]])) acc$finish <- cand[["finishReason"]]
  } else if (!is.null(j[["promptFeedback"]]) && .std_finish_reason(j) == "filter") {
    acc$finish <- "blocked"
  }
  if (!is.null(j[["usageMetadata"]])) acc$usage <- .llmr_usage(j)
}

# Reuse the standardized finish vocabulary for stream-reported reasons.
.map_stream_finish <- function(fr) {
  if (is.null(fr)) return("stop")
  .std_finish_reason(list(choices = list(list(finish_reason = fr))))
}
