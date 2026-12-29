# Validate log records and reconstruct requests from their contents.

#' Read model calls from a log
#'
#' `llm_log_read()` reads the file written by [llm_log_enable()] into a data
#' frame. Use it to inspect the replies or parse them again.
#' [llm_usage()], [llm_failures()] and [report()] accept this table.
#' [llm_parse_structured_col()] and [llm_parse_tags_col()] read `response_text`.
#' [parse_embeddings()] reads vectors from the embedding rows.
#'
#' @param log Path to a JSONL log.
#' @param strict If `TRUE` (the default), stop at the first unreadable record.
#'   If `FALSE`, skip damaged lines and warn with their numbers.
#' @return An `llmr_experiment` data frame with one row per reply or failed
#'   call. A batch request gets its row when the result is in the log.
#'
#'   The columns include `provider`, `model`, `messages` and `response_text`.
#'   `success`, `finish_reason`, token counts, `duration`, `response_id`,
#'   `error_message` and `status_code` are as in [call_llm_par()].
#'   `ts` gives the time in UTC, `kind` the type of call and `model_version`
#'   the model the server reported.
#'
#'   `response` holds the [llmr_response] parsed from the original reply
#'   without user edits. Failed calls and records without a body have
#'   `NULL` here. Version 1.0 records keep the available text and counts.
#'   Missing values are `NA` in ordinary columns and `NULL` in list columns.
#'
#'   To ask another model, select the `messages` column of text requests,
#'   add a `config` list-column and pass the frame to [call_llm_par()].
#'   LLMR leaves `messages` empty when it cannot recover a text request,
#'   including turns with attachments or tool results.
#'
#'   The list-column `record` holds everything the log has about the call.
#'   For the first row, `record[[1]]$request` is the request without
#'   credentials and file contents, `record[[1]][["response"]]` the original
#'   reply and `record[[1]]$files` the paths of attached files.
#' @seealso [llm_log_enable()]
#' @examples
#' # Inspect a file with one record.
#' log <- tempfile(fileext = ".jsonl")
#' writeLines(paste0(
#'   '{"ts":"2026-12-20T10:00:01+0000","schema_version":"1.0","kind":"call",',
#'   '"provider":"openai","model":"gpt-6-luna","status":200,',
#'   '"request":{"messages":[{"role":"user","content":"Capital of France?"}],',
#'   '"reasoning_effort":"none"},"usage":{"sent":5,"rec":1},',
#'   '"response_id":"r-1","text":"Paris"}'), log)
#' read <- llm_log_read(log)
#' read$response_text
#' read$record[[1]]$usage
#' llm_usage(read)
#' @export
llm_log_read <- function(log, strict = TRUE) {
  stopifnot(isTRUE(strict) || isFALSE(strict))
  if (!is.character(log) || length(log) != 1L || is.na(log)) {
    rlang::abort("`log` must be a single file path.")
  }
  if (!file.exists(log)) {
    rlang::abort(sprintf("Log file not found: %s", log))
  }
  if (identical(getOption("llmr.log_file"), normalizePath(log, winslash = "/"))) llm_log_active()
  lines <- readLines(log, warn = FALSE, encoding = "UTF-8")
  line_no <- grep("[^ \r\t]", lines, useBytes = TRUE)
  lines <- lines[line_no]
  if (!length(lines)) rlang::abort("The log contains no records.")

  submissions <- new.env(parent = emptyenv())
  str1 <- function(x) as.character(x %||% NA_character_)
  parse_line <- function(i) {
    r <- .llmr_parse_line(lines[[i]], line_no[i])
    kind <- str1(r$kind)
    if (kind %in% c("batch_request", "batch")) {
      key <- .llmr_batch_key(r)
      if (kind == "batch_request") {
        if (!is.null(key)) submissions[[key]] <- r[names(r) %in% c("request", "files")]
        return(NULL)
      }
      # The request and the result of a batch call are separate lines.
      if (!is.null(key)) r <- c(r, submissions[[key]])
    }
    provider <- str1(r$provider)
    model <- str1(r[["model"]])
    status <- .as_int1(r$status)
    failed <- kind %in% "error" || !is.null(r$error) || isFALSE(r$success) ||
      (!is.na(status) && (status < 200 || status >= 300))
    raw <- r[["response"]]
    success <- if (failed) FALSE else if (!is.na(status) || isTRUE(r$success) ||
      !is.null(raw) || !is.null(r$text) || !is.null(r$usage)) TRUE else NA
    ts <- as.POSIXct(str1(r$ts), format = "%Y-%m-%dT%H:%M:%OS%z", tz = "UTC")
    duration <- r$duration_s %||% NA_real_
    reply <- NULL
    if (!failed && !is.null(raw)) {
      if (kind %in% c("embedding", "local")) {
        # Keep each vector as one numeric array. The original JSON stays on the reply.
        embed <- kind == "embedding"
        value <- jsonlite::parse_json(raw, simplifyVector = embed,
                                      simplifyDataFrame = FALSE, simplifyMatrix = FALSE)
        reply <- new_llmr_response(if (!embed) value$content, provider, model,
          finish_reason = if (embed) NA_character_ else .llmr_local_finish(value),
          usage = if (embed) .llmr_usage(value) else
            .llmr_token_usage(value$tokens_evaluated, value$tokens_predicted),
          response_id = .response_id_from(value), model_version = .model_version_from(value),
          duration_s = duration, raw = value, raw_json = raw, adjustments = .llmr_logged_changes(r), ts = ts)
        if (embed) reply$data <- .llmr_embedding_data(value, r)
      } else {
        # A gateway may require a response modifier supplied only at call time.
        reply <- tryCatch(.llmr_logged_response(r), error = function(e) {
          warning("Cannot parse the reply on log line ", line_no[i], ". ", conditionMessage(e), call. = FALSE)
          NULL
        })
        if (is.null(reply)) success <- NA
      }
      if (!is.null(reply) && (!is.null(r$model_sha256) || !is.null(r$runtime_build)))
        reply <- .llmr_local_record(reply, r)
    }
    usage <- r$usage %||% reply$usage
    fields <- c("sent", "rec", "total", "reasoning", "cached")
    counts <- lapply(fields, function(field) .llmr_integer_count(usage[[field]]))
    names(counts) <- paste0(fields, "_tokens")
    c(list(ts = ts, kind = kind, provider = provider, model = model,
      model_version = str1(r$model_version %||% reply$model_version), messages = list(.llmr_log_messages(r)),
      response_text = str1(r$text %||% reply$text), success = success, error_message = str1(r$error),
      finish_reason = str1(r$finish_reason %||% reply$finish_reason)), counts,
      list(response_id = str1(r$response_id %||% reply$response_id), duration = duration,
           status_code = status, response = list(reply), record = list(r)))
  }
  entries <- lapply(seq_along(lines), function(i) tryCatch(parse_line(i), error = function(e) {
    if (strict) stop("Cannot read log line ", line_no[i], ". ", conditionMessage(e), call. = FALSE)
    warning("Skipping log line ", line_no[i], ". ", conditionMessage(e), call. = FALSE)
    NULL
  }))
  entries <- Filter(Negate(is.null), entries)
  # Fetching a batch again repeats its results. Keep the last one of each.
  keys <- vapply(entries, function(x) .llmr_batch_key(x$record[[1L]]) %||% NA_character_, "")
  entries <- entries[is.na(keys) | !duplicated(keys, fromLast = TRUE)]
  sv <- unique(unlist(lapply(entries, function(x) x$record[[1L]]$schema_version), use.names = FALSE))
  if (length(sv) > 1L) cli::cli_warn("This log contains multiple schema versions ({.val {sv}}).")
  if (length(entries) && !length(sv))
    cli::cli_warn("These records lack schema_version. Reading them as schema 'pre-1.0'.")

  fields <- .llmr_result_columns(0L)
  fields[c("raw_response_json", "error_code", "bad_param")] <- NULL
  calls <- tibble::tibble(ts = as.POSIXct(character(), tz = "UTC"), kind = character(),
    provider = character(), model = character(), model_version = character(), messages = list(), !!!fields,
    record = list())
  calls <- dplyr::bind_rows(calls, entries)
  class(calls) <- c("llmr_experiment", class(calls))
  calls
}

.llmr_parse_line <- function(text, line) {
  if (!validUTF8(text)) stop("Invalid UTF-8 on log line ", line, ".", call. = FALSE)
  rec <- tryCatch(jsonlite::parse_json(text), error = function(e) stop("Invalid JSON.", call. = FALSE))
  .llmr_check_log_record(rec, line)
  rec
}

.llmr_check_log_record <- function(rec, line) {
  object <- function(x) is.list(x) && !is.null(names(x))
  if (!object(rec)) stop("Expected a JSON object on log line ", line, ".", call. = FALSE)
  scalar <- c("ts", "kind", "provider", "model", "model_version", "schema_version", "status",
              "batch_id", "custom_id", "text", "finish_reason", "response_id", "error")
  for (f in intersect(scalar, names(rec))) {
    v <- rec[[f]]
    if (!is.null(v) && (!is.atomic(v) || length(v) != 1L))
      stop("Expected a single value for `", f, "`.", call. = FALSE)
  }
  if (!is.null(rec$status) && is.na(.as_int1(rec$status))) stop("Invalid HTTP status.")
  if (!is.null(rec$duration_s) && !is.numeric(rec$duration_s)) stop("Invalid duration.")
  if (!is.null(rec$success) && !is.logical(rec$success)) stop("Invalid success flag.")
  if (!is.null(rec[["response"]]) && !is.character(rec[["response"]])) stop("Invalid reply body.")
  for (f in c("request", "usage"))
    if (!is.null(rec[[f]]) && !object(rec[[f]])) stop("Expected an object for `", f, "`.")
  invisible(TRUE)
}

# A missing attachment, tool turn or omitted text makes the whole request incomplete.
.llmr_log_messages <- function(rec) {
  req <- rec[["request"]]
  if (is.null(req)) return(NULL)
  omitted <- "^<inline data omitted: [0-9]+ chars; sha256=[0-9a-f]{64}>$"
  embedding <- identical(rec$kind, "embedding") || identical(rec$endpoint, "embeddings")
  # Use whole field names. `req$prompt` would also match `prompt_cache_key`.
  if (embedding && !is.null(req[["input"]])) {
    values <- unlist(req[["input"]], use.names = FALSE)
  } else if (is.character(req[["prompt"]])) {
    values <- req[["prompt"]]
  } else {
    system <- req[["systemInstruction"]] %||% req[["system"]] %||% req[["instructions"]]
    turns <- if (embedding) req[["requests"]] %||% list(req) else
      req[["messages"]] %||% req[["contents"]] %||% req[["input"]]
    if (is.character(turns)) turns <- list(list(role = "user", content = turns))
    if (!is.null(system)) turns <- c(list(list(role = "system", content = system)), turns)
    values <- vapply(turns, function(turn) {
      if (!is.list(turn) || !is.null(turn$tool_calls) || !is.null(turn$function_call) ||
          !is.null(turn$non_text) || !is.null(turn$audio)) return(NA_character_)
      parts <- turn[["content"]] %||% turn[["parts"]]
      if (rlang::is_string(parts)) return(parts)
      if (!is.list(parts)) return(NA_character_)
      parts <- parts$parts %||% parts
      if (length(parts) != 1L || !is.list(parts[[1L]])) return(NA_character_)
      part <- parts[[1L]]
      if (any(!names(part) %in% c("type", "text", "cache_control")) ||
          !isTRUE((part$type %||% "text") %in% c("text", "input_text", "output_text"))) return(NA_character_)
      part[["text"]] %||% NA_character_
    }, "", USE.NAMES = FALSE)
    if (!embedding && length(values)) {
      roles <- vapply(turns, function(x) if (is.list(x)) x$role %||% "" else "", "")
      if (!all(roles %in% c("system", "developer", "user", "assistant", "model"))) return(NULL)
      names(values) <- roles
    }
  }
  if (is.character(values) && length(values) && !anyNA(values) && !any(grepl(omitted, values))) values
}
