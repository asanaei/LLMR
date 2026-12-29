# Write model calls and collect records from workers.

#' Record model calls and read replies from a log
#'
#' `llm_log_enable()` opens a local file and records each model call as one
#' JSON object per line for this R session. `llm_log_disable()` stops logging.
#' Read records with [llm_log_read()].
#'
#' @param path A file path or the state from `llm_log_active()`. LLMR creates
#'   the file if needed and resolves relative paths when you open it.
#'   Pass a value returned by `llm_log_enable()` or `llm_log_disable()` to
#'   restore the settings and counts. `NULL` turns logging off.
#' @param include_messages Use `FALSE` to omit the request body
#'   and reply. The log keeps identifiers and available token counts.
#'   Reading replies requires `TRUE`.
#' @param reuse `FALSE` sends every call. `TRUE` reads matching replies and
#'   sends only missing calls. `"only"` sends nothing. A missing reply raises
#'   `llmr_reuse_miss` or gives a failed row in [call_llm_par()]. Leave
#'   `memoize` off when reading replies.
#'
#' @section What the log keeps:
#' The log keeps the request and full reply before any edits, including
#' stream events. It omits credentials. For an attached file, it keeps the
#' path in `files` and omits the contents.
#' When a stream ends in invalid text, the log keeps the readable prefix in
#' `response` and the remaining bytes as base64 in `response_tail`.
#' The request and reply can contain sensitive text, so keep the file private.
#' Embedding records include every vector. At about 12 bytes per number,
#' 1,000 vectors of 1,536 numbers take about 18 MB plus the input text.
#'
#' Each record gives the time, provider and requested model. LLMR records
#' the model that answered and the settings LLMR changed. It includes the response
#' ID, finish reason, token counts, HTTP status and duration when available.
#'
#' @section Reading replies:
#' LLMR matches the model and provider, the messages in order and the
#' declared settings, including the endpoint and `no_change`. It checks
#' attachments by content and media type and includes file names sent
#' to the provider. A managed local model must use the same model file.
#' A `request_modifier` runs before LLMR looks for a matching reply, so the
#' edited request body can match. Account settings and time limits do not
#' affect the match.
#'
#' For identical requests, LLMR numbers calls from one when you open the path
#' and uses the next reply for each call. A retry keeps its draw number.
#' [call_llm_par()] assigns numbers in row order. For each number, LLMR reads
#' the last successful reply. Repeating a notebook chunk continues the count.
#' Open the path again to start at one. A permanent failure can move later
#' replies up one place.
#'
#' Chat replies have `reused = TRUE` and keep their original times and usage.
#' LLMR applies your current `response_modifier` to ordinary replies.
#' [call_llm_stream()] delivers the saved chunks to your callback.
#' [get_batched_embeddings()] reads each request separately. Use the same
#' batch size. Local token functions can read their results without starting
#' a server. The `llmr_local` attribute then includes `reused = TRUE`.
#' A tool loop runs the tools again. A different tool result changes
#' the next request. [llm_batch_fetch()] saves replies for ordinary calls.
#'
#' @section Limits:
#' Failed calls, interrupted streams and records without a full reply or
#' draw number cannot answer a request. Calls with `req_builder`, custom
#' provider methods, batch operations and [llm_par_resume()] need live
#' requests and fail under `"only"`. A call inside a parallel worker hook
#' has no draw number. Converting text to tokens and back produces no record.
#'
#' @section Workers:
#' Use one R session per log. [call_llm_par()] collects its workers' files.
#' For your own workers, pass the state from `llm_log_active()` as shown
#' below. Each worker writes beside the log and calls `llm_log_disable()`
#' when done. The parent collects finished files when you call
#' `llm_log_enable(log)` or next use the log. It numbers replies in merge order.
#' An inactive state does nothing. Run in one process to reuse replies.
#'
#' After a crash, wait for workers to exit and open the path again.
#' LLMR warns about damaged lines and skips them when looking up replies.
#'
#' @return `llm_log_enable()` and `llm_log_disable()` invisibly return
#'   the prior path with its logging state, or `NULL`. `llm_log_status()`
#'   prints the status and returns the path or `NULL` invisibly.
#'   `llm_log_active()` returns a list with `active`, `path`,
#'   `include_messages` and `reuse`.
#' @seealso [llm_log_read()], [llm_usage()], [report()]
#' @export
#' @examples
#' \dontrun{
#' cfg <- llm_config("groq", "openai/gpt-oss-20b")
#' d <- data.frame(city = c("Tunis", "Lima"))
#'
#' # Resume after a crash by running these lines again.
#' llm_log_enable("study.jsonl", reuse = TRUE)
#' x <- llm_replicate(d, country, "Country of {city}?", cfg, .times = 3)
#'
#' # Add two replicates per city.
#' llm_log_enable("study.jsonl", reuse = TRUE)
#' y <- llm_replicate(d, country, "Country of {city}?", cfg, .times = 5)
#'
#' # Run without a key.
#' llm_log_enable("study.jsonl", reuse = "only")
#' z <- llm_replicate(d, country, "Country of {city}?", cfg, .times = 5)
#' report(z)
#' llm_log_disable()
#'
#' llm_log_enable("cities.jsonl")
#' items <- c("Capital of Peru?", "Capital of Tunisia?")
#' log <- llm_log_active()
#' res <- future.apply::future_lapply(items, function(i) {
#'   LLMR::llm_log_enable(log)
#'   on.exit(LLMR::llm_log_disable())
#'   LLMR::call_llm(cfg, i)
#' }, future.seed = TRUE)
#' llm_log_enable(log)
#' llm_log_disable()
#' }
llm_log_enable <- function(path = "llmr_log.jsonl", include_messages = TRUE, reuse = FALSE) {
  if (is.null(path)) return(llm_log_disable())
  worker <- FALSE
  if (is.list(path)) {
    saved <- path
    if (isFALSE(saved$active)) return(invisible(NULL))
    worker <- !identical(attr(saved, "owner"), Sys.getpid())
    if (worker && (!isFALSE(saved$reuse) || !isFALSE(reuse)))
      stop("To reuse replies from the log, run in one process.", call. = FALSE)
    path <- saved$path
  } else {
    saved <- attr(path, "llmr_state", exact = TRUE)
    attr(path, "llmr_state") <- NULL
  }
  stopifnot(is.character(path), length(path) == 1L, !is.na(path), nzchar(path))
  if (!is.null(saved)) {
    if (missing(include_messages)) include_messages <- saved$include_messages
    if (missing(reuse)) reuse <- saved$reuse
  }
  if (!isTRUE(reuse) && !isFALSE(reuse) && !identical(reuse, "only"))
    stop("Set `reuse` to FALSE, TRUE or \"only\".", call. = FALSE)
  if (!isFALSE(reuse) && !isTRUE(include_messages))
    stop("Reading replies requires `include_messages = TRUE`.", call. = FALSE)

  read_only <- identical(reuse, "only") && file.exists(path)
  available <- tryCatch({
    close(file(path, open = if (read_only) "rb" else "ab"))
    TRUE
  }, warning = function(e) FALSE, error = function(e) FALSE)
  if (!available) stop("Cannot open the log for ", if (read_only) "reading" else "appending",
                       ": ", path, call. = FALSE)
  path <- normalizePath(path, winslash = "/", mustWork = TRUE)
  old <- .llmr_log_previous()
  session <- new.env(parent = emptyenv())
  session$pid <- Sys.getpid()
  session$path <- path
  session$reuse <- reuse
  session$inputs <- new.env(parent = emptyenv())
  counts <- if (!worker) attr(saved, "counts") %||% saved$counts
  session$counts <- counts %||% new.env(parent = emptyenv())
  if (worker) session$shard <- paste0(.llmr_log_shard_path(path, llm_uuid()), ".worker")
  else .llmr_log_merge(path, counts = counts)
  if (!isFALSE(reuse)) .llmr_index_log(session)
  options(llmr.log_file = path, llmr.log_messages = isTRUE(include_messages))
  .llmr_log_state$session <- session
  invisible(old)
}

.llmr_log_state <- new.env(parent = emptyenv())
.llmr_log_state$failures <- 0L

.llmr_log_previous <- function() {
  state <- llm_log_active()
  if (!state$active) return(NULL)
  structure(state$path, llmr_state = list(include_messages = state$include_messages,
    reuse = state$reuse, counts = attr(state, "counts")))
}

#' @rdname llm_log_enable
#' @export
llm_log_disable <- function() {
  old <- .llmr_log_previous()
  shard <- .llmr_log_state$session$shard
  if (!is.null(shard) && file.exists(shard) && !file.rename(shard, paste0(shard, ".done")))
    stop("Cannot close the worker log ", shard, call. = FALSE)
  options(llmr.log_file = NULL)
  .llmr_log_state$session <- NULL
  invisible(old)
}

#' @rdname llm_log_enable
#' @export
llm_log_status <- function() {
  state <- llm_log_active()
  if (!state$active) message("LLMR log: disabled")
  else message("LLMR log: ", if (identical(state$reuse, "only")) "reading from " else "writing to ",
               state$path, if (state$include_messages) " (messages included)" else " (metadata and parameters only)",
               if (isTRUE(state$reuse)) " (reuse enabled)")
  failures <- .llmr_log_state$failures
  if (failures > 0L) {
    message("  ", .llmr_count(failures, "logging write"), " failed this session. ",
            "The log omits the affected calls.")
  }
  invisible(state$path)
}

#' @rdname llm_log_enable
#' @export
llm_log_active <- function() {
  p <- getOption("llmr.log_file")
  session <- .llmr_log_state$session
  current <- !is.null(p) && identical(p, session$path) && identical(session$pid, Sys.getpid())
  if (current && is.null(session$shard) && isFALSE(session$reuse)) {
    start <- file.size(p)
    merged <- .llmr_log_merge(p, counts = session$counts)
    if (length(merged) && !is.null(session$index)) .llmr_index_log(session, start)
  }
  structure(list(active = !is.null(p), path = p,
                 include_messages = isTRUE(getOption("llmr.log_messages", TRUE)),
                 reuse = if (current) session$reuse else FALSE),
            owner = Sys.getpid(), counts = if (current) session$counts)
}

# A per-session monotone counter for internal identifiers.
.llmr_uuid_state <- new.env(parent = emptyenv())
.llmr_uuid_state$n <- 0L

# Internal short, sortable, process-unique identifier.
llm_uuid <- function() {
  .llmr_uuid_state$n <- .llmr_uuid_state$n + 1L
  ts <- format(as.numeric(Sys.time()) * 1000, scientific = FALSE)
  b36 <- function(n) {
    n <- floor(as.numeric(n))
    if (!is.finite(n) || n < 1) return("0")
    digs <- c(0:9, letters); out <- character(0)
    while (n >= 1) { out <- c(digs[(n %% 36) + 1], out); n <- floor(n / 36) }
    paste(out, collapse = "")
  }
  paste(b36(ts), Sys.getpid(), .llmr_uuid_state$n, sep = "-")
}

# A run owns its shards even when a future pool stays alive between runs.
.llmr_log_shard_path <- function(path, run = getOption("llmr.log_parallel", llm_uuid())) {
  born <- sprintf("%.0f", as.numeric(ps::ps_create_time()) * 1e6)
  paste(path, "llmr-shard", Sys.getpid(), born, run, sep = ".")
}

# A crash can leave a complete record without its delimiter, or a fragment.
# Keep the bytes in either case and put the next record on its own line.
.llmr_log_boundary <- function(path) {
  size <- file.size(path)
  if (is.na(size) || size == 0) return(0)
  con <- file(path, "rb")
  on.exit(close(con))
  seek(con, size - 1, origin = "start")
  if (!identical(readBin(con, "raw", 1L), charToRaw("\n"))) {
    cat("\n", file = path, append = TRUE)
    size <- file.size(path)
  }
  size
}

.llmr_batch_key <- function(r) {
  if (!is.null(r$batch_id) && !is.null(r$custom_id))
    paste(r$provider, r$batch_id, r$custom_id, sep = "\r")
}

# A batch reserves its draw at submission. Fetching consumes no further draw.
.llmr_worker_draw <- function(line, counts, assigned = FALSE) {
  r <- tryCatch(jsonlite::parse_json(line), error = function(e) {
    warning("Cannot read a draw number from a damaged log record.", call. = FALSE)
    NULL
  })
  if (!is.list(r) || !rlang::is_string(r$reuse_hash) || !is.numeric(r$draw)) return(NULL)
  key <- .llmr_batch_key(r)
  if (identical(r$kind, "batch")) {
    if (!is.null(key)) r$draw <- counts[[key]] %||% r$draw
  } else {
    if (!assigned) r$draw <- (counts[[r$reuse_hash]] %||% 1L)[1L]
    if (!is.null(key)) counts[[key]] <- r$draw
  }
  if (is.null(r$error) && !isFALSE(r$success) && !identical(r$kind, "error") &&
      (is.null(r$status) || r$status %in% 200:299)) .llmr_count_draw(r, counts)
  r$draw
}

.llmr_log_merge <- function(path, run = NULL, counts = NULL, into = path) {
  prefix <- paste0(basename(path), ".llmr-shard.")
  files <- list.files(dirname(path), all.files = TRUE)
  suffix <- substring(files[startsWith(files, prefix)], nchar(prefix) + 1L)
  pattern <- "^[1-9][0-9]*[.][1-9][0-9]*[.][1-9a-z][0-9a-z]*-[1-9][0-9]*-[1-9][0-9]*([.]worker([.]done)?)?$"
  merged <- character()
  for (s in grep(pattern, suffix, value = TRUE)) {
    parts <- strsplit(s, ".", fixed = TRUE)[[1]]
    if (as.numeric(parts[1]) > .Machine$integer.max) next
    shard <- paste0(path, ".llmr-shard.", s)
    if (dir.exists(shard) || nzchar(Sys.readlink(shard), keepNA = FALSE)) next
    if (!is.null(run)) {
      if (parts[3] != run) next
    } else if (!endsWith(s, ".done")) {
      pid <- as.integer(parts[1])
      live <- tryCatch({
        p <- ps::ps_handle(pid)
        born <- sprintf("%.0f", as.numeric(ps::ps_create_time(p)) * 1e6)
        born == parts[2] && ps::ps_is_running(p) && ps::ps_status(p) != "zombie"
      }, error = function(e) {
        if (!pid %in% ps::ps_pids()) return(FALSE)
        warning("Cannot check the log worker. Leaving its file in place. ", conditionMessage(e), call. = FALSE)
        TRUE
      })
      if (live) next
    }
    .llmr_log_boundary(into)
    if (length(parts) > 3L) {
      # Recovery continues the completed draws on disk. Replay starts at one.
      if (is.null(counts)) {
        counts <- new.env(parent = emptyenv())
        con <- file(path, "rb")
        tryCatch(repeat {
          block <- readLines(con, 64L, warn = FALSE, encoding = "UTF-8")
          if (!length(block)) break
          for (line in block) if (nzchar(trimws(line)))
            .llmr_worker_draw(line, counts, assigned = TRUE)
        }, finally = close(con))
      }
      lines <- readLines(shard, warn = FALSE, encoding = "UTF-8")
      for (i in seq_along(lines)) {
        draw <- .llmr_worker_draw(lines[i], counts)
        if (!is.null(draw)) lines[i] <- sub('"draw":[0-9]+', paste0('"draw":', draw), lines[i])
      }
      cat(lines, file = into, sep = "\n", append = TRUE)
    } else if (!file.append(into, shard)) stop("Cannot merge log file ", shard, call. = FALSE)
    if (!file.remove(shard)) stop("Cannot remove merged log file ", shard, call. = FALSE)
    merged <- c(merged, shard)
  }
  invisible(merged)
}

.llmr_credential_field <- function(x) {
  grepl(paste0("^(key|auth|api[_-]?key|x-api-key|x-goog-api-key|authorization|proxy-authorization|",
               "password|secret|client[_-]?secret|bearer|token|(access|refresh)[_-]?token|",
               "credentials?|cookie|([a-z]+[_-])?headers?)$"), x, ignore.case = TRUE)
}

# Connection diagnostics can include a URL with user information or a signed query.
.llmr_log_diagnostic <- function(x) {
  x <- gsub("(://)[^/[:space:]]*@", "\\1", x, perl = TRUE)
  x <- gsub("(https?://[^?#[:space:]]+)[?#][^[:space:]]*", "\\1", x, ignore.case = TRUE)
  gsub(r"((?i)(bearer\s+|(?:authorization|cookie|api[-_]?key|token|secret|password|headers?)['"]*\s*[:=])[^\r\n]*)",
       "[omitted]", x, perl = TRUE)
}

# Only the structure of a content block identifies inline media. A text turn
# can contain any string, including an example data URL.
.llmr_log_scrub <- function(x, settings = TRUE, media = FALSE) {
  if (inherits(x, "llmr_secret")) return(NULL)
  if (!is.list(x)) return(x)
  type <- x[["type"]]
  media <- media || isTRUE(type %in% c("file", "input_file", "image", "input_image",
                                       "image_url", "document", "audio", "input_audio"))
  if (settings && length(names(x))) x <- x[!.llmr_credential_field(names(x))]
  for (i in seq_along(x)) {
    key <- names(x)[i] %||% ""
    value <- x[[i]]
    if (is.list(value)) {
      child <- settings && !key %in% c(.llmr_log_message_fields, "content", "parts", "properties",
                                       "schema", "input_schema", "responseSchema", "responseJsonSchema")
      inline <- key %in% c("inlineData", "inline_data", "fileData", "file_data", "input_audio") ||
        (media && key %in% c("source", "file", "image_url", "audio"))
      x[i] <- list(.llmr_log_scrub(value, child, inline))
    } else if (media && key %in% c("data", "file_data", "image_url", "url", "data_uri") &&
               is.character(value) && length(value) == 1L && !is.na(value) &&
               (key %in% c("data", "file_data") || startsWith(value, "data:"))) {
      x[[i]] <- "<inline data omitted>"
    } else if (is.character(value) && (settings || media) &&
               !key %in% c(.llmr_log_message_fields, "content") && any(grepl("^https?://", value, TRUE))) {
      x[[i]] <- .llmr_log_diagnostic(value)
    }
  }
  x
}

# The paths of attached files as the caller gave them.
.llmr_files <- function(config, messages) {
  if (.is_embedding_config(config)) return(NULL)
  files <- if (is.character(messages)) messages[.llm_roles(messages) == "file"] else
    unlist(lapply(messages, function(turn) if (is.list(turn) && is.list(turn$content))
      lapply(turn$content, function(part) if (is.list(part)) part$path %||% part$attached)))
  if (length(files)) as.list(unname(files))
}

.llmr_log_message_fields <- c("messages", "input", "contents", "system", "instructions",
                              "systemInstruction", "system_instruction",
                              "prompt", "text", "tools")

# Only these scalar settings have a known meaning outside the messages.
# A hook can put text or token IDs into any other field.
.llmr_log_numbers <- c(
  "temperature", "seed", "top_p", "topP", "top_k", "topK", "min_p", "n",
  "max_tokens", "max_completion_tokens", "max_output_tokens", "maxOutputTokens",
  "frequency_penalty", "frequencyPenalty", "presence_penalty", "presencePenalty",
  "repetition_penalty", "repeat_penalty", "logprobs", "top_logprobs", "responseLogprobs",
  "dimensions", "outputDimensionality", "output_dimensionality", "n_predict", "n_probs",
  "thinking_budget", "budget_tokens", "thinkingBudget", "typical_p", "repeat_last_n"
)
.llmr_log_flags <- c("store", "stream", "cache_prompt", "include_usage", "logprobs",
                     "responseLogprobs", "includeThoughts", "enable_thinking",
                     "return_tokens", "post_sampling_probs", "autoTruncate")

.llmr_log_params <- function(body, changes, include, model = NULL) {
  if (!is.list(body)) return(NULL)
  fields <- setdiff(names(body), .llmr_log_message_fields)
  if (include) return(if (length(fields)) body[fields])
  fields <- setdiff(fields, c("content", "parts", "requests", "logit_bias"))
  hook <- .llmr_hook_fields(changes)
  params <- list()
  for (key in fields) {
    x <- body[[key]]
    if (key %in% hook || "body" %in% hook) {
      params[[key]] <- .llmr_describe(key, x, hook = TRUE)
    } else if (key == "model" && identical(x, model)) {
      params[[key]] <- model
    } else if (key %in% c("generationConfig", "thinkingConfig", "thinking", "reasoning",
                          "output_config", "stream_options", "chat_template_kwargs") && is.list(x)) {
      params[[key]] <- .llmr_log_params(x, changes, FALSE)
    } else if (length(x) == 1L && !is.object(x) &&
               ((key %in% .llmr_log_numbers && is.numeric(x)) ||
                (key %in% .llmr_log_flags && is.logical(x)))) {
      params[[key]] <- unname(x)
    } else if (is.character(x) && length(x) == 1L) {
      params[[key]] <- .llmr_describe(key, x)
    } else {
      params[[key]] <- paste0("<", typeof(x), ">")
    }
  }
  # Gemini repeats the embedding settings inside each request.
  if (is.list(body[["requests"]]) && length(body[["requests"]]) && !"requests" %in% hook) {
    settings <- .llmr_log_params(body[["requests"]][[1L]], changes, FALSE)
    if (length(settings)) params$requests <- settings
  }
  if (length(params)) params
}

.llmr_log_event <- function(kind, provider = NULL, model = NULL, status = NULL,
                            request = NULL, response = NULL, error_message = NULL,
                            duration_s = NULL, context = .llmr_context(),
                            raw_json = NULL, batch_id = NULL, custom_id = NULL) {
  path <- getOption("llmr.log_file")
  if (is.null(path)) return(invisible(NULL))
  session <- .llmr_log_state$session
  shard <- !isFALSE(getOption("llmr.log_parallel", FALSE))
  usage_error <- NULL
  err <- tryCatch({
    if (shard) path <- .llmr_log_shard_path(path)
    else if (!is.null(session$shard)) path <- session$shard
    include <- isTRUE(getOption("llmr.log_messages", TRUE))
    if (is.environment(context)) context$logged <- TRUE
    id <- context$part %||% context$record
    reply <- inherits(response, "llmr_response")
    ts <- (if (reply) response$ts) %||% Sys.time()
    # Keep the arrival time of the final event through a stream replay.
    stamp <- format(ts, "%Y-%m-%dT%H:%M:%S%z")
    if (kind == "stream") {
      fraction <- substring(sprintf("%.9f", as.numeric(ts) %% 1), 2L)
      stamp <- paste0(format(ts, "%Y-%m-%dT%H:%M:%S"), fraction, format(ts, "%z"))
    }
    rec <- list(
      ts = stamp,
      schema_version = "1.1", llmr_version = as.character(utils::packageVersion("LLMR")),
      kind = kind, provider = provider, model = model, status = status
    )
    rec$batch_id <- batch_id
    rec$custom_id <- custom_id
    rec$endpoint <- context$endpoint
    rec$reuse_hash <- id$reuse_hash
    rec$draw <- id$draw
    if (!is.null(batch_id) && !is.null(custom_id) && !is.null(session$counts)) {
      key <- .llmr_batch_key(rec)
      if (kind == "batch_request") session$counts[[key]] <- id$draw
      else rec$draw <- session$counts[[key]] %||% id$draw
    }
    changes <- (if (reply) response$adjustments) %||% .llmr_adjustments(context$changes)
    if (!is.null(changes)) {
      rec$adjustments <- changes[!.llmr_credential_field(changes$param), , drop = FALSE]
      if (!include) {
        a <- rec$adjustments
        unknown <- !a$param %in% c(.llmr_log_numbers, .llmr_log_flags)
        for (field in c("declared", "sent")) {
          hide <- unknown & !is.na(a[[field]]) & !startsWith(a[[field]], "<")
          if (field == "sent") hide <- hide & !a$action %in% c("renamed", "routed")
          a[[field]][hide] <- "<value>"
        }
        rec$adjustments <- a
      }
    }
    if (include && kind == "batch") rec$settings <- attr(changes, "settings", exact = TRUE)
    for (field in c("model_sha256", "runtime_build", "device")) rec[[field]] <- context$local[[field]]
    if (include) for (field in c("preparation", "schema_tool", "dimensions", "center"))
      rec[[field]] <- context[[field]]
    body <- request$body$data
    if (include) body <- .llmr_log_scrub(body)
    rec$parameters <- .llmr_log_params(body, changes, include, model)
    if (include && is.list(body) && !is.null(names(body))) rec$request <- body
    if (include) rec$files <- id$files
    if (include && is.character(response) && length(response) == 1L) rec$text <- response
    if (reply) {
      for (field in c("model_version", "finish_reason", "usage", "response_id", "duration_s", if (include) "text"))
        rec[[field]] <- response[[field]]
      if (kind %in% c("call", "batch")) raw_json <- response$raw_json
    } else if (kind == "embedding" && is.list(response)) {
      rec$model_version <- .model_version_from(response)
      rec$response_id <- .response_id_from(response)
      rec$usage <- tryCatch(.llmr_usage(response), error = identity)
    } else if (kind == "local" && is.list(response)) {
      rec$finish_reason <- .llmr_local_finish(response)
      rec$usage <- tryCatch(.llmr_token_usage(response$tokens_evaluated, response$tokens_predicted),
                            error = identity)
    }
    if (inherits(rec$usage, "error")) {
      usage_error <- rec$usage
      rec$usage <- NULL
    }
    if (include && is.raw(raw_json)) {
      # Keep the readable prefix and preserve a cut character or binary tail exactly.
      n <- match(as.raw(0), raw_json, nomatch = length(raw_json) + 1L) - 1L
      text <- rawToChar(raw_json[seq_len(n)])
      if (!validUTF8(text)) {
        clean <- charToRaw(iconv(text, "UTF-8", "UTF-8", sub = ""))
        n <- match(FALSE, raw_json[seq_along(clean)] == clean, nomatch = length(clean) + 1L) - 1L
        while (!validUTF8(rawToChar(raw_json[seq_len(n)]))) n <- n - 1L
        text <- rawToChar(raw_json[seq_len(n)])
      }
      if (n < length(raw_json)) {
        rec$response_tail <- jsonlite::base64_enc(raw_json[(n + 1L):length(raw_json)])
        error_message <- error_message %||% "The reply contains invalid text."
      }
      Encoding(text) <- "UTF-8"
      raw_json <- text
    }
    if (include) rec$response <- raw_json
    if (!is.null(error_message)) rec$error <- if (include) .llmr_log_diagnostic(error_message) else "Request failed"
    rec$duration_s <- rec$duration_s %||% duration_s
    line <- jsonlite::toJSON(rec, auto_unbox = TRUE, null = "null", na = "null", digits = NA,
                             json_verbatim = .llmr_has_literal(rec$request))
    pos <- .llmr_log_boundary(path)
    con <- file(path, open = "ab")
    tryCatch(writeLines(line, con, useBytes = TRUE), finally = close(con))
    if (!shard && identical(session$path, path)) {
      session$version <- rec$llmr_version
      if (is.null(session$index)) {
        if (!isFALSE(session$reuse)) .llmr_index_log(session)
      } else if (.llmr_eligible(rec)) {
        added <- session$index$added
        added[[paste(rec$reuse_hash, rec$draw)]] <- c(pos, nchar(line, "bytes"))
      }
    }
    NULL
  }, warning = identity, error = identity)
  if (!is.null(usage_error))
    warning("Cannot read token counts. ", conditionMessage(usage_error), call. = FALSE)
  if (!is.null(err)) {
    n <- .llmr_log_state$failures + 1L
    .llmr_log_state$failures <- n
    if (n == 1L) {
      warning("The model call ran, but writing to the log failed: ", conditionMessage(err),
              ". See llm_log_status() for the count of failed writes.", call. = FALSE)
    }
  }
  invisible(NULL)
}
