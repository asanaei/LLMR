# Submit, inspect and collect asynchronous provider jobs.

.llmr_batch_job <- function(provider, config, batch_id, custom_ids,
                            extra = list()) {
  # A closure can capture the input data. Keep only settings needed to fetch the job.
  mp <- config$model_params
  keep <- vapply(names(mp), function(key) {
    if (key %in% c("api_url", "timeout", "llmr_schema_tool")) return(TRUE)
    value <- mp[[key]]
    if (is.list(value) && key %in% c("json_schema", "response_format", "response_json_schema",
                                    "responseJsonSchema", "responseSchema", "tools", "tool_choice"))
      return(TRUE)
    is.atomic(value) && length(value) == 1L && !is.na(value) &&
      !startsWith(.llmr_describe(key, value), "<")
  }, TRUE)
  config$model_params <- mp[keep]
  structure(
    c(list(provider = provider,
           config = config,
           batch_id = batch_id,
           custom_ids = custom_ids,
           n = length(custom_ids),
           submitted_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
           llmr_version = as.character(utils::packageVersion("LLMR"))),
      extra),
    class = "llmr_batch_job"
  )
}

#' @export
print.llmr_batch_job <- function(x, ...) {
  cat(sprintf("<llmr_batch_job %s | %s | %s | submitted %s>\n",
              x$provider, x$batch_id, .llmr_count(x$n, "request"), x$submitted_at))
  cat("  check:  llm_batch_status(job)\n  fetch:  llm_batch_fetch(job)\n")
  invisible(x)
}

# An RDS file would include a literal key.
.llmr_batch_save <- function(job, state_path) {
  if (!is.null(state_path)) {
    if (inherits(job$config$api_key, "llmr_secret_literal")) {
      stop("state_path would write this config's literal API key to disk. ",
           "Build the config from an environment variable (the default, or ",
           "llm_api_key_env()) and resubmit.", call. = FALSE)
    }
    saveRDS(job, state_path)
  }
  job
}

.llmr_batch_load <- function(job) {
  if (is.character(job) && length(job) == 1L && file.exists(job)) {
    job <- readRDS(job)
    if (!inherits(job, "llmr_batch_job")) stop("File does not contain an llmr_batch_job.", call. = FALSE)
  }
  if (!inherits(job, "llmr_batch_job"))
    stop("Pass an llmr_batch_job or the path to a saved one.", call. = FALSE)
  if (identical(llm_log_active()$reuse, "only"))
    .llmr_reuse_miss(job$config, reason = "Batch operations require a live request.")
  job
}

.batch_api_base <- function(config) {
  spec <- .llmr_provider(config$provider)
  url <- config$model_params$api_url
  if (is.null(url)) {
    if (spec$batch == "gemini") return(spec$batch_base)
    url <- spec$endpoint
  }
  url <- sub("/$", "", url)
  suffix <- switch(spec$batch,
    openai = "/(chat/completions|responses)$",
    anthropic = "/messages$",
    gemini = "/models/[^/:]+:(generateContent|streamGenerateContent|batchGenerateContent)$")
  if (length(url) != 1L || is.na(url) || !grepl("^https?://[^/?#]+/[^?#]*$", url) ||
      !grepl(suffix, sub("^https?://[^/?#]+", "", url))) {
    end <- switch(spec$batch, openai = "/chat/completions or /responses",
                  anthropic = "/messages", gemini = "/models/MODEL:generateContent")
    stop("Cannot derive batch endpoints from `api_url`. Supply an HTTP or HTTPS endpoint ending in ",
         end, " without a query or fragment.", call. = FALSE)
  }
  switch(spec$batch, openai = sub(suffix, "", url), anthropic = url,
         gemini = sub(suffix, "/", url))
}

.batch_api_perform <- function(req, config) {
  if (!is.null(config$model_params$api_url)) {
    req <- httr2::req_options(req, followlocation = FALSE)
  }
  req <- .llmr_set_timeout(req, .llmr_request_timeout(config))
  resp <- .llmr_send(req, config$provider, config$model)
  code <- httr2::resp_status(resp)
  if (code >= 300) {
    err <- try(httr2::resp_body_json(resp), silent = TRUE)
    msg <- .llmr_error_fields(err)$reason
    .llmr_error(
      message = paste0("Batch API request failed (HTTP ", code, "): ", msg),
      category = if (code >= 500) "server" else if (code == 429) "rate_limit"
                 else if (code %in% c(401, 403)) "auth" else if (code == 400) "param" else "unknown",
      status_code = code
    )
  }
  resp
}

# A named vector is a single conversation. Each unnamed string is a separate request.
.batch_inputs <- function(messages) {
  if (is.character(messages)) {
    messages <- if (is.null(names(messages))) as.list(messages) else list(messages)
  }
  if (!is.list(messages) || !length(messages)) {
    stop("`messages` must be a character vector or a non-empty list of message specs.",
         call. = FALSE)
  }
  messages
}

# A text extraction failure still leaves the provider counts available.
.batch_row_from_content <- function(content, schema_tool = NULL) {
  usage <- .llmr_usage(content)
  read_error <- NULL
  text <- tryCatch(extract_text(content, schema_tool), error = function(e) {
    read_error <<- conditionMessage(e)
    NA_character_
  })
  list(
    read_error       = read_error,
    response_text    = text,
    finish_reason    = tryCatch(.std_finish_reason(content), error = function(e) NA_character_),
    sent_tokens      = usage$sent,
    rec_tokens       = usage$rec,
    total_tokens     = usage$total,
    reasoning_tokens = usage$reasoning,
    cached_tokens    = usage$cached,
    response_id      = .response_id_from(content),
    raw_response_json = tryCatch(
      as.character(jsonlite::toJSON(content, auto_unbox = TRUE, null = "null")),
      error = function(e) NA_character_)
  )
}

.batch_empty_results <- function(n, custom_ids) {
  columns <- .llmr_result_columns(n)
  columns$success <- logical(n)
  fields <- c("response_text", "success", "error_message", "finish_reason", "sent_tokens",
              "rec_tokens", "total_tokens", "reasoning_tokens", "cached_tokens",
              "response_id", "raw_response_json")
  tibble::tibble(custom_id = custom_ids, model_version = rep(NA_character_, n),
                 !!!columns[fields])
}

# Preserve the provider's counts even when a reply has unreadable text.
.batch_fill_success <- function(res, i, content, schema_tool = NULL) {
  fields <- tryCatch(.batch_row_from_content(content, schema_tool), error = identity)
  if (inherits(fields, "error")) {
    res$error_message[i] <- paste("malformed record:", conditionMessage(fields))
    return(res)
  }
  for (nm in intersect(names(fields), names(res))) {
    value <- fields[[nm]]
    if (length(value) == 1L) res[[nm]][i] <- value
  }
  res$model_version[i] <- .model_version_from(content, fingerprint = FALSE)
  if (is.null(fields$read_error)) res$success[i] <- TRUE
  else res$error_message[i] <- paste("unreadable reply:", fields$read_error)
  res
}

# The first result for each submitted ID owns its row.
.batch_ledger <- function(custom_ids) {
  e <- new.env(parent = emptyenv())
  e$idx <- stats::setNames(seq_along(custom_ids), custom_ids)
  e$seen <- rep(FALSE, length(custom_ids))
  e$raw <- vector("list", length(custom_ids))
  e$status <- vector("list", length(custom_ids))
  e$malformed <- 0L
  e$unknown <- 0L
  e$duplicates <- character(0)
  e$claim <- function(id) {
    # A non-character id must not index by position, so it is read as text.
    id <- if (is.null(id) || !length(id)) "" else as.character(id[[1]])
    i <- unname(e$idx[id])
    if (is.null(i) || !length(i) || is.na(i)) {
      e$unknown <- e$unknown + 1L
      return(NULL)
    }
    if (e$seen[i]) {
      e$duplicates <- c(e$duplicates, id)
      return(NULL)
    }
    e$seen[i] <- TRUE
    i
  }
  e
}

# Label rows no record filled, and report everything that was skipped.
.batch_close <- function(res, led, job) {
  missing <- !led$seen
  res$error_message[missing & is.na(res$error_message)] <- "not returned by provider"
  if (!is.null(getOption("llmr.log_file"))) for (i in seq_len(job$n)) {
    id <- list(reuse_hash = job$reuse_hash[i], draw = job$draw[i])
    changes <- job$adjustments[[i]]
    raw <- led$raw[[i]]
    reply <- NULL
    if (res$success[i] && !is.null(raw)) {
      reply <- .llmr_parse_response(raw, job$provider, job$config$model, ts = Sys.time(),
        schema_tool = .llmr_schema_tool(job$config, changes), adjustments = changes)
    }
    .llmr_log_event("batch", job$provider, job$config$model, led$status[[i]],
      response = reply, batch_id = job$batch_id, custom_id = job$custom_ids[i],
      raw_json = raw, error_message = if (!res$success[i]) res$error_message[i],
      context = list(record = id, endpoint = job$endpoint, schema_tool = .llmr_schema_tool(job$config, changes),
                     changes = if (!is.null(changes)) list(changes)))
  }
  notes <- c(
    if (any(missing)) paste("The provider omitted", .llmr_count(sum(missing), "submitted request")),
    if (led$malformed) paste(.llmr_count(led$malformed, "result line"), "could not be parsed"),
    if (led$unknown) paste(.llmr_count(led$unknown, "result"), "had an id that was not submitted"),
    if (length(led$duplicates)) paste0("Ignored ", .llmr_count(length(led$duplicates), "duplicate result"),
      " and kept the first (ids: ", paste(utils::head(unique(led$duplicates), 5L), collapse = ", "), ")"))
  if (length(notes)) {
    warning("Batch results: ", paste(notes, collapse = "; "), ".", call. = FALSE)
  }
  versions <- res$model_version
  res$model_version <- NULL
  attr(res, "model_version") <- versions
  res
}

#' Submit a batch job to a provider's batch API
#'
#' Use a batch for replies that may take longer than one HTTP request
#' allows. The provider runs the job on its servers. Some providers charge
#' less per token for batch requests. Use [llm_batch_status()] to check the
#' job and [llm_batch_fetch()] to get the results in submission order.
#'
#' OpenAI and Groq accept files. Anthropic accepts message batches.
#' Gemini accepts inline requests outside Vertex. Each request uses the
#' same body as [call_llm()]. LLMR assigns custom IDs in submission order
#' with `llmr-%06d`, starting at `llmr-000001`.
#'
#' With [llm_log_enable()] active, submission writes a `batch_request`
#' record for each request and fetching writes a `batch` record for each
#' result. Enable the log again if you fetch in another session. To read
#' the replies with [llm_mutate()], enable the log after fetching with
#' `reuse = TRUE` or `reuse = "only"`.
#' The batch functions contact the provider and cannot run under `"only"`.
#'
#' @param config An [llm_config] for a generative model. Its `timeout`
#'   limits each HTTP request. The job can keep running on the provider's
#'   server after a request ends. The job keeps your `api_url` or
#'   `base_url` for every batch operation. Supply a URL ending in
#'   `/chat/completions`, `/responses`, `/messages` or a Gemini model
#'   operation such as `/models/MODEL:generateContent`.
#'   LLMR rejects ambiguous URLs before uploading data.
#' @param messages An unnamed character vector (each element becomes one
#'   request's user message); a named character vector like
#'   `c(system = ..., user = ...)` (a single multi-role request); or a list
#'   with one element per request, where each element is any messages form
#'   accepted by [call_llm()]. Multimodal file parts are not supported in
#'   batch jobs.
#' @param state_path An optional file path for saving the job as RDS.
#'   Use an environment variable for the key. LLMR refuses to save a
#'   config that holds a literal key.
#' @return An `llmr_batch_job` with draw numbers and
#'   `adjustments` in submission order. It also holds the endpoint, declared
#'   schemas and simple settings such as temperature. It omits messages,
#'   hooks and unrecognized text.
#' @examples
#' \dontrun{
#' d <- data.frame(city = c("Tunis", "Lima"))
#' cfg <- llm_config("groq", "openai/gpt-oss-20b")
#' llm_log_enable("cities.jsonl")
#' msgs <- llm_render_messages(d, "Country of {city}?")
#' job <- llm_batch_submit(cfg, msgs, state_path = "cities.rds")
#' llm_batch_status(job)
#'
#' # Fetch after the job finishes.
#' answers <- llm_batch_fetch("cities.rds")
#' d$country <- answers$response_text
#' d$ok <- answers$success
#' llm_log_disable()
#' }
#' @inheritSection llm_fn Batching, chunking, and row packing
#' @seealso [llm_batch_status()], [llm_batch_fetch()], [llm_batch_cancel()];
#'   and, for the two synchronous senses of "batch", [get_batched_embeddings()]
#'   (embedding chunking) and [llm_mutate()] (`.rows_per_prompt` row packing).
#' @export
llm_batch_submit <- function(config, messages, state_path = NULL) {
  stopifnot(inherits(config, "llm_config"))
  if (length(messages)) config <- .llmr_local_config(config)
  if (.is_embedding_config(config)) {
    stop("Batch jobs are supported for generative configs only.", call. = FALSE)
  }
  msgs <- .batch_inputs(messages)
  custom_ids <- sprintf("llmr-%06d", seq_along(msgs))

  spec <- .llmr_provider(config$provider)
  if (spec$batch == "none") {
    supported <- names(Filter(function(x) x$batch != "none", .llmr_providers))
    stop("Provider '", config$provider, "' has no supported batch API in LLMR. ",
         "Supported: ", paste(supported, collapse = ", "), ".", call. = FALSE)
  }
  if (spec$batch == "gemini" && .gemini_is_vertex(config)) {
    stop("Gemini batch jobs are supported on the developer API, not Vertex.", call. = FALSE)
  }

  if (identical(llm_log_active()$reuse, "only"))
    .llmr_reuse_miss(config, reason = "Submitting a batch requires a live request.")
  reserved <- new.env(parent = emptyenv())
  base <- .batch_api_base(config)
  requests <- lapply(seq_along(msgs), function(i) {
    .llmr_call_context <- .llmr_new_context()
    .llmr_identify(config, msgs[[i]], reserved, batch = TRUE)
  })
  missing <- vapply(requests, function(r) is.null(r$draw), TRUE)
  if (any(missing)) warning(.llmr_count(sum(missing), "batch request"), " could not be hashed.", call. = FALSE)
  job <- switch(spec$batch,
    openai    = .batch_submit_openai(config, requests, custom_ids, base),
    anthropic = .batch_submit_anthropic(config, requests, custom_ids, base),
    gemini    = .batch_submit_gemini(config, requests, custom_ids)
  )
  job$endpoint <- requests[[1]]$endpoint
  job$adjustments <- lapply(requests, function(r) {
    changes <- .llmr_adjustments(r$changes)
    attr(changes, "settings") <- .llmr_settings(r$body, changes)
    changes
  })
  job$reuse_hash <- vapply(requests, function(r) r$reuse_hash %||% NA_character_, "")
  job$draw <- vapply(requests, function(r) r$draw %||% NA_integer_, 0L)
  if (!is.null(getOption("llmr.log_file"))) for (i in seq_along(requests)) {
    id <- requests[[i]]
    .llmr_count_draw(id)
    .llmr_log_event("batch_request", config$provider, config$model,
      request = list(body = list(data = id$body)), batch_id = job$batch_id,
      custom_id = custom_ids[i], context = list(record = id, changes = id$changes,
                                               endpoint = id$endpoint))
  }
  if (!is.null(state_path)) job$state_path <- state_path
  .llmr_batch_save(job, state_path)
}

#' Check the status of a batch job
#'
#' @param job An `llmr_batch_job` from [llm_batch_submit()], or the path to one
#'   saved with `state_path`.
#' @return A one-row tibble with `provider`, `batch_id`, `status` (provider's
#'   wording; `"completed"`/`"ended"`/`"done"` mean ready), `n_total`,
#'   `n_completed` and `n_failed` (NA if the provider does not report counts).
#' @seealso [llm_batch_submit()], [llm_batch_fetch()]
#' @export
llm_batch_status <- function(job) {
  job <- .llmr_batch_load(job)
  switch(.llmr_provider(job$provider)$batch,
    openai    = .batch_status_openai(job),
    anthropic = .batch_status_anthropic(job),
    gemini    = .batch_status_gemini(job)
  )
}

#' Fetch the results of a batch job
#'
#' Retrieves a finished job and returns one row per submitted request in
#' submission order. The rows contain the core result columns of
#' [call_llm_par()] (response text, success, finish reason, token counts
#' including cached tokens, response id and raw JSON). Batch results have no
#' `duration`, `status_code`, `error_code`, or `bad_param` columns, and a
#' failed row's `finish_reason` is `NA`.
#'
#' Rows for failed requests carry the provider's error message. A request
#' the provider did not return is marked "not returned by provider". A reply
#' that cannot be read is a failed row with the reason. The function gives one
#' warning for unparseable result lines, results for ids that were not
#' submitted, and duplicate results; it keeps the first result for each id.
#' Parse structured replies afterwards with [llm_parse_structured_col()] or
#' [llm_parse_tags_col()], exactly as for live results.
#'
#' @inheritParams llm_batch_status
#' @return A tibble with `custom_id` plus the diagnostic columns described
#'   above. The `model_version` attribute gives the served model for each
#'   row as a character vector, with `NA` where the model is unknown.
#'   The function stops if the job is unfinished. Check [llm_batch_status()].
#' @export
llm_batch_fetch <- function(job) {
  job <- .llmr_batch_load(job)
  switch(.llmr_provider(job$provider)$batch,
    openai    = .batch_fetch_openai(job),
    anthropic = .batch_fetch_anthropic(job),
    gemini    = .batch_fetch_gemini(job)
  )
}

#' Cancel a batch job
#'
#' @inheritParams llm_batch_status
#' @return The provider's response, invisibly.
#' @export
llm_batch_cancel <- function(job) {
  job <- .llmr_batch_load(job)
  req <- .batch_job_request(job)
  suffix <- if (.llmr_provider(job$provider)$batch == "gemini") ":cancel" else "/cancel"
  resp <- httr2::req_url(req, paste0(req$url, suffix)) |>
    httr2::req_method("POST") |>
    .batch_api_perform(job$config)
  invisible(httr2::resp_body_json(resp))
}

# Gemini supplies the collection name as part of its job ID.
.batch_job_request <- function(job) {
  config <- job$config
  protocol <- .llmr_provider(job$provider)$batch
  base <- .batch_api_base(config)
  path <- if (protocol == "gemini") job$batch_id else paste0("/batches/", job$batch_id)
  headers <- .llmr_auth_headers(config, model = if (protocol == "openai") config$model)
  if (protocol == "anthropic") headers[["anthropic-version"]] <- "2023-06-01"
  httr2::request(paste0(base, path)) |> httr2::req_headers(!!!headers)
}

.batch_submit_openai <- function(config, requests, custom_ids, base) {
  endpoint <- if (identical(requests[[1]]$endpoint, "responses")) "/v1/responses" else "/v1/chat/completions"
  lines <- vapply(seq_along(requests), function(i) {
    as.character(jsonlite::toJSON(list(
      custom_id = custom_ids[[i]],
      method = "POST",
      url = endpoint,
      body = requests[[i]]$body
    ), auto_unbox = TRUE, null = "null", digits = 22))
  }, character(1))

  tmp <- tempfile(fileext = ".jsonl")
  on.exit(unlink(tmp), add = TRUE)
  writeLines(lines, tmp, useBytes = TRUE)

  up <- httr2::request(paste0(base, "/files")) |>
    httr2::req_headers(!!!.llmr_auth_headers(config)) |>
    httr2::req_body_multipart(
      purpose = "batch",
      file = curl::form_file(tmp, type = "application/jsonl")
    ) |>
    .batch_api_perform(config) |>
    httr2::resp_body_json()

  created <- httr2::request(paste0(base, "/batches")) |>
    httr2::req_headers(!!!.llmr_auth_headers(config)) |>
    httr2::req_body_json(list(
      input_file_id = up[["id"]],
      endpoint = endpoint,
      completion_window = "24h"
    )) |>
    .batch_api_perform(config) |>
    httr2::resp_body_json()

  .llmr_batch_job(config$provider, config, created[["id"]], custom_ids,
                  extra = list(input_file_id = up[["id"]]))
}

.batch_status_openai <- function(job) {
  j <- .batch_job_request(job) |>
    .batch_api_perform(job$config) |>
    httr2::resp_body_json()
  counts <- j[["request_counts"]]
  tibble::tibble(
    provider = job$provider, batch_id = job$batch_id,
    status = j[["status"]] %||% NA_character_,
    n_total = .llmr_integer_count(counts[["total"]] %||% job$n, "request"),
    n_completed = .llmr_integer_count(counts[["completed"]], "request"),
    n_failed = .llmr_integer_count(counts[["failed"]], "request")
  )
}

.batch_fetch_openai <- function(job) {
  base <- .batch_api_base(job$config)
  j <- .batch_job_request(job) |>
    .batch_api_perform(job$config) |>
    httr2::resp_body_json()
  if (!identical(j[["status"]], "completed")) {
    stop("Batch job is not finished (status: ", j[["status"]] %||% "unknown",
         "). Poll with llm_batch_status().", call. = FALSE)
  }

  read_jsonl <- function(file_id) {
    if (is.null(file_id)) return(character(0))
    txt <- httr2::request(paste0(base, "/files/", file_id, "/content")) |>
      httr2::req_headers(!!!.llmr_auth_headers(job$config)) |>
      .batch_api_perform(job$config) |>
      httr2::resp_body_string()
    strsplit(txt, "\n", fixed = TRUE)[[1]]
  }

  .batch_read_jsonl(job, c(read_jsonl(j[["output_file_id"]]), read_jsonl(j[["error_file_id"]])))
}

.batch_submit_anthropic <- function(config, requests, custom_ids, base) {
  requests <- lapply(seq_along(requests), function(i) {
    list(custom_id = custom_ids[[i]], params = requests[[i]]$body)
  })
  created <- httr2::request(paste0(base, "/batches")) |>
    httr2::req_headers(
      !!!.llmr_auth_headers(config),
      "anthropic-version" = "2023-06-01") |>
    httr2::req_body_json(list(requests = requests)) |>
    .batch_api_perform(config) |>
    httr2::resp_body_json()
  .llmr_batch_job("anthropic", config, created[["id"]], custom_ids)
}

.batch_status_anthropic <- function(job) {
  j <- .batch_job_request(job) |>
    .batch_api_perform(job$config) |>
    httr2::resp_body_json()
  rc <- j[["request_counts"]]
  tibble::tibble(
    provider = "anthropic", batch_id = job$batch_id,
    status = j[["processing_status"]] %||% NA_character_,
    n_total = job$n,
    n_completed = .llmr_integer_count(rc[["succeeded"]], "request"),
    n_failed = sum(vapply(c("errored", "expired", "canceled"), function(key)
      .llmr_integer_count(rc[[key]] %||% 0L, "request"), 0L))
  )
}

.batch_fetch_anthropic <- function(job) {
  req <- .batch_job_request(job)
  j <- req |>
    .batch_api_perform(job$config) |>
    httr2::resp_body_json()
  if (!identical(j[["processing_status"]], "ended")) {
    stop("Batch job is not finished (status: ", j[["processing_status"]] %||% "unknown",
         "). Poll with llm_batch_status().", call. = FALSE)
  }
  # A gateway can relay an upstream URL. Keep the configured host.
  results <- if (is.null(job$config$model_params$api_url)) j[["results_url"]] else paste0(req$url, "/results")
  txt <- httr2::req_url(req, results) |>
    .batch_api_perform(job$config) |>
    httr2::resp_body_string()

  .batch_read_jsonl(job, strsplit(txt, "\n", fixed = TRUE)[[1]])
}

.batch_read_jsonl <- function(job, lines) {
  res <- .batch_empty_results(job$n, job$custom_ids)
  led <- .batch_ledger(job$custom_ids)
  anthropic <- .llmr_provider(job$provider)$batch == "anthropic"
  path <- if (anthropic) c("result", "message") else c("response", "body")
  for (ln in lines) {
    if (!nzchar(trimws(ln))) next
    rec <- tryCatch(jsonlite::parse_json(ln, simplifyVector = FALSE), error = function(e) NULL)
    if (!is.list(rec)) { led$malformed <- led$malformed + 1L; next }
    i <- led$claim(rec[["custom_id"]])
    if (is.null(i)) next
    tool <- NULL
    if (anthropic) {
      result <- rec[["result"]]
      if (!identical(result[["type"]], "succeeded")) {
        reason <- .llmr_error_fields(result[["error"]], result[["type"]] %||% "batch request failed")$reason
        res$error_message[i] <- as.character(reason)
        next
      }
      body <- result[["message"]]
      tool <- .llmr_schema_tool(job$config, job$adjustments[[i]])
      success <- TRUE
    } else {
      response <- rec[["response"]]
      body <- if (is.list(response)) response[["body"]]
      led$status[[i]] <- response[["status_code"]] %||% NA_integer_
      success <- is.list(body) && length(body) > 0L && (response[["status_code"]] %||% 500) < 400 &&
        is.null(rec[["error"]]) && is.null(body[["error"]])
    }
    if (is.list(body) && !is.null(getOption("llmr.log_file")))
      led$raw[i] <- .batch_bodies(ln, path, list(body))
    if (success) {
      res <- .batch_fill_success(res, i, body, tool)
    } else {
      fallback <- .llmr_error_fields(body, "batch request failed")$reason
      res$error_message[i] <- as.character(.llmr_error_fields(rec, fallback)$reason)
    }
  }
  .batch_close(res, led, job)
}

.batch_submit_gemini <- function(config, requests, custom_ids) {
  requests <- lapply(seq_along(requests), function(i) {
    list(request = requests[[i]]$body, metadata = list(key = custom_ids[[i]]))
  })
  endpoint <- .gemini_developer_endpoint(config, "batchGenerateContent")
  endpoint <- sub(":[^/:]+/?$", ":batchGenerateContent", endpoint)
  created <- httr2::request(endpoint) |>
    httr2::req_headers(
      "Content-Type" = "application/json",
      !!!.llmr_auth_headers(config)) |>
    httr2::req_body_json(list(batch = list(
      display_name = paste0("llmr-", format(Sys.time(), "%Y%m%d%H%M%S")),
      input_config = list(requests = list(requests = requests))
    ))) |>
    .batch_api_perform(config) |>
    httr2::resp_body_json()
  # the operation name ("batches/xxx") is the job handle
  .llmr_batch_job("gemini", config, created[["name"]], custom_ids)
}

.gemini_batch_get <- function(job) {
  resp <- .batch_job_request(job) |>
    .batch_api_perform(job$config)
  j <- httr2::resp_body_json(resp)
  if (!is.null(getOption("llmr.log_file"))) attr(j, "raw") <- httr2::resp_body_string(resp)
  j
}

.batch_status_gemini <- function(job) {
  j <- .gemini_batch_get(job)
  state <- j[["metadata"]][["state"]] %||% if (isTRUE(j[["done"]])) "done" else "running"
  tibble::tibble(
    provider = "gemini", batch_id = job$batch_id,
    status = as.character(state),
    n_total = job$n, n_completed = NA_integer_, n_failed = NA_integer_
  )
}

.batch_fetch_gemini <- function(job) {
  j <- .gemini_batch_get(job)
  if (!isTRUE(j[["done"]])) {
    stop("Batch job is not finished (state: ",
         j[["metadata"]][["state"]] %||% "running", "). Poll with llm_batch_status().",
         call. = FALSE)
  }
  path <- c("response", "inlinedResponses", "inlinedResponses")
  inlined <- tryCatch(j[[path]], error = function(e) NULL)
  res <- .batch_empty_results(job$n, job$custom_ids)
  if (is.null(inlined)) {
    stop("This Gemini batch did not return inline responses; file-based output ",
         "is not supported by llm_batch_fetch() yet.", call. = FALSE)
  }
  led <- .batch_ledger(job$custom_ids)
  raw <- attr(j, "raw", exact = TRUE)
  replies <- lapply(inlined, function(item) if (is.list(item)) item[["response"]])
  if (!is.null(raw)) bodies <- .batch_bodies(raw, c(path, "*", "response"), replies)
  for (k in seq_along(inlined)) {
    item <- inlined[[k]]
    if (!is.list(item)) { led$malformed <- led$malformed + 1L; next }
    i <- led$claim(item[["metadata"]][["key"]])
    if (is.null(i)) next
    if (is.list(replies[[k]])) {
      if (!is.null(raw)) led$raw[i] <- bodies[k]
      res <- .batch_fill_success(res, i, replies[[k]])
    } else {
      msg <- .llmr_error_fields(item, "batch request failed")$reason
      res$error_message[i] <- as.character(msg)
    }
  }
  .batch_close(res, led, job)
}

# Follow the same path as the parsed result, keeping the original spelling
# of numbers and strings. A quoted token can contain any of the delimiters.
.batch_bodies <- function(text, path, replies) {
  pattern <- '"(?:[^"\\\\]++|\\\\.)*+"|[][{}:,]|[^][{}:,"[:space:]]+'
  hits <- gregexpr(pattern, text, perl = TRUE)[[1L]]
  tokens <- regmatches(text, list(hits))[[1L]]
  last <- hits + attr(hits, "match.length") - 1L
  level <- cumsum((tokens %in% c("{", "[")) - (tokens %in% c("}", "]")))

  # Each pair of adjacent separators bounds one whole value. The wildcard
  # visits the elements of Gemini's results array in their original order.
  select <- function(first, end, path) {
    if (!length(path)) return(substr(text, hits[first], last[end]))
    if (first >= end || !tokens[first] %in% c("{", "[")) return(NA_character_)
    at <- first:end
    direct <- at[level[at] == level[first]]
    commas <- direct[tokens[direct] == ","]
    if (path[1L] == "*") {
      starts <- c(first, commas) + 1L
      ends <- c(commas, end) - 1L
      return(vapply(seq_along(starts), function(i)
        select(starts[i], ends[i], path[-1L]), ""))
    }
    colons <- direct[tokens[direct] == ":"]
    names <- tokens[colons - 1L]
    escaped <- grepl("\\", names, fixed = TRUE)
    keys <- substring(names, 2L, nchar(names) - 1L)
    keys[escaped] <- vapply(names[escaped], jsonlite::parse_json, "")
    i <- match(path[1L], keys)
    if (is.na(i)) return(NA_character_)
    select(colons[i] + 1L, c(commas, end)[i] - 1L, path[-1L])
  }

  slices <- select(1L, length(tokens), path)
  lapply(seq_along(replies), function(i) {
    if (!is.list(replies[[i]])) return(NULL)
    slice <- slices[i]
    if (!is.na(slice) && identical(jsonlite::parse_json(slice), replies[[i]])) return(slice)
    warning("Cannot identify the raw batch reply at position ", i, ". Skipping its body.",
            call. = FALSE)
    NULL
  })
}
