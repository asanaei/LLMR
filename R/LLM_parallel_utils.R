# Build experiment frames and run their rows in parallel.

.compose_msg <- function(user, sys = NULL) {
  if (is.null(sys) || (length(sys) == 1L && is.na(sys))) {
    user
  } else {
    c(system = sys, user = user)
  }
}

.unnest_config_to_cols <- function(results_df) {
  configs <- results_df$config
  for (key in c("provider", "model")) {
    if (!key %in% names(results_df))
      results_df[[key]] <- sapply(configs, function(cfg) cfg[[key]] %||% NA_character_)
  }
  all_model_param_names <- unique(unlist(lapply(configs, function(cfg) names(cfg$model_params))))
  if (length(all_model_param_names)) {
    columns <- lapply(all_model_param_names, function(key) {
      vals <- lapply(configs, function(cfg) cfg$model_params[[key]])
      scalar <- vapply(vals, function(x) is.null(x) || (is.atomic(x) && length(x) == 1L), TRUE)
      if (all(scalar)) .llmr_scalar_column(vals) else vals
    })
    params_df <- tibble::as_tibble(stats::setNames(columns, all_model_param_names))
    duplicates <- intersect(names(params_df), names(results_df))
    for (key in duplicates) {
      if (!identical(params_df[[key]], results_df[[key]]))
        warning(sprintf(
          "Parameter '%s' is present both in the input data and in the config; keeping the existing column.", key))
    }
    results_df <- dplyr::bind_cols(results_df, params_df[setdiff(names(params_df), duplicates)])
  }

  params <- union(c("provider", "model"), all_model_param_names)
  result <- c("response_text", "raw_response_json", "success", "error_message")
  meta <- setdiff(names(results_df), c(params, "config", result))
  columns <- c(meta, params, result)
  columns <- columns[columns %in% names(results_df)]
  results_df[, c(columns, setdiff(names(results_df), columns))]
}

.llmr_empty_comparison <- function(index) {
  fields <- .llmr_result_columns(0L)
  out <- tibble::tibble(!!!index, provider = character(), model = character(),
                        !!!fields[c("response_text", "raw_response_json", "success",
                                    "error_message", "finish_reason")])
  class(out) <- c("llmr_experiment", class(out))
  out
}

#' Vary one setting for a fixed message
#'
#' [call_llm_par()] runs one row per value. If LLMR knows a model rejects
#' a fixed temperature, it omits the value and records the change. In a
#' temperature sweep, it fails rows with rejected values before sending.
#' Check `bad_param` and `success`. If a field is absent from the entire
#' API, such as `seed` on Anthropic, LLMR omits it even in a sweep.
#'
#' @param base_config Base llm_config object to modify.
#' @param param_name Character. Name of the parameter to vary
#'   (e.g., "temperature", "max_tokens").
#' @param param_values Vector. Values to test for the parameter.
#' @param messages A character vector or a list of message objects
#'   (same for all calls).
#' @param ... Additional arguments passed to `call_llm_par`
#'   (e.g., tries, verbose, progress).
#'
#' @return An `llmr_experiment` tibble with a column named by `param_name`,
#'   the `config` and `messages` columns and the results of [call_llm_par()].
#'
#' @seealso \code{\link{setup_llm_parallel}}, \code{\link{reset_llm_parallel}},
#'   \code{\link{call_llm_par}}
#' @export
#'
#' @examples
#' \dontrun{
#'   # Temperature sweep
#'   config <- llm_config("deepseek", "deepseek-flash", thinking = FALSE)
#'   messages <- "Give one reason to use a public library."
#'   temperatures <- c(0, 0.3, 0.7, 1.0, 1.5)
#'
#'   setup_llm_parallel(workers = 4, verbose = TRUE)
#'   results <- call_llm_sweep(config, "temperature", temperatures, messages)
#'   as.data.frame(results)[c("temperature", "success", "response_text")]
#'   reset_llm_parallel(verbose = TRUE)
#' }
call_llm_sweep <- function(base_config,
                           param_name,
                           param_values,
                           messages,
                           ...) {
  if (length(param_values) == 0) {
    warning("No parameter values provided. Returning empty tibble.")
    return(.llmr_empty_comparison(list(swept_param_name = character())))
  }

  # The provider determines S3 dispatch and belongs on the config itself.
  top_level <- c("provider", "model", "api_key", "embedding",
                 "troubleshooting", "no_change")

  experiments <- tibble::tibble(
    !!param_name := param_values, # Use the actual parameter name directly
    config = lapply(param_values, function(val) {
      modified_config <- base_config
      if (param_name %in% top_level) {
        modified_config[[param_name]] <- val
        class(modified_config) <- c("llm_config", modified_config$provider)
      } else {
        if (is.null(modified_config$model_params)) modified_config$model_params <- list()
        modified_config$model_params[[param_name]] <- val
      }
      modified_config
    }),
    messages = rep(list(messages), length(param_values))
  )

  call_llm_par(experiments, ...)
}

#' Send several messages with the same configuration
#'
#' [call_llm_broadcast()] runs one request per element of `messages`.
#'
#' @param config Single llm_config object to use for all calls.
#' @param messages A character vector, with one prompt per element, or a
#'   list of pre-formatted message lists.
#' @param ... Additional arguments passed to `call_llm_par`
#'   (e.g., tries, verbose, progress).
#'
#' @return An `llmr_experiment` tibble with message_index metadata, provider,
#'   model, all model parameters, response_text, raw_response_json, success,
#'   error_message, and the other diagnostics in [call_llm_par()]. Its `config`
#'   list-column allows [llm_par_resume()] to re-run failures.
#'
#' @seealso \code{\link{setup_llm_parallel}}, \code{\link{reset_llm_parallel}},
#'   \code{\link{call_llm_par}}, \code{\link{llm_fn}}, \code{\link{llm_mutate}}
#'
#' @export
#'
#' @examples
#' \dontrun{
#'   # Broadcast different questions
#'   config <- llm_config(provider = "groq", model = "openai/gpt-oss-20b")
#'
#'   messages <- list(
#'     list(list(role = "user", content = "What is 2+2?")),
#'     list(list(role = "user", content = "What is 3*5?")),
#'     list(list(role = "user", content = "What is 10/2?"))
#'   )
#'
#'   setup_llm_parallel(workers = 4, verbose = TRUE)
#'   results <- call_llm_broadcast(config, messages)
#'   reset_llm_parallel(verbose = TRUE)
#' }
call_llm_broadcast <- function(config,
                               messages,
                               ...) {
  if (is.character(messages))
    messages <- as.list(messages)

  experiments <- tibble::tibble(
    message_index = seq_along(messages),
    config = rep(list(config), length(messages)),
    messages = messages
  )

  call_llm_par(experiments, ...)
}

#' Compare configurations on one message
#'
#' [call_llm_compare()] sends the same message with each configuration.
#'
#' @param configs_list A list of llm_config objects to compare.
#' @param messages A character vector or a list of message objects
#'   (same for all configs).
#' @param ... Additional arguments passed to `call_llm_par`
#'   (e.g., tries, verbose, progress).
#'
#' @return An `llmr_experiment` tibble with config_index metadata, provider,
#'   model, all varying model parameters, response_text, raw_response_json,
#'   success, error_message, and the other diagnostics in [call_llm_par()].
#'   Its `config` list-column allows [llm_par_resume()] to re-run failures.
#'
#' @seealso \code{\link{setup_llm_parallel}}, \code{\link{reset_llm_parallel}},
#'   \code{\link{call_llm_par}}
#' @export
#'
#' @examples
#' \dontrun{
#'   # Compare different models
#'   config1 <- llm_config(provider = "openai", model = "gpt-6-luna")
#'   config2 <- llm_config(provider = "groq", model = "openai/gpt-oss-20b")
#'
#'   configs_list <- list(config1, config2)
#'   messages <- "Explain quantum computing"
#'
#'   setup_llm_parallel(workers = 4, verbose = TRUE)
#'   results <- call_llm_compare(configs_list, messages)
#'   reset_llm_parallel(verbose = TRUE)
#' }
call_llm_compare <- function(configs_list,
                             messages,
                             ...) {
  if (length(configs_list) == 0) {
    warning("No configs provided. Returning empty tibble.")
    return(.llmr_empty_comparison(list(config_index = integer())))
  }

  experiments <- tibble::tibble(
    config_index = seq_along(configs_list),
    config = configs_list,
    messages = rep(list(messages), length(configs_list))
  )

  call_llm_par(experiments, ...)
}

.llmr_default_workers <- function(rows = Inf, slots = NULL) {
  if (!is.null(slots)) return(min(rows, slots))

  cores <- parallelly::availableCores(which = "all")
  n <- min(cores)
  # Linux can report the full hardware count through several sources.
  # An explicit maximum can also cap the count reported as "system".
  hardware <- c("system", "/proc/self/status", "cgroups.cpuset",
                "cgroups2.cpuset.cpus", "cgroups2.cpuset.cpus.effective", "nproc")
  limits <- c(cores[!names(cores) %in% hardware], getOption("parallelly.availableCores.max"))
  limited <- !isTRUE(n == cores["system"]) || any(limits <= n | limits < 8L)
  min(rows, max(if (limited) 1L else 8L, n - 1L))
}

# Workers spend most of their time waiting for network replies.
.llmr_worker_plan <- function(strategy, workers) {
  old <- options(parallelly.maxWorkers.localhost = Inf)
  on.exit(options(old))
  future::plan(strategy, workers = workers)
}

# Keep the worker in the package namespace so its closure contains no experiment data.
.llmr_par_worker <- function(row, tries, wait_seconds, backoff_factor, memoize,
                             start_jitter, parent_pid, log_file, log_messages, quiet, timeout, tick, run = NULL) {
  if (!is.null(tick)) on.exit(tick(), add = TRUE)
  if (Sys.getpid() != parent_pid) {
    old <- options(llmr.log_file = log_file, llmr.log_messages = log_messages,
                   llmr.log_parallel = run, llmr.quiet = quiet,
                   llmr.timeout = timeout)
    on.exit(options(old), add = TRUE)
  }

  as_char_or_na <- function(x) {
    if (!length(x) || all(is.na(x))) return(NA_character_)
    as.character(x[[1]])
  }
  if (start_jitter > 0)
    Sys.sleep(.llmr_preserve_seed(stats::runif(1, 0, start_jitter), reseed = TRUE))

  start_time <- Sys.time()
  elapsed <- function() as.numeric(difftime(Sys.time(), start_time, units = "secs"))
  raw_json_str <- NA_character_

  tryCatch({
    if (inherits(row$adapted, "error")) stop(row$adapted)
    if (!is.null(row$bad_param)) {
      .llmr_error(sprintf("%s cannot use the varied setting `%s`. Omit it or choose another model.",
                          row$config$model, row$bad_param),
                  "param", provider = row$config$provider, model = row$config$model,
                  param = row$bad_param, call = NULL)
    }
    if (inherits(row$record, "error")) stop(row$record)
    row$attempt <- new.env(parent = emptyenv())
    .llmr_prepared_row <- row
    result_content <- call_llm_robust(
      config        = row$config,
      messages      = row$messages,
      tries         = tries,
      wait_seconds  = wait_seconds,
      backoff_factor= backoff_factor,
      verbose       = FALSE,
      memoize       = memoize
    )

    raw_json_str <- attr(result_content, "raw_json") %||% NA_character_

    is_obj <- inherits(result_content, "llmr_response")
    local_embedding <- identical(row$config$provider, "llamacpp") &&
      (isTRUE(row$config$managed) || is.null(row$config$model_params$api_url)) &&
      .is_embedding_config(row$config)
    # Keep the reuse flag out of the text representation of a provider list.
    if (!is_obj && !local_embedding && !is.null(row$record$position) && is.list(result_content))
      result_content$reused <- NULL
    u <- tokens(result_content)
    result <- .llmr_result_columns(1L)
    result$response_text <- if (local_embedding) NA_character_ else as.character(result_content)
    result$raw_response_json <- raw_json_str
    result$success <- TRUE
    result$finish_reason <- finish_reason(result_content)
    result$sent_tokens <- .llmr_integer_count(u[["sent"]])
    result$rec_tokens <- .llmr_integer_count(u[["rec"]])
    result$total_tokens <- .llmr_integer_count(u[["total"]])
    result$reasoning_tokens <- .llmr_integer_count(u[["reasoning"]])
    result$cached_tokens <- .llmr_integer_count(u[["cached"]])
    result$response_id <- if (is_obj) as_char_or_na(result_content$response_id) else NA_character_
    result$duration <- if (is_obj) result_content$duration_s else elapsed()
    result$response <- list(if (is_obj || local_embedding) result_content)
    result$row_index <- row$index
    result
  }, error = function(e) {
    result <- .llmr_result_columns(1L)
    result$row_index <- row$index
    result$success <- FALSE
    result$error_message <- conditionMessage(e)
    result$duration <- elapsed()
    field <- function(name) tryCatch(e[[name]], error = function(...) NULL)
    result$status_code <- .as_int1(field("status_code"))
    result$response_id <- as_char_or_na(field("request_id"))
    result$bad_param <- as_char_or_na(field("param"))
    result$error_code <- as_char_or_na(field("code"))
    if (inherits(row$adapted, "error") || !is.null(row$bad_param) || isFALSE(row$attempt$sent) ||
        inherits(row$record, "error") || inherits(e, "llmr_reuse_miss"))
      result$error_code <- "llmr_not_sent"
    hit <- grep("^llmr_api_(.+)_error$", class(e), value = TRUE)
    reason <- if (inherits(e, "llmr_reuse_miss")) "reuse_miss"
              else if (length(hit)) sub("^llmr_api_(.+)_error$", "\\1", hit[[1]]) else "unknown"
    result$finish_reason <- paste0("error:", reason)
    body <- field("response_body")
    result$raw_response_json <- if (!is.null(body)) {
      tryCatch(as.character(jsonlite::toJSON(body, auto_unbox = TRUE, null = "null")),
               error = function(...) raw_json_str)
    } else raw_json_str
    result
  })
}

#' Run one model call per row
#'
#' Each row pairs a configuration with a message. LLMR keeps the other
#' columns and returns results in input order. Printing the result gives
#' a summary line. Use `as.data.frame()` to display the rows.
#'
#' @param experiments A data frame with a `config` list-column of
#'   [llm_config()] objects. The `messages` column holds one string per
#'   row or a list with one [call_llm()] message specification per row.
#' @param simplify If TRUE (default), puts the provider, model, and model
#'   parameters from each row's config into separate columns for filtering
#'   and grouping.
#' @param tries Integer. Total number of attempts per call (first call plus
#'   retries). Default is 10.
#' @param wait_seconds Numeric. Initial wait time (seconds) before retry.
#'   Default is 2.
#' @param backoff_factor Multiplier for successive waits. The default
#'   is `120^(1/tries)`.
#' @param verbose Logical. If TRUE, prints progress and debug information.
#' @param memoize Logical. If TRUE, enables caching for identical requests.
#'   Under a multisession plan, each worker process keeps its own cache, so
#'   identical requests are cached separately by each worker.
#' @param max_workers Number of workers to start for this call. The default
#'   (`NULL`) depends on the number of rows and the model. LLMR ignores
#'   this argument when you have already set up workers.
#' @param progress Logical. If TRUE, shows a progress bar.
#' @param start_jitter Each call starts after a uniformly distributed delay
#'   between 0 and \code{start_jitter} seconds. The default is 0 (no delay);
#'   set a few seconds when launching very large runs against a provider with
#'   strict burst limits.
#'
#' @return An `llmr_experiment` tibble containing all original columns plus:
#' \itemize{
#'   \item \code{response_text} - assistant text (or \code{NA} on failure)
#'   \item \code{raw_response_json} - raw JSON string (on failure: the
#'         provider's error body when available)
#'   \item \code{success}, \code{error_message}
#'   \item \code{finish_reason} - e.g. "stop", "length", "filter", "tool",
#'         or "error:`category`"
#'   \item `sent_tokens`, `rec_tokens`, `total_tokens`, `reasoning_tokens`
#'         and `cached_tokens`
#'   \item \code{response_id}
#'   \item \code{duration} - seconds
#'   \item \code{status_code}, \code{error_code}, \code{bad_param} - error
#'         diagnostics (NA on success). `error_code` is `"llmr_not_sent"`
#'         when LLMR rejects a row before sending it.
#'   \item \code{response} - the full \code{llmr_response} object
#'         (or \code{NULL} on failure)
#' }
#'
#' The `response` column holds `llmr_response` objects on success, or `NULL`
#' on failure. For managed local embeddings it holds the embedding response
#' and `response_text` is `NA`.
#'
#' Each request has the time limit set by [llm_config()] (600 seconds
#' by default). A row that reaches the limit fails with `success = FALSE`
#' and `finish_reason = "error:timeout"`. LLMR does not send it again.
#' [call_llm_robust()] retries failures to connect.
#' With [llm_log_enable()] set to `reuse = "only"`, a missing reply
#' gives a failed row with `finish_reason = "error:reuse_miss"`.
#'
#' @section Workers and memory:
#' [call_llm_par()] gives each worker one row at a time. Each worker is
#' an R process. Calls to a hosted model spend most of their time waiting
#' for the network, so you can safely run more workers than CPU cores if
#' you have enough memory. On Linux, a multisession worker used about
#' 135 MiB of resident memory after a small request. Larger inputs and
#' extra packages can raise that figure.
#'
#' LLMR defaults to one fewer worker than the number of available cores,
#' with a minimum of eight. The minimum falls to one when a job scheduler,
#' `R CMD check`, or a setting such as `mc.cores` limits the core count.
#' [call_llm_par()] starts at most one worker per row by default. It runs
#' each managed local model separately and uses one worker per server slot,
#' up to the number of rows for that model.
#'
#' With the future package's default sequential strategy, LLMR starts
#' temporary multisession workers. LLMR keeps a worker pool you set up with
#' [setup_llm_parallel()] or [future::plan()]. Use
#' `setup_llm_parallel(strategy = "sequential")` to run in the current
#' R process.
#'
#' @section Runners in other packages:
#' When a function in the LLMR family accepts `.runner`, you can pass
#' [call_llm_par()] or a function of `experiments` and `...` that returns
#' one result per input row in order. Include the columns the calling
#' function needs, such as `response_text` and `success`. A custom function
#' can supply replies without sending requests.
#'
#' @section Random numbers:
#' The call preserves the caller's random stream. Each row gets its own
#' parallel random stream. If a hook draws random numbers, repeating the
#' same run with no draws in between gives the hook the same numbers.
#'
#' @seealso
#' To set up the environment, see \code{\link{setup_llm_parallel}} and
#' \code{\link{reset_llm_parallel}}.
#' For simpler, pre-configured parallel tasks, see
#' \code{\link{call_llm_broadcast}}, \code{\link{call_llm_sweep}}, and
#' \code{\link{call_llm_compare}}.
#' To create experiment designs, see \code{\link{build_factorial_experiments}}.
#' @export
#'
#' @examples
#' \dontrun{
#' # Simple example: Compare two models on one prompt
#' cfg1 <- llm_config("openai", "gpt-6-luna")
#' cfg2 <- llm_config("groq", "openai/gpt-oss-20b")
#'
#' experiments <- tibble::tibble(
#'   model_id = c("gpt-6-luna", "openai/gpt-oss-20b"),
#'   config = list(cfg1, cfg2),
#'   messages = "Count the number of the letter e in this word: Freundschaftsbeziehungen "
#' )
#'
#' setup_llm_parallel(workers = 2)
#' results <- call_llm_par(experiments, progress = TRUE)
#' reset_llm_parallel()
#'
#' as.data.frame(results)[c("model_id", "response_text")]
#'
#' }
call_llm_par <- function(experiments,
                         simplify = TRUE,
                         tries = 10,
                         wait_seconds = 2,
                         backoff_factor = 120^(1/tries),
                         verbose = FALSE,
                         memoize = FALSE,
                         max_workers = NULL,
                         progress = FALSE,
                         start_jitter = 0) {
  if (progress && !requireNamespace("progressr", quietly = TRUE)) {
    warning("The 'progressr' package is not available. Progress tracking will be disabled.")
    progress <- FALSE
  }

  log <- llm_log_active()
  if (memoize && !isFALSE(log$reuse))
    stop("Set memoize = FALSE when reading replies from a log.", call. = FALSE)
  if (!is.data.frame(experiments)) {
    stop("experiments must be a tibble/data.frame")
  }
  if (!all(c("config", "messages") %in% names(experiments))) {
    stop("experiments must have 'config' and 'messages' columns")
  }
  if (nrow(experiments) == 0) {
    warning("No experiments provided. Returning empty input tibble with result columns.")
    # On an empty design the response column precedes the HTTP diagnostics.
    fields <- .llmr_result_columns(0L)
    response <- fields["response"]
    fields$response <- NULL
    fields <- append(fields, response, after = match("duration", names(fields)))
    out <- dplyr::bind_cols(experiments, tibble::as_tibble(fields))
    class(out) <- unique(c("llmr_experiment", class(out)))
    return(out)
  }

  for (i in seq_len(nrow(experiments))) {
    if (!inherits(experiments$config[[i]], "llm_config")) {
      stop(sprintf("Row %d 'config' is not an llm_config object.", i))
    }
  }
  other <- attr(experiments, "llmr_design", exact = TRUE)
  attr(experiments, "llmr_design") <- NULL
  prepared <- .llmr_prepare_configs(experiments$config, other, parent.frame())
  session <- .llmr_log_state$session
  resume <- !is.null(other)
  if (resume && !is.null(session) && is.null(session$index)) .llmr_index_log(session)
  run <- if (log$active) llm_uuid()
  if (verbose) {
    message("Processing ", .llmr_count(nrow(experiments), "experiment"), " with ",
            .llmr_count(ncol(experiments) - 2L, "user metadata column"))
  }

  rows <- .llmr_preserve_seed(.llmr_prepare_rows(experiments, prepared, resume, log))
  results <- .llmr_dispatch(rows$live, rows$local, prepared$methods, log, run,
                            max_workers, progress, tries, wait_seconds, backoff_factor,
                            memoize, start_jitter)
  if (log$active) {
    start <- file.size(log$path)
    merged <- .llmr_log_merge(log$path, run, into = session$shard %||% log$path)
    if (length(merged) && !is.null(session$index)) .llmr_index_log(session, start)
    ok_by_row <- logical(nrow(experiments))
    for (result in results) ok_by_row[result$row_index] <- result$success
    for (row in c(rows$local, rows$live)) if (ok_by_row[row$index]) .llmr_count_draw(row$record)
  }
  # Workers have separate note histories. Report hook changes once in the parent.
  for (result in results) {
    reply <- result$response[[1L]]
    if (!inherits(reply, "llmr_response") || isTRUE(reply$reused)) next
    changes <- reply$adjustments
    if (length(.llmr_hook_fields(changes)))
      .llmr_notes(experiments$config[[result$row_index]], changes, NULL)
  }
  out <- .llmr_assemble_experiments(experiments, results, verbose)
  if (simplify) out <- .unnest_config_to_cols(out)
  out <- tibble::as_tibble(out)
  class(out) <- unique(c("llmr_experiment", class(out)))
  out
}

# Successful rows still define the treatments when resuming a sweep.
.llmr_prepare_configs <- function(input, other, caller) {
  force(caller)
  design <- c(input, other)
  group <- vctrs::vec_group_id(design)
  configs <- design[!duplicated(group)]
  group <- group[seq_along(input)]
  # Only configurations with rows to send need adaptation.
  active <- seq_len(max(group))
  methods <- lapply(configs, .llmr_override, caller = caller)
  adapted <- bad <- vector("list", length(configs))
  # Resolve each local address once, before choosing the route and hashing.
  entries <- new.env(parent = emptyenv())
  for (i in active) {
    if (length(methods[[i]])) next
    cfg <- configs[[i]] <- .llmr_local_config(configs[[i]], entries = entries)
    result <- tryCatch(.llmr_adapt(cfg), error = identity)
    if (!inherits(result, "error")) .llmr_notes(cfg, result$adjustments, result$structured)
    adapted[[i]] <- result
  }
  models <- vapply(configs, function(cfg) paste(cfg$provider, cfg$model, sep = "\r"), "")
  for (ids in split(seq_along(configs), models)) {
    rejected <- lapply(adapted[ids], `[[`, "rejected")
    keys <- unique(unlist(rejected))
    if (!length(keys)) next
    declarations <- lapply(configs[ids], function(cfg) {
      d <- .llmr_draft(cfg$model_params)
      .llmr_normalize(d, cfg$provider)
      list(params = d$params, source = d$source)
    })
    for (key in keys) {
      values <- lapply(declarations, function(d) {
        value <- d$params[[key]]
        if (key == "thinking" && is.list(value)) value <- value$type
        if (key == "stop") value <- unname(unlist(value))
        if (is.numeric(value)) as.numeric(value) else value
      })
      if (length(unique(values)) > 1L) {
        fail <- which(vapply(rejected, function(x) key %in% x, TRUE))
        for (i in fail) bad[[ids[i]]] <- declarations[[i]]$source[[key]] %||% key
      }
    }
  }
  n_bad <- sum(lengths(bad[group]) > 0L)
  if (n_bad && !isTRUE(getOption("llmr.quiet"))) {
    message(.llmr_count(n_bad, "row"), " will fail before sending because the model rejects ",
            "a varied setting (", paste(unique(unlist(bad)), collapse = ", "), ").")
  }

  specs <- lapply(active, function(i) {
    list(config = configs[[i]], adapted = adapted[[i]], bad_param = bad[[i]],
         method = methods[[i]])
  })
  list(rows = specs[group], methods = methods[active])
}

# Assign draw numbers in input order, before splitting off the log hits.
.llmr_prepare_rows <- function(experiments, prepared, resume, log) {
  reserved <- new.env(parent = emptyenv())
  rows <- lapply(seq_len(nrow(experiments)), function(i) {
    row <- prepared$rows[[i]]
    row$index <- i
    row["messages"] <- list(experiments$messages[[i]])
    row$resume <- resume
    if (log$active && !inherits(row$adapted, "error") && is.null(row$bad_param)) {
      .llmr_call_context <- .llmr_new_context()
      .llmr_call_context$prepared <- row$config
      .llmr_call_context$adapted <- row$adapted
      .llmr_call_context$worker <- TRUE
      row$record <- if (length(row$method)) list(custom = TRUE, files = .llmr_files(row$config, row$messages)) else
        tryCatch(.llmr_identify(row$config, row$messages, reserved, resume), error = identity)
    }
    row
  })
  local <- vapply(rows, function(r) inherits(r$adapted, "error") ||
                    !is.null(r$bad_param) || inherits(r$record, "error"), TRUE)
  if (log$active) {
    missing <- !local & vapply(rows, function(r) !length(r$method) && is.null(r$record$draw), TRUE)
    if (any(missing)) warning("LLMR could not hash ", .llmr_count(sum(missing), "row"),
                              " or assign a draw number.", call. = FALSE)
    hit <- vapply(rows, function(r) !is.null(r$record$position), TRUE)
    local <- local | hit | identical(log$reuse, "only")
    if (length(rows) > 1L && !isFALSE(log$reuse) && !isTRUE(getOption("llmr.quiet"))) {
      message("LLMR will read ", .llmr_count(sum(hit), "reply", "replies"),
              " from the log and send ", .llmr_count(sum(!local), "request"), ".")
    }
  }
  list(local = rows[local], live = rows[!local])
}

.llmr_dispatch <- function(rows, local_rows, methods, log, run, max_workers, progress,
                           tries, wait_seconds, backoff_factor, memoize, start_jitter) {
  parent_pid <- Sys.getpid()
  # Only rows that need the server bind to it. Keep the original config
  # in the result so the server's session key never travels back.
  bound <- lapply(rows, `[[`, "config")
  builtin <- !vapply(rows, function(row) length(row$method) > 0L, TRUE)
  bound[builtin] <- .llmr_local_prebind(bound[builtin], lapply(rows[builtin], `[[`, "messages"))
  for (i in seq_along(rows)) rows[[i]]$config <- bound[[i]]

  # The namespace supplies the built-in methods. Send only overrides and
  # extensions for providers represented in these rows.
  globals <- list()
  packages <- c("LLMR", if (progress) "progressr")
  for (override in methods) {
    if (!length(override)) next
    method <- override[[1L]]
    deps <- future::getGlobalsAndPackages(method, envir = environment(method))
    globals[names(deps$globals)] <- deps$globals
    globals[names(override)] <- override
    packages <- union(packages, deps$packages)
  }

  current_plan <- future::plan("list")
  auto <- length(current_plan) == 1L && inherits(current_plan[[1L]], "sequential") &&
    !inherits(current_plan[[1L]], "tweaked")
  if (auto) on.exit(future::plan(current_plan), add = TRUE)
  groups <- if (length(rows)) list(rows) else list()
  if (auto && is.null(max_workers)) {
    # Give each managed server its own pool so its queue cannot consume
    # a row's time limit. Hosted calls share the network worker count.
    server <- vapply(bound, function(cfg) {
      if (isTRUE(cfg$managed)) cfg$model_params$api_url else ""
    }, "")
    if (any(nzchar(server))) groups <- split(rows, server)
  }

  dispatch <- function(group, tick) {
    if (auto) {
      cfg <- group[[1]]$config
      slots <- cfg$slots
      if (is.null(max_workers) && isTRUE(cfg$managed) && is.null(slots)) {
        warning("The server did not report its slots. Using one worker.", call. = FALSE)
        slots <- 1L
      }
      workers <- max_workers %||% .llmr_default_workers(length(group), slots)
      .llmr_worker_plan(future::multisession, workers)
    }
    future.apply::future_lapply(
      group, .llmr_par_worker, tries = tries, wait_seconds = wait_seconds,
      backoff_factor = backoff_factor, memoize = memoize, start_jitter = start_jitter,
      parent_pid = parent_pid, log_file = log$path, run = run,
      log_messages = log$include_messages, quiet = getOption("llmr.quiet"),
      timeout = getOption("llmr.timeout"), tick = tick,
      future.chunk.size = 1L, future.seed = TRUE, future.globals = globals,
      future.packages = packages
    )
  }
  collect <- function(tick = NULL) {
    force(tick)
    cached <- lapply(local_rows, .llmr_par_worker, tries = tries, wait_seconds = wait_seconds,
                     backoff_factor = backoff_factor, memoize = memoize, start_jitter = 0,
                     parent_pid = parent_pid, tick = tick)
    c(cached, unlist(lapply(groups, dispatch, tick = tick), recursive = FALSE))
  }
  .llmr_preserve_seed({
    if (progress) {
      progressr::with_progress(collect(progressr::progressor(steps = length(rows) + length(local_rows))))
    } else collect()
  })
}

.llmr_assemble_experiments <- function(experiments, results, verbose) {
  values <- dplyr::bind_rows(results)
  fields <- .llmr_result_columns(nrow(experiments))
  for (name in names(fields)) {
    dest <- name
    suffix <- 1L
    while (dest %in% names(experiments)) {
      dest <- paste0(name, ".", suffix)
      suffix <- suffix + 1L
    }
    if (dest != name) {
      warning(sprintf("Input data already has a column named '%s'. Results will be in '%s'.", name, dest))
    }
    column <- fields[[name]]
    column[values$row_index] <- values[[name]]
    experiments[[dest]] <- column
  }
  if (verbose) {
    message("Parallel processing completed: ", sum(values$success, na.rm = TRUE), "/",
            .llmr_count(nrow(experiments), "experiment"), " successful")
  }
  experiments
}

#' Build a factorial experiment design
#'
#' Creates a tibble with every combination of configurations, messages,
#' and repetitions, with metadata.
#'
#' @param configs List of llm_config objects to test.
#' @param repetitions Integer. Number of repetitions per combination.
#'   Default is 1.
#' @param config_labels Character vector of labels for configs. If NULL,
#'   uses "provider_model".
#' @param user_prompts Character vector (or list) of user-turn prompts.
#' @param user_prompt_labels Optional labels for the user prompts.
#' @param system_prompts Optional character vector of system messages. Each
#'   system prompt is paired with each user prompt, as with the other factors.
#'   Missing/NA values are ignored; those messages are user-only.
#' @param system_prompt_labels Optional labels for the system prompts.
#'
#' @return A tibble with config and messages list-columns, config_label,
#'   user_prompt_label, system_prompt_label, and repetition. Ready for use
#'   with call_llm_par().
#' @export
#'
#' @examples
#' \dontrun{
#'   # Factorial design: 3 configs x 2 user prompts x 10 reps = 60 experiments
#'   configs <- list(llm_config("openai", "gpt-6-luna"),
#'                   llm_config("anthropic", "claude-sonnet-5-6"),
#'                   llm_config("groq", "openai/gpt-oss-20b"))
#'   user_prompts <- c("Control prompt", "Treatment prompt")
#'
#'   experiments <- build_factorial_experiments(
#'     configs = configs,
#'     user_prompts = user_prompts,
#'     repetitions = 10,
#'     config_labels = c("luna", "claude", "gpt-oss"),
#'     user_prompt_labels = c("control", "treatment")
#'   )
#'
#'   # Use with call_llm_par
#'   results <- call_llm_par(experiments, progress = TRUE)
#' }
build_factorial_experiments <- function(configs,
                                        user_prompts,
                                        system_prompts = NULL,
                                        repetitions = 1,
                                        config_labels  = NULL,
                                        user_prompt_labels = NULL,
                                        system_prompt_labels = NULL
) {
  if (inherits(configs, "llm_config")) configs <- list(configs)

  if (length(configs) == 0 || length(user_prompts) == 0) {
    stop("Both configs and user_prompts must have at least one element")
  }

  if (is.null(config_labels)) {
    config_labels <- sapply(configs, function(cfg) {
      paste(cfg$provider %||% "NA", cfg$model %||% "NA", sep = "_")
    })
  } else if (length(config_labels) != length(configs)) {
    stop("config_labels must have the same length as configs")
  }

  if (is.null(user_prompt_labels)) {
    user_prompt_labels <- paste0("user_", seq_along(user_prompts))
  } else if (length(user_prompt_labels) != length(user_prompts)) {
    stop("user_prompt_labels must have the same length as user_prompts")
  }
  configs_df <- tibble::tibble(
    config_idx   = seq_along(configs),
    config       = configs,
    config_label = config_labels
  )

  user_df <- tibble::tibble(
    user_idx   = seq_along(user_prompts),
    user_prompt = user_prompts,
    user_prompt_label = user_prompt_labels
  )

  sys_df <- if (!is.null(system_prompts)) tibble::tibble(
    sys_idx   = seq_along(system_prompts),
    system_prompt = system_prompts,
    system_prompt_label = system_prompt_labels %||%
      paste0("system_", seq_along(system_prompts))
  ) else tibble::tibble(
    sys_idx = 1L,
    system_prompt = NA_character_,
    system_prompt_label = NA_character_
  )

  experiments <- tidyr::expand_grid(
    configs_df, user_df, sys_df,
    repetition = seq_len(repetitions)
  ) |>
    dplyr::mutate(
      messages = purrr::map2(user_prompt, system_prompt, .compose_msg)
    ) |>
    dplyr::select(config, messages,
                  config_label,
                  user_prompt_label,
                  system_prompt_label,
                  repetition)

  return(experiments)
}

#' Set up workers for parallel LLM calls
#'
#' [call_llm_par()] uses these workers across calls until you change the
#' strategy or call [reset_llm_parallel()]. Each request has its own
#' `timeout` in [llm_config()], which defaults to 600 seconds.
#'
#' @param workers Number of workers to start. The default (`NULL`) uses
#'   the available core count as described below. Use
#'   `setup_llm_parallel(4)` to start four workers.
#' @param strategy The default (`NULL`) selects `"multisession"`.
#'   Use `"multicore"` for forked processes on systems that support them.
#'   Use `"sequential"` to run one call at a time in the current R process.
#' @inheritSection call_llm_par Workers and memory
#' @param verbose Logical. If TRUE, prints setup information.
#'
#' @return The future plan in effect before setup, invisibly.
#' @export
#'
#' @examples
#' # Two background workers, then back to sequential processing
#' setup_llm_parallel(workers = 2, verbose = TRUE)
#' reset_llm_parallel()
#'
#' # Run each call in this R session
#' setup_llm_parallel(strategy = "sequential")
#' reset_llm_parallel()
setup_llm_parallel <- function(workers = NULL, strategy = NULL, verbose = FALSE) {
  current_plan <- future::plan()
  strategy <- strategy %||% "multisession"

  workers <- if (is.null(workers)) .llmr_default_workers() else max(1, as.integer(workers))

  if (verbose) {
    message(sprintf("Setting up parallel environment:"))
    message(sprintf("  Requested Strategy: %s", strategy))
    message(sprintf("  Requested Workers: %d", workers))
    message(sprintf("  Available cores on system: %d", parallelly::availableCores()))
  }

  if (strategy == "sequential") {
    # An explicit sequential strategy must be distinct from future's default.
    future::plan(future::sequential, gc = FALSE)
  } else if (strategy %in% c("multicore", "multisession")) {
    if (strategy == "multicore" && .Platform$OS.type == "windows") {
      warning("'multicore' is not supported on Windows. Using 'multisession' instead.")
      strategy <- "multisession"
    }
    .llmr_worker_plan(strategy, workers)
  } else {
    stop("Invalid strategy. Choose from: 'sequential', 'multicore', 'multisession'")
  }

  if (verbose) {
    message(sprintf("Parallel environment set to: %s with %s.",
                    class(future::plan())[1], .llmr_count(future::nbrOfWorkers(), "worker")))
  }

  invisible(current_plan)
}

#' Reset Parallel Environment
#'
#' Resets the future plan to sequential processing.
#'
#' @param verbose Logical. If TRUE, prints reset information.
#'
#' @return The future plan in effect before the reset, invisibly.
#' @export
#'
#' @examples
#' old_plan <- setup_llm_parallel(workers = 2)
#' # ... parallel calls with call_llm_par() ...
#' reset_llm_parallel(verbose = TRUE)
#' # To return to the plan in place before setup_llm_parallel():
#' future::plan(old_plan)
reset_llm_parallel <- function(verbose = FALSE) {
  if (verbose) {
    message("Resetting parallel environment to sequential processing...")
  }

  previous_plan <- future::plan(future::sequential)

  if (verbose) {
    message("Future plan set to sequential. The plan before reset was ", class(previous_plan)[1], ".")
  }

  invisible(previous_plan)
}

#' Resume failed parallel LLM calls
#'
#' Repeats calls for rows whose `success` value is not `TRUE` and updates
#' their results in the supplied data frame.
#'
#' @details
#' A draw number identifies one occurrence of the same request in the log.
#' With log reuse, LLMR sends each selected row with the lowest draw number
#' that has no successful record. Under `reuse = "only"` these rows stay
#' failed. See [llm_log_enable()].
#'
#' The function selects rows by `success` regardless of `finish_reason`.
#' Truncated and content-filtered replies with `success = TRUE` are retained.
#' To repeat such a request, pass its `config` and `messages` columns to
#' [call_llm_par()]. For a token-limit truncation, increase `max_tokens`
#' in the configuration before repeating the request.
#'
#' The function rejects column names made of a recognized result-column
#' name followed by a numeric suffix, such as `success.1` or `duration.1`.
#' These names can indicate a collision between input and result columns.
#' Rename conflicting input columns before the original [call_llm_par()]
#' call. This check also applies when no row needs to be repeated.
#'
#' When both `structured_ok` and `structured_data` are present, LLMR
#' recomputes them for repeated rows. It does not replace extracted structured
#' fields. It warns whenever it repeats calls with both columns present,
#' whether or not fields were extracted.
#'
#' LLMR does not recompute tag diagnostics or extracted tag columns. It warns
#' if it repeats calls and both `tags_ok` and `tags_data` are present.
#'
#' To refresh extracted fields, drop the field columns and run
#' [llm_parse_structured_col()] or [llm_parse_tags_col()] with the same
#' field specification. The parsers add suffixes if the field names
#' match columns already in the data.
#'
#' @param results A result data frame from [call_llm_par()] containing
#'   `config`, `messages`, and `success`.
#' @param tries Total number of attempts allowed for each repeated call,
#'   including its first attempt. The default is 3. See [call_llm_robust()].
#' @param ... Other arguments passed to [call_llm_par()]. `simplify` is
#'   fixed at `FALSE` and must not be supplied here.
#' @return An `llmr_experiment` with the same columns as `results` and
#'   updated values for the rows that ran again. A repeated call may fail
#'   again. If there are no calls to repeat, the function returns the
#'   input object and prints a message.
#' @examples
#' \dontrun{
#' results <- call_llm_par(experiments)
#' results <- llm_par_resume(results, tries = 3)
#' }
#' @seealso [call_llm_par()], [llm_failures()]
#' @export
llm_par_resume <- function(results, tries = 3, ...) {
  # Suffixed diagnostics indicate a possible name collision. Reject them
  # before selecting failures because patching by name could replace input data.
  diag_cols <- names(.llmr_result_columns(0L))
  if (is.data.frame(results)) {
    renamed <- diag_cols[vapply(diag_cols, function(d)
      any(grepl(paste0("^", d, "\\.[0-9]+$"), names(results))), logical(1))]
    if (length(renamed)) {
      stop("This result has collision-renamed diagnostic column(s) (e.g. '",
           renamed[[1]], ".1'), which happens when the input frame already had ",
           "column(s) named like a diagnostic (",
           paste(renamed, collapse = ", "), "). Rename those input column(s) ",
           "before calling call_llm_par() so llm_par_resume() patches the right ",
           "columns.", call. = FALSE)
    }
  }
  if (!is.data.frame(results) ||
      !all(c("config", "messages", "success") %in% names(results))) {
    stop("results must be the output of call_llm_par(), containing 'config', 'messages', and 'success'.")
  }

  failed_idx <- which(!(results$success %in% TRUE))
  if (length(failed_idx) == 0) {
    message("All runs successful. Nothing to resume.")
    return(results)
  }

  message("Found ", .llmr_count(length(failed_idx), "failed run"), ". Retrying...")

  failed_experiments <- results[failed_idx, c("config", "messages"), drop = FALSE]
  # An empty list still marks a resume when every row failed.
  attr(failed_experiments, "llmr_design") <- results$config[-failed_idx]
  resumed <- call_llm_par(failed_experiments, tries = tries, simplify = FALSE, ...)

  for (col in names(resumed)) {
    if (col %in% names(results)) {
      results[[col]][failed_idx] <- resumed[[col]]
    }
  }

  if (all(c("structured_ok", "structured_data") %in% names(results))) {
    sub <- results[failed_idx, "response_text", drop = FALSE]
    reparsed <- llm_parse_structured_col(sub, fields = character(0),
                                         structured_col = "response_text")
    results$structured_ok[failed_idx]   <- reparsed$structured_ok
    results$structured_data[failed_idx] <- reparsed$structured_data
    warning("Extracted structured fields may be stale for rows that ran again. ",
            "Drop the field columns and run llm_parse_structured_col() ",
            "with the same field specification.",
            call. = FALSE)
  }
  if (all(c("tags_ok", "tags_data") %in% names(results))) {
    warning("Tag columns (tags_ok, tags_data and extracted fields) may be stale ",
            "for rows that ran again. Drop the field columns and run ",
            "llm_parse_tags_col() with the same field specification.", call. = FALSE)
  }

  if (!inherits(results, "llmr_experiment")) {
    class(results) <- unique(c("llmr_experiment", class(results)))
  }
  results
}

#' LLM-as-a-Judge Evaluation
#'
#' Evaluates output in a target column against a prompt using
#' [llm_mutate_tags()] to extract tags. The target column value is available
#' in the prompt template as `{.target}`.
#'
#' @param .data Data frame of experiment results.
#' @param .target Bare column name containing the output to evaluate.
#' @param .config The judge [llm_config].
#' @param prompt Evaluation prompt template. Use `{.target}` to reference the
#'   target column value (other data columns are also available). The function
#'   warns if the prompt references neither `{.target}` nor the target column,
#'   because the judge would not see the text it evaluates.
#' @param .tags Tags to extract from the judge response. Defaults to
#'   `c("reasoning", "score")`.
#' @param .output Name of the column that receives the judge's raw response.
#'   Default `"judge_res"`.
#' @param ... Passed to [llm_mutate_tags()].
#' @return `.data` with judge output columns appended.
#'
#' @examples
#' \dontrun{
#' results |>
#'   llm_judge(
#'     .target = response_text,
#'     .config = judge_cfg,
#'     prompt = "Rate this answer on a 1-5 scale:\n{.target}",
#'     .tags = c("reasoning", "score")
#'   )
#' }
#'
#' @seealso [llm_mutate_tags()], [llm_parse_tags()]
#' @export
llm_judge <- function(.data, .target, .config, prompt,
                      .tags = c("reasoning", "score"),
                      .output = "judge_res", ...) {
  target_sym <- rlang::ensym(.target)
  target_name <- rlang::as_name(target_sym)

  if (!target_name %in% names(.data)) stop("Target column not found in .data.")
  if (".target" %in% names(.data)) {
    stop("`.data` already contains a column named '.target', which llm_judge() ",
         "uses internally for the prompt template. Rename that column first.")
  }
  stopifnot(is.character(.output), length(.output) == 1L, nzchar(.output))

  # A judge needs a placeholder that supplies the text being evaluated.
  if (is.character(prompt)) {
    squeezed <- gsub("\\{\\s*([^{}]*?)\\s*\\}", "{\\1}", prompt, perl = TRUE)
    refers <- grepl("{.target}", squeezed, fixed = TRUE) |
      grepl(paste0("{", target_name, "}"), squeezed, fixed = TRUE)
    if (!any(refers)) {
      warning(sprintf(paste0(
        "The judge prompt contains neither `{.target}` nor `{%s}`, so the judge ",
        "does not see the text it is asked to evaluate."), target_name), call. = FALSE)
    }
  }

  eval_data <- .data
  eval_data[[".target"]] <- eval_data[[target_name]]

  out <- do.call(llm_mutate_tags, c(
    list(
      .data = eval_data,
      output = rlang::sym(.output),
      prompt = prompt,
      .config = .config,
      .tags = .tags
    ),
    list(...)
  ))

  out[[".target"]] <- NULL

  if (inherits(.data, "llmr_experiment") && !inherits(out, "llmr_experiment")) {
    class(out) <- unique(c("llmr_experiment", class(out)))
  }
  out
}

# Suffixed diagnostics follow any input columns with the same name.
.llmr_diag_col <- function(object, base) {
  cands <- grep(paste0("^", base, "(\\.[0-9]+)?$"), names(object), value = TRUE)
  if (!length(cands)) return(NA_character_)
  cands[length(cands)]
}

#' @export
print.llmr_experiment <- function(x, ...) {
  sc <- .llmr_diag_col(x, "success")
  # A count or a summary of the runs has no replies.
  if (!is.na(sc) && !is.na(.llmr_diag_col(x, "response_text"))) {
    models <- unique(stats::na.omit(as.character(x[["model"]])))
    model_text <- if (length(models) > 2L) sprintf("%d models", length(models)) else
      paste(models, collapse = ", ")
    parts <- c(.llmr_count(nrow(x), "run"),
               sprintf("%d/%d successful", sum(x[[sc]] %in% TRUE), nrow(x)),
               if (length(models)) model_text)
    cat("<llmr_experiment: ", paste(parts, collapse = " | "), ">\n", sep = "")
  }
  frame <- x
  class(frame) <- setdiff(class(x), "llmr_experiment")
  print(frame, ...)
  invisible(x)
}

#' @export
summary.llmr_experiment <- function(object, ...) {
  sc <- .llmr_diag_col(object, "success")
  st <- .llmr_diag_col(object, "sent_tokens")
  rt <- .llmr_diag_col(object, "rec_tokens")
  du <- .llmr_diag_col(object, "duration")
  tt <- .llmr_diag_col(object, "total_tokens")
  fr <- .llmr_diag_col(object, "finish_reason")

  total <- nrow(object)
  success <- if (!is.na(sc)) sum(object[[sc]], na.rm = TRUE) else NA_integer_
  total_sent <- if (!is.na(st)) sum(object[[st]], na.rm = TRUE) else NA_integer_
  total_rec  <- if (!is.na(rt)) sum(object[[rt]], na.rm = TRUE) else NA_integer_

  cat("-- LLMR Experiment Summary --\n")
  cat(sprintf("Total Runs: %s (%.1f%% successful)\n",
              format(total, big.mark = ",", decimal.mark = "."),
              (success / max(1, total)) * 100))
  cat(sprintf("Total Tokens: %s sent | %s received\n\n",
              format(total_sent, big.mark = ",", decimal.mark = "."),
              format(total_rec, big.mark = ",", decimal.mark = ".")))

  if ("model" %in% names(object) && !anyNA(c(sc, du, tt, fr))) {
    cat("-- Performance By Model --\n")
    agg <- object |>
      dplyr::group_by(model) |>
      dplyr::summarize(
        Success = sprintf("%s%%", round(mean(.data[[sc]], na.rm = TRUE) * 100, 1)),
        `Avg Latency` = sprintf("%.1fs", mean(.data[[du]], na.rm = TRUE)),
        `Avg Tokens` = format(round(mean(.data[[tt]], na.rm = TRUE)), big.mark = ",", decimal.mark = "."),
        Truncated = sprintf("%s%%", round(mean(.data[[fr]] == "length", na.rm = TRUE) * 100, 1)),
        .groups = "drop"
      )
    print(as.data.frame(agg), row.names = FALSE)
  }
  invisible(object)
}
