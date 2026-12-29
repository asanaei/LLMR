# Typed API errors, retries and memoized calls.

.llmr_error <- function(message, category = c("param","auth","billing","rate_limit","server","timeout","unknown"),
                        status_code = NA_integer_,
                        provider = NA_character_,
                        model = NA_character_,
                        param = NA_character_,
                        code = NA_character_,
                        request_id = NA_character_,
                        retry_after = NA_real_,
                        response_body = NULL,
                        class = NULL,
                        call = rlang::caller_env(),
                        ...) {
  category <- match.arg(category)
  cls <- c(
    class,
    paste0("llmr_api_", category, "_error"),
    "llmr_api_error", "error", "condition"
  )

  # cli interprets braces in a provider's error message as R expressions.
  safe_message <- gsub("}", "}}", gsub("{", "{{", message, fixed = TRUE), fixed = TRUE)
  cli::cli_abort(
    message = safe_message, class = cls, call = call,
    status_code = status_code, provider = provider, model = model,
    param = param, code = code, request_id = request_id, retry_after = retry_after,
    response_body = response_body, ...
  )
}

# Delays and port choices need independent draws. Parallel dispatch starts
# from the caller's seed so hooks can reproduce their draws on each worker.
.llmr_preserve_seed <- function(expr, reseed = FALSE) {
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  if (had) old <- get(".Random.seed", envir = globalenv())
  on.exit({
    if (had) assign(".Random.seed", old, envir = globalenv())
    else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE))
      rm(".Random.seed", envir = globalenv())
  })
  if (reseed) set.seed(NULL)
  force(expr)
}

# Jitter prevents workers with equal wait times from retrying together.
retry_with_backoff <- function(func,
                               tries = 5,
                               initial_wait = 10,
                               backoff_factor = 5,
                               error_filter_func = NULL,
                               ...) {
  last_error <- NULL
  for (attempt in seq_len(tries)) {
    result <- tryCatch(
      # Box the value so that a legitimate NULL return is not mistaken for a
      # failed attempt.
      list(value = func(...)),
      error = function(e) {
        if (!is.null(error_filter_func) && !error_filter_func(e)) {
          stop(e)
        }
        last_error <<- e
        NULL
      }
    )
    if (!is.null(result)) return(result$value)
    ra <- suppressWarnings(as.numeric(last_error$retry_after %||% NA_real_))
    requested <- length(ra) == 1L && !is.na(ra) && ra >= 0
    if (requested && ra > 300) {
      last_error$message <- paste0(last_error$message, "\nThe provider asked for a wait of ",
                                   ra, " seconds. LLMR stops for waits over 300 seconds.")
      break
    }
    if (attempt == tries) break
    delay <- if (requested) ra else initial_wait * backoff_factor ^ (attempt - 1L)
    # A requested wait is a minimum, so its jitter only adds time.
    low <- if (requested) 1 else 0.8
    wait_time <- delay * .llmr_preserve_seed(stats::runif(1, low, 1.2), reseed = TRUE)
    if (requested) wait_time <- min(wait_time, 300)
    message(sprintf("Attempt %d of %d failed: %s", attempt, tries,
                    conditionMessage(last_error)))
    message("Waiting ", .llmr_count(round(wait_time, 1), "second"), " before retry...")
    Sys.sleep(wait_time)
  }
  if (!is.null(last_error)) stop(last_error) else stop("All attempts failed.")
}

#' Call an LLM API with retries
#'
#' Retries [call_llm()] after rate limits, server errors and network failures,
#' including connection timeouts. It stops if the request reaches the time
#' limit in [llm_config()] because the provider may have charged for the call.
#'
#' The provider can set the wait in seconds or give a date in `Retry-After`.
#' LLMR stops if the provider asks for more than five minutes. Otherwise,
#' it waits the requested time plus a random extra of up to 20 percent,
#' capped at five minutes. Without a usable header, waits grow exponentially
#' and vary by up to 20 percent. These draws leave R's random stream unchanged.
#'
#' @param config An \code{llm_config} object from \code{\link{llm_config}}.
#' @param messages A list of message objects (or character vector for embeddings).
#' @param tries Integer. Total number of attempts (the first call plus retries)
#'   before giving up. Default is 5.
#' @param wait_seconds Numeric. Initial wait time (seconds) before the first
#'   retry. Default is 2.
#' @param backoff_factor Numeric. Multiplier for wait time after each failure.
#'   Default is 3.
#' @param verbose Logical. If TRUE, prints the full API response.
#' @param memoize Logical. If TRUE, calls are cached to avoid repeated
#'   identical requests. Default is FALSE.
#'
#' @return The successful result from \code{\link{call_llm}}, or an error if all
#'   retries fail.
#' @seealso
#' \code{\link{call_llm}} for the underlying, non-robust API call.
#' \code{\link{llm_config}} to create the configuration object.
#' \code{\link{chat_session}} for stateful, interactive conversations.
#' @export
#'
#' @examples
#' \dontrun{
#' robust_resp <- call_llm_robust(
#' config = llm_config("groq", "openai/gpt-oss-20b"),
#' messages = list(list(role = "user", content = "Hello, LLM!")),
#' tries = 5,
#' wait_seconds = 2,
#' memoize = FALSE
#' )
#' print(robust_resp)
#' as.character(robust_resp)
#' }
call_llm_robust <- function(config, messages,
                            tries = 5,
                            wait_seconds = 2,
                            backoff_factor = 3,
                            verbose = FALSE,
                            memoize = FALSE) {
  if (memoize && !isFALSE(llm_log_active()$reuse))
    stop("Set memoize = FALSE when reading replies from a log.", call. = FALSE)
  row <- parent.frame()[[".llmr_prepared_row"]]
  retry <- NULL
  if (!is.null(row) || !is.null(getOption("llmr.log_file"))) {
    force(config)
    if (!missing(messages)) force(messages)
    retry <- .llmr_new_context(config)
    retry$robust <- TRUE
    if (!is.null(row)) {
      retry$attempt <- row$attempt
      retry$prepared <- config
      retry$adapted <- row$adapted
      retry$record <- row$record
      retry$resume <- row$resume
      retry$worker <- TRUE
    } else if (!isTRUE(retry$worker)) {
      counts <- .llmr_log_state$session$counts
      on.exit(if (is.null(returnValue())) .llmr_release_draw(counts, retry$record), add = TRUE)
    }
  }
  method <- if (!is.null(row)) row$method else .llmr_override(config, parent.frame())
  call_func <- function() {
    # Between attempts a calling handler can make an independent call.
    .llmr_retry_context <- retry
    if (!is.null(retry)) retry$changes <- list()
    if (length(method)) assign(names(method), method[[1L]], envir = environment())
    if (!memoize) return(call_llm(config, messages, verbose = verbose))
    cache_llm_call(config, messages, verbose = verbose)
  }

  is_retryable_error <- function(e) {
    if (inherits(e, c("llmr_reuse_miss", "llmr_local_install_error", "llmr_local_declined")))
      return(FALSE)
    # A permanent API error may contain words that suggest a network failure.
    if (inherits(e, "llmr_api_rate_limit_error") || inherits(e, "llmr_api_server_error")) {
      return(TRUE)
    }
    if (inherits(e, "llmr_api_error")) return(FALSE)
    # Untyped errors (network layer, providers without parsed bodies): fall
    # back to message inspection for transient signatures.
    err_msg <- conditionMessage(e)
    grepl(
      "429|500|502|503|504|408|rate limit|too many requests|temporarily unavailable|overloaded|timeout|timed out|resolve host|could not resolve|connection refused|connection reset|peer closed",
      err_msg, ignore.case = TRUE
    )
  }

  tryCatch(
    retry_with_backoff(
      func = call_func,
      tries = tries,
      initial_wait = wait_seconds,
      backoff_factor = backoff_factor,
      error_filter_func = is_retryable_error
    ),
    error = function(e) {
      log_llm_error(e)
      stop(e)
    }
  )
}

#' @importFrom memoise memoise
#' @noRd
cache_llm_call <- memoise::memoise(function(config, messages, verbose = FALSE) {
  call_llm(config, messages, verbose = verbose)
})

log_llm_error <- function(err) {
  stamp <- Sys.time()
  msg <- conditionMessage(err)
  message(sprintf("[%s] LLMR Error: %s", stamp, msg))
  invisible(NULL)
}
