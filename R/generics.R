# Diagnostics for replies, experiments and coded frames.

#' Machine-readable diagnostics for results from LLMR or related packages
#'
#' Inspect token counts on a reply or outcomes across a run.
#'
#' @param x A reply, an experiment, a frame with a run summary or an
#'   object returned by an LLMR method package.
#' @param ... Passed to methods.
#' @return For a reply, returns a [llm_response_record()] row with `reused`.
#'   For an experiment, returns [llm_usage()] with `n_reused` added. A coded
#'   data frame gives one row per `output` with `n_calls`, `n_failed`,
#'   `n_truncated`, `n_filtered`, `n_unmatched` and `n_reused`. For both
#'   kinds of run, `n_reused` counts replies read from the log. `first_reused`
#'   and `last_reused` give the earliest and latest original reply dates
#'   in UTC, or `NA` if none are available.
#' @seealso [report()]
#' @examples
#' # A method package defines a method for its own result class:
#' diagnostics.toy_result <- function(x, ...) {
#'   tibble::tibble(n = length(x$scores), mean_score = mean(x$scores))
#' }
#' res <- structure(list(scores = c(0.2, 0.4, 0.9)), class = "toy_result")
#' diagnostics(res)
#' @export
diagnostics <- function(x, ...) {
  UseMethod("diagnostics")
}

#' @export
diagnostics.default <- function(x, ...) {
  runs <- attr(x, "llmr_run", exact = TRUE)
  if (is.data.frame(x) && length(runs)) {
    return(dplyr::bind_rows(lapply(names(runs), function(name) {
      r <- runs[[name]]
      tibble::tibble(output = name, n_calls = r$n_calls, n_failed = r$n_failed,
        n_truncated = r$n_truncated, n_filtered = r$n_filtered, n_unmatched = r$n_unmatched,
        n_reused = r$n_reused %||% NA_integer_, first_reused = r$first_reused %||% as.Date(NA),
        last_reused = r$last_reused %||% as.Date(NA))
    })))
  }
  cls <- class(x)
  if (!length(cls)) cls <- typeof(x)
  .llmr_error(
    message = sprintf(
      "No diagnostics() method for objects of class <%s>.",
      paste(cls, collapse = ", ")
    ),
    category = "param"
  )
}

#' @rdname diagnostics
#' @export
diagnostics.llmr_response <- function(x, ...) {
  row <- llm_response_record(x, ended_at = x$ts)
  row$reused <- isTRUE(x$reused)
  row
}

#' @rdname diagnostics
#' @export
diagnostics.llmr_experiment <- function(x, ...) {
  col <- .llmr_diag_col(x, "response")
  replies <- if (!is.na(col)) x[[col]]
  dplyr::bind_cols(llm_usage(x, ...), .llmr_reuse_summary(replies))
}

.llmr_reuse_summary <- function(replies) {
  read <- Filter(function(r) is.list(r) && isTRUE(r$reused), replies)
  times <- vapply(read, function(r) as.numeric(r$ts %||% NA_real_), 0)
  dates <- as.Date(as.POSIXct(times, origin = "1970-01-01", tz = "UTC"), tz = "UTC")
  list(n_reused = if (is.null(replies)) NA_integer_ else length(read),
       first_reused = if (length(dates)) min(dates) else as.Date(NA),
       last_reused = if (length(dates)) max(dates) else as.Date(NA))
}

.llmr_count <- function(n, noun, plural = paste0(noun, "s")) {
  if (is.na(n)) return(paste("an unknown number of", plural))
  paste(format(n, big.mark = ",", decimal.mark = ".", trim = TRUE), if (n == 1L) noun else plural)
}

.llmr_reuse_text <- function(summary) {
  n <- summary$n_reused
  if (!isTRUE(n > 0)) return(NULL)
  dates <- unique(c(summary$first_reused, summary$last_reused))
  paste0("LLMR read ", .llmr_count(n, "reply", "replies"), " from the log",
         if (!anyNA(dates)) paste0(", originally received ",
           if (length(dates) == 1L) "on " else "from ", paste(dates, collapse = " to "), " (UTC)"),
         ".")
}
