# Summarize diagnostic columns and estimate costs from supplied prices.

.llm_diag_map <- function(x, prefix = NULL) {
  nm <- names(x)

  direct <- c(
    text      = "response_text",
    ok        = "success",
    err       = "error_message",
    finish    = "finish_reason",
    sent      = "sent_tokens",
    rec       = "rec_tokens",
    total     = "total_tokens",
    reasoning = "reasoning_tokens",
    cached    = "cached_tokens",
    id        = "response_id",
    status    = "status_code",
    ecode     = "error_code",
    param     = "bad_param",
    duration  = "duration",
    batch     = "rowpack_id",
    batch_n   = "rows_per_prompt",
    batch_i   = "rowpack_row"
  )

  # A pair of suffixed diagnostics distinguishes collisions from unrelated input columns.
  collided <- is.null(prefix) &&
    any(grepl("^success\\.[0-9]+$", nm)) &&
    any(grepl("^finish_reason\\.[0-9]+$", nm))
  if (collided) {
    pick <- function(base) {
      hits <- grep(paste0("^", base, "\\.[0-9]+$"), nm, value = TRUE)
      if (length(hits)) {
        hits[which.max(as.integer(sub(paste0("^", base, "\\."), "", hits)))]
      } else if (base %in% nm) {
        base
      } else {
        NA_character_
      }
    }
    direct2 <- vapply(unname(direct), pick, character(1))
    names(direct2) <- names(direct)
    return(direct2)
  }

  use_direct <- is.null(prefix) && all(c("success", "finish_reason") %in% nm)
  if (use_direct) {
    direct[!(direct %in% nm)] <- NA_character_
    return(direct)
  }

  if (is.null(prefix)) {
    # Parser flags such as tags_ok have no matching finish column.
    ok_cols <- nm[grepl("_ok$", nm)]
    cand <- sub("_ok$", "", ok_cols)
    cand <- cand[paste0(cand, "_finish") %in% nm]
    if (length(cand) == 1L) {
      prefix <- cand[[1]]
    } else if (length(cand) == 0L) {
      stop("Could not find diagnostic columns. Supply `prefix =` (the ",
           "llm_mutate() output column name), or pass a call_llm_par() result.",
           call. = FALSE)
    } else {
      stop("Found multiple diagnostic blocks (", paste(cand, collapse = ", "),
           "). Supply `prefix =` to choose one.", call. = FALSE)
    }
  }

  pref <- c(
    text      = prefix,
    ok        = paste0(prefix, "_ok"),
    err       = paste0(prefix, "_err"),
    finish    = paste0(prefix, "_finish"),
    sent      = paste0(prefix, "_sent"),
    rec       = paste0(prefix, "_rec"),
    total     = paste0(prefix, "_tot"),
    reasoning = paste0(prefix, "_reason"),
    cached    = paste0(prefix, "_cached"),
    id        = paste0(prefix, "_id"),
    status    = paste0(prefix, "_status"),
    ecode     = paste0(prefix, "_ecode"),
    param     = paste0(prefix, "_param"),
    duration  = paste0(prefix, "_t"),
    batch     = paste0(prefix, "_rowpack"),
    batch_n   = paste0(prefix, "_rpn"),
    batch_i   = paste0(prefix, "_rpi")
  )
  pref[!(pref %in% nm)] <- NA_character_
  pref
}

.llm_get_col <- function(x, colname, default) {
  if (is.na(colname) || !colname %in% names(x)) {
    return(rep(default, nrow(x)))
  }
  x[[colname]]
}

#' Summarize token usage and outcomes of an LLM run
#'
#' Summarizes diagnostic columns from [call_llm_par()], from
#' [call_llm_broadcast()] or [llm_fn()] with `.return = "columns"`, or from
#' [llm_mutate()]. It returns a one-row tibble of counts and token totals,
#' summing available counts and durations and omitting missing values. Check
#' `n_unknown_tokens` before interpreting a zero, and supply `price_table` to
#' estimate cost. `n_failed` includes skipped rows and requests rejected before
#' sending; [report()] counts failures among attempted calls separately.
#'
#' A reply read from the log contributes the tokens and duration of the
#' original call. Reading it incurs no additional provider charge.
#'
#' @param x A data frame from [call_llm_par()] or [llm_mutate()].
#' @param prefix For an [llm_mutate()] result, the output column name whose
#'   diagnostics to summarize (e.g. `"answer"`). Inferred automatically when a
#'   single diagnostic block is present; required when several are.
#' @param price_table Optional data frame with your provider's current prices.
#'   It must contain `model`, `input`, and `output` columns (in one currency per
#'   **million** tokens) and may include `cached` (the price per million cached
#'   prompt tokens). When supplied, it adds a `cost_estimate` column. Cached
#'   tokens are billed at the `cached` rate, or the `input` rate if there is no
#'   `cached` column. Remaining sent tokens are billed at `input`. Tokens beyond
#'   the prompt are billed at `output`. LLMR uses the received count, or
#'   `total_tokens - sent_tokens` if both counts are known and the difference
#'   is larger. This can include Gemini's thinking tokens. For
#'   Anthropic rows, the sent count excludes cache reads, so all sent tokens
#'   are billed at `input`. The provider for each row comes from the `provider`
#'   column of `x`, as in [call_llm_par()] results, or from an optional
#'   `provider` column in `price_table`. Results from [llm_mutate()],
#'   [llm_fn()], and [llm_batch_fetch()] need the latter for Anthropic models.
#'   Supply a one-row price table when `x` has no `model` column. LLMR
#'   warns about rows with cached tokens and no known provider. Rates must
#'   be numeric, finite, and nonnegative, and each model may appear once. A
#'   missing `cached` rate is allowed only for models whose rows have no cached
#'   tokens. Cache-write charges are not included. LLMR supplies no price list.
#'
#' @return A one-row tibble: `n`, `n_ok`, `n_failed`, `ok_rate`, `n_truncated`
#'   (finish `"length"`), `n_filtered` (finish `"filter"`), `sent_tokens`,
#'   `rec_tokens`, `total_tokens`, `reasoning_tokens`, `cached_tokens`
#'   (prompt tokens served from the provider's cache, when reported),
#'   `n_unknown_tokens`, `duration_s`, `rowpack_calls` and `rows_per_rowpack`.
#'   With `price_table`, it also gives `cost_estimate` in the table's currency.
#'
#'   `n_unknown_tokens` counts rows with a missing sent, received or total
#'   token count, including failed calls. LLMR calculates the total from
#'   sent and received counts if both are available. It excludes skipped
#'   rows and rows numbered after the first within a grouped request because
#'   those rows have no separate token counts. See [llm_fn()] for row packing.
#'
#'   `rowpack_calls` counts distinct request IDs in `rowpack_id` or
#'   `<output>_rowpack`. `rows_per_rowpack` divides the number of result rows
#'   by that count. Both are `NA` if the result has no such IDs.
#'
#' @seealso [llm_failures()], [llm_preview()], [llm_par_resume()].
#'
#' @examples
#' res <- tibble::tibble(
#'   success = c(TRUE, TRUE, FALSE),
#'   finish_reason = c("stop", "length", "error:rate_limit"),
#'   sent_tokens = c(10L, 12L, NA_integer_),
#'   rec_tokens = c(5L, 7L, NA_integer_),
#'   total_tokens = c(15L, 19L, NA_integer_),
#'   reasoning_tokens = c(NA_integer_, NA_integer_, NA_integer_),
#'   duration = c(0.4, 0.5, 0.1)
#' )
#' llm_usage(res)
#' @export
llm_usage <- function(x, prefix = NULL, price_table = NULL) {
  if (!is.data.frame(x)) {
    stop("`x` must be a data frame (a call_llm_par() or llm_mutate() result).",
         call. = FALSE)
  }
  m <- .llm_diag_map(x, prefix)
  n <- nrow(x)

  ok        <- .llm_get_col(x, m[["ok"]],        NA)
  finish    <- .llm_get_col(x, m[["finish"]],    NA_character_)
  sent      <- .llm_get_col(x, m[["sent"]],      NA_integer_)
  rec       <- .llm_get_col(x, m[["rec"]],       NA_integer_)
  total     <- .llm_get_col(x, m[["total"]],     NA_integer_)
  reasoning <- .llm_get_col(x, m[["reasoning"]], NA_integer_)
  cached    <- .llm_get_col(x, m[["cached"]],    NA_integer_)
  duration  <- .llm_get_col(x, m[["duration"]],  NA_real_)
  batch     <- .llm_get_col(x, m[["batch"]],     NA)

  has_batch <- !all(is.na(batch))
  uniq_batches <- if (has_batch) length(unique(stats::na.omit(batch))) else NA_integer_
  batch_i <- .llm_get_col(x, m[["batch_i"]], NA_integer_)

  # Skipped rows and later rows of a pack have no independent token counts.
  batch_follow_on <- !is.na(batch_i) & batch_i > 1L
  skipped <- finish %in% "skipped"
  total <- ifelse(is.na(total) & !is.na(sent) & !is.na(rec), sent + rec, total)
  n_unknown_tokens <- sum((is.na(sent) | is.na(rec) | is.na(total)) &
                            !batch_follow_on & !skipped)

  out <- tibble::tibble(
    n                = n,
    n_ok             = sum(ok %in% TRUE),
    n_failed         = sum(!(ok %in% TRUE)),
    ok_rate          = if (n) mean(ok %in% TRUE) else NA_real_,
    n_truncated      = sum(finish %in% "length"),
    n_filtered       = sum(finish %in% "filter"),
    sent_tokens      = sum(sent,      na.rm = TRUE),
    rec_tokens       = sum(rec,       na.rm = TRUE),
    total_tokens     = sum(total,     na.rm = TRUE),
    reasoning_tokens = sum(reasoning, na.rm = TRUE),
    cached_tokens    = sum(cached,    na.rm = TRUE),
    n_unknown_tokens = n_unknown_tokens,
    duration_s       = sum(duration,  na.rm = TRUE),
    rowpack_calls         = if (has_batch) uniq_batches else NA_integer_,
    rows_per_rowpack = if (has_batch) n / uniq_batches else NA_real_
  )
  if (!is.null(price_table)) {
    out$cost_estimate <- .llm_cost_estimate(x, m, price_table)
  }
  out
}

.llm_cost_estimate <- function(x, m, price_table) {
  if (!is.data.frame(price_table) ||
      !all(c("model", "input", "output") %in% names(price_table))) {
    stop("`price_table` must be a data frame with columns `model`, `input`, ",
         "`output` (and optionally `cached`), in currency per million tokens.",
         call. = FALSE)
  }
  rate_cols <- intersect(c("input", "output", "cached"), names(price_table))
  for (col in rate_cols) {
    if (!is.numeric(price_table[[col]])) {
      stop(sprintf("`price_table$%s` must be numeric (a factor would be read as its codes).", col),
           call. = FALSE)
    }
  }
  dup <- unique(as.character(price_table$model[duplicated(price_table$model)]))
  if (length(dup)) {
    stop("`price_table` lists model(s) more than once: ", paste(dup, collapse = ", "),
         ".", call. = FALSE)
  }
  sent   <- .llm_get_col(x, m[["sent"]],   NA_integer_)
  rec    <- .llm_get_col(x, m[["rec"]],    NA_integer_)
  total  <- .llm_get_col(x, m[["total"]],  NA_integer_)
  cached <- .llm_get_col(x, m[["cached"]], NA_integer_)

  if ("model" %in% names(x)) {
    model <- as.character(x$model)
  } else if (nrow(price_table) == 1L) {
    model <- rep(price_table$model[[1]], nrow(x))
  } else {
    stop("`x` has no `model` column; supply a one-row `price_table` ",
         "(or use a call_llm_par() result, which carries `model`).", call. = FALSE)
  }

  idx <- match(model, price_table$model)
  if (anyNA(idx)) {
    warning("No price found for model(s): ",
            paste(unique(model[is.na(idx)]), collapse = ", "),
            ". Those rows are excluded from the estimate.", call. = FALSE)
  }
  p_in    <- price_table$input[idx]
  p_out   <- price_table$output[idx]
  p_cache <- if ("cached" %in% names(price_table)) price_table$cached[idx] else p_in

  cached0 <- ifelse(is.na(cached), 0, as.numeric(cached))
  sent0   <- ifelse(is.na(sent),   0, as.numeric(sent))
  rec0    <- ifelse(is.na(rec),    0, as.numeric(rec))

  priced <- !is.na(idx)
  bad_rate <- function(v) is.na(v) | !is.finite(v) | v < 0
  bad <- priced & (bad_rate(p_in) | bad_rate(p_out) |
                   (cached0 > 0 & bad_rate(p_cache)) |
                   (!is.na(p_cache) & bad_rate(p_cache)))
  if (any(bad)) {
    stop("`price_table` has a missing, negative, or non-finite rate for model(s): ",
         paste(unique(model[bad]), collapse = ", "),
         ". A missing `cached` rate is allowed only for rows without cached tokens.",
         call. = FALSE)
  }
  p_cache <- ifelse(is.na(p_cache), 0, p_cache)  # only rows with no cached tokens remain NA

  # Anthropic excludes cache reads from its input count. Other providers include them.
  provider <- if ("provider" %in% names(x)) tolower(as.character(x$provider)) else
    rep(NA_character_, nrow(x))
  if ("provider" %in% names(price_table)) {
    from_table <- tolower(as.character(price_table$provider[idx]))
    provider <- ifelse(is.na(provider), from_table, provider)
  }
  unknown_rule <- priced & cached0 > 0 & is.na(provider)
  if (any(unknown_rule)) {
    warning(sprintf(paste0(
      "The provider is unknown for %s with cached tokens. The estimate assumes the ",
      "sent count includes the cached tokens, as most providers' counts do. ",
      "Anthropic's count excludes them; add a `provider` column to ",
      "`price_table` to price such rows by their provider's rule."),
      .llmr_count(sum(unknown_rule), "row")), call. = FALSE)
  }
  fresh <- ifelse(provider %in% "anthropic", sent0, pmax(sent0 - cached0, 0))
  # Gemini includes reasoning in the total even when the visible output excludes it.
  out0 <- ifelse(!is.na(total) & !is.na(sent),
                 pmax(as.numeric(total) - as.numeric(sent), rec0), rec0)

  cost <- fresh * p_in + cached0 * p_cache + out0 * p_out
  sum(cost, na.rm = TRUE) / 1e6
}

#' List the rows of an LLM run that failed or were truncated
#'
#' Returns diagnostic rows where `success` is not `TRUE`, or where
#' `finish_reason` is `"length"` or `"filter"`. The `include` argument selects
#' which rows to return. Accepts results from [call_llm_par()] and
#' [llm_mutate()].
#'
#' Pass the original [call_llm_par()] result to [llm_par_resume()] to repeat
#' rows whose `success` value is not `TRUE`. Successful truncated or filtered
#' replies are retained. To repeat those requests, pass their `config` and
#' `messages` columns to [call_llm_par()]. A token-limit truncation may require
#' a larger `max_tokens` value in the configuration.
#'
#' @inheritParams llm_usage
#' @param include Use `"failed"` for rows without a successful call,
#'   including skipped rows. Use `"truncated"` for length limits and
#'   filters. The default `"all"` includes both groups.
#'
#' @return A tibble with `row` (the row index in `x`), `success`,
#'   `finish_reason`, `status_code`, `error_code`, `bad_param`,
#'   `error_message`, and `response_id`. It has zero rows if nothing matched.
#'   Columns missing from `x` contain `NA`.
#'
#' @seealso [llm_par_resume()] to re-run failed rows, [llm_usage()].
#'
#' @examples
#' res <- tibble::tibble(
#'   success = c(TRUE, FALSE, TRUE),
#'   finish_reason = c("stop", "error:server", "length"),
#'   error_message = c(NA, "HTTP 503", NA)
#' )
#' llm_failures(res)
#' @export
llm_failures <- function(x, prefix = NULL, include = c("all", "failed", "truncated")) {
  if (!is.data.frame(x)) {
    stop("`x` must be a data frame (a call_llm_par() or llm_mutate() result).",
         call. = FALSE)
  }
  include <- match.arg(include)
  m <- .llm_diag_map(x, prefix)

  ok     <- .llm_get_col(x, m[["ok"]],     NA)
  finish <- .llm_get_col(x, m[["finish"]], NA_character_)

  is_failed    <- !(ok %in% TRUE)
  is_truncated <- finish %in% c("length", "filter")

  bad <- switch(include,
                failed    = which(is_failed),
                truncated = which(is_truncated),
                all       = which(is_failed | is_truncated))

  if (!length(bad)) {
    columns <- .llmr_result_columns(0L)
    fields <- c("success", "finish_reason", "status_code", "error_code", "bad_param",
                "error_message", "response_id")
    return(tibble::tibble(row = integer(), !!!columns[fields]))
  }

  tibble::tibble(
    row           = bad,
    success       = ok[bad],
    finish_reason = finish[bad],
    status_code   = .llm_get_col(x, m[["status"]], NA_integer_)[bad],
    error_code    = .llm_get_col(x, m[["ecode"]],  NA_character_)[bad],
    bad_param     = .llm_get_col(x, m[["param"]],   NA_character_)[bad],
    error_message = .llm_get_col(x, m[["err"]],     NA_character_)[bad],
    response_id   = .llm_get_col(x, m[["id"]],      NA_character_)[bad]
  )
}

# Keep local rejections distinct from errors returned by a provider.
.llmr_attempted <- function(x) {
  code <- .llmr_diag_col(x, "error_code")
  finish <- .llmr_diag_col(x, "finish_reason")
  sent <- rep(TRUE, nrow(x))
  if (!is.na(finish)) sent <- !x[[finish]] %in% "skipped"
  if (!is.na(code)) sent <- sent & !x[[code]] %in% "llmr_not_sent"
  sent
}
