# Run records and methods paragraphs for coded frames and experiments.

.llm_record_run <- function(out, data, nm, config, calls, prompt, messages, system,
                            added = character(), labels = NULL, unmatched = NA_integer_) {
  mp <- config$model_params
  hooks <- c("request_modifier", "req_builder", "response_modifier")
  hooks <- hooks[vapply(mp[hooks], is.function, NA)]
  # Keep the declared names of model settings and omit connection details.
  omit <- c(hooks, "timeout", "api_url", "base_url", "max_tries", "verbose", "cache",
            "cache_prompt", "use_responses_api", "anthropic_beta", "vertex", "project",
            "location", "stream", "stream_options", "llmr_schema_tool", "messages",
            "input", "contents", "system", "prompt", "instructions")
  fields <- setdiff(names(mp), omit)
  fields <- fields[vapply(mp[fields], function(x)
    length(x) > 0L && !(is.atomic(x) && length(x) == 1L && is.na(x)), TRUE)]
  params <- .llmr_settings(mp[fields])
  # The embedding matrix carries no call records.
  n_calls <- n_unsent <- failed <- truncated <- filtered <- NA_integer_
  responses <- list()
  if (!is.null(calls)) {
    sent <- .llmr_attempted(calls)
    ok <- calls$success[sent]
    finish <- calls$finish_reason[sent]
    n_calls <- length(ok)
    n_unsent <- sum(!sent & !calls$finish_reason %in% "skipped")
    failed <- sum(!ok)
    truncated <- sum(finish[ok] == "length")
    filtered <- sum(finish[ok] == "filter")
    responses <- calls[["response"]][which(sent & calls$success)]
  }
  dates <- vapply(responses, function(r) as.numeric(r$ts %||% NA_real_), 0)
  dates <- as.POSIXct(dates[is.finite(dates)], origin = "1970-01-01", tz = "UTC")
  changes <- unique(lapply(responses, function(r) {
    x <- r$adjustments
    if (is.null(x)) return(NULL)
    x[!.llm_private_field(x$param), , drop = FALSE]
  }))
  if (any(vapply(changes, function(x) any(x$param == "messages" & x$action == "added" &
                                         !x$reason %in% c("request_modifier", "req_builder")), NA))) {
    added <- union(added, .llmr_json_object_instruction)
  }
  runs <- attr(data, "llmr_run", exact = TRUE) %||% list()
  runs[[nm]] <- c(list(
    prompt = prompt, messages = messages, system_prompt = system, instructions = added,
    labels = labels, label_rule = if (!is.null(labels)) "label-match-v1",
    provider = config$provider, model = config$model, params = params,
    hooks = stats::setNames(rep(TRUE, length(hooks)), hooks),
    adjustments = changes, served = .llmr_served(responses, useNA = "ifany"),
    first_call = if (length(dates)) min(dates) else as.POSIXct(NA),
    last_call = if (length(dates)) max(dates) else as.POSIXct(NA),
    r_version = as.character(getRversion()),
    llmr_version = as.character(utils::packageVersion("LLMR")),
    n_rows = nrow(data), n_calls = n_calls, n_unsent = n_unsent, n_failed = failed,
    n_truncated = truncated, n_filtered = filtered, n_unmatched = unmatched
  ), .llmr_reuse_summary(if (!is.null(calls)) responses))
  attr(out, "llmr_run") <- runs
  out
}

#' Draft a methods-section report from an LLMR-family result object
#'
#' [llm_mutate()] and [llm_replicate()] store a summary for each output
#' in the `llmr_run` attribute. Call `report()` on the returned frame.
#' Some operations, including column selection on a base data frame, drop
#' the attribute. The counts describe the original run even after you filter
#' the data. An experiment report uses the retained rows.
#'
#' Both reports count replies read from the log and give their original
#' dates. A row LLMR rejects before sending counts separately from a call
#' that failed. A coded frame excludes rows skipped for missing input from
#' both counts. For embeddings, the frame records the number of rows.
#' Counts of calls, unsent requests, failures, truncations, filtered
#' replies and reused replies are unknown. Unmatched counts apply only
#' when you supply `.labels`.
#'
#' Reports describe the types of values supplied by hooks.
#'
#' @param x A frame with a run summary, an experiment from [call_llm_par()]
#'   or a result from an LLMR method package.
#' @param ... Further arguments for the selected method.
#' @param prefix For an `llmr_experiment`, the output-column prefix when the
#'   object uses [llm_mutate()] diagnostic names. It is inferred when possible.
#' @param task For an `llmr_experiment`, an optional clause describing the task,
#'   such as `"to classify open-ended responses"`.
#' @return For a frame with `llmr_run`, one string with a paragraph per
#'   output. Each paragraph describes the settings and results of the run.
#'   The experiment method returns one paragraph. Other packages define
#'   their own report formats.
#' @seealso [diagnostics()], [llm_usage()], [llm_log_enable()]
#' @examples
#' call_llm.echo <- function(config, messages, verbose = FALSE) messages[[1]]
#' x <- llm_mutate(data.frame(reply = c("yes", "maybe")), vote, "{reply}",
#'                 .config = llm_config("echo", "demo"), .labels = c("yes", "no"),
#'                 max_workers = 1)
#' cat(report(x))
#' @export
report <- function(x, ...) {
  UseMethod("report")
}

.llmr_served <- function(replies, useNA = "no") {
  ids <- vapply(replies, function(r) r$model_version %||% NA_character_, "")
  table(ids, useNA = useNA)
}

# Read the final body description. A rename alone cannot tell us the value
# on the wire, since switches can become modes and hooks can remove fields.
.llm_run_settings <- function(params, changes) {
  sent <- attr(changes, "settings", exact = TRUE)
  display <- function(x) {
    value <- unlist(x, use.names = FALSE)
    paste(names(x), "=", sub("^(schema |id )([0-9a-f]{12})[0-9a-f]{52}$", "\\1\\2", value))
  }
  if (is.null(sent)) {
    declared <- if (length(params)) paste(display(params), collapse = ", ") else "no generation settings"
    return(list(sent = NULL, text = paste0("The configuration specified ", declared,
      ". The settings sent were not recorded.")))
  }
  hooks <- changes$reason %in% c("request_modifier", "req_builder")
  changed <- changes$param[hooks]
  routine <- changes$action == "added" & !hooks & !changes$param %in% .llmr_chosen_limits
  sent <- sent[!names(sent) %in% setdiff(changes$param[routine], changed)]
  notes <- character()
  for (i in seq_len(nrow(changes))) {
    key <- changes$param[i]
    if (key %in% c("messages", "contents", "input")) next
    if (changes$action[i] == "dropped") {
      setting <- if (hooks[i]) key else paste(key, "=", changes$declared[i])
      notes <- c(notes, if (is.na(changes$sent[i])) paste(setting, "was not sent.")
               else paste("LLMR omitted part of", paste0(key, ".")))
    } else if (changes$action[i] == "added") {
      if (hooks[i]) notes <- c(notes, paste("A hook changed", paste0(key, ".")))
      else if (key %in% names(sent) && !key %in% changed)
        notes <- c(notes, paste(key, "was added by LLMR."))
    }
  }
  text <- if (length(sent)) paste0("LLMR sent ", paste(display(sent), collapse = ", "), ".")
          else "LLMR sent no explicit generation settings."
  # Type descriptions carry too little information for an equality claim.
  comparable <- !any(startsWith(unlist(sent, use.names = FALSE) %||% character(), "<"))
  attr(sent, "route") <- changes$sent[changes$param == "route" & changes$action == "routed"]
  list(sent = if (comparable) sent, text = paste(c(text, unique(notes)), collapse = " "))
}

#' @export
report.default <- function(x, ...) {
  runs <- attr(x, "llmr_run", exact = TRUE)
  if (!is.data.frame(x) || !is.list(runs) || !length(runs)) {
    cls <- class(x)
    if (!length(cls)) cls <- typeof(x)
    .llmr_error(
      message = sprintf(
        "No report() method for objects of class <%s>; methods are available for LLMR experiments and result objects from the LLMR method packages.",
        paste(cls, collapse = ", ")
      ),
      category = "param"
    )
  }

  sent <- list()
  paragraphs <- character(length(runs))
  for (i in seq_along(runs)) {
    r <- runs[[i]]
    nm <- names(runs)[i]
    ids <- names(r$served)
    known <- !is.na(ids)
    served <- if (any(known)) {
      paste0("The provider identified the answering model as ",
             paste0(ids[known], " (", as.integer(r$served[known]), ")", collapse = ", "), ".")
    } else "The answering model was not recorded."

    records <- r$adjustments
    if (!length(records)) records <- list(NULL)
    settings <- if (isTRUE(r$n_calls == 0L)) list() else
      lapply(records, function(z) .llm_run_settings(r$params, z))
    if (length(settings) == 1L && !is.null(settings[[1L]]$sent)) {
      sent[[nm]] <- settings[[1L]]$sent
    }
    same <- character()
    for (j in seq_len(i - 1L)) {
      other <- runs[[j]]
      if (identical(other$provider, r$provider) && identical(other$model, r$model) &&
          !identical(other$params, r$params) && !is.null(sent[[nm]]) &&
          identical(sent[[names(runs)[j]]], sent[[nm]])) {
        same <- c(same, paste0("The declared settings for ", names(runs)[j], " and ", nm,
                               " differed. LLMR sent the same settings for both outputs."))
      }
    }

    template <- r$messages %||% r$prompt
    roles <- .llm_roles(template)
    if (!is.null(r$system_prompt) && !"system" %in% roles) {
      template <- c(r$system_prompt, template)
      roles <- c("system", roles)
    }
    first <- as.Date(r$first_call, tz = "UTC")
    last <- as.Date(r$last_call, tz = "UTC")
    dates <- if (is.na(first)) "Call dates were not recorded."
             else if (first == last) paste0("Replies arrived on ", first, " (UTC).")
             else paste0("Replies arrived from ", first, " to ", last, " (UTC).")
    paragraphs[i] <- paste(c(
      paste0("For ", nm, ", we requested ", r$model, " through ", r$provider, "."),
      if (!isTRUE(r$n_calls == 0L)) served,
      if (any(known) && any(!known))
        paste0("The provider omitted the model ID for ", .llmr_count(sum(r$served[!known]), "reply", "replies"), "."),
      if (length(settings) > 1L) "The recorded adjustments varied across calls.",
      unique(vapply(settings, `[[`, "", "text")),
      if (length(r$hooks)) paste0("The configuration used ", paste(names(r$hooks), collapse = ", "), "."),
      same,
      paste0("The ", roles, " template was ", encodeString(template, quote = '"'), "."),
      if (length(r$instructions)) paste0("LLMR added ", encodeString(r$instructions, quote = '"'), "."),
      if (!is.null(r$labels)) paste0("We matched replies to ",
        paste(encodeString(as.character(r$labels), quote = '"'), collapse = ", "),
        " using ", r$label_rule, "."),
      if (is.na(r$n_calls)) paste0("The run covered ", .llmr_count(r$n_rows, "row"), ". The call count is unknown.")
      else paste0("The run made ", .llmr_count(r$n_calls, "call"), " for ", .llmr_count(r$n_rows, "row"),
                  " and recorded ", .llmr_count(r$n_failed, "failure"), "."),
      if (isTRUE(r$n_unsent > 0L)) paste0("LLMR did not send ", .llmr_count(r$n_unsent, "request"), "."),
      if (nrow(x) != r$n_rows) paste0("This frame holds ", .llmr_count(nrow(x), "row"), "."),
      if (is.na(r$n_truncated) || is.na(r$n_filtered))
        "Counts of truncated and filtered replies were unavailable."
      else paste0("The provider truncated ", .llmr_count(r$n_truncated, "reply", "replies"),
                  " and filtered ", r$n_filtered, "."),
      if (!is.null(r$labels)) paste0("Successful calls yielded ",
        .llmr_count(r$n_unmatched, "unmatched reply", "unmatched replies"), "."),
      dates, .llmr_reuse_text(r),
      paste0("We used R ", r$r_version, " and LLMR ", r$llmr_version, ".")
    ), collapse = " ")
  }
  paste(paragraphs, collapse = "\n\n")
}

#' @rdname report
#' @export
report.llmr_experiment <- function(x, prefix = NULL, task = NULL, ...) {
  sent <- .llmr_attempted(x)
  unsent <- sum(!sent)
  if (unsent) x <- x[sent, , drop = FALSE]
  if (unsent && !nrow(x))
    return(paste0("The run made 0 calls. LLMR did not send ", .llmr_count(unsent, "row"), "."))
  u <- llm_usage(x, prefix = prefix)
  if (u$n == 0L) {
    return(paste(
      "The experiment result contains no calls; no model, provider, inference",
      "settings, or token usage were recorded."
    ))
  }

  response_col <- .llmr_diag_col(x, "response")
  replies <- if (!is.na(response_col)) x[[response_col]]
  ids <- which(vapply(replies, inherits, TRUE, "llmr_response"))
  identifiers <- function(field) {
    values <- sort(unique(stats::na.omit(as.character(x[[field]]))))
    if (length(values)) return(values)
    sort(unique(vapply(replies[ids], function(r) r[[field]] %||% NA_character_, "")))
  }
  models <- identifiers("model")
  providers <- identifiers("provider")
  model_part <- if (length(models)) {
    paste0(if (length(models) > 1L) "the large language models " else "the large language model ",
           paste(sQuote(models, q = FALSE), collapse = ", "))
  } else {
    "a large language model (model identifier not recorded in this result frame)"
  }
  provider_part <- if (length(providers)) {
    paste0(" accessed through the ", paste(providers, collapse = ", "),
           if (length(providers) > 1L) " APIs" else " API")
  } else ""

  task_part <- if (!is.null(task) && nzchar(task)) paste0(" ", task) else ""

  settings_part <- if (is.na(response_col)) .llmr_experiment_columns(x)
                   else .llmr_experiment_calls(x, replies, ids)

  fail_part <- if (u$n_failed > 0 || u$n_truncated > 0) {
    paste0(" ", .llmr_count(u$n_failed, "call"), " failed and ", .llmr_count(u$n_truncated, "response"),
           if (u$n_truncated == 1L) " was" else " were", " truncated. See llm_failures().")
  } else {
    " All calls completed without failures or truncation."
  }

  run_part <- paste0(
    "The run comprised ", .llmr_count(u$n, "call"), ", of which ", u$n_ok,
    " succeeded (", sprintf("%.1f%%", 100 * u$ok_rate), "). ",
    if (unsent) paste0("LLMR did not send ", .llmr_count(unsent, "row"), ". ")
  )

  paste0(
    "Text was processed with ", model_part, provider_part, task_part,
    " via LLMR. ", run_part,
    "Token usage as reported by the provider(s): ",
    format(u$sent_tokens, big.mark = ",", decimal.mark = "."), " sent and ",
    format(u$rec_tokens, big.mark = ",", decimal.mark = "."), " received",
    if (!is.na(u$cached_tokens) && u$cached_tokens > 0)
      paste0(" (of the sent tokens, ", format(u$cached_tokens, big.mark = ",", decimal.mark = "."),
             " were served from the provider's prompt cache)") else "",
    ".", settings_part, fail_part,
    " Proprietary models can change behind a fixed name; the response-level ",
    "model identifiers and request ids needed for exact attribution are ",
    "retained when logging is enabled via llm_log_enable()."
  )
}

# Frames supplied by other packages may contain only declared columns.
.llmr_experiment_columns <- function(x) {
  settings <- character(0)
  for (p in c("temperature", "top_p", "max_tokens", "seed")) {
    if (p %in% names(x)) {
      vals <- unique(stats::na.omit(x[[p]]))
      if (length(vals) == 1L) settings <- c(settings, paste0(p, " = ", vals))
      else if (length(vals) > 1L) settings <- c(settings, paste0(p, " varied (", paste(utils::head(vals, 4L), collapse = ", "),
                                                                 if (length(vals) > 4L) ", ..." else "", ")"))
    }
  }
  if (length(settings)) {
    paste0(" Inference settings: ", paste(settings, collapse = "; "), ".")
  } else {
    " Inference settings beyond provider defaults were not recorded in this result frame."
  }
}

.llmr_experiment_calls <- function(x, replies, ids) {
  # Read the retained calls, so filtering rows also filters every count.
  dates <- as.Date(vapply(replies[ids], function(r) {
    if (inherits(r$ts, "POSIXt")) format(r$ts, "%Y-%m-%d", tz = "UTC") else NA_character_
  }, ""))
  dates <- dates[!is.na(dates)]
  settings_part <- if (length(dates)) {
    paste0(" Calls ran on ", paste(unique(range(dates)), collapse = " through "), " (UTC).")
  } else ""
  reuse <- .llmr_reuse_text(.llmr_reuse_summary(replies[ids]))
  if (length(reuse)) settings_part <- paste0(settings_part, " ", reuse)
  labels <- vapply(ids, function(i) {
    r <- replies[[i]]
    paste(r$provider, r$model)
  }, "")
  for (rows in split(ids, labels)) {
    served <- .llmr_served(replies[rows])
    r <- replies[[rows[1L]]]
    label <- paste(r$provider, "model", r$model)
    if (length(served)) {
      counts <- sprintf("%s (%d)", names(served), served)
      settings_part <- paste0(settings_part, " The provider served ", label, " as ",
                              paste(counts, collapse = ", "), ".")
    }
    settings <- vapply(rows, function(i) {
      reply <- replies[[i]]
      .llm_run_settings(.llmr_settings(x[["config"]][[i]]$model_params), reply$adjustments)$text
    }, "")
    counts <- table(settings)
    for (s in names(counts)) {
      scope <- if (counts[[s]] < length(rows)) sprintf(" in %d of %d calls", counts[[s]], length(rows))
      settings_part <- paste0(settings_part, " For ", label, scope, ", ", s)
    }
  }
  settings_part
}
