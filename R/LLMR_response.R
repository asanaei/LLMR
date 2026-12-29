# Read provider replies and expose text, finish reasons and token counts.

#' LLMR Response Object
#'
#' [call_llm()] returns an `llmr_response` for a chat request.
#'
#' ## Fields
#' - `text` holds the answer or `NA` if no text was available.
#' - `provider` and `model` identify the service and model you requested.
#' - `model_version` gives the model ID the server returned. LLMR falls
#'   back to the server fingerprint if available, then to `NA`.
#' - Replies from a local server that LLMR starts record the model file hash
#'   in `model_sha256` and the llama.cpp build in `runtime_build`. The
#'   `device` field identifies the processor or GPU. See [llm_local_start()].
#' - `finish_reason` is `"stop"`, `"length"`, `"filter"`, `"tool"` or
#'   `"other"` on a completed call.
#' - `usage` lists `sent`, `rec`, `total`, `reasoning` and `cached` token
#'   counts. A missing count is `NA`.
#' - `thinking` holds reasoning text when the provider returns it
#'   separately and LLMR recognizes it. Otherwise it is `NA`.
#' - `response_id` holds the provider's reply ID when available.
#' - `duration_s` gives elapsed seconds until the reply arrives.
#' - `ts` records when the reply arrived as a POSIXct time.
#' - `reused` is `TRUE` on replies read from a log and absent on live
#'   replies. Use `isTRUE(x$reused)`. Reused replies keep the original
#'   time and token counts. See [llm_log_enable()].
#' - `adjustments` lists request changes in a tibble. Each row gives the
#'   parameter (`param`), the `action` (dropped, added, renamed, or routed),
#'   the `declared` and `sent` values, and the `reason`. For a rename, `sent`
#'   gives the field name. A request sent as declared has zero rows.
#'   The field is `NULL` if LLMR did not track request changes, for example
#'   when a provider method is called directly instead of through [call_llm()].
#' - `raw` holds the parsed reply and `raw_json` the original JSON.
#'   A stream may keep only the last event and set `raw_json` to `NA`.
#' - [call_llm_tools()] adds `messages`, `tool_history` and `tool_loop`.
#'
#' `print()` shows the text and a status line with the requested model,
#' finish reason, token counts and seconds. `as.character()` extracts `text`.
#'
#' @section See also:
#' [call_llm()], [call_llm_robust()], [llm_chat_session()],
#' [llm_config()], [llm_mutate()], [llm_fn()]
#'
#' @name llmr_response
#'
#' @examples
#' # Minimal fabricated example (no network):
#' r <- structure(
#'   list(
#'     text = "Hello!",
#'     provider = "openai",
#'     model = "demo",
#'     finish_reason = "stop",
#'     usage = list(sent = 12L, rec = 5L, total = 17L, reasoning = NA_integer_, cached = NA_integer_),
#'     response_id = "resp_123",
#'     duration_s = 0.012,
#'     raw = list(choices = list(list(message = list(content = "Hello!")))),
#'     raw_json = "{}"
#'   ),
#'   class = "llmr_response"
#' )
#' as.character(r)
#' finish_reason(r)
#' tokens(r)
#' print(r)
NULL

new_llmr_response <- function(text,
                              provider = NA_character_,
                              model = NA_character_,
                              finish_reason = NA_character_,
                              usage = list(sent = NA_integer_,
                                           rec = NA_integer_,
                                           total = NA_integer_,
                                           reasoning = NA_integer_,
                                           cached = NA_integer_),
                              response_id = NA_character_,
                              duration_s = NA_real_,
                              raw = NULL,
                              raw_json = NULL,
                              model_version = NA_character_,
                              thinking = NA_character_,
                              adjustments = .llmr_adjustments(),
                              ts = Sys.time()) {
  structure(
    list(
      text          = as.character(text %||% NA_character_),
      provider      = provider,
      model         = model,
      model_version = model_version,
      finish_reason = finish_reason,
      usage         = usage,
      thinking      = thinking,
      response_id   = response_id,
      duration_s    = duration_s,
      raw           = raw,
      raw_json      = raw_json,
      adjustments   = adjustments,
      ts            = ts
    ),
    class = "llmr_response"
  )
}

#' Get finish reason
#'
#' Returns the standardized finish reason for an \code{llmr_response}.
#'
#' @param x An \code{llmr_response} object.
#' @return A length-1 character vector or \code{NA_character_}.
#' @examples
#' r <- structure(list(text="hi", model="demo", finish_reason="stop",
#'   usage=list(sent=1L, rec=1L, total=2L, reasoning=NA_integer_, cached=NA_integer_),
#'   duration_s=0.01), class="llmr_response")
#' finish_reason(r)
#' @rdname llmr_response
#' @export
finish_reason <- function(x) {
  if (inherits(x, "llmr_response")) x$finish_reason else NA_character_
}

#' Get token usage
#'
#' Returns a list with token counts for an \code{llmr_response}.
#'
#' @param x An \code{llmr_response} object.
#' @return A list \code{list(sent, rec, total, reasoning, cached)}. Missing
#'   values are \code{NA}, meaning the provider did not report the count.
#'   `total` is the provider's own total when it reports one, otherwise
#'   `sent + rec`, and `NA` when either part is unknown.
#'
#'   Providers count reasoning differently. OpenAI-compatible providers include
#'   reasoning tokens in `rec` (their `completion_tokens`). Gemini's `rec` is
#'   the visible output only (`candidatesTokenCount`). LLMR counts an omitted
#'   output as zero when Gemini reports the input and total. Gemini's total
#'   includes thinking. Its input includes tool tokens. `reasoning` holds
#'   reasoning or thought tokens when the provider reports them separately.
#'
#'   `cached` counts prompt tokens the provider read from its cache (cheaper
#'   than fresh input tokens); it is `NA` for providers that do not report
#'   cache usage. Anthropic's `sent` excludes these cache reads; other
#'   providers' `sent` includes them.
#' @examples
#' r <- structure(list(text="hi", model="demo", finish_reason="stop",
#'   usage=list(sent=1L, rec=1L, total=2L, reasoning=NA_integer_, cached=NA_integer_),
#'   duration_s=0.01), class="llmr_response")
#' tokens(r)
#' @rdname llmr_response
#' @export
tokens <- function(x) {
  if (!inherits(x, "llmr_response")) {
    return(list(sent = NA, rec = NA, total = NA, reasoning = NA, cached = NA))
  }
  x$usage
}

#' Did the response hit a length cap?
#'
#' Checks whether a token limit truncated the response.
#'
#' @param x An \code{llmr_response} object.
#' @return \code{TRUE} if truncated, otherwise \code{FALSE}.
#' @examples
#' r <- structure(list(text="hi", model="demo", finish_reason="stop",
#'   usage=list(sent=1L, rec=1L, total=2L, reasoning=NA_integer_, cached=NA_integer_),
#'   duration_s=0.01), class="llmr_response")
#' is_truncated(r)
#' @rdname llmr_response
#' @export
is_truncated <- function(x) identical(finish_reason(x), "length")

#' @rdname llmr_response
#' @param ... Ignored.
#' @exportS3Method as.character llmr_response
as.character.llmr_response <- function(x, ...) x$text

#' @rdname llmr_response
#' @param ... Ignored.
#' @exportS3Method print llmr_response
print.llmr_response <- function(x, ...) {
  txt <- x$text %||% ""
  cat(txt, "\n", sep = "")

  u  <- x$usage
  fr <- x$finish_reason %||% "other"
  if (length(fr) != 1L || is.na(fr)) fr <- "other"
  # The default keeps an unknown finish reason from suppressing the status line.
  hint <- switch(fr,
                 length = "Hit token limit; raise max_tokens.",
                 filter = "Content filtered; adjust prompt/safety.",
                 tool   = "Tool call; supply tool handler.",
                 stop   = "",
                 other  = "",
                 "")
  cat(sprintf("[model=%s | finish=%s | sent=%s rec=%s tot=%s | t=%.3fs] %s\n",
              x$model %||% "?", fr,
              u$sent %||% NA_integer_, u$rec %||% NA_integer_, u$total %||% NA_integer_,
              x$duration_s %||% NA_real_, hint))
  invisible(x)
}

# A gateway can attach data to a chat reply. The request determines its kind.
.llmr_parse_response <- function(raw_json, provider = NULL, model = NULL,
                                 response_modifier = NULL, verbose = FALSE,
                                 duration_s = NA_real_, adjustments = NULL,
                                 ts = as.POSIXct(NA), schema_tool = NULL,
                                 embedding = FALSE) {
  content <- jsonlite::parse_json(raw_json, simplifyVector = FALSE)
  if (!embedding && grepl('"tool_use"|"functionCall"|"tool_calls"|"function_call"', raw_json))
    content <- .llmr_keep_numbers(raw_json, content)
  if (is.function(response_modifier)) content <- response_modifier(content)
  if (verbose) {
    cat("Full API Response:\n")
    print(content)
  }
  if (embedding) return(content)

  txt <- extract_text(content, schema_tool)
  fr  <- .std_finish_reason(content)
  out <- new_llmr_response(
    text         = txt %||% NA_character_,
    provider     = provider %||% NA_character_,
    model        = model %||% NA_character_,
    finish_reason= fr,
    usage        = .llmr_usage(content),
    response_id  = .response_id_from(content),
    duration_s   = duration_s,
    raw          = content,
    raw_json     = raw_json,
    model_version = .model_version_from(content),
    thinking     = .thinking_from(content),
    adjustments  = adjustments,
    ts           = ts
  )

  attr(out, "full_response") <- content
  attr(out, "raw_json")      <- raw_json

  out
}

# Each format has its own reply text. Finish signals and usage can occur
# under several formats, including replies from compatible gateways.
extract_text <- function(content, schema_tool = NULL) {
  if (identical(content[["object"]], "response") && is.list(content[["output"]])) {
    return(.llmr_parse_responses(content))
  }
  if (!is.null(content[["choices"]])) return(.llmr_parse_chat(content))
  if (!is.null(content[["content"]])) return(.llmr_parse_anthropic(content, schema_tool))
  if (!is.null(content[["candidates"]])) return(.llmr_parse_gemini(content))
  NA_character_
}

.llmr_parse_responses <- function(content) {
  out_texts <- c()
  for (item in content[["output"]]) {
    type <- item[["type"]]
    if (identical(type, "message") && is.list(item[["content"]])) {
      for (block in item[["content"]]) {
        if (isTRUE(block[["type"]] %in% c("output_text", "text")))
          out_texts <- c(out_texts, block[["text"]])
      }
    } else if (isTRUE(type %in% c("output_text", "text"))) {
      out_texts <- c(out_texts, item[["text"]])
    } else if (is.character(item[["output_text"]])) {
      out_texts <- c(out_texts, item[["output_text"]])
    } else if (is.character(item[["text"]])) {
      out_texts <- c(out_texts, item[["text"]])
    }
  }
  if (length(out_texts) > 0) return(paste(out_texts, collapse = "\n"))
  return(NA_character_)
}

# A tool argument can also be named text. Read only the visible text
# directly on a block, without searching its children.
.llmr_block_text <- function(blocks) {
  if (!length(blocks)) return(NA_character_)
  text <- vapply(blocks, function(b) {
    if (!is.list(b)) stop("Expected a message content block.", call. = FALSE)
    if (isTRUE(b[["thought"]])) return("")
    if (!is.null(b[["type"]]) && !b[["type"]] %in% c("text", "output_text")) return("")
    value <- b[["text"]]
    if (is.character(value) && length(value) == 1L && !is.na(value)) value else ""
  }, "")
  text <- text[nzchar(text)]
  if (length(text)) paste(text, collapse = "\n") else NA_character_
}

.llmr_parse_chat <- function(content) {
  if (length(content[["choices"]]) == 0) return(NA_character_)
  ch <- content[["choices"]][[1]]
  if (!is.list(ch)) stop("Expected an object in choices.", call. = FALSE)
  message <- ch[["message"]]
  answer <- message[["content"]]
  if (is.list(answer)) answer <- .llmr_block_text(answer)
  if (length(answer) && !is.na(answer[1L])) return(answer)
  # A refusal can be the only visible text.
  refusal <- message[["refusal"]]
  if (is.character(refusal) && nzchar(refusal[1])) return(refusal[1])
  ch[["text"]] %||% NA_character_
}

.llmr_parse_anthropic <- function(content, schema_tool = NULL) {
  cc <- content[["content"]]
  if (!is.null(schema_tool)) for (block in cc) {
    if (identical(block[["type"]], "tool_use") && identical(block[["name"]], schema_tool) &&
        !is.null(block[["input"]])) {
      if (is.character(block[["input"]])) return(block[["input"]])
      return(jsonlite::toJSON(block[["input"]], auto_unbox = TRUE, null = "null", digits = NA))
    }
  }
  .llmr_block_text(cc)
}

.llmr_parse_gemini <- function(content) {
  if (length(content[["candidates"]]) == 0) return(NA_character_)
  cand <- content[["candidates"]][[1]]
  if (!is.list(cand)) stop("Expected an object in candidates.", call. = FALSE)
  body <- cand[["content"]]
  if (is.character(body)) {
    out <- paste(body[nzchar(body)], collapse = "\n")
    return(if (nzchar(out)) out else NA_character_)
  }
  # Some gateways wrap the content object in a one-element array.
  if (is.list(body) && is.null(names(body)) && length(body)) body <- body[[1L]]
  if (is.list(body)) return(.llmr_block_text(body[["parts"]]))
  if (is.character(cand[["text"]]) && nzchar(cand[["text"]])) return(cand[["text"]])
  NA_character_
}

.std_finish_reason <- function(content) {
  fr <- NULL
  if (length(content[["choices"]])) {
    # An OpenAI-style refusal is a content filter in standardized terms even
    # though the provider labels the finish "stop".
    choice <- content[["choices"]][[1]]
    ref <- choice[["message"]][["refusal"]]
    if (!is.null(ref) && is.character(ref) && nzchar(ref[1])) return("filter")
    fr <- choice[["finish_reason"]] %||% choice[["finishReason"]]
  }

  if (is.null(fr) && identical(content[["object"]], "response")) {
    has_call <- FALSE
    for (item in content[["output"]]) {
      if (identical(item[["type"]], "function_call")) has_call <- TRUE
      if (identical(item[["type"]], "refusal")) return("filter")
      if (identical(item[["type"]], "message") && is.list(item[["content"]])) {
        for (block in item[["content"]]) if (identical(block[["type"]], "refusal")) return("filter")
      }
    }
    fr <- content[["status"]]
    if (identical(fr, "incomplete")) {
      fr <- content[["incomplete_details"]][["reason"]] %||% "other"
      if (identical(fr, "max_output_tokens")) return("length")
    } else if (has_call) {
      return("tool")
    }
  }

  blocked <- content[["promptFeedback"]][["blockReason"]]
  if (is.character(blocked) && nzchar(blocked) && blocked != "BLOCK_REASON_UNSPECIFIED")
    return("filter")
  if (is.null(fr) && length(content[["candidates"]])) {
    fr <- content[["candidates"]][[1]][["finishReason"]]
  }
  if (is.null(fr) && !is.null(content[["stop_reason"]])) {
    fr <- content[["stop_reason"]]
  }

  fr <- tolower(as.character(fr %||% ""))
  if (!nzchar(fr)) return("other")
  if (fr %in% c("stop","end_turn","stop_sequence","completed","done")) return("stop")
  if (fr %in% c("length","max_tokens","max_token","maxoutputtokens","max_completion_tokens","incomplete")) return("length")
  if (fr %in% c("content_filter","safety","blocked","refusal","recitation",
                "prohibited_content","blocklist","spii","image_safety")) return("filter")
  if (fr %in% c("tool_calls","tool_use","tool","function_call")) return("tool")
  "other"
}

.response_id_from <- function(content) {
  as.character(content[["id"]] %||% content[["responseId"]] %||% NA_character_)
}

.token_counts <- function(j) {
  if (!is.null(j) && !is.list(j)) stop("Expected a response object.", call. = FALSE)
  u <- j[["usage"]]
  if (!is.null(u)) {
    if (!is.list(u)) stop("Expected an object in usage.", call. = FALSE)
    # Exact names keep token detail objects out of a missing count.
    sent <- u[["prompt_tokens"]] %||% u[["input_tokens"]]
    rec <- u[["completion_tokens"]] %||% u[["output_tokens"]]
    if (!is.null(sent) || !is.null(rec))
      return(list(sent = sent %||% NA_integer_, rec = rec %||% NA_integer_))
  }
  m <- j[["usageMetadata"]]
  if (!is.null(m)) {
    if (!is.list(m)) stop("Expected an object in usageMetadata.", call. = FALSE)
    # Gemini omits zero counts only in complete records.
    if (!is.null(m[["promptTokenCount"]]) || !is.null(m[["candidatesTokenCount"]])) {
      absent <- if (is.null(m[["totalTokenCount"]])) NA_integer_ else 0L
      sent <- .llmr_integer_count(m[["promptTokenCount"]] %||% absent)
      tools <- .llmr_integer_count(m[["toolUsePromptTokenCount"]] %||% 0L)
      return(list(sent = sent + tools, rec = m[["candidatesTokenCount"]] %||% absent))
    }
  }
  list(sent = NA_integer_, rec = NA_integer_)
}

# A provider total can include reasoning that the visible output omits.
.llmr_usage <- function(content) {
  counts <- .token_counts(content)
  total <- content[["usage"]][["total_tokens"]] %||% content[["usageMetadata"]][["totalTokenCount"]]
  .llmr_token_usage(counts$sent, counts$rec, total,
                    .reasoning_tokens_from(content), .cached_tokens_from(content))
}

.llmr_token_usage <- function(sent, rec, total = NULL, reasoning = NULL, cached = NULL) {
  sent <- .llmr_integer_count(sent)
  rec <- .llmr_integer_count(rec)
  total <- .llmr_integer_count(total)
  if (is.na(total)) total <- sent + rec
  list(sent = sent, rec = rec, total = total,
       reasoning = .llmr_integer_count(reasoning), cached = .llmr_integer_count(cached))
}

.llmr_integer_count <- function(x, what = "token") {
  if (is.null(x) || identical(x, NA)) return(NA_integer_)
  if (!is.numeric(x) || length(x) != 1L || is.nan(x) || is.infinite(x))
    stop("Expected a single number for a ", what, " count.", call. = FALSE)
  as.integer(x)
}

# A gateway may supply a scalar in place of a details object.
.llmr_detail_count <- function(details, field) {
  if (is.list(details)) details[[field]]
}

.reasoning_tokens_from <- function(content) {
  u <- content[["usage"]]
  .llmr_detail_count(u[["completion_tokens_details"]], "reasoning_tokens") %||%
    .llmr_detail_count(u[["output_tokens_details"]], "reasoning_tokens") %||%
    content[["usageMetadata"]][["thoughtsTokenCount"]]
}

.cached_tokens_from <- function(content) {
  u <- content[["usage"]]
  .llmr_detail_count(u[["prompt_tokens_details"]], "cached_tokens") %||%
    .llmr_detail_count(u[["input_tokens_details"]], "cached_tokens") %||%
    u[["cache_read_input_tokens"]] %||% u[["prompt_cache_hit_tokens"]] %||%
    content[["usageMetadata"]][["cachedContentTokenCount"]]
}

.model_version_from <- function(content, fingerprint = TRUE) {
  mv <- content[["model"]] %||% content[["modelVersion"]]
  if (is.character(mv) && length(mv) == 1L && nzchar(mv)) return(mv)
  # A backend fingerprint identifies a deployment, not a served model.
  if (!fingerprint) return(NA_character_)
  fp <- content[["system_fingerprint"]]
  if (is.character(fp) && length(fp) == 1L && nzchar(fp)) return(fp)
  NA_character_
}

.thinking_from <- function(content) {
  if (is.list(content[["content"]])) {
    th <- vapply(content[["content"]], function(b) {
      if (identical(b[["type"]], "thinking") && is.character(b[["thinking"]])) b[["thinking"]] else ""
    }, character(1))
    th <- th[nzchar(th)]
    if (length(th)) return(paste(th, collapse = "\n"))
  }
  # OpenAI-compatible reasoners (DeepSeek, some Groq/Together models)
  if (length(content[["choices"]])) {
    msg <- content[["choices"]][[1]][["message"]]
    rc <- msg[["reasoning_content"]] %||% msg[["reasoning"]] %||% msg[["thinking"]]
    if (!is.null(rc) && is.character(rc) && nzchar(rc[1])) return(rc[1])
  }
  msg <- content[["message"]]
  if (is.list(msg) && is.character(msg[["thinking"]])) return(msg[["thinking"]][1])
  if (length(content[["candidates"]])) {
    parts <- tryCatch(content[["candidates"]][[1]][["content"]][["parts"]], error = function(e) NULL)
    if (is.list(parts) && length(parts)) {
      th <- vapply(parts, function(p) {
        if (isTRUE(p[["thought"]]) && is.character(p[["text"]])) p[["text"]] else ""
      }, character(1))
      th <- th[nzchar(th)]
      if (length(th)) return(paste(th, collapse = "\n"))
    }
  }
  NA_character_
}
