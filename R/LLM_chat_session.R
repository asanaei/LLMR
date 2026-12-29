# Chat history and token totals for one conversation.

#' @importFrom utils head tail
#' @importFrom utils modifyList

.msg <- function(role, content) {
  # File parts must reach the provider intact.
  if (is.list(content)) return(list(role = role, content = content))
  list(role = role, content = as.character(content)[1])
}

.chat_append_input <- function(e, text, role) {
  if (is.character(text) && length(text) > 1L && !is.null(names(text))) {
    msgs <- .normalize_messages(text)
    e$messages <- append(e$messages, msgs)
    return(length(msgs))
  }
  if (is.character(text) && length(text) > 1L) {
    msgs <- lapply(text, function(t) .msg(role, t))
    e$messages <- append(e$messages, msgs)
    return(length(msgs))
  }
  e$messages <- append(e$messages, list(.msg(role, text)))
  1L
}

.chat_content_string <- function(content) {
  if (is.character(content)) return(content[1])
  if (is.list(content)) {
    parts <- vapply(content, function(p) {
      if (identical(p$type, "file")) paste0("[file: ", p$path %||% "?", "]")
      else p$text %||% ""
    }, character(1))
    return(paste(parts[nzchar(parts)], collapse = " "))
  }
  as.character(content)[1]
}

.add0 <- function(x) {
  v <- .llmr_integer_count(x)
  if (is.na(v)) 0L else v
}

# Count a reply once if either side of its usage record is missing.
.usage_unknown <- function(s, r) {
  as.integer(is.null(s) || is.null(r) || length(s) != 1L || length(r) != 1L ||
             is.na(s) || is.na(r))
}

#' Chat Session Object and Methods
#'
#' [chat_session()] stores messages in R. Each send passes the whole
#' history to [call_llm_robust()]. A failed request removes the turns
#' added for that request.
#'
#' @section Public methods:
#' \describe{
#'   \item{\code{$send(text, ..., role = "user")}}{
#'     Append a message (default role `"user"`), query the model,
#'     print the assistant's reply (unless `quiet = TRUE`), and invisibly
#'     return the reply text. `text` may also be a named character vector
#'     using the same multimodal shortcut as [call_llm()], e.g.
#'     `chat$send(c(user = "Describe this image.", file = "plot.png"))`.}
#'   \item{\code{$send_structured(text, schema, ..., role = "user", .validate_local = TRUE)}}{
#'     Send a message using `schema` for structured output and append the
#'     assistant's reply. Parse the JSON, validate it locally if
#'     `.validate_local = TRUE`, and invisibly return the result.}
#'   \item{\code{$send_tags(text, .tags, ..., role = "user")}}{
#'     Send a message with XML-like tag instructions added, append the
#'     assistant's reply, parse the requested tags, and invisibly return
#'     the parsed list.}
#'   \item{\code{$history()}}{Raw list of messages.}
#'   \item{\code{$history_df()}}{Two-column data frame (`role`, `content`).}
#'   \item{\code{$tokens_sent()}/\code{$tokens_received()}}{Running token totals
#'     over the replies whose usage the provider reported.}
#'   \item{\code{$usage_unknown()}}{The number of replies missing either token
#'     count. The running totals include each count the provider supplied.}
#'   \item{\code{$reset()}}{Clear history (retains the optional system message).}
#' }
#'
#' @param config  An [llm_config] **for a generative model** (`embedding = FALSE`).
#' @param system  Optional system prompt inserted once at the beginning.
#' @param quiet Set to `TRUE` to suppress reply printing in `$send()`,
#'   `$send_structured()` and `$send_tags()`. These methods return
#'   their results invisibly.
#' @param ...     Default arguments forwarded to every [call_llm_robust()] call
#'   (e.g. `verbose = TRUE`).
#' @param x,object An `llm_chat_session` object.
#' @param n Number of turns to display.
#' @param width Character width for truncating long messages.
#'
#' @return For `chat_session()`, an object of class **`llm_chat_session`**.
#'   `as.data.frame()` returns the message history. `summary()` returns
#'   a list with message and exchange counts, token totals, `usage_unknown`
#'   and the last assistant reply. `head()` and `tail()` print and
#'   invisibly return the selected rows.
#'
#' @seealso
#' [llm_config()], [call_llm()], [call_llm_robust()], [llm_fn()],
#' [llm_mutate()]
#'
#' @name llm_chat_session
#'
#' @examples
#' if (interactive()) {
#'   cfg  <- llm_config("openai", "gpt-6-luna")
#'   chat <- chat_session(cfg, system = "Be concise.")
#'   chat$send("Who invented the moon?")
#'   chat$send("Explain why in one short sentence.")
#'   chat           # print() shows a summary and first 10 turns
#'   summary(chat)  # stats
#'   tail(chat, 2)
#'   as.data.frame(chat)
#' }
NULL
#' @title Start a chat session with history
#' @rdname llm_chat_session
#' @export
chat_session <- function(config, system = NULL, quiet = FALSE, ...) {
  stopifnot(inherits(config, "llm_config"))
  if (.is_embedding_config(config))
    stop("chat_session requires a generative model (embedding = FALSE).")
  quiet <- isTRUE(quiet)

  e <- new.env(parent = emptyenv())
  e$messages <- if (is.null(system)) list() else list(.msg("system", system))
  e$raw      <- list()
  e$sent     <- 0
  e$received <- 0
  e$unknown  <- 0L
  defaults   <- list(...)

  ask <- function(extra, n = 1L) {
    # Only the turns added by the failed send are rolled back.
    tryCatch({
      clean <- unname(lapply(e$messages, function(m) list(role = m$role, content = m$content)))
      cfg2 <- .llmr_local_config(extra$config %||% config)
      if (identical(cfg2$provider, "llamacpp") && .is_embedding_config(cfg2)) {
        stop("chat_session requires a generative model (embedding = FALSE).", call. = FALSE)
      }
      extra$config <- NULL
      extra$messages <- NULL

      args <- c(list(config = cfg2, messages = clean), modifyList(defaults, extra))
      do.call(call_llm_robust, args)
    }, error = function(err) {
      e$messages <- e$messages[seq_len(length(e$messages) - n)]
      stop(err)
    })
  }

  remember <- function(resp, txt, usage = tokens(resp)) {
    e$sent <- e$sent + .add0(usage$sent)
    e$received <- e$received + .add0(usage$rec)
    e$unknown <- e$unknown + .usage_unknown(usage$sent, usage$rec)
    e$raw <- append(e$raw, list(resp))
    e$messages <- append(e$messages, list(.msg("assistant", txt)))
  }

  send <- function(text, ..., role = "user") {
    n_appended <- .chat_append_input(e, text, role)
    resp <- ask(list(...), n_appended)
    is_reply <- inherits(resp, "llmr_response")
    txt <- if (is_reply) as.character(resp) else resp
    if (is.null(txt)) txt <- "Error: Failed to get a response."
    if (is_reply) {
      fr <- finish_reason(resp)
      remember(resp, txt)
    } else {
      raw <- attr(resp, "full_response")
      fr <- NULL
      remember(raw, txt, .token_counts(raw))
    }

    if (!quiet) {
      if (is_reply) {
        print(resp)
      } else {
        cat(txt, "\n")
      }
      if (!is.null(fr) && !identical(fr, "stop")) {
        msg <- switch(fr,
                      "length" = "finish_reason=length; increase max_tokens or shorten context.",
                      "filter" = "finish_reason=filter; adjust prompt/safety settings.",
                      "tool"   = "finish_reason=tool; provide tool handler or disable tools.",
                      sprintf("finish_reason=%s.", fr)
        )
        message(msg)
      }
    }
    invisible(txt)
  }

  send_structured <- function(text, schema, ..., role = "user",
                              .validate_local = TRUE) {
    stopifnot(is.list(schema))
    e$messages <- append(e$messages, list(.msg(role, text)))

    cfgs <- enable_structured_output(config, schema = schema)
    resp <- ask(list(config = cfgs, ...))
    txt <- as.character(resp)
    parsed <- llm_parse_structured(txt)
    if (!is.null(schema) && isTRUE(.validate_local)) {
      df <- data.frame(response_text = txt, stringsAsFactors = FALSE)
      df$structured_data <- list(parsed)
      df2 <- llm_validate_structured_col(df, schema, structured_list_col = "structured_data")
      if (isFALSE(df2$structured_valid[[1]])) {
        message("Structured validation error: ", df2$structured_error[[1]])
      }
    }

    remember(resp, txt)
    if (!quiet) print(resp)
    invisible(parsed)
  }

  send_tags <- function(text, .tags, ..., role = "user") {
    tags <- .validate_tags(.tags)
    instruction <- .tag_prompt(tags)
    augmented <- paste(text, instruction, sep = "\n\n")
    e$messages <- append(e$messages, list(.msg(role, augmented)))

    resp <- ask(list(...))
    txt <- as.character(resp)
    parsed <- llm_parse_tags(txt, tags = tags)

    remember(resp, txt)
    if (!quiet) print(resp)
    invisible(parsed)
  }

  history    <- function()  e$messages
  history_df <- function()  data.frame(
    role    = vapply(e$messages, `[[`, "", "role"),
    content = vapply(e$messages, function(m) .chat_content_string(m$content), character(1)),
    stringsAsFactors = FALSE
  )
  tokens_sent      <- function() e$sent
  tokens_received  <- function() e$received
  usage_unknown    <- function() e$unknown
  reset <- function() {
    e$messages <- if (is.null(system)) list() else list(.msg("system", system))
    e$raw <- list(); e$sent <- 0; e$received <- 0; e$unknown <- 0L
    invisible(NULL)
  }

  structure(
    list(
      send            = send,
      send_structured = send_structured,
      send_tags       = send_tags,
      history         = history,
      history_df      = history_df,
      tokens_sent     = tokens_sent,
      tokens_received = tokens_received,
      usage_unknown   = usage_unknown,
      reset           = reset
    ),
    class = "llm_chat_session"
  )
}

#' @title Convert a chat session to a data frame
#' @rdname llm_chat_session
#' @export
as.data.frame.llm_chat_session <- function(x, ...) {
  x$history_df()
}

#' @title Summary statistics for a chat session
#' @rdname llm_chat_session
#' @export
summary.llm_chat_session <- function(object, ...) {
  hist <- object$history_df()
  out  <- list(
    messages         = nrow(hist),
    exchanges        = sum(hist$role == "assistant"),
    tokens_sent      = object$tokens_sent(),
    tokens_received  = object$tokens_received(),
    usage_unknown    = if (is.function(object$usage_unknown)) object$usage_unknown() else NA_integer_,
    last_assistant   = tail(hist$content[hist$role == "assistant"], 1)
  )
  class(out) <- "summary.llm_chat_session"
  out
}

#' @export
print.summary.llm_chat_session <- function(x, ...) {
  cat("llm_chat_session summary\n",
      "-----------------------\n",
      "Messages:         ", x$messages,        "\n",
      "Exchanges:        ", x$exchanges,       "\n",
      "Tokens sent:      ", x$tokens_sent,     "\n",
      "Tokens received:  ", x$tokens_received, "\n",
      if (isTRUE(x$usage_unknown > 0))
        sprintf("Usage unknown:    %d repl%s with missing counts\n", x$usage_unknown,
                if (x$usage_unknown == 1L) "y" else "ies"),
      "Last assistant:   ", x$last_assistant,  "\n", sep = "")
  invisible(x)
}

.format_rows <- function(df, width = getOption("width") - 15) {
  for (i in seq_len(nrow(df))) {
    txt <- df$content[i]
    if (nchar(txt) > width)
      txt <- paste0(substr(txt, 1, width - 3), "...")
    cat(sprintf("[%s] %s\n", df$role[i], txt))
  }
}

#' @title Display the first part of a chat session
#' @rdname llm_chat_session
#' @export
head.llm_chat_session <- function(x, n = 6L, width = getOption("width") - 15, ...) {
  slice <- utils::head(x$history_df(), n, ...)
  .format_rows(slice, width)
  invisible(slice)
}

#' @title Display the last part of a chat session
#' @rdname llm_chat_session
#' @export
tail.llm_chat_session <- function(x, n = 6L, width = getOption("width") - 15, ...) {
  slice <- utils::tail(x$history_df(), n, ...)
  .format_rows(slice, width)
  invisible(slice)
}

#' @title Print a chat session object
#' @rdname llm_chat_session
#' @export
print.llm_chat_session <- function(x, width = getOption("width") - 15, ...) {
  hist <- x$history_df()
  cat("llm_chat_session (turns:", nrow(hist),
      "| sent:", x$tokens_sent(),
      "| rec:",  x$tokens_received(), ")\n\n")

  .format_rows(utils::head(hist, 10), width)
  if (nrow(hist) > 10) cat("...\n")
  invisible(x)
}
