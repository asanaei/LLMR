# Token probabilities, scoring and continuations on a local server.

.llmr_local_research_server <- function(config) {
  if (!inherits(config, "llm_config") || !identical(config$provider, "llamacpp")) {
    stop("This function needs a local model: llm_config(\"llamacpp\", model), after llm_local_install().",
         call. = FALSE)
  }
  if (identical(llm_log_active()$reuse, "only"))
    .llmr_reuse_miss(config, reason = "The log has no matching input for this operation.")
  config <- .llmr_local_config(config)
  url <- config$model_params$api_url
  if (!is.null(url)) {
    config$local_entry <- .llmr_local_registry_list()[[config$model]] %||%
      .llmr_local_legacy[[config$model]] %||% list()
  }
  if (.is_embedding_config(config)) {
    stop(sprintf("%s is an embedding model; token-level functions need a generative model.", config$model),
         call. = FALSE)
  }
  timeout <- .llmr_request_timeout(config)
  if (is.null(url)) {
    srv <- .llmr_local_ensure(config$model, entry = config$local_entry)
    srv$timeout <- timeout
    return(srv)
  }
  base <- sub("/v1/.*$", "", sub("/+$", "", url))
  srv <- list(model = config$model, url = base, key = Sys.getenv("LLAMACPP_API_KEY", unset = ""),
              device = "unknown", build = "user-run server", sha256 = NA_character_,
              ctx = NA_integer_, timeout = timeout)
  meta <- .llmr_local_request(srv, "/v1/models", method = "GET")
  m1 <- if (length(meta[["data"]])) meta[["data"]][[1]][["meta"]] else NULL
  srv$n_vocab <- as.integer(m1[["n_vocab"]] %||% NA_integer_)
  srv$ctx <- as.integer(m1[["n_ctx"]] %||% NA_integer_)
  srv
}

.llmr_local_provenance <- function(x, ...) {
  srv <- x$srv
  c(list(model = srv$model, sha256 = srv$sha256, llama_cpp = srv$build,
         device = srv$device, ctx = srv$ctx,
         time = x$time %||% format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")),
    if (isTRUE(x$reused)) list(reused = TRUE), list(...))
}

.llmr_local_chat_messages <- function(messages) {
  msgs <- .normalize_messages(messages)
  lapply(msgs, function(m) {
    if (!is.character(m$content) || length(m$content) != 1L) {
      stop("Token-level functions take text messages only.", call. = FALSE)
    }
    list(role = m$role, content = m$content)
  })
}

.llmr_local_thinking <- function(thinking, config) {
  th <- thinking %||% config$model_params$thinking %||% FALSE
  if (!is.logical(th) || length(th) != 1L || is.na(th)) {
    stop("`thinking` must be TRUE or FALSE.", call. = FALSE)
  }
  th
}

# With thinking off, prefill follows the empty reasoning block.
.llmr_local_context <- function(config, messages = NULL, prompt = NULL,
                                prefill = NULL, thinking = FALSE,
                                operation = NULL, continuation = NULL) {
  force(thinking)
  if (is.null(messages) == is.null(prompt)) {
    stop("Supply exactly one of `messages` (chat, rendered with the model's template) or `prompt` (raw text).",
         call. = FALSE)
  }
  prefill <- prefill %||% ""
  if (!is.character(prefill) || length(prefill) != 1L || is.na(prefill)) {
    stop("`prefill` must be one string.", call. = FALSE)
  }
  if (!is.null(prompt)) {
    if (!is.character(prompt) || length(prompt) != 1L || is.na(prompt)) {
      stop("`prompt` must be one string.", call. = FALSE)
    }
  }
  msgs <- if (is.null(prompt)) .llmr_local_chat_messages(messages)
  x <- new.env(parent = emptyenv())
  log <- llm_log_active()
  if (log$active && !is.null(operation)) {
    config <- .llmr_local_config(config)
    x$config <- config
    x$changes <- list()
    sha <- tryCatch(.llmr_model_sha(config), error = function(e) {
      if (identical(log$reuse, "only")) .llmr_reuse_miss(config, reason = conditionMessage(e))
      warning(conditionMessage(e), call. = FALSE)
      NULL
    })
    # The file determines the template and token pieces. Keep these inputs
    # with the first completion so a lookup needs no running server.
    x$key <- .llmr_hash_body(list(config$provider, config$model, config$model_params$api_url, sha,
                                  operation, msgs, prompt, prefill, thinking, continuation), digits = NA)
    saved <- .llmr_log_state$session$inputs[[x$key]]
    if (!isFALSE(log$reuse) && !is.null(saved)) {
      x$srv <- saved$srv
      x$srv$n_vocab <- x$srv$n_vocab %||% NA_integer_
      x$srv$ctx <- x$srv$ctx %||% NA_integer_
      x$text <- saved$text
      x$anchor <- saved$anchor
      x$ctx_ids <- as.integer(unlist(saved$ctx_ids, use.names = FALSE))
      x$pieces <- saved$pieces
      x$reused <- TRUE
      return(x)
    }
    x$save <- log$include_messages
  }
  srv <- x$srv <- .llmr_local_research_server(config)
  if (!is.null(prompt)) {
    x$text <- paste0(prompt, prefill)
    return(x)
  }
  e <- if (is.null(config$model_params$api_url)) .llmr_local_lookup(config$model)
  if (isTRUE(e$base)) {
    warning(sprintf("%s is a base model without instruction tuning; its chat template may not be meaningful. Pass `prompt =` to give it raw text.",
                    config$model), call. = FALSE)
  }
  kw <- list(enable_thinking = isTRUE(thinking))
  if (nzchar(prefill) && !isTRUE(thinking)) {
    with_prefill <- c(msgs, list(list(role = "assistant", content = prefill)))
    r <- .llmr_local_request(srv, "/apply-template",
                             list(messages = with_prefill, chat_template_kwargs = kw))
    if (is.character(r[["prompt"]]) && endsWith(r[["prompt"]], prefill)) {
      x$text <- r[["prompt"]]
      return(x)
    }
  }
  r <- .llmr_local_request(srv, "/apply-template", list(messages = msgs, chat_template_kwargs = kw))
  x$text <- paste0(r[["prompt"]], prefill)
  x
}

.llmr_check_count <- function(x, what, min = 1L) {
  if (!is.numeric(x) || length(x) != 1L || is.na(x) || x != round(x) || x < min ||
      x > .Machine$integer.max) {
    stop(sprintf("`%s` must be one whole number of at least %d.", what, min), call. = FALSE)
  }
  as.integer(x)
}

# llama.cpp seeds are unsigned 32-bit; 4294967295 means "random".
.llmr_check_seed <- function(seed) {
  if (is.null(seed)) return(NULL)
  if (!is.numeric(seed) || length(seed) != 1L || is.na(seed) || seed != round(seed) ||
      seed < 0 || seed >= 4294967295) {
    stop("`seed` must be one whole number from 0 to 4294967294.", call. = FALSE)
  }
  as.numeric(seed)
}

.llmr_piece <- function(p) {
  if (is.character(p)) return(p)
  rawToChar(as.raw(unlist(p)))
}

.llmr_piece_bytes <- function(p) {
  if (is.character(p)) charToRaw(enc2utf8(p)) else as.raw(unlist(p))
}

.llmr_top_tibble <- function(tops) {
  lp <- vapply(tops, function(t) as.numeric(t[["logprob"]]), 0)
  tibble::tibble(
    rank    = seq_along(tops),
    id      = vapply(tops, function(t) as.integer(t[["id"]]), 0L),
    token   = vapply(tops, function(t) as.character(t[["token"]]), ""),
    logprob = lp,
    prob    = exp(lp),
    bytes   = lapply(tops, function(t) as.raw(unlist(t[["bytes"]])))
  )
}

# llama.cpp can omit probabilities when the sampled token is part of a character.
.llmr_local_anchor <- function(x) {
  if (!is.null(x$anchor)) return(x$anchor)
  if (is.null(x$srv$url)) x$srv <- .llmr_local_research_server(x$config)
  ids <- .llmr_local_request(x$srv, "/tokenize", list(content = "\n", add_special = FALSE))[["tokens"]]
  if (length(ids) != 1L) stop("The model's tokenizer has no single token for a newline.", call. = FALSE)
  x$save <- TRUE
  x$anchor <- as.integer(ids[[1]])
}

.llmr_local_finish <- function(r) {
  switch(r[["stop_type"]] %||% "", eos = "stop", word = "stop", limit = "length", NA_character_)
}

.llmr_local_completion <- function(x, body, parse) {
  force(body)
  if (is.null(x$key)) return(parse(.llmr_local_request(x$srv, "/completion", body)))
  config <- x$config
  srv <- x$srv
  path <- "/completion"
  hash <- .llmr_hash_body(list(model = config$model, sha256 = srv$sha256,
                               endpoint = paste0(config$model_params$api_url, path), body = body))
  session <- .llmr_log_state$session
  id <- list(reuse_hash = hash)
  if (!isTRUE(.llmr_context()$worker))
    id <- .llmr_draw(id, live = is.function(config$model_params$req_builder))
  on.exit(if (is.null(returnValue())) .llmr_release_draw(session$counts, id))
  if (!is.null(id$position)) {
    rec <- .llmr_read_record(id$position)
    if (!is.null(rec)) {
      x$time <- rec$ts
      x$srv$build <- rec$runtime_build %||% NA_character_
      x$srv$device <- rec$device %||% NA_character_
      x$srv$sha256 <- rec$model_sha256 %||% NA_character_
      return(parse(jsonlite::parse_json(rec$response)))
    }
  }
  if (identical(session$reuse, "only")) .llmr_reuse_miss(config, id)
  if (is.null(srv$url)) srv <- x$srv <- .llmr_local_research_server(config)
  x$reused <- FALSE
  x$time <- NULL
  x$record <- id
  x$endpoint <- path
  x$local <- .llmr_local_fields(srv)
  if (isTRUE(x$save)) {
    x$preparation <- list(key = x$key, text = x$text, anchor = x$anchor,
      ctx_ids = as.list(x$ctx_ids), pieces = x$pieces,
      srv = srv[intersect(names(srv), c("model", "device", "sha256", "ctx", "build", "n_vocab"))])
  } else x$preparation <- NULL
  # A successful HTTP status says nothing about the requested probability.
  start <- Sys.time()
  x$status <- x$raw <- reply <- NULL
  failure <- "Local request interrupted"
  on.exit({
    .llmr_log_event("local", "llamacpp", srv$model, x$status, list(body = list(data = body)),
      response = if (!is.null(returnValue())) reply, context = x, raw_json = x$raw,
      error_message = if (is.null(returnValue())) failure,
      duration_s = as.numeric(difftime(Sys.time(), start, units = "secs")))
  }, add = TRUE)
  withCallingHandlers({
    reply <- .llmr_local_request(srv, path, body, context = x)
    result <- parse(reply)
    x$save <- FALSE
    result
  }, error = function(e) failure <<- conditionMessage(e))
}

#' Render a chat as the text a local model reads
#'
#' Applies the model's chat template, as llama.cpp does for a chat request,
#' and returns the resulting text. With `prefill`, the text ends with the
#' beginning of the assistant's turn. [llm_continue()], [llm_next_token()],
#' and [llm_score()] use this text as context.
#'
#' @param config An [llm_config()] for provider `"llamacpp"`.
#' @param messages Chat messages, as in [call_llm()].
#' @param prefill Text the assistant's turn starts with.
#' @param thinking For reasoning models such as Qwen3. If `FALSE`, the
#'   template closes the model's reasoning block before the reply, and
#'   `prefill` starts the answer. If `TRUE`, the turn remains open and
#'   `prefill` is placed where the model would begin. It can also start the
#'   reasoning (for Qwen3, start it with `"<think>\n"`). Defaults to the
#'   configuration's `thinking` setting, or `FALSE` if unset.
#' @return One string.
#' @seealso [llm_next_token()], [llm_continue()]
#' @examples
#' if (llm_local_ready("smollm2-360m")) {
#'   cfg <- llm_config("llamacpp", "smollm2-360m")
#'   llm_local_start("smollm2-360m", threads = 2)
#'   cat(llm_render_template(cfg, "Name a color.", prefill = "My answer is"))
#'   llm_local_stop()
#' }
#' @export
llm_render_template <- function(config, messages, prefill = NULL, thinking = NULL) {
  .llmr_local_context(config, messages = messages, prefill = prefill,
                      thinking = .llmr_local_thinking(thinking, config))$text
}

#' Convert text to tokens and back with a local model
#'
#' @param config An [llm_config()] for provider `"llamacpp"`.
#' @param text One string.
#' @param special If `TRUE`, read special-token text such as `<|im_start|>` as
#'   the special token. Otherwise, read it as plain text.
#' @param ids Integer token IDs.
#' @return `llm_tokenize()` returns a tibble with `id`, `piece` (the token's
#'   text), and `bytes` (its raw bytes). A token can be part of a multi-byte
#'   character, so its `piece` alone is then invalid text.
#'   `llm_detokenize()` returns one string.
#' @examples
#' if (llm_local_ready("smollm2-360m")) {
#'   cfg <- llm_config("llamacpp", "smollm2-360m")
#'   llm_local_start("smollm2-360m", threads = 2)
#'   tk <- llm_tokenize(cfg, "The capital of France is Paris.")
#'   llm_detokenize(cfg, tk$id)
#'   llm_local_stop()
#' }
#' @export
llm_tokenize <- function(config, text, special = FALSE) {
  if (!is.character(text) || length(text) != 1L || is.na(text)) {
    stop("`text` must be one string.", call. = FALSE)
  }
  srv <- .llmr_local_research_server(config)
  r <- .llmr_local_request(srv, "/tokenize", list(content = text, add_special = FALSE,
                                                  parse_special = isTRUE(special),
                                                  with_pieces = TRUE))
  tibble::tibble(id = vapply(r[["tokens"]], function(t) as.integer(t[["id"]]), 0L),
                 piece = vapply(r[["tokens"]], function(t) .llmr_piece(t[["piece"]]), ""),
                 bytes = lapply(r[["tokens"]], function(t) .llmr_piece_bytes(t[["piece"]])))
}

#' @rdname llm_tokenize
#' @export
llm_detokenize <- function(config, ids) {
  if (!is.numeric(ids) || anyNA(ids)) stop("`ids` must be integer token ids.", call. = FALSE)
  srv <- .llmr_local_research_server(config)
  .llmr_local_request(srv, "/detokenize", list(tokens = as.list(as.integer(ids))))[["content"]]
}

#' The next-token distribution of a local model
#'
#' Returns the model's probability distribution over the next token after a
#' context. The context is the chat template applied to `messages` or the
#' raw `prompt`, followed by `prefill`. The probabilities come before sampling
#' (temperature, top-k, top-p), so they do not depend on the configuration's
#' sampling parameters.
#'
#' llama.cpp computes the probabilities in single precision. The whole
#' vocabulary sums to 1 within about 5e-4, and a value can differ by about
#' 3e-4 with the number of tokens requested. The values also depend on the
#' device (see [llm_local_start()]).
#'
#' @param config An [llm_config()] for provider `"llamacpp"`.
#' @param messages Chat messages, as in [call_llm()]; rendered with the
#'   model's chat template. Supply this or `prompt`.
#' @param prompt Raw text, used as written (for base models, or to control the
#'   context exactly).
#' @param prefill Text appended to the context; with `messages`, the start of
#'   the assistant's turn (see [llm_render_template()]).
#' @param top_n Number of most probable tokens to return.
#' @param full If `TRUE`, return the whole vocabulary.
#' @param thinking See [llm_render_template()].
#' @return A tibble with `rank`, `id`, `token`, `logprob`, `prob`, and `bytes`
#'   (the token's raw bytes, which matter for tokens that are parts of a
#'   multi-byte character). The attribute `llmr_local` records the model, its
#'   file's sha256, the llama.cpp build, the device, and the context text.
#' @seealso [llm_continue()], [llm_score()], [llm_choice_probs()]
#' @examples
#' if (llm_local_ready("smollm2-360m")) {
#'   cfg <- llm_config("llamacpp", "smollm2-360m")
#'   llm_local_start("smollm2-360m", threads = 2)
#'   llm_next_token(cfg, prompt = "The capital of France is", top_n = 5)
#'   llm_local_stop()
#' }
#' @export
llm_next_token <- function(config, messages = NULL, prompt = NULL, prefill = NULL,
                           top_n = 20, full = FALSE, thinking = NULL) {
  if (!isTRUE(full)) top_n <- .llmr_check_count(top_n, "top_n")
  thinking <- .llmr_local_thinking(thinking, config)
  context <- .llmr_local_context(config, messages, prompt, prefill, thinking, "next")
  srv <- context$srv
  text <- context$text
  n <- if (isTRUE(full)) {
    if (is.na(srv$n_vocab)) stop("The server does not report its vocabulary size, so `full = TRUE` is unavailable.", call. = FALSE)
    srv$n_vocab
  } else top_n
  # Forcing a complete token keeps the probability list available.
  .llmr_local_completion(context, list(
    prompt = text, n_predict = 1L, n_probs = n, temperature = 0,
    cache_prompt = FALSE, post_sampling_probs = FALSE,
    logit_bias = list(list(.llmr_local_anchor(context), 1000))), function(r) {
    cp <- r[["completion_probabilities"]]
    if (!length(cp) || !length(cp[[1]][["top_logprobs"]]))
      stop("The server returned no token probabilities for this context.", call. = FALSE)
    out <- .llmr_top_tibble(cp[[1]][["top_logprobs"]])
    attr(out, "llmr_local") <- .llmr_local_provenance(
      context, context = text, n_context_tokens = .llmr_integer_count(r[["tokens_evaluated"]]),
      thinking = thinking)
    out
  })
}

#' Continue a reply, or any text, with a local model
#'
#' Generates continuations of a context. The context is the chat template
#' applied to `messages` with the assistant's turn starting with `prefill`,
#' or the raw `prompt` followed by `prefill`. With `n > 1`, the function
#' samples several continuations from the same point.
#'
#' Unless the arguments or configuration specify otherwise, the model samples
#' from its full distribution at temperature 1, without top-k, top-p, or
#' min-p truncation, repetition penalties, or other samplers that alter the
#' distribution. llama.cpp's own defaults (top-k 40, top-p 0.95, min-p 0.05)
#' are not used. When the arguments are not given, the configuration's
#' `temperature`, `top_p`, `top_k`, and `min_p` are used. Other generation
#' settings in the configuration are not used.
#'
#' @inheritParams llm_next_token
#' @param n Number of continuations.
#' @param max_tokens Largest number of tokens to generate for each.
#' @param seed `NULL` for unseeded sampling, or a whole number from 0 to
#'   4294967294. Continuation `i` uses seed `seed + i - 1`, so the sample can
#'   be reproduced on the same llama.cpp build and device.
#' @param temperature,top_p,top_k,min_p Sampling settings; `top_k` limits
#'   sampling to the `top_k` most probable tokens, with 0 meaning no limit.
#' @param top_n If above 0, also return each generated token's log-probability
#'   and the `top_n` most probable alternatives. llama.cpp omits these for a
#'   token that is part of a multi-byte character.
#' @param ... Further llama.cpp `/completion` fields, sent as given (for
#'   example `stop`, `grammar`, or `logit_bias`).
#' @return A tibble with one row per continuation: `sample`, `seed`,
#'   `prefill`, `continuation`, `text` (`prefill` followed by the
#'   continuation), `finish_reason` (`"stop"` or `"length"`), `n_tokens`, and,
#'   with `top_n > 0`, a list column `logprobs`. The attribute `llmr_local`
#'   records the model, build, device, context, and sampling settings.
#' @seealso [llm_next_token()], [llm_score()]
#' @examples
#' if (llm_local_ready("smollm2-360m")) {
#'   cfg <- llm_config("llamacpp", "smollm2-360m")
#'   llm_local_start("smollm2-360m", threads = 2)
#'   llm_continue(cfg, messages = "Is coffee good for you?",
#'                prefill = "Honestly, I am not sure, but", n = 2,
#'                max_tokens = 20, seed = 110)
#'   llm_local_stop()
#' }
#' @export
llm_continue <- function(config, messages = NULL, prompt = NULL, prefill = "",
                         n = 1, max_tokens = 256, seed = NULL,
                         temperature = NULL, top_p = NULL, top_k = NULL, min_p = NULL,
                         thinking = NULL, top_n = 0, ...) {
  thinking <- .llmr_local_thinking(thinking, config)
  n <- .llmr_check_count(n, "n")
  max_tokens <- .llmr_check_count(max_tokens, "max_tokens")
  top_n <- .llmr_check_count(top_n, "top_n", min = 0L)
  seed <- .llmr_check_seed(seed)
  mp <- config$model_params %||% list()
  samp <- list(temperature = temperature %||% mp$temperature %||% 1,
               top_p = top_p %||% mp$top_p %||% 1,
               top_k = as.integer(top_k %||% mp$top_k %||% 0L),
               min_p = min_p %||% mp$min_p %||% 0,
               typical_p = 1, repeat_penalty = 1, presence_penalty = 0,
               frequency_penalty = 0, dry_multiplier = 0, xtc_probability = 0,
               top_n_sigma = -1, mirostat = 0L, dynatemp_range = 0,
               adaptive_target = -1)
  if (n > 1L && samp$temperature == 0) {
    warning("With temperature 0 every continuation is the single most probable one; set `temperature` above 0 to sample.",
            call. = FALSE)
  }
  context <- .llmr_local_context(config, messages, prompt, prefill, thinking, "continue")
  text <- context$text
  extra <- list(...)
  rows <- vector("list", n)
  for (i in seq_len(n)) {
    body <- c(list(prompt = text, n_predict = max_tokens, cache_prompt = FALSE,
                   n_probs = top_n, return_tokens = TRUE), samp)
    s <- if (is.null(seed)) NA_real_ else (seed + i - 1) %% 4294967295
    if (!is.na(s)) body$seed <- s
    body <- utils::modifyList(body, extra)
    rows[[i]] <- .llmr_local_completion(context, body, function(r) {
      if (!rlang::is_string(r[["content"]])) stop("The server returned no continuation.", call. = FALSE)
      lp <- if (top_n > 0L) {
        cp <- r[["completion_probabilities"]] %||% list()
        tibble::tibble(
          pos = seq_along(cp),
          id = vapply(cp, function(e) as.integer(e[["id"]]), 0L),
          token = vapply(cp, function(e) as.character(e[["token"]]), ""),
          logprob = vapply(cp, function(e) as.numeric(e[["logprob"]]), 0),
          top = lapply(cp, function(e) .llmr_top_tibble(e[["top_logprobs"]])))
      } else NULL
      fr <- .llmr_local_finish(r)
      tibble::tibble(
        sample = i, seed = s, prefill = prefill %||% "", continuation = r[["content"]],
        text = paste0(prefill %||% "", r[["content"]]), finish_reason = fr,
        n_tokens = .llmr_integer_count(r[["tokens_predicted"]]),
        logprobs = if (top_n > 0L) list(lp) else list(NULL))
    })
  }
  out <- dplyr::bind_rows(rows)
  if (top_n == 0L) out$logprobs <- NULL
  attr(out, "llmr_local") <- .llmr_local_provenance(
    context, context = text, thinking = thinking, sampling = samp,
    max_tokens = max_tokens, extra = if (length(extra)) extra else NULL)
  out
}

#' Score a text a local model did not write
#'
#' Computes the log-probability of each token of `continuation` given the
#' context before it, whether or not the model would have produced that text.
#' The continuation is tokenized on its own and appended to the tokenized
#' context. Each token is scored by one request whose prompt contains the
#' context and the tokens before it. The score is read from the model's
#' distribution at that point (forcing the token does not change its value).
#'
#' The values come from processing the context and preceding tokens afresh
#' for each token. When llama.cpp generates the same tokens one at a time,
#' its reported log-probabilities differ because of floating-point effects,
#' by about 1e-3 on Apple GPUs and up to about 0.1 on the CPU. `cache = TRUE`
#' reuses work from the previous request, making it faster and reproducing
#' the values from generation.
#'
#' @inheritParams llm_next_token
#' @param continuation The text to score, one string.
#' @param top_n Number of most probable alternatives to record at each
#'   position.
#' @param cache If `TRUE`, let the server reuse the shared prefix between
#'   requests (see Details).
#' @return A tibble with one row per token of `continuation`: `pos`, `id`,
#'   `token`, `bytes`, `logprob`, `prob`, `rank` (the token's rank among the
#'   alternatives, `NA` when below `top_n`), and `top` (a list of tibbles of
#'   the alternatives). Attributes `total_logprob` and `mean_logprob` give the
#'   sum and mean, and `llmr_local` the source and context.
#' @seealso [llm_choice_probs()], [llm_next_token()]
#' @examples
#' if (llm_local_ready("smollm2-360m")) {
#'   cfg <- llm_config("llamacpp", "smollm2-360m")
#'   llm_local_start("smollm2-360m", threads = 2)
#'   s <- llm_score(cfg, " Lyon.", prompt = "The capital of France is")
#'   attr(s, "total_logprob")
#'   llm_local_stop()
#' }
#' @export
llm_score <- function(config, continuation, messages = NULL, prompt = NULL,
                      prefill = NULL, top_n = 5, thinking = NULL, cache = FALSE) {
  if (!is.character(continuation) || length(continuation) != 1L || is.na(continuation) ||
      !nzchar(continuation)) {
    stop("`continuation` must be one non-empty string.", call. = FALSE)
  }
  top_n <- .llmr_check_count(top_n, "top_n")
  thinking <- .llmr_local_thinking(thinking, config)
  context <- .llmr_local_context(config, messages, prompt, prefill, thinking, "score", continuation)
  srv <- context$srv
  text <- context$text
  if (is.null(context$pieces)) {
    tokens <- .llmr_local_request(srv, "/tokenize",
      list(content = text, add_special = TRUE, parse_special = TRUE))
    context$ctx_ids <- vapply(tokens[["tokens"]], as.integer, 0L)
    pieces <- .llmr_local_request(srv, "/tokenize",
      list(content = continuation, add_special = FALSE, parse_special = FALSE, with_pieces = TRUE))
    context$pieces <- lapply(pieces[["tokens"]], `[`, c("id", "piece"))
  }
  ctx_ids <- context$ctx_ids
  ct <- context$pieces
  ids <- vapply(ct, function(t) as.integer(t[["id"]]), 0L)
  pieces <- vapply(ct, function(t) .llmr_piece(t[["piece"]]), "")
  piece_bytes <- lapply(ct, function(t) .llmr_piece_bytes(t[["piece"]]))
  rows <- vector("list", length(ids))
  for (i in seq_along(ids)) {
    prefix <- as.list(c(ctx_ids, ids[seq_len(i - 1L)]))
    body <- list(prompt = prefix, n_predict = 1L, n_probs = top_n, temperature = 0,
                 cache_prompt = isTRUE(cache), post_sampling_probs = FALSE,
                 logit_bias = list(list(ids[[i]], 1000)))
    score <- .llmr_local_completion(context, body, function(r) {
      cp <- r[["completion_probabilities"]]
      if (!length(cp) || !length(cp[[1]][["top_logprobs"]])) {
        if (is.na(srv$n_vocab %||% NA))
          stop(sprintf("Token %d at position %d is part of a multi-byte character, and the server does not report its vocabulary size, so its probability cannot be read.",
                       ids[[i]], i), call. = FALSE)
        return(list())
      }
      token <- cp[[1]]
      if (!identical(as.integer(token[["id"]]), ids[[i]]))
        stop(sprintf("The server scored token %s where %d was requested at position %d.",
                     format(token[["id"]]), ids[[i]], i), call. = FALSE)
      lp <- token[["logprob"]]
      if (!is.numeric(lp) || length(lp) != 1L || is.na(lp))
        stop("The server returned no score for this token.", call. = FALSE)
      list(lp = as.numeric(lp), top = .llmr_top_tibble(token[["top_logprobs"]]))
    })
    if (!length(score)) {
      # Read a partial character from the full distribution while forcing a complete token.
      body$n_probs <- srv$n_vocab
      body$logit_bias <- list(list(.llmr_local_anchor(context), 1000))
      score <- .llmr_local_completion(context, body, function(r) {
        top <- .llmr_top_tibble(r[["completion_probabilities"]][[1]][["top_logprobs"]])
        hit <- match(ids[[i]], top$id)
        if (is.na(hit)) stop(sprintf("Token %d at position %d is missing from the model's distribution.",
                                     ids[[i]], i), call. = FALSE)
        list(lp = top$logprob[[hit]], top = head(top, top_n))
      })
    }
    rows[[i]] <- tibble::tibble(pos = i, id = ids[[i]], token = pieces[[i]],
      bytes = list(piece_bytes[[i]]), logprob = score$lp, prob = exp(score$lp),
      rank = match(ids[[i]], score$top$id), top = list(score$top))
  }
  out <- dplyr::bind_rows(rows)
  attr(out, "total_logprob") <- sum(out$logprob)
  attr(out, "mean_logprob") <- mean(out$logprob)
  attr(out, "llmr_local") <- .llmr_local_provenance(
    context, context = text, n_context_tokens = length(ctx_ids), thinking = thinking,
    cache = isTRUE(cache))
  out
}

#' Probabilities a local model gives to a set of options
#'
#' The function scores each option after the same context with [llm_score()].
#' It adds the token log-probabilities for each option and scales the option
#' probabilities to sum to one. Longer options can score higher if the model
#' gives their tokens high enough probabilities. Use `n_tokens` to check how
#' many tokens each score covers.
#'
#' @inheritParams llm_next_token
#' @param options Character vector of options, each scored as a continuation.
#'   Write each as the model would produce it: after a prompt that ends
#'   mid-sentence, a word usually begins with a space (`" Paris"`); at the
#'   start of a chat reply it does not (`"Yes"`).
#' @return A tibble with `option`, `logprob`, `n_tokens`, and `prob`.
#' @seealso [llm_score()]
#' @examples
#' if (llm_local_ready("smollm2-360m")) {
#'   cfg <- llm_config("llamacpp", "smollm2-360m")
#'   llm_local_start("smollm2-360m", threads = 2)
#'   llm_choice_probs(cfg, c(" Paris", " Lyon"), prompt = "The capital of France is")
#'   llm_local_stop()
#' }
#' @export
llm_choice_probs <- function(config, options, messages = NULL, prompt = NULL,
                             prefill = NULL, thinking = NULL) {
  if (!is.character(options) || length(options) < 2L || anyNA(options) ||
      any(!nzchar(options)) || anyDuplicated(options)) {
    stop("`options` must hold at least two distinct, non-empty strings.", call. = FALSE)
  }
  sc <- lapply(options, function(o)
    llm_score(config, o, messages = messages, prompt = prompt, prefill = prefill,
              top_n = 1, thinking = thinking))
  lp <- vapply(sc, function(s) attr(s, "total_logprob"), 0)
  w <- exp(lp - max(lp))
  out <- tibble::tibble(option = options, logprob = lp,
                        n_tokens = vapply(sc, nrow, 0L), prob = w / sum(w))
  attr(out, "llmr_local") <- attr(sc[[1]], "llmr_local")
  out
}
