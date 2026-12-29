# Configure models and build chat requests for each provider.

#' LLMR: unified LLM workflows for R
#'
#' Choose a model with [llm_config()] and ask a question with [call_llm()].
#' See `vignette("setup")` to set up a provider or install a local model.
#'
#' @section Work with text:
#' Use [llm_fn()] for a vector and [llm_mutate()] for a data frame.
#' Supply `.labels` to match answers to a fixed set of choices.
#' Use `.structured = TRUE` for JSON or `.tags` for named text fields.
#' [llm_agreement()] compares codes with a reference column.
#'
#' @section Repeat a study:
#' [llm_log_enable()] records calls for reuse. [llm_replicate()] repeats
#' each row. [build_factorial_experiments()] and [call_llm_par()] run
#' combinations of models and messages. [report()] drafts methods text.
#'
#' @keywords internal
"_PACKAGE"

.normalize_messages <- function(messages) {
  if (is.list(messages) && length(messages) && is.list(messages[[1]]) &&
      !is.null(messages[[1]]$role) &&
      (!is.null(messages[[1]]$content) || !is.null(messages[[1]]$parts))) {
    return(messages)
  }
  if (!is.character(messages))
    stop("`messages` must be a character vector or a list of message objects.")

  roles <- .llm_roles(messages)
  if (!"file" %in% roles) {
    return(lapply(seq_along(messages), function(i)
      list(role = roles[i], content = messages[[i]])))
  }

  # A file belongs to the entire adjoining run of user text and files.
  turns <- list()
  i <- 1L
  while (i <= length(messages)) {
    role <- roles[i]
    if (!role %in% c("user", "file")) {
      turns[[length(turns) + 1L]] <- list(role = role, content = messages[[i]])
      i <- i + 1L
      next
    }
    start <- i
    while (i <= length(messages) && roles[i] %in% c("user", "file")) i <- i + 1L
    block <- start:(i - 1L)
    if (!"user" %in% roles[block])
      stop("A user block containing a 'file' part must also contain at least one 'user' text part.")
    parts <- lapply(block, function(j) {
      if (roles[j] == "user") list(type = "text", text = messages[[j]])
      else list(type = "file", path = path.expand(messages[[j]]))
    })
    turns[[length(turns) + 1L]] <- list(role = "user", content = parts)
  }
  turns
}

#' @noRd
#' @importFrom mime guess_type
.process_file_content <- function(part) {
  if (!is.null(part$source)) return(part$source)
  file_path <- part$path
  if (!file.exists(file_path)) {
    stop("File not found at path: ", file_path)
  }
  bytes <- readBin(file_path, "raw", n = file.size(file_path))
  # Inline data URLs and provider file blocks need unbroken base64.
  list(mime_type = mime::guess_type(file_path, empty = "application/octet-stream"),
       data = gsub("[\r\n]", "", jsonlite::base64_enc(bytes)))
}

.llmr_split_system <- function(messages) {
  # A missing role must fail before it can put a null turn in either list.
  indices <- stats::setNames(seq_along(messages), names(messages))
  system <- purrr::keep(indices, function(i) messages[[i]]$role == "system")
  system_messages <- messages[system]
  user_messages <- messages[setdiff(seq_along(messages), system)]

  system_text <- if (length(system_messages) > 0) {
    paste(vapply(system_messages, function(x) .chat_content_string(x$content), ""), collapse = " ")
  } else {
    NULL
  }

  list(system_text = system_text, user_messages = user_messages)
}

get_endpoint <- function(config, default_endpoint) {
  config$model_params$api_url %||% default_endpoint
}

#' Create an LLM configuration
#'
#' `llm_config()` records the model and its settings. [call_llm()] translates
#' the settings for the provider when it builds a request.
#'
#' @param provider Character scalar naming a provider in the table below.
#'   Other names use the OpenAI request format. Use `"llamacpp"` for models
#'   installed with [llm_local_install()]. Voyage serves embeddings only.
#'
#'   LLMR looks for `<PROVIDER>_API_KEY` and then `<PROVIDER>_KEY` in
#'   uppercase at call time. Gemini also checks `GOOGLE_API_KEY` and
#'   Meta checks `MODEL_API_KEY`. Gemini on Vertex uses `VERTEX_ACCESS_TOKEN`.
#' @param model Character scalar. Model name understood by the chosen provider.
#'   For example, use `"gpt-6-luna"` with OpenAI or `"openai/gpt-oss-20b"`
#'   with Groq.
#' @param api_key Omit this argument to use the provider's default variables.
#'   Use [llm_api_key_env()] if you store the key in an environment variable
#'   with a different name. You can also give an uppercase variable name,
#'   `"env:VAR"` or a vector of names to try in order.
#'   A literal key triggers a warning. An empty string warns and selects
#'   the default variable. Printing the configuration masks the key.
#' @param troubleshooting Set to `TRUE` to print the messages and configuration
#'   with the API key masked.
#' @param base_url An endpoint URL. LLMR stores it as `api_url`.
#' @param embedding `NULL` (default), `TRUE`, or `FALSE`. Use `TRUE` for the
#'   provider's embeddings API and `FALSE` for its chat API. Voyage serves only
#'   embeddings, so LLMR always uses its embeddings API. With `NULL`, LLMR
#'   checks the kind of a known local model. Otherwise it looks for
#'   `"embedding"` in the model name.
#' @param no_change Set this to `TRUE` to send parameter names and values as
#'   written. Supply the provider's own fields. LLMR skips the system message
#'   that asks the model to return only a valid JSON object in
#'   [JSON object mode][enable_structured_output()].
#'   LLMR still supplies the output cap Anthropic requires.
#' @param ... Model settings and connection details.
#'   \itemize{
#'     \item `max_tokens` limits output. It takes precedence over
#'       `max_completion_tokens` and `max_output_tokens`. LLMR sends `stop`
#'       or `stop_sequences` as an array under the provider's field name.
#'     \item `temperature`, `top_p` and `top_k` control sampling. LLMR
#'       also accepts `frequency_penalty`, `presence_penalty` and
#'       `repetition_penalty` where supported.
#'     \item `seed` requests repeatable sampling where supported. Check the
#'       served model in `model_version`. Results can still vary.
#'     \item `logprobs` and `top_logprobs` request token probabilities
#'       where supported. See [llm_logprobs()].
#'     \item `reasoning_effort` sets the effort level. LLMR sends the value
#'       unchanged. See Thinking models below.
#'     \item `timeout` sets a time limit in seconds for each HTTP request,
#'           including batch and local requests. Supply one positive number
#'           or `Inf` to remove the limit. The default is 600 seconds.
#'           `options(llmr.timeout = ...)` sets the session default.
#'           [call_llm_stream()] applies the limit to silence between events.
#'           Other calls stop at the total limit with an
#'           `llmr_api_timeout_error`. LLMR does not repeat the request.
#'     \item `cache = TRUE` marks the system message and tools for caching
#'       on Anthropic. Some providers cache shared text automatically.
#'       Read the cached token count in `tokens(x)$cached` when available.
#'     \item OpenAI-compatible services receive extra fields as written.
#'       Use `request_modifier` to add fields outside the Anthropic or
#'       Gemini request settings.
#'   }
#'
#' @section Thinking models:
#' Claude Opus and Sonnet from version 5 and Haiku from 5.5 think by
#' default. The output cap covers thinking and the visible answer. Anthropic
#' requires a cap. LLMR supplies 16000 tokens on models that think by default
#' and 2048 on other models. Anthropic recommends starting at 64000 for Opus 5.6
#' at `xhigh` or `max` effort. Use [call_llm_stream()] or [llm_batch_submit()]
#' for caps that large or replies that may take more than ten minutes.
#'
#' Claude accepts `thinking = TRUE` or a native type such as `"adaptive"`.
#' Manual thinking needs a `thinking_budget` of at least 1024 tokens.
#' Set the cap above that budget. LLMR supplies 1024 if you omit the budget.
#' Models that support only adaptive thinking omit the budget.
#' `thinking = FALSE` takes precedence over a budget and asks the model
#' to turn thinking off where possible.
#' Sonnet 5.5 can think between tool calls with this setting.
#' `include_thoughts = TRUE` requests summaries from Claude or Gemini. Read
#' them in `response$thinking`.
#'
#' Gemini 3 and 4 use `reasoning_effort` as the thinking level. A level
#' takes precedence over a budget. Gemini 2.5 Flash-Lite uses a budget.
#' On GPT models that require reasoning to be off for custom sampling,
#' set `reasoning_effort = "none"` if the model accepts it.
#'
#' @section Settings sent:
#' LLMR records changes in `adjustments` on the response. It prints a note
#' once per model and parameter when it drops or replaces a setting,
#' changes the route or supplies an output or thinking limit.
#'
#' [call_llm_par()] fails a row before sending if its model rejects a setting
#' and another row for the same provider and model gives that setting a
#' different value or omits it. LLMR compares aliases and nested forms
#' of the same setting together. [llm_par_resume()] includes successful
#' rows in this comparison.
#' LLMR omits settings absent from the provider's API, such as `seed` on
#' Anthropic, even when you vary the setting across requests with
#' [call_llm_sweep()] or [call_llm_par()].
#'
#' LLMR adds `store = FALSE` on OpenAI's chat and Responses endpoints
#' unless you set `store` or `no_change = TRUE`. It records this default
#' silently. This asks OpenAI to skip storing the response for retrieval.
#' OpenAI's abuse monitoring and other retention policies apply to these calls.
#'
#' @inheritSection call_llm_par Workers and memory
#' @section Advanced hooks:
#' The change record gives the field name and value type for edits by
#' a request hook. It omits the values themselves.
#' \itemize{
#'   \item `request_modifier(body)` returns an edited generative request body.
#'   \item `req_builder(req)` returns an edited HTTP request before sending.
#'   \item `response_modifier(content)` returns the parsed reply for LLMR
#'     to interpret on a regular call.
#' }
#'
#' @return An object of class `c("llm_config", provider)`. Fields:
#'   `provider`, `model`, `api_key`, `troubleshooting`, `embedding`,
#'   `no_change`, and `model_params` (a named list of extras). `print()` masks
#'   the API key.
#'
#' @evalRd paste0(
#'   "\\section{Providers}{\n",
#'   "The table lists request formats. Claude also accepts native schemas ",
#'   "on some models. See \\code{\\link{enable_structured_output}}.\n",
#'   "\\tabular{llll}{\nProvider \\tab Structured output \\tab ",
#'   "Embeddings \\tab Batch \\cr\n",
#'   paste(vapply(names(.llmr_providers), function(id) {
#'     p <- .llmr_providers[[id]]
#'     paste(id, p$structured, if (is.null(p$embedding)) "no" else "yes",
#'           if (p$batch == "none") "no" else "yes", sep = " \\tab ")
#'   }, ""), collapse = " \\cr\n"), "\n}\n}")
#'
#' @section Endpoint overrides:
#' LLMR applies model rules on its own endpoints. It limits temperature
#' to 0 through 1 on Anthropic and 0 through 2 elsewhere, with a warning.
#' With `api_url` or `base_url`, supply the settings your server accepts.
#' LLMR still translates field names for the request format.
#'
#' @section Vertex Gemini:
#' Use `provider = "gemini", vertex = TRUE` for Gemini on Vertex AI. Supply
#' `project` and optionally `location`; when `api_key` is omitted, LLMR looks for
#' `VERTEX_ACCESS_TOKEN` and sends it as a Bearer token.
#'
#' @seealso
#'   \code{\link{call_llm}},
#'   \code{\link{call_llm_robust}},
#'   \code{\link{llm_chat_session}},
#'   \code{\link{call_llm_par}},
#'   \code{\link{get_batched_embeddings}}
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Basic OpenAI config
#' cfg <- llm_config("openai", "gpt-6-luna", reasoning_effort = "none",
#'                   temperature = 0.7, max_tokens = 300)
#'
#' # Generative call returns an llmr_response object
#' r <- call_llm(cfg, "Say hello in Greek.")
#' print(r)
#' as.character(r)
#'
#' # Embeddings (inferred from the model name)
#' e_cfg <- llm_config("gemini", "gemini-embedding-2")
#'
#' # Voyage always serves embeddings
#' e_cfg2 <- llm_config("voyage", "voyage-3.5-lite", embedding = TRUE)
#'
#' # Use the global Vertex endpoint for this model.
#' project <- "my-gcp-project"
#' model <- "gemini-3.5-flash-lite"
#' v_cfg <- llm_config("gemini", model, vertex = TRUE, project = project,
#'   base_url = paste0("https://aiplatform.googleapis.com/v1/projects/", project,
#'                     "/locations/global/publishers/google/models/", model,
#'                     ":generateContent"))
#' }
llm_config <- function(provider, model, api_key = NULL,
                       troubleshooting = FALSE,
                       base_url = NULL,
                       embedding = NULL,
                       no_change = FALSE,
                       ...) {
  model_params <- list(...)
  if (!is.null(model_params$timeout)) .llmr_check_timeout(model_params$timeout)
  if (identical(provider, "meta")) .meta_contributor_notice(model)
  if (!isTRUE(no_change) && is.null(base_url) && is.null(model_params$api_url) &&
      !is.null(model_params$temperature)) {
    temp <- model_params$temperature
    anthropic <- identical(provider, "anthropic")
    limit <- if (anthropic) 1 else 2
    if (temp < 0 || temp > limit) {
      temp <- min(max(temp, 0), limit)
      warning(if (anthropic) "Anthropic temperature" else "Temperature",
              " must be between 0 and ", limit, "; setting it at: ", temp)
    }
    model_params$temperature <- temp
  }
  if (!is.null(base_url)) model_params$api_url <- base_url

  empty_string_key <- is.character(api_key) && length(api_key) == 1L &&
    !is.na(api_key) && !nzchar(api_key)
  if (empty_string_key) {
    # An empty value can come from an unset environment variable.
    warning("api_key is an empty string; falling back to the provider's default ",
            "environment variables. Prefer omitting api_key altogether.")
  }
  if (missing(api_key) || is.null(api_key) || empty_string_key) {
    default_key_env <- .default_api_key_env(provider, model_params$vertex)
    api_key_handle <- llm_api_key_env(default_key_env)
  } else if (inherits(api_key, "llmr_secret")) {
    api_key_handle <- api_key
  } else if (is.character(api_key) && anyNA(api_key)) {
    stop("'api_key' must not be NA. Omit it to use the provider's default environment variables.")
  } else if (is.character(api_key) && length(api_key) > 1L) {
    # A vector means a list of environment-variable names tried in order.
    nm <- sub("^env:", "", api_key)
    if (!all(grepl("^[A-Za-z_][A-Za-z0-9_]*$", nm))) {
      stop("A vector 'api_key' must contain only environment-variable names, ",
           "e.g. c(\"MY_PRIMARY_KEY\", \"MY_FALLBACK_KEY\").")
    }
    api_key_handle <- llm_api_key_env(nm)
  } else if (is.character(api_key) && length(api_key) == 1L) {
    if (grepl("^env:", api_key)) {
      api_key_handle <- llm_api_key_env(sub("^env:", "", api_key))
    } else if (grepl("^[A-Z][A-Z0-9_]*$", api_key)) {
      # An unset variable must fail at call time. Never send its name as a literal.
      api_key_handle <- llm_api_key_env(api_key)
    } else {
      api_key_handle <- structure(
        list(kind = "literal", value = api_key),
        class = c("llmr_secret", "llmr_secret_literal")
      )
      warning(sprintf(
        "A literal API key was supplied. Prefer '%s' in ~/.Renviron.",
        paste(.default_api_key_env(provider), collapse = " or ")
      ))
    }
  } else {
    stop("Unsupported 'api_key' argument. Use llm_api_key_env(\"", .default_api_key_env(provider, model_params$vertex)[1L], "\") or a valid env var name.")
  }

  config <- list(
    provider = provider,
    model = model,
    api_key = api_key_handle,
    troubleshooting = troubleshooting,
    embedding = embedding,
    no_change = isTRUE(no_change),
    model_params = model_params
  )
  class(config) <- c("llm_config", provider)
  return(config)
}

#' Print an LLM configuration with the API key masked
#'
#' A literal key appears as `<llmr_secret: literal>` and an environment
#' reference as `<llmr_secret: env:VARNAME>`.
#'
#' @param x An `llm_config` object.
#' @param ... Ignored.
#' @return `x` invisibly (for `print`); a character vector (for `format`).
#' @export
print.llm_config <- function(x, ...) {
  cat(format(x), sep = "\n")
  invisible(x)
}

#' @rdname print.llm_config
#' @export
format.llm_config <- function(x, ...) {
  mp <- x$model_params %||% list()
  fmt_val <- function(v) {
    if (is.function(v)) return("<function>")
    if (is.list(v)) return(sprintf("<list of %d>", length(v)))
    paste(utils::head(as.character(v), 5L), collapse = ",")
  }
  param_str <- if (length(mp)) {
    paste(vapply(names(mp), function(nm) paste0(nm, "=", fmt_val(mp[[nm]])),
                 character(1)), collapse = ", ")
  } else "none"
  c(
    sprintf("<llm_config  provider=%s  model=%s%s>",
            x$provider %||% "?", x$model %||% "?",
            if (isTRUE(x$embedding)) "  [embedding]" else ""),
    sprintf("  api_key: %s", .mask_api_key(x$api_key)),
    sprintf("  params:  %s", param_str)
  )
}

# Voyage accepts only embeddings. Explicit mode takes priority elsewhere.
.is_embedding_config <- function(config) {
  if (.llmr_provider(tolower(config$provider %||% ""))$wire == "embeddings") return(TRUE)
  if (!is.null(config$embedding)) return(isTRUE(config$embedding))
  if (identical(config$provider, "llamacpp")) {
    entry <- config$local_entry
    if (is.null(entry) && (is.null(config$model_params$api_url) || !grepl("/", config$model, fixed = TRUE))) {
      entry <- .llmr_local_lookup(config$model)
    }
    if (!is.null(entry$kind)) return(entry$kind == "embedding")
  }
  grepl("embedding", config$model %||% "", ignore.case = TRUE)
}

# Follow the same class order as UseMethod, including subclasses and
# registered extensions. A method outside LLMR can replace the entire request.
.llmr_override <- function(config, caller) {
  ns <- environment(.llmr_override)
  # Package wrappers can mask a provider method on the search path.
  lookup <- if (identical(topenv(caller), ns)) globalenv() else caller
  for (cls in c(class(config), "default")) {
    name <- paste0("call_llm.", cls)
    method <- get0(name, envir = caller, mode = "function", inherits = FALSE) %||%
      get0(name, envir = lookup, mode = "function")
    # A package method on the search path can have a registered replacement.
    if (is.null(method) || identical(method, ns[[name]]))
      method <- get0(name, envir = ns$.__S3MethodsTable__., inherits = FALSE) %||% method
    if (is.null(method)) next
    if (identical(method, ns[[name]])) return(NULL)
    return(stats::setNames(list(method), name))
  }
  NULL
}

#' Send messages to a model or request embeddings
#'
#' `call_llm()` uses the provider and model in `config`. You can attach
#' local files to chat requests when the provider supports them.
#'
#' @param config An \code{\link{llm_config}} object.
#' @param messages A character vector or a list of message objects.
#'   \itemize{
#'     \item Each element of an unnamed character vector becomes a `"user"` message.
#'     \item A named character vector uses names for roles such as `"system"`,
#'           `"user"` and `"assistant"`. Use `"file"` for a local file path.
#'           LLMR combines consecutive `"user"` and `"file"` entries into one
#'           user message when the group includes a file. The group needs at
#'           least one `"user"` entry.
#'     \item A message object has the form `list(role=..., content=...)`.
#'           To send text with a file, set `content` to a list of parts such as
#'           `list(list(type="text", text="..."), list(type="file", path="..."))`.
#'   }
#' @param verbose Set to `TRUE` to print the full parsed API response.
#'
#' @return
#' - Chat calls return an [llmr_response]. `print(x)` shows the text
#'   and a status line. `as.character(x)` gives the text. See
#'   [finish_reason()] and [tokens()].
#' - Embedding calls return a list with a `data` element for the vectors. Use
#'   [parse_embeddings()] to get a matrix.
#'
#' @section Provider notes:
#' \itemize{
#'   \item OpenAI uses Chat Completions by default. LLMR uses Responses for
#'     models and tool requests that require it or when you set
#'     `use_responses_api = TRUE`. Both routes accept PDFs as file parts.
#'     LLMR puts system text first as a developer message for GPT-6.2 and
#'     later on the Responses API. The reply records the switch to the
#'     Responses API in `adjustments`.
#'   \item Anthropic accepts images and PDF documents. Text blocks hold
#'     the reply unless LLMR requested a schema tool and Claude called it.
#'     See [enable_structured_output()] for the models that take a native schema.
#'     A refusal has finish reason `"filter"`. Use `anthropic_beta` to set
#'     the `anthropic-beta` header.
#'   \item Gemini uses `generateContent`. It keeps function calls and their
#'     thought signatures together. Use `vertex = TRUE` with `project` for
#'     Vertex AI.
#'   \item Use `deepseek-flash` or `deepseek-v4-pro` with DeepSeek.
#'     Set `thinking = FALSE` for a non-reasoning call.
#'   \item On Together, `thinking = FALSE` turns reasoning off for models
#'     that can work without it. On xAI this works for Grok 4.3. Later Grok
#'     models always reason, so LLMR leaves the setting out and records it.
#'   \item \strong{Ollama (local).} LLMR uses OpenAI-compatible endpoints
#'         at `http://localhost:11434/v1/*` without an Authorization header.
#'         Use `api_url` to change the endpoint.
#'   \item \strong{Alibaba and Moonshot.} LLMR uses the international hosts
#'         `dashscope-intl.aliyuncs.com` and `api.moonshot.ai` by default.
#'         Use `api_url` to specify `dashscope.aliyuncs.com` or
#'         `api.moonshot.cn` for a mainland China account.
#'   \item \strong{OpenRouter.} Use `OPENROUTER_API_KEY` for its hosted
#'         chat models. You can add the optional `HTTP-Referer` and `X-Title`
#'         headers with the `req_builder` hook in [llm_config()].
#'   \item \strong{Local models (llama.cpp).} Use `provider = "llamacpp"`
#'         with a model name or Hugging Face address. At an interactive
#'         console, LLMR offers to download missing files as described in
#'         [llm_local_install()]. LLMR starts the server when you first use
#'         the model. You do not need to supply an API key for this server.
#'         Use [llm_next_token()], [llm_continue()] or [llm_score()] to work
#'         with individual tokens.
#'         For chat models, `thinking = FALSE` turns off the reasoning step
#'         of models such as Qwen3 through their chat template. For embedding
#'         models, `task` selects the model's task prefix and `dimensions`
#'         shortens vectors to a supported size. Qwen3 Embedding defaults
#'         to `task = "query"`. Use `"document"` for passages. Nomic defaults
#'         to `"search_document"` and accepts `"search_query"`, `"clustering"`
#'         and `"classification"`. Use `prefix` to provide your own text.
#'         Replies from a local server that LLMR starts include the model
#'         file hash in `model_sha256` and the llama.cpp build in
#'         `runtime_build`. The `device` field identifies the processor or GPU.
#'         Supply `api_url` to use your own llama.cpp server. Set
#'         `LLAMACPP_API_KEY` if that server requires a key.
#'   \item Use `llm_config("meta", "muse-spark-1.3")` with `META_API_KEY`
#'     or `MODEL_API_KEY`. Muse Spark returns reasoning in `thinking`.
#' }
#'
#' @section Errors you can catch:
#' Use `tryCatch()` and read the explanation with `conditionMessage(e)`.
#' Catch `llmr_api_error` for all API errors or select a cause by class.
#' \itemize{
#'   \item `llmr_api_param_error` flags an invalid request.
#'   \item `llmr_api_auth_error` signals a missing key or denied access.
#'   \item `llmr_api_billing_error` signals a balance or spending limit.
#'   \item `llmr_api_rate_limit_error` and `llmr_api_server_error` can
#'     trigger retries in [call_llm_robust()]. An empty reply counts as a
#'     server error.
#'   \item `llmr_api_timeout_error` means the request reached its time
#'     limit. LLMR does not retry it.
#'   \item `llmr_api_unknown_error` covers other API failures.
#' }
#' These conditions have `provider`, `model`, `status_code`, `code`,
#' `param`, `request_id`, `retry_after` (seconds) and `response_body`.
#' A field can be `NA` or `NULL` when unavailable. An error during a
#' stream can also have class `llmr_stream_error` and carry `partial_text`.
#'
#' Other conditions have their own classes.
#' \itemize{
#'   \item `llmr_reuse_miss` gives `provider`, `model` and `draw` when
#'     `reuse = "only"` cannot supply a reply. `draw` can be `NULL`.
#'   \item `llmr_local_declined` signals a canceled selection or download.
#'   \item `llmr_local_install_error` signals a missing installation
#'     or an installation failure. A failed Hugging Face lookup can
#'     supply `status_code`.
#'   \item `llmr_local_timeout` signals a device trial that ran out of
#'     time. It also inherits from `llmr_local_install_error`. Use the
#'     message for local errors. Declines and trial timeouts have no
#'     extra data fields.
#'   \item `llmr_tool_limit` means the next tool would exceed the call
#'     limit. With a hook or saved state, `tool_loop` holds progress.
#' }
#'
#' @section Message normalization:
#' LLMR expands `~` in file paths supplied through a named character vector.
#' It reads the files and includes their contents in the request format the
#' provider accepts.
#'
#' @seealso
#'   \code{\link{llm_config}},
#'   \code{\link{call_llm_robust}},
#'   \code{\link{llm_chat_session}},
#'   \code{\link{parse_embeddings}},
#'   \code{\link{finish_reason}},
#'   \code{\link{tokens}}
#'
#' @examples
#' \dontrun{
#' cfg <- llm_config("openai", "gpt-6-luna")
#' r <- call_llm(cfg, "Say hello in Greek.")
#' r
#' as.character(r)
#' finish_reason(r)
#' tokens(r)
#' r$adjustments
#'
#' # Manual thinking on Claude Sonnet 4.6
#' ## max_tokens must cover the thinking budget plus the visible reply.
#' a_cfg <- llm_config("anthropic", "claude-sonnet-4-6",
#'                     max_tokens = 20000,
#'                     thinking_budget = 16000)
#' r2 <- call_llm(a_cfg, "Compute 87*93 in your head. Give only the final number.")
#' # reasoning text: r2$thinking
#' # final text:     as.character(r2)
#'
#' # Describe an image
#' msg <- c(
#'   system = "Answer briefly.",
#'   user   = "Describe this image in one sentence.",
#'   file   = "~/Pictures/example.png"
#' )
#' call_llm(cfg, msg)
#'
#' # Embeddings
#' e_cfg <- llm_config("voyage", "voyage-3.5-lite",
#'                     embedding = TRUE)
#' emb_raw <- call_llm(e_cfg, c("first", "second"))
#' emb_mat <- parse_embeddings(emb_raw)
#'
#' # Continue a conversation
#' ch <- chat_session(cfg)
#' ch$send("Say hello in Greek.")   # prints the same status line as `print.llmr_response`
#' ch$history()
#' }
#'
#' @export
call_llm <- function(config, messages, verbose = FALSE) {
  force(config)
  if (!missing(messages)) force(messages)
  .llmr_call_context <- .llmr_new_context(config)
  notify <- attr(config, "on_adjustments", exact = TRUE)
  if (is.function(notify)) on.exit(.llmr_notify_adjustments(notify, returnValue()), add = TRUE)
  context <- .llmr_call_context
  log <- llm_log_active()
  if (log$active && !missing(messages)) {
    if (is.null(context$record)) {
      if (length(.llmr_override(config, parent.frame()))) {
        context$record <- list(custom = TRUE, files = .llmr_files(config, messages))
      } else {
        config <- .llmr_local_config(config)
        context$local_entry <- config$local_entry
        context$record <- .llmr_identify(config, messages, nested = isTRUE(context$worker))
      }
    }
    id <- context$record
    context$changes <- id$changes %||% list()
    context$schema_tool <- id$schema_tool
    context$endpoint <- id$endpoint
    if (!isTRUE(context$worker) && !isTRUE(context$robust)) {
      counts <- .llmr_log_state$session$counts
      on.exit(if (is.null(returnValue())) .llmr_release_draw(counts, context$record), add = TRUE)
    }
    if (isTRUE(id$custom)) {
      on.exit({
        result <- returnValue()
        if (!is.null(result) && !isTRUE(context$logged))
          .llmr_log_event("call", config$provider, config$model,
                          response = result, context = context)
      }, add = TRUE)
    }
    if (!is.null(id$position) && !length(id$parts)) {
      reply <- .llmr_read_reply(config, id$position, verbose)
      if (!is.null(reply)) return(reply)
    }
  }
  if (identical(log$reuse, "only") && !isTRUE(context$record$position))
    .llmr_reuse_miss(config, context$record,
                     if (isTRUE(context$resume)) "Resuming a failed row requires a live request."
                     else if (isTRUE(context$record$custom)) "Custom provider methods require a live call.")
  if (isTRUE(config$troubleshooting)) {
    cat("\n\nInside call_llm for troubleshooting\n")
    if (!missing(messages)) print(messages)
    print(.mask_config_for_print(config))
    cat("\n\n")
  }

  UseMethod("call_llm", config)
}

#' @export
call_llm.default <- function(config, messages, verbose = FALSE) {
  if (is.null(.llmr_context()$adapted))
    message("Provider-specific function not present, defaulting to OpenAI format.")
  call_llm.openai(config, messages, verbose)
}

.openai_messages <- function(config, messages, adapted) {
  is_responses_api <- adapted$route == "responses"
  turns <- lapply(.normalize_messages(messages), function(msg) {
    if (!identical(msg$role, "user") || is.character(msg$content)) return(msg)
    if (is.list(msg$content)) {
      parts <- lapply(msg$content, function(part) {
        if (part$type == "text") {
          list(type = if (is_responses_api) "input_text" else "text", text = part$text)
        } else if (part$type == "file") {
          fd <- .process_file_content(part)
          url <- paste0("data:", fd$mime_type, ";base64,", fd$data)
          if (identical(fd$mime_type, "application/pdf")) {
            file <- list(filename = part$filename %||% basename(part$path), file_data = url)
            if (is_responses_api) return(c(list(type = "input_file"), file))
            return(list(type = "file", file = file))
          }
          if (is_responses_api) list(type = "input_image", image_url = url)
          else list(type = "image_url", image_url = list(url = url))
        } else NULL
      })
      msg$content <- purrr::compact(parts)
    }
    msg
  })
  if (!adapted$json_sentence) return(turns)
  .ensure_json_object_instruction(turns, prefix = attr(config, "tool_prefix"))
}

.llmr_chat_body <- function(config, messages, adapted) {
  body <- .llmr_context()$record$body
  if (!is.null(body)) return(body)
  build <- switch(adapted$route, responses = .openai_responses_body,
                  anthropic = .anthropic_chat_body, gemini = .gemini_chat_body,
                  chat = .openai_chat_body)
  body <- build(config, messages, adapted)
  modifier <- config$model_params$request_modifier
  if (!is.function(modifier)) return(body)
  modified <- modifier(body)
  .llmr_body_changes(body, modified, "request_modifier", config)
  modified
}

.openai_chat_body <- function(config, messages, adapted) {
  messages <- .openai_messages(config, messages, adapted)
  c(purrr::compact(list(model = config$model, messages = messages)), adapted$params)
}

.openai_responses_body <- function(config, messages, adapted) {
  formatted_messages <- .openai_messages(config, messages, adapted)
  body0 <- list(model = config$model)
  system <- vapply(formatted_messages, function(x) identical(x$role, "system"), TRUE)
  sys_msgs <- formatted_messages[system]
  other_msgs <- formatted_messages[!system]

  instructions <- if (length(sys_msgs) > 0) {
    paste(vapply(sys_msgs, function(x) {
      if (is.list(x$content)) {
        paste(vapply(x$content, function(p) if (p$type %in% c("text", "input_text")) p$text else "", character(1)), collapse = " ")
      } else as.character(x$content)
    }, character(1)), collapse = "\n\n")
  } else NULL

  # GPT-6.2 places top-level guidance after the input.
  if (adapted$developer && length(sys_msgs)) {
    body0$input <- c(list(list(role = "developer", content = instructions)), other_msgs)
  } else {
    body0$input <- if (length(other_msgs)) other_msgs else formatted_messages
    if (length(other_msgs)) body0$instructions <- instructions
  }
  c(purrr::compact(body0), adapted$params)
}

#' @export
call_llm.openai <- function(config, messages, verbose = FALSE) {
  if (.is_embedding_config(config)) {
    return(call_llm.openai_embedding(config, messages, verbose))
  }
  req <- .compat_chat_request(config, messages)
  tryCatch(perform_request(req, verbose, config$provider, config$model, config),
           llmr_api_param_error = function(e) {
    body <- req$body$data
    if (isTRUE(config$no_change) || !identical(e$param, "max_tokens") ||
        is.null(body$max_tokens)) stop(e)
    cap <- if (is.null(body$input)) "max_completion_tokens" else "max_output_tokens"
    .llmr_adjust("max_tokens", "renamed", body$max_tokens, cap, "Provider rejected max_tokens")
    body[[cap]] <- body$max_tokens
    body$max_tokens <- NULL
    perform_request(httr2::req_body_json(req, body), verbose, config$provider, config$model, config)
  })
}

#' @export
call_llm.anthropic <- function(config, messages, verbose = FALSE) {
  if (.is_embedding_config(config)) {
    stop("Embedding models are not currently supported for ", .llmr_providers$anthropic$label, "!")
  }
  req <- .anthropic_chat_request(config, messages)
  perform_request(req, verbose, provider = config$provider, model = config$model, config = config)
}

.anthropic_chat_body <- function(config, messages, adapted) {
  messages <- .normalize_messages(messages)
  formatted <- .llmr_split_system(messages)

  # Anthropic expects an array of blocks even for a single string.
  processed_user_messages <- lapply(formatted$user_messages, function(msg) {
    if (identical(msg$role, "assistant") && is.list(msg$content) &&
        any(vapply(msg$content, function(b) identical(b$type, "tool_use"), TRUE)))
      return(msg)
    blocks <- if (is.character(msg$content)) {
      list(list(type = "text", text = msg$content))
    } else if (is.list(msg$content)) {
      purrr::compact(lapply(msg$content, function(part) {
        if (identical(part$type, "text")) {
          list(type = "text", text = part$text)
        } else if (identical(part$type, "file")) {
          fd <- .process_file_content(part)
          # Anthropic accepts PDFs in document blocks.
          list(
            type = if (identical(fd$mime_type, "application/pdf")) "document" else "image",
            source = list(
              type = "base64",
              media_type = fd$mime_type,
              data = fd$data
            )
          )
        } else {
          # Preserve tool results and signed thinking blocks verbatim.
          part
        }
      }))
    } else {
      list(list(type = "text", text = as.character(msg$content)))
    }
    list(
      role = if (msg$role %in% c("user","assistant")) msg$role else "user",
      content = blocks
    )
  })

  system <- formatted$system_text
  if (!isTRUE(config$no_change) && isTRUE(config$model_params$cache) && !is.null(system)) {
    system <- list(list(type = "text", text = system, cache_control = list(type = "ephemeral")))
  }
  params <- adapted$params
  last <- intersect(c("thinking", "tools", "tool_choice"), names(params))
  c(purrr::compact(list(model = config$model)), params[setdiff(names(params), last)],
    purrr::compact(list(system = system, messages = processed_user_messages)), params[last])
}

.anthropic_chat_request <- function(config, messages, extra_body = list()) {
  endpoint <- get_endpoint(config, default_endpoint = .llmr_providers$anthropic$endpoint)

  mp <- config$model_params
  adapted <- .llmr_prepare(config)
  body <- .llmr_chat_body(config, messages, adapted)
  if (length(extra_body)) body <- utils::modifyList(body, extra_body)

  httr2::request(endpoint) |>
    httr2::req_headers(
      "Content-Type"      = "application/json",
      !!!.llmr_auth_headers(config),
      "anthropic-version" = "2023-06-01",
      !!! ( if (!is.null(mp$anthropic_beta)) list("anthropic-beta" = mp$anthropic_beta) else NULL )
    ) |>
    httr2::req_body_json(body)
}

.gemini_is_vertex <- function(config) {
  isTRUE(config$model_params$vertex)
}

.gemini_vertex_endpoint <- function(config, suffix = .llmr_providers$gemini$chat) {
  mp <- config$model_params %||% list()
  project <- mp$project %||% mp$vertex_project
  if (is.null(project) || !nzchar(as.character(project)[1])) {
    stop("Vertex Gemini mode requires `project` in llm_config(...).")
  }

  location <- mp$location %||% mp$region %||% "us-central1"
  location <- as.character(location)[1]
  project <- as.character(project)[1]
  suffix <- sub("^:", "", as.character(suffix)[1])

  default_endpoint <- sprintf(
    .llmr_providers$gemini$vertex,
    location,
    project,
    location,
    config$model,
    suffix
  )
  get_endpoint(config, default_endpoint)
}

.gemini_developer_endpoint <- function(config, suffix = .llmr_providers$gemini$chat) {
  suffix <- sub("^:", "", as.character(suffix)[1])
  get_endpoint(
    config,
    default_endpoint = sprintf(.llmr_providers$gemini$endpoint, config$model, suffix)
  )
}

.llmr_auth_headers <- function(config, style = .llmr_provider(config$provider)$auth,
                               model = config$model) {
  if (style == "none") return(list())
  key <- .resolve_api_key(config$api_key, provider = config$provider, model = model)
  if (!nzchar(key)) return(list())
  if (style == "bearer") return(list(Authorization = paste("Bearer", key)))
  stats::setNames(list(key), style)
}

.gemini_auth_headers <- function(config) {
  spec <- .llmr_providers$gemini
  .llmr_auth_headers(config, if (.gemini_is_vertex(config)) spec$vertex_auth else spec$auth)
}

#' @export
call_llm.gemini <- function(config, messages, verbose = FALSE) {
  if (.is_embedding_config(config)) {
    return(call_llm.gemini_embedding(config, messages, verbose))
  }

  req <- .gemini_chat_request(config, messages)
  perform_request(req, verbose, provider = config$provider, model = config$model, config = config)
}

.gemini_chat_body <- function(config, messages, adapted) {
  messages <- .normalize_messages(messages)
  params <- adapted$params
  formatted <- .llmr_split_system(messages)
  systemInstruction <- if (!is.null(formatted$system_text)) {
    list(parts = list(list(text = formatted$system_text)))
  }
  formatted_messages <- lapply(formatted$user_messages, function(msg) {
    if (!is.null(msg$parts)) return(msg)
    parts <- if (is.character(msg$content)) {
      list(list(text = msg$content))
    } else if (is.list(msg$content)) {
      purrr::compact(lapply(msg$content, function(part) {
        if (!is.null(part$functionCall) || !is.null(part$functionResponse) ||
            !is.null(part$thoughtSignature) || is.null(part$type)) return(part)
        if (part$type == "text") {
          list(text = part$text)
        } else if (part$type == "file") {
          fd <- .process_file_content(part)
          list(inlineData = list(
            mimeType = fd$mime_type,
            data     = fd$data
          ))
        } else NULL
      }))
    } else {
      list(list(text = as.character(msg$content)))
    }
    list(role = if (msg$role %in% c("assistant", "model")) "model" else "user",
         parts = parts)
  })

  tools <- params$tools
  tool_config <- params$toolConfig
  params$tools <- params$toolConfig <- NULL
  purrr::compact(list(contents = formatted_messages, generationConfig = params,
                      systemInstruction = systemInstruction, tools = tools, toolConfig = tool_config))
}

.gemini_chat_request <- function(config, messages, suffix = .llmr_providers$gemini$chat,
                                 query = NULL) {
  endpoint  <- if (.gemini_is_vertex(config)) {
    .gemini_vertex_endpoint(config, suffix)
  } else {
    .gemini_developer_endpoint(config, suffix)
  }

  if (suffix == "streamGenerateContent" && !is.null(config$model_params$api_url)) {
    path <- sub("[?#].*$", "", endpoint)
    path <- sub(":(streamGenerateContent|generateContent)/?$", "", path)
    endpoint <- paste0(sub("/$", "", path), ":", suffix, sub("^[^?#]*", "", endpoint))
  }
  adapted <- .llmr_prepare(config)
  body <- .llmr_chat_body(config, messages, adapted)
  req <- httr2::request(endpoint) |>
    httr2::req_headers(
      "Content-Type"   = "application/json",
      !!!.gemini_auth_headers(config)
    ) |>
    httr2::req_body_json(body)
  if (!is.null(query)) req <- httr2::req_url_query(req, !!!query)
  req
}

.openai_compat_chat <- function(config, messages, verbose) {
  spec <- .llmr_provider(config$provider)
  if (.is_embedding_config(config)) {
    if (is.null(spec$embedding)) {
      stop("Embedding models are not currently supported for ", spec$label, "!")
    }
    return(.compat_embedding(config, messages, verbose, spec))
  }
  req <- .compat_chat_request(config, messages)
  perform_request(req, verbose, provider = config$provider, model = config$model, config = config)
}

.compat_chat_request <- function(config, messages, endpoint = NULL,
                                 auth_style = .llmr_provider(config$provider)$auth,
                                 extra_body = list(), adapted = .llmr_prepare(config)) {
  spec <- .llmr_provider(config$provider)
  if (adapted$route == "responses") {
    endpoint <- endpoint %||% get_endpoint(config, spec$responses)
    endpoint <- sub("v1/chat/completions/?$", "v1/responses", endpoint)
  } else {
    endpoint <- endpoint %||% get_endpoint(config, spec$endpoint)
  }
  body <- .llmr_chat_body(config, messages, adapted)
  if (length(extra_body)) body <- utils::modifyList(body, extra_body)
  httr2::request(endpoint) |>
    httr2::req_headers("Content-Type" = "application/json",
                       !!!.llmr_auth_headers(config, auth_style)) |>
    httr2::req_body_json(body)
}

#' @export
call_llm.groq <- function(config, messages, verbose = FALSE) {
  .openai_compat_chat(config, messages, verbose)
}

#' @export
call_llm.together <- function(config, messages, verbose = FALSE) {
  .openai_compat_chat(config, messages, verbose)
}

#' @export
call_llm.deepseek <- function(config, messages, verbose = FALSE) {
  .openai_compat_chat(config, messages, verbose)
}

#' @export
call_llm.xiaomi <- function(config, messages, verbose = FALSE) {
  .openai_compat_chat(config, messages, verbose)
}

#' @export
call_llm.alibaba <- function(config, messages, verbose = FALSE) {
  .openai_compat_chat(config, messages, verbose)
}

#' @export
call_llm.zhipu <- function(config, messages, verbose = FALSE) {
  .openai_compat_chat(config, messages, verbose)
}

#' @export
call_llm.moonshot <- function(config, messages, verbose = FALSE) {
  .openai_compat_chat(config, messages, verbose)
}

#' @export
call_llm.xai <- function(config, messages, verbose = FALSE) {
  .openai_compat_chat(config, messages, verbose)
}

#' @export
call_llm.meta <- function(config, messages, verbose = FALSE) {
  .openai_compat_chat(config, messages, verbose)
}

# Meta serves Contributor mode as separate model ids ending in "-contributor".
# Configuring one draws a once-per-session notice about training use.
.meta_contributor_notice <- function(model) {
  if (!is.character(model) || length(model) != 1L || is.na(model)) return(invisible(NULL))
  if (endsWith(model, "-contributor") && !isTRUE(getOption("llmr.quiet"))) {
    rlang::inform(
      c(sprintf("Meta Contributor mode: \"%s\".", model),
        "i" = "Meta may use the prompts and replies to train its models.",
        "i" = "Do not send personal or confidential data in this mode."),
      .frequency = "once", .frequency_id = "llmr_meta_contributor")
  }
  invisible(NULL)
}

#' @export
call_llm.openrouter <- function(config, messages, verbose = FALSE) {
  .openai_compat_chat(config, messages, verbose)
}

#' @export
#' @rdname call_llm
#' @section Using a local Ollama server:
#' Ollama provides an OpenAI-compatible HTTP API on localhost by default.
#' Start the server with `ollama serve` in the background, then run
#' `ollama pull llama3` in a terminal. Configure LLMR with
#' `llm_config("ollama", "llama3", embedding = FALSE)` for chat or
#' `llm_config("ollama", "nomic-embed-text", embedding = TRUE)` for embeddings.
#' Use `api_url` to override the default endpoint,
#' `http://localhost:11434/v1/*`.
call_llm.ollama <- function(config, messages, verbose = FALSE) {
  .openai_compat_chat(config, messages, verbose)
}
