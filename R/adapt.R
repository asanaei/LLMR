# Translate a declared configuration into request fields and record each change.

.llmr_connection_fields <- c("anthropic_beta", "vertex", "project", "vertex_project",
                             "location", "region")

# Drops remove fields from the draft. Renames and additions return the value
# for the caller to place in the output, including inside nested objects.
.llmr_draft <- function(params) {
  d <- new.env(parent = emptyenv())
  d$params <- params
  d$structured <- "none"
  d$changes <- list()
  d$source <- list()

  d$change <- function(param, action, declared, sent, reason) {
    if (action %in% c("renamed", "dropped")) param <- d$source[[param]] %||% param
    if (param == "thinking.type" && is.list(declared)) declared <- declared$type
    if (action == "renamed" && identical(param, sent)) return(invisible(NULL))
    d$changes[[length(d$changes) + 1L]] <- .llmr_change(param, action, declared, sent, reason)
  }
  d$drop <- function(keys, reason) {
    for (key in intersect(keys, names(d$params))) {
      d$change(key, "dropped", d$params[[key]], NULL, reason)
      d$params[[key]] <- NULL
    }
  }
  # Only model-specific rejections invalidate a varied setting.
  d$rejected <- character()
  d$reject <- function(keys, reason) {
    d$rejected <- union(d$rejected, intersect(keys, names(d$params)))
    d$drop(keys, reason)
  }
  d$alias <- function(keys, to) {
    present <- intersect(c(keys, to), names(d$params))
    present <- present[!vapply(d$params[present], is.null, logical(1))]
    if (!length(present)) return(invisible(NULL))
    from <- present[1L]
    d$drop(present[-1L], paste(from, "takes precedence"))
    if (from != to || !is.null(d$source[[from]])) {
      d$params[[to]] <- d$rename(from, to)
      if (from != to) d$params[[from]] <- NULL
    }
  }
  d$rename <- function(from, to) {
    value <- d$params[[from]]
    d$change(from, "renamed", value, to, "Provider field name")
    value
  }
  d$add <- function(key, value, reason) {
    d$change(key, "added", NULL, value, reason)
    value
  }
  d
}

# Model checks and comparisons across rows use the same parameter names.
# Remember the original paths for adjustments and bad_param.
.llmr_normalize <- function(d, provider) {
  take <- function(key, field, parent = NULL) {
    nested <- !is.null(parent)
    obj <- if (nested) d$params[[parent]] else d$params
    if (!is.list(obj) || is.null(obj[[field]])) return(invisible(NULL))
    path <- if (nested) paste(parent, field, sep = ".") else field
    if (is.null(d$params[[key]])) {
      d$params[[key]] <- obj[[field]]
      d$source[[key]] <- path
    } else {
      d$change(path, "dropped", obj[[field]], NULL, paste(key, "takes precedence"))
    }
    if (nested) {
      obj[[field]] <- NULL
      d$params[[parent]] <- if (length(obj)) obj
    } else d$params[[field]] <- NULL
  }
  take("max_tokens", "max_completion_tokens")
  take("max_tokens", "max_output_tokens")
  take("stop", "stop_sequences")
  if (provider == "openai") {
    take("reasoning_effort", "effort", "reasoning")
  } else if (provider == "anthropic") {
    take("reasoning_effort", "effort", "output_config")
    take("thinking_budget", "budget_tokens")
    take("thinking_budget", "budget_tokens", "thinking")
    if (!is.null(d$params[["thinking"]]) && is.list(d$params[["thinking"]]))
      d$source$thinking <- "thinking.type"
  } else if (provider == "gemini") {
    take("max_tokens", "maxOutputTokens")
    take("stop", "stopSequences")
    take("top_p", "topP")
    take("top_k", "topK")
    take("reasoning_effort", "thinkingLevel")
    take("reasoning_effort", "thinkingLevel", "thinkingConfig")
    take("thinking_budget", "thinkingBudget")
    take("thinking_budget", "thinkingBudget", "thinkingConfig")
    take("include_thoughts", "includeThoughts")
    take("include_thoughts", "includeThoughts", "thinkingConfig")
  }
  invisible(d)
}

# A date belongs to a snapshot, never to the version. Match the entire id so
# that a gateway prefix or a model with a similar name cannot select a rule.
.llmr_model <- function(id) {
  id <- sub("-[0-9]{4}-?[0-9]{2}-?[0-9]{2}$", "", id)
  id <- sub("^claude-([234])(-[0-9])?-(opus|sonnet|haiku)$", "claude-\\3-\\1\\2", id)
  if (id == "gemini-helium") id <- "gemini-4-helium"
  if (id == "claude-mythos-preview") id <- "claude-mythos-5"
  pattern <- paste0("^(claude-(?:opus|sonnet|haiku|fable|mythos)|gpt|gemini)-",
                    "([0-9]{1,2})(?:[.-]([0-9]{1,2}))?(.*)$")
  m <- regmatches(id, regexec(pattern, id, perl = TRUE))[[1]]
  if (!length(m)) return(NULL)
  family <- sub("^claude-", "", m[2])
  if (family %in% c("gemini", "gpt") && grepl("^(gpt|gemini)-[0-9]+-[0-9]", id)) return(NULL)
  variant <- m[5]
  valid <- switch(family,
    gpt = c("", "-mini", "-nano", "-pro", "-astra", "-sol", "-terra", "-luna",
            if (id %in% c("gpt-5.2-codex", "gpt-5.3-codex")) "-codex"),
    gemini = c("-flash", "-flash-lite", "-pro", "-carbon", "-argon",
               "-neon", "-helium", "-hydrogen"),
    "")
  if (family == "gemini") variant <- sub("-(preview|exp)(-[0-9]{2}-[0-9]{2})?$|-[0-9]{3}$", "", variant)
  if (!variant %in% valid) return(NULL)
  version <- numeric_version(paste(m[3], if (nzchar(m[4])) m[4] else "0", sep = "."))
  list(family = family, version = version, variant = variant)
}

.llmr_responses_only <- c(
  "o1-pro", "o3-pro", "gpt-5-pro", "o3-deep-research", "o4-mini-deep-research",
  "gpt-5.2-pro", "gpt-5.4-pro", "gpt-5.5-pro",
  "gpt-5-codex", "gpt-5.1-codex", "gpt-5.1-codex-max", "gpt-5.1-codex-mini",
  "gpt-5.2-codex", "gpt-5.3-codex"
)

.llmr_adapt <- function(config, embedding = .is_embedding_config(config), route_only = FALSE) {
  provider <- config$provider %||% "openai"
  spec <- .llmr_provider(if (embedding) sub("_embedding$", "", provider) else provider)
  route <- if (embedding) "embeddings" else spec$wire
  mp <- config$model_params %||% list()
  custom <- !is.null(mp$api_url) && !isTRUE(config$managed)
  raw <- isTRUE(config$no_change)
  controls <- c("api_url", "use_responses_api", "request_modifier", "req_builder",
                "response_modifier", "timeout", "cache", "llmr_schema_tool",
                "gemini_enable_response_schema")
  if (route %in% c("anthropic", "gemini", "embeddings")) controls <- c(controls, .llmr_connection_fields)
  if (embedding && provider == "llamacpp") controls <- c(controls, "task", "prefix", "dimensions", "truncate")
  d <- .llmr_draft(mp[setdiff(names(mp), controls)])
  if (!raw) d$params <- Filter(Negate(is.null), d$params)
  d$rules <- !custom && !raw
  if (d$rules && !embedding) {
    .llmr_normalize(d, provider)
    d$drop(intersect(names(d$params), spec$drop), "Unsupported by the provider")
  }
  if (!raw && provider == "llamacpp") .llmr_adapt_local(d, embedding)

  if (route == "chat" && !is.null(spec$responses)) {
    use <- isTRUE(mp$use_responses_api) || grepl("/responses/?([?#].*)?$", mp$api_url %||% "")
    if (!custom && provider == "openai") {
      id <- sub("-[0-9]{4}-[0-9]{2}-[0-9]{2}$", "", config$model)
      use <- use || id %in% .llmr_responses_only
      if (!raw) {
        automatic <- .llmr_adapt_openai(d, config$model, use)
        # A chat tool turn can continue only on chat. An explicit endpoint
        # or a model served only by Responses still takes precedence.
        if (!identical(attr(config, "tool_route"), "chat")) use <- automatic
      }
    }
    if (use) {
      route <- "responses"
      d$change("route", "routed", "chat", route, "OpenAI Responses API")
    }
  }

  if (route_only) return(route)

  if (raw) {
    # A saved config can carry a local validation copy alongside the wire schema.
    if (!is.null(mp$llmr_schema_tool)) d$structured <- "tool"
    schema <- mp$json_schema
    if (!is.null(schema)) {
      format <- mp$response_format
      wrapped <- if (is.list(format)) format$json_schema
      duplicate <- (is.list(wrapped) && (identical(schema, wrapped$schema) ||
        (isTRUE(wrapped$strict) && identical(.strict_harden(schema), wrapped$schema)))) ||
        (spec$structured == "json_object" && is.list(format) && identical(format$type, "json_object")) ||
        (route == "gemini" && identical(schema, mp$response_json_schema)) ||
        (route == "anthropic" && !is.null(mp$llmr_schema_tool) && any(vapply(mp$tools,
          function(t) identical(t$name, mp$llmr_schema_tool) && identical(t$input_schema, schema), TRUE)))
      if (duplicate) d$params$json_schema <- NULL
    }
    if (route == "anthropic" && is.null(mp$max_tokens)) {
      d$params$max_tokens <- d$add("max_tokens", 2048, "Anthropic requires an output cap")
    }
  } else if (embedding) {
    .llmr_adapt_embeddings(d, config, spec)
  } else {
    if (route == "chat" && d$rules) .llmr_chat_controls(d, config)
    cap <- switch(route, responses = "max_output_tokens", gemini = "maxOutputTokens",
                  anthropic = "max_tokens",
                  if (provider == "openai" && !custom) "max_completion_tokens"
                  else if (is.null(mp$max_tokens) && !is.null(mp$max_completion_tokens))
                    "max_completion_tokens" else "max_tokens")
    d$alias(c("max_tokens", "max_completion_tokens", "max_output_tokens"), cap)
    stop_field <- switch(route, gemini = "stopSequences", anthropic = "stop_sequences", "stop")
    d$alias(c("stop", "stop_sequences"), stop_field)
    if (!is.null(d$params[[stop_field]])) {
      d$params[[stop_field]] <- unname(as.list(d$params[[stop_field]]))
    }
    switch(route,
      chat      = .llmr_adapt_chat(d, config),
      responses = .llmr_adapt_responses(d, spec),
      anthropic = .llmr_adapt_anthropic(d, config),
      gemini    = .llmr_adapt_gemini(d, config),
      stop("Unknown request format ", route, ".", call. = FALSE)
    )
  }
  # Stateless reasoning turns need the encrypted item on the next request.
  if (route == "responses" && !is.null(attr(config, "tool_prefix")) && !raw &&
      !"reasoning.encrypted_content" %in% unlist(d$params$include)) {
    field <- d$add("include", "reasoning.encrypted_content", "Continue reasoning across tool calls")
    d$params$include <- c(as.list(d$params$include), list(field))
  }
  list(params = d$params, route = route, structured = d$structured,
       adjustments = .llmr_adjustments(d$changes), rejected = d$rejected,
       json_sentence = d$rules && route %in% c("chat", "responses") && d$structured == "json_object",
       developer = isTRUE(d$developer),
       schema_tool = if (route == "anthropic" && d$structured == "tool")
         mp$llmr_schema_tool %||% "llmr_schema")
}

.llmr_adapt_local <- function(d, embedding) {
  mp <- d$params
  th <- mp[["thinking"]]
  if (is.logical(th) && length(th) == 1L && !is.na(th)) {
    kw <- mp$chat_template_kwargs %||% list()
    kw$enable_thinking <- d$rename("thinking", "chat_template_kwargs.enable_thinking")
    d$params$chat_template_kwargs <- kw
    d$params$thinking <- NULL
  }
  if (!is.null(mp$repetition_penalty)) {
    if (is.null(mp$repeat_penalty)) {
      d$params$repeat_penalty <- d$rename("repetition_penalty", "repeat_penalty")
      d$params$repetition_penalty <- NULL
    } else {
      d$drop("repetition_penalty", "repeat_penalty takes precedence")
    }
  }
  if (d$rules && !embedding && is.null(mp$cache_prompt)) {
    d$params$cache_prompt <- d$add("cache_prompt", FALSE, "Start a fresh local generation")
  }
}

.llmr_adapt_embeddings <- function(d, config, spec) {
  local <- identical(config$provider, "llamacpp")
  body_names <- if (spec$wire == "gemini") {
    c(if (!.gemini_is_vertex(config)) "model", "content")
  } else c("model", "input")
  if (local) body_names <- c(body_names, "encoding_format")
  if (d$rules) d$drop(c(body_names, "temperature", "max_tokens", "max_completion_tokens",
           "max_output_tokens", "top_p", "top_k", "frequency_penalty", "presence_penalty",
           "repetition_penalty", "seed", "logprobs", "top_logprobs", "thinking_budget",
           "include_thoughts", "thinking", "reasoning_effort", "response_format",
           "json_schema", "response_schema", "tools", "tool_choice",
           "stop", "stop_sequences", "metadata", "budget_tokens", "reasoning",
           "thinkingConfig", "thinkingLevel", "thinkingBudget", "includeThoughts",
           "topP", "topK", "stopSequences", "maxOutputTokens", "responseJsonSchema",
           "responseSchema", "responseMimeType", "responseLogprobs"), "Embedding request")
  d$params <- purrr::compact(d$params)
  if (spec$wire == "gemini") {
    aliases <- c(task_type = "taskType", output_dimensionality = "outputDimensionality",
                 auto_truncate = "autoTruncate")
    for (key in names(aliases)) d$alias(key, aliases[[key]])
  }
  if (local && d$rules && is.null(d$params$encoding_format)) {
    encoding <- d$add("encoding_format", "float", "Local embedding format")
    d$params <- c(list(encoding_format = encoding), d$params)
  }
}

# The Chat endpoint accepts function calls on some models only with effort
# set to none. Decide the route before translating the cap or the schema.
.llmr_adapt_openai <- function(d, id, responses) {
  if (is.null(d$params$store)) {
    d$params$store <- d$add("store", FALSE, "Do not store the response for retrieval")
  }
  model <- .llmr_model(id)
  if (!identical(model$family, "gpt")) return(responses)
  v <- model$version
  if (v < "5" || v >= "7") return(responses)
  tier <- model$variant
  if (tier == "-pro" && !responses) return(responses)
  off <- .llmr_gpt_thinking(d, v, tier)
  .llmr_gpt_sampling(d, v, tier, off)
  d$developer <- v >= "6.2"
  tools <- length(d$params$tools) > 0L
  responses || (tools && v >= "5.4" && (!off || v >= "6.1" || tier == "-astra"))
}

.llmr_gpt_thinking <- function(d, v, tier) {
  levels <- c("low", "medium", "high")
  if (v < "5.1") levels <- c("minimal", levels)
  if (v >= "5.2") levels <- c(levels, "xhigh")
  if (v >= "5.6") levels <- c(levels, "max")
  if (v >= "5.1" && v < "6.2" && tier != "-astra" && !(v >= "6.1" && tier == "-sol")) {
    levels <- c("none", levels)
  }
  if (tier == "-codex") levels <- c("low", "medium", "high", "xhigh")
  if (tier == "-pro") levels <- if (v < "5.1") "high" else c("medium", "high", "xhigh")
  if (isFALSE(d$params[["thinking"]])) {
    if ("none" %in% levels) {
      d$drop("reasoning_effort", "Thinking is off")
      d$change("thinking", "renamed", FALSE, "reasoning_effort", "Disable reasoning")
      d$params$thinking <- NULL
      d$source$reasoning_effort <- NULL
      d$params$reasoning_effort <- "none"
    } else d$reject("thinking", "This model cannot turn off reasoning")
  }
  effort <- d$params$reasoning_effort
  if (!is.null(effort) && !isTRUE(effort %in% levels))
    d$reject("reasoning_effort", "Unsupported effort for this model")
  identical(d$params$reasoning_effort, "none")
}

.llmr_gpt_sampling <- function(d, v, tier, off) {
  if (!off) {
    d$reject(c("temperature", "top_p", "logprobs", "top_logprobs"),
             "Sampling requires a model and effort that allow non-reasoning calls")
    include <- d$params$include
    if ("message.output_text.logprobs" %in% include) {
      keep <- include[include != "message.output_text.logprobs"]
      d$change("include", "dropped", include, keep, "Reasoning excludes log probabilities")
      d$params$include <- if (length(keep)) as.list(keep)
    }
  }
  if ((tier == "-luna" && v >= "6") || (tier == "-astra" && v >= "6.3")) {
    d$reject("stop", "This model does not accept stop sequences")
  }
}

.llmr_chat_controls <- function(d, config) {
  mp <- d$params
  th <- mp[["thinking"]]
  if (config$provider == "together" && (isTRUE(th) || isFALSE(th))) {
    if (is.null(mp[["reasoning"]][["enabled"]])) {
      d$change("thinking", "renamed", th, "reasoning.enabled", "Together reasoning switch")
      d$params$thinking <- NULL
      d$params$reasoning <- c(mp[["reasoning"]], list(enabled = th))
    } else d$drop("thinking", "reasoning.enabled takes precedence")
  }
  if (config$provider == "deepseek" &&
      config$model %in% c("deepseek-flash", "deepseek-v4-flash", "deepseek-v4-pro")) {
    if (isTRUE(th) || isFALSE(th)) {
      type <- if (th) "enabled" else "disabled"
      d$change("thinking", "renamed", th, "thinking.type", "DeepSeek thinking mode")
      d$params$thinking <- list(type = type)
    }
    effort <- mp$reasoning_effort
    if (!is.null(effort) && !effort %in% c("none", "minimal", "low", "medium", "high", "xhigh", "max")) {
      d$reject("reasoning_effort", "Unsupported effort for this model")
    }
  }
  if (config$provider == "xai" && grepl("^grok-4[.][3567]$", config$model)) {
    if (isTRUE(th)) d$drop("thinking", "Reasoning is on by default")
    if (isFALSE(th) && config$model == "grok-4.3") {
      d$drop("reasoning_effort", "Thinking is off")
      d$change("thinking", "renamed", FALSE, "reasoning_effort", "Disable reasoning")
      d$params$thinking <- NULL
      d$params$reasoning_effort <- mp$reasoning_effort <- "none"
    } else if (isFALSE(th)) d$reject("thinking", "This model cannot turn off reasoning")
    levels <- if (config$model == "grok-4.3") c("none", "low", "medium") else
      c("low", "medium", "high", "xhigh")
    if (!is.null(mp$reasoning_effort) && !mp$reasoning_effort %in% levels) {
      d$reject("reasoning_effort", "Unsupported effort for this model")
    }
    d$reject(c("presence_penalty", "frequency_penalty", "stop"),
             "Unsupported by this Grok model")
  }
}

.llmr_adapt_chat <- function(d, config) {
  mp <- d$params
  if (!is.null(d$source$reasoning_effort) && !is.null(mp$reasoning_effort))
    d$change("reasoning_effort", "renamed", mp$reasoning_effort, "reasoning_effort", "Chat effort field")
  if (!is.null(mp$json_schema)) {
    if (is.null(mp$response_format)) {
      if (d$rules && .llmr_provider(config$provider)$structured == "json_object") {
        d$drop("json_schema", "The response format uses local schema validation")
        d$params$response_format <- d$add("response_format", list(type = "json_object"), "JSON object mode")
      } else {
        schema <- d$rename("json_schema", "response_format.json_schema.schema")
        d$params$response_format <- list(type = "json_schema", json_schema = list(
          name = "llmr_schema", schema = .strict_harden(schema, d), strict = TRUE))
      }
    } else if (!identical(mp$response_format$type, "json_schema")) {
      d$drop("json_schema", "The response format uses local schema validation")
    }
    d$params$json_schema <- NULL
  }
  d$structured <- d$params$response_format$type %||% "none"
  if (!d$rules) return(invisible(NULL))

  # Empty tool and format arrays are explicit values on chat endpoints.
  arrays <- c("response_format", "tools", "tool_choice")
  empty <- setdiff(names(d$params)[lengths(d$params) == 0L], arrays)
  d$drop(empty, "Empty chat parameter")
  first <- c("temperature", "top_p", "top_k", "frequency_penalty", "presence_penalty",
             "repetition_penalty", "seed", "logprobs", "top_logprobs",
             "max_tokens", "max_completion_tokens", arrays)
  fields <- union(intersect(first, names(d$params)), names(d$params))
  d$params <- Filter(Negate(is.null), d$params[fields])
}

.llmr_adapt_responses <- function(d, spec) {
  if (d$rules) d$drop(spec$responses_drop, "Unsupported by the Responses API")
  mp <- d$params
  if (!is.null(mp$reasoning_effort)) {
    d$params[["reasoning"]]$effort <- d$rename("reasoning_effort", "reasoning.effort")
    d$params$reasoning_effort <- NULL
  }
  if (!is.null(mp$logprobs)) {
    if (isTRUE(mp$logprobs)) {
      d$rename("logprobs", "include")
      d$params$include <- as.list(union(unlist(mp$include), "message.output_text.logprobs"))
    } else d$drop("logprobs", "Responses omits log probabilities by default")
    d$params$logprobs <- NULL
  }
  format <- mp$response_format
  if (!is.null(format)) {
    d$rename("response_format", "text.format")
    if (!is.null(format$json_schema)) format <- c(list(type = "json_schema"), format$json_schema)
    d$params$response_format <- NULL
  } else if (!is.null(mp$json_schema)) {
    schema <- d$rename("json_schema", "text.format.schema")
    format <- list(type = "json_schema", name = "llmr_schema",
                   schema = .strict_harden(schema, d), strict = TRUE)
  }
  if (!is.null(format)) {
    d$params$text$format <- format
    d$params$json_schema <- NULL
    d$structured <- format$type
  }
  # Chat nests a function definition. Responses puts its fields on the tool.
  if (length(mp$tools)) {
    d$params$tools <- lapply(mp$tools, function(tool) {
      if (!is.null(tool[["function"]])) {
        d$change("tools.function", "renamed", tool, "tools", "Flat function definition")
        tool <- c(list(type = "function"), tool[["function"]])
        if (is.null(tool$strict)) tool$strict <- d$add("tools.strict", FALSE, "Chat function default")
      }
      tool
    })
  }
  if (is.list(mp$tool_choice) && !is.null(mp$tool_choice[["function"]])) {
    d$rename("tool_choice", "tool_choice.name")
    d$params$tool_choice <- list(type = "function", name = mp$tool_choice[["function"]]$name)
  }
  d$params <- purrr::compact(d$params)
}

# First version in each family with each capability. The off switch is a
# separate threshold because Sonnet 5.5 alone accepts between_tools.
.llmr_claude <- list(
  opus   = c(effort = "4.5", adaptive = "4.6", fixed = "4.7", default = "5",   native = "5.5", always = "5.5"),
  sonnet = c(effort = "4.6", adaptive = "4.6", fixed = "5",   default = "5",   native = "5.5", always = "5.6"),
  haiku  = c(effort = "5.5", adaptive = "5.5", fixed = "5.5", default = "5.5"),
  fable  = c(effort = "5",   adaptive = "5",   fixed = "5",   default = "5",   native = "5.1", always = "5"),
  mythos = c(effort = "5",   adaptive = "5",   fixed = "5",   default = "5",   native = "5.1", always = "5")
)

.llmr_adapt_anthropic <- function(d, config) {
  model <- .llmr_model(config$model)
  family <- model$family %||% ""
  thresholds <- .llmr_claude[[family]]
  # Unknown Claude model IDs use the latest capability thresholds.
  has <- function(key) d$rules && (is.null(thresholds) ||
    (key %in% names(thresholds) && model$version >= thresholds[[key]]))
  preview <- d$rules && config$model == "claude-mythos-preview"
  adaptive_only <- has("fixed") && !preview
  if (d$rules && is.null(d$params$max_tokens)) {
    cap <- if (has("default")) 16000 else 2048
    d$params$max_tokens <- d$add("max_tokens", cap, "Anthropic requires an output cap")
  }
  type <- .llmr_claude_mode(d, family, has, adaptive_only)
  .llmr_claude_thinking(d, config, type)
  .llmr_claude_sampling(d, type, has, adaptive_only)

  # Manual thinking cannot force a tool, even on models without effort control.
  manual <- d$rules && identical(type, "enabled")
  supports_schema <- !is.null(thresholds) && model$version >= "4.5"
  ours <- config$model_params$llmr_schema_tool
  choice <- d$params$tool_choice
  forced <- is.null(choice) || (!is.null(ours) && is.list(choice) && identical(choice$name, ours))
  if (manual && !supports_schema && !is.null(d$params$json_schema) && forced) {
    .llmr_error("This Claude model cannot combine manual thinking with a forced schema tool. Omit thinking or choose a model with native structured output.",
                "param", provider = config$provider, model = config$model, param = "thinking")
  }
  .llmr_claude_schema(d, ours, has("native") || (manual && supports_schema))

  if (d$rules) {
    fields <- c("max_tokens", "temperature", "top_p", "top_k", "stop_sequences",
                "metadata", "output_config", "thinking", "tools", "tool_choice")
    d$drop(setdiff(names(d$params), fields), "Outside the Anthropic messages format")
    d$params <- purrr::compact(d$params[intersect(fields, names(d$params))])
  }
  tools <- d$params$tools
  if (length(tools)) {
    nm <- vapply(tools, function(t) t$name %||% "", "")
    keep <- !duplicated(nm) | nm == ""
    if (d$rules && !all(keep)) {
      tools <- tools[keep]
      d$change("tools", "dropped", d$params$tools, tools, "Duplicate tool names")
    }
    if (isTRUE(config$model_params$cache)) {
      tools[[length(tools)]]$cache_control <- list(
        type = d$add("tools.cache_control", "ephemeral", "Tool caching"))
    }
    d$params$tools <- tools
  }
}

.llmr_claude_mode <- function(d, family, has, adaptive_only) {
  mp <- d$params
  effort <- mp$reasoning_effort %||% ""
  th <- mp[["thinking"]]
  type <- if (is.list(th)) th$type else if (is.character(th)) th
  budgets <- intersect(c("thinking_budget", "budget_tokens"), names(mp))
  if (isFALSE(th) || isTRUE(type %in% c("disabled", "between_tools"))) {
    d$drop(budgets, "Thinking is off")
    if (isFALSE(th)) {
      type <- if (has("default") || !d$rules) "disabled"
      if (family == "sonnet" && has("native")) type <- "between_tools"
    }
    limited <- family %in% c("opus", "haiku") || identical(type, "between_tools")
    between <- family == "sonnet" && has("native") && !has("always")
    if (is.null(type)) {
      d$drop("thinking", "Thinking is off by default")
    } else if (d$rules && (has("always") || (between != (type == "between_tools")) ||
               (has("default") && limited && effort %in% c("xhigh", "max")))) {
      d$reject("thinking", "This model or effort does not allow that off switch")
      type <- NULL
    }
  } else {
    if (isTRUE(th) || (length(budgets) && is.null(type))) {
      type <- if (adaptive_only) "adaptive" else "enabled"
    }
    if (identical(type, "adaptive") && d$rules && !has("adaptive")) {
      d$reject("thinking", "This model requires a thinking budget")
      type <- if (length(budgets)) "enabled"
    }
    if (identical(type, "enabled") && adaptive_only) {
      d$reject("thinking", "This model uses adaptive thinking")
      type <- "adaptive"
    }
    if (adaptive_only) d$reject(budgets, "Adaptive thinking takes no token budget")
    if (is.null(type) && (has("default") || !d$rules) && !is.null(mp$include_thoughts)) type <- "adaptive"
  }
  type
}

.llmr_claude_thinking <- function(d, config, type) {
  if (is.null(type)) return(invisible(NULL))
  th <- d$params[["thinking"]]
  thinking <- if (is.list(th)) th else list()
  if (is.null(th)) {
    d$add("thinking.type", type, "Thinking mode for this request")
  } else if (!is.list(th)) d$rename("thinking", "thinking.type")
  thinking$type <- type

  budgets <- intersect(c("thinking_budget", "budget_tokens"), names(d$params))
  if (type == "enabled") {
    if (length(budgets)) {
      d$drop(budgets[-1], paste(budgets[1], "takes precedence"))
      thinking$budget_tokens <- d$rename(budgets[1], "thinking.budget_tokens")
      d$params[[budgets[1]]] <- NULL
    }
    if (d$rules) {
      budget <- thinking$budget_tokens
      if (is.null(budget)) {
        budget <- thinking$budget_tokens <- d$add("thinking.budget_tokens", 1024,
                                                   "Manual thinking requires a budget")
      }
      if (!is.numeric(budget) || length(budget) != 1L || !is.finite(budget) ||
          budget < 1024 || budget != floor(budget) || d$params$max_tokens <= budget) {
        .llmr_error("Anthropic max_tokens must exceed thinking_budget. Set thinking_budget to at least 1024 whole tokens and raise max_tokens above it.",
                    "param", provider = config$provider, model = config$model,
                    param = if (length(budgets)) d$source$thinking_budget %||% budgets[1] else "max_tokens")
      }
    }
  } else if (d$rules) {
    d$drop(budgets, "This thinking type takes no token budget")
  }
  if (d$rules && type %in% c("disabled", "between_tools")) {
    for (field in setdiff(names(thinking), "type")) {
      d$change(paste0("thinking.", field), "dropped", thinking[[field]], NULL,
               "The off switch takes no other fields")
    }
    thinking <- list(type = type)
  }
  if (!is.null(d$params$include_thoughts) && type %in% c("enabled", "adaptive")) {
    d$rename("include_thoughts", "thinking.display")
    thinking$display <- if (isTRUE(d$params$include_thoughts)) "summarized" else "omitted"
    d$params$include_thoughts <- NULL
  }
  d$params$thinking <- thinking
}

.llmr_claude_sampling <- function(d, type, has, adaptive_only) {
  mp <- d$params
  effort <- mp$reasoning_effort
  if (!is.null(effort)) {
    levels <- c(if (has("effort")) c("low", "medium", "high"),
                if (has("adaptive")) "max", if (adaptive_only) "xhigh")
    if (d$rules && !isTRUE(effort %in% levels)) {
      d$reject("reasoning_effort", "Unsupported effort for this model")
    } else {
      d$params$output_config$effort <- d$rename("reasoning_effort", "output_config.effort")
      d$params$reasoning_effort <- NULL
    }
  }
  # The 2023-06-01 Messages API accepts default sampling values even on
  # models with fixed sampling. Manual thinking narrows the older ranges.
  fixed <- has("fixed")
  active <- isTRUE(type %in% c("enabled", "adaptive"))
  if (d$rules && (fixed || active)) {
    if (!is.null(mp$temperature) && mp$temperature != 1)
      d$reject("temperature", "This model and thinking mode require temperature 1")
    if (!is.null(mp$top_p)) {
      valid <- if (fixed) mp$top_p == 0.99 else mp$top_p >= 0.95 && mp$top_p <= 1
      if (!valid) d$reject("top_p", "Outside the range for this model and thinking mode")
    }
    d$reject("top_k", "This model and thinking mode do not accept top_k")
  }
  if (d$rules && !is.null(d$params$temperature))
    d$reject("top_p", "Claude accepts either temperature or top_p")
}

.llmr_claude_schema <- function(d, ours, native) {
  # Keep the declared tool in the config. Only the copy on the wire changes.
  mp <- d$params
  if (!is.null(mp$json_schema)) {
    if (native) {
      if (!is.null(ours)) {
        tools <- mp$tools
        i <- which(vapply(tools, function(x) identical(x$name, ours), TRUE))
        if (length(i)) {
          d$change("tools", "routed", tools, "output_config.format", "Native structured output")
          tools <- tools[-tail(i, 1L)]
          d$params$tools <- if (length(tools)) tools
        }
        if (is.list(mp$tool_choice) && identical(mp$tool_choice$name, ours)) {
          d$change("tool_choice", "routed", mp$tool_choice, "output_config.format", "Native structured output")
          d$params$tool_choice <- NULL
        }
      }
      schema <- d$rename("json_schema", "output_config.format.schema")
      d$params$output_config$format <- list(type = "json_schema", schema = .strict_harden(schema, d, anthropic = TRUE))
      d$structured <- "json_schema"
    } else {
      if (is.null(ours)) {
        if (any(vapply(mp$tools, function(t) identical(t$name, "llmr_schema"), TRUE)))
          stop("Choose a distinct schema name with enable_structured_output().", call. = FALSE)
        tool <- list(name = "llmr_schema", description = .llmr_schema_description,
                     input_schema = d$rename("json_schema", "tools.input_schema"))
        d$params$tools <- append(mp$tools, list(tool))
        if (is.null(mp$tool_choice))
          d$params$tool_choice <- d$add("tool_choice", list(type = "tool", name = tool$name), "Schema tool")
      }
      d$structured <- "tool"
    }
    d$params$json_schema <- NULL
  }
}

.llmr_adapt_gemini <- function(d, config) {
  id <- config$model
  # Google routes these Developer API ids to different models.
  if (!.gemini_is_vertex(config)) {
    id <- switch(id, "gemini-2.5-pro" = "gemini-3.8-flash",
                 "gemini-2.5-flash" = "gemini-3.5-flash-lite", id)
  }
  model <- .llmr_model(id)
  known <- d$rules && identical(model$family, "gemini")
  .llmr_gemini_thinking(d, model, known)
  .llmr_gemini_sampling(d, model, known)
  .llmr_gemini_schema(d, config)
}

.llmr_gemini_thinking <- function(d, model, known) {
  v <- model$version
  th <- d$params[["thinking"]]
  if (known && v >= "3" && isFALSE(th)) {
    d$drop("thinking_budget", "The off switch takes precedence")
    d$reject("thinking", "This Gemini model cannot turn off thinking")
  } else if (known && v >= "2.5" && v < "3") {
    d$reject("reasoning_effort", "Gemini 2.5 uses a thinking budget")
    if (isFALSE(th) || (isTRUE(th) && is.null(d$params$thinking_budget))) {
      d$drop("thinking_budget", "Thinking is off")
      d$params$thinkingConfig$thinkingBudget <- if (isTRUE(th)) -1 else 0
      d$rename("thinking", "thinkingConfig.thinkingBudget")
      d$params$thinking <- NULL
    }
  }
}

.llmr_gemini_sampling <- function(d, model, known) {
  v <- model$version
  if (known && v >= "3.5") {
    d$reject(c("temperature", "top_p", "top_k"), "This Gemini model ignores sampling controls")
  }
  if (known && v >= "3") {
    levels <- c("low", "medium", "high")
    if (v == "3" && model$variant == "-pro") levels <- c("low", "high")
    if ((v < "3.7" && model$variant %in% c("-flash", "-flash-lite")) ||
        model$variant == "-helium") levels <- c(levels, "minimal")
    if (model$variant %in% c("-neon", "-hydrogen", "-helium")) levels <- c(levels, "xhigh")
    effort <- d$params$reasoning_effort
    if (!is.null(effort) && !isTRUE(tolower(effort) %in% levels))
      d$reject("reasoning_effort", "Unsupported thinking level for this Gemini model")
    if (!is.null(d$params$reasoning_effort))
      d$reject("thinking_budget", "Use a thinking level or a budget on Gemini")
  }
  settings <- c(reasoning_effort = "thinkingLevel", thinkingLevel = "thinkingLevel",
                thinking_budget = "thinkingBudget", thinkingBudget = "thinkingBudget",
                include_thoughts = "includeThoughts", includeThoughts = "includeThoughts")
  if (d$rules && (!known || v < "2.5") && is.null(d$source$reasoning_effort))
    settings <- settings[names(settings) != "reasoning_effort"]
  for (key in intersect(names(settings), names(d$params))) {
    dest <- settings[[key]]
    if (!is.null(d$params$thinkingConfig[[dest]])) {
      d$drop(key, paste(dest, "already set"))
    } else {
      d$params$thinkingConfig[[dest]] <- d$rename(key, paste0("thinkingConfig.", dest))
      d$params[[key]] <- NULL
    }
  }
  # Translate the switch before the count, which takes the name logprobs.
  if (is.logical(d$params$logprobs)) d$alias("logprobs", "responseLogprobs")
  aliases <- c(top_p = "topP", top_k = "topK", presence_penalty = "presencePenalty",
               frequency_penalty = "frequencyPenalty", top_logprobs = "logprobs",
               response_mime_type = "responseMimeType", response_schema = "responseSchema",
               response_json_schema = "responseJsonSchema")
  for (key in names(aliases)) d$alias(key, aliases[[key]])
  if (d$rules && !is.null(d$params$logprobs) && is.null(d$params$responseLogprobs)) {
    d$params$responseLogprobs <- d$add("responseLogprobs", TRUE, "A logprob count requires the switch")
  }
}

.llmr_gemini_schema <- function(d, config) {
  if (isFALSE(config$model_params$gemini_enable_response_schema) && d$rules)
    d$drop("json_schema", "Gemini schema validation is off")
  if (!is.null(d$params$json_schema)) {
    if (is.null(d$params$responseJsonSchema)) {
      d$params$responseJsonSchema <- d$rename("json_schema", "responseJsonSchema")
    }
    d$params$json_schema <- NULL
  }
  if (!is.null(d$params$responseJsonSchema)) {
    d$structured <- "responseJsonSchema"
    if (d$rules) d$drop("responseSchema", "responseJsonSchema takes precedence")
  } else if (!is.null(d$params$responseSchema)) d$structured <- "responseSchema"
  if (d$rules && is.null(d$params$responseMimeType)) {
    mime <- if (d$structured == "none") "text/plain" else "application/json"
    d$params$responseMimeType <- d$add("responseMimeType", mime, "Default response type")
  }
  if (d$structured == "none" && identical(d$params$responseMimeType, "application/json"))
    d$structured <- "json_object"
  if (d$rules) {
    fields <- c("temperature", "maxOutputTokens", "topP", "topK", "seed", "presencePenalty",
                "frequencyPenalty", "stopSequences", "responseLogprobs", "logprobs",
                "thinkingConfig", "responseMimeType", "responseSchema", "responseJsonSchema")
    if (any(vapply(d$params$tools, function(t) !is.null(t$functionDeclarations), TRUE)))
      fields <- c(fields, "tools", "toolConfig")
    d$drop(setdiff(names(d$params), fields), "Outside the Gemini generation settings")
    d$params <- purrr::compact(d$params[intersect(fields, names(d$params))])
  }
}
