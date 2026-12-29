# Call context and descriptions of changes to request settings.

.llmr_new_context <- function(config = NULL) {
  context <- new.env(parent = emptyenv())
  class(context) <- "llmr_call_context"
  context$changes <- list()
  if (!is.null(config)) for (frame in rev(sys.frames())) {
    outer <- frame[[".llmr_call_context"]]
    if (inherits(outer, "llmr_call_context")) {
      context$worker <- outer$worker
      break
    }
    # Only the function invoking the generic for an attempt binds this name.
    retry <- frame[[".llmr_retry_context"]]
    if (inherits(retry, "llmr_call_context")) return(retry)
    if (!is.null(frame[[".llmr_prepared_row"]])) {
      context$worker <- TRUE
      break
    }
  }
  context
}

.llmr_context <- function() {
  for (frame in rev(sys.frames())) {
    context <- frame[[".llmr_call_context"]]
    if (inherits(context, "llmr_call_context") && is.environment(context)) return(context)
  }
  NULL
}

# Exclude account details at every depth, including fields added by hooks.
.llm_private_field <- function(x) {
  grepl(paste0("key|secret|password|auth|credential|cookie|header|url|email|phone|",
               "user|account|metadata|project|session|organization|",
               "access.?token|refresh.?token|bearer|signature|",
               "(^|[._-])(id|token|client_id|name|address)$"),
        x, ignore.case = TRUE)
}

# A hook can copy research data into any field, even a sampling control.
# Keep only recognized setting strings and the destinations of renames.
.llmr_describe <- function(param, x, hook = FALSE) {
  if (is.null(x)) return(NA_character_)
  kind <- paste0("<", typeof(x), ">")
  if (hook || .llm_private_field(param)) return(kind)
  if (!is.atomic(x) || length(x) != 1L) return(sprintf("<%s of %d>", typeof(x), length(x)))
  if (is.numeric(x) || is.logical(x)) return(as.character(x))
  choices <- switch(param,
    route = c("chat", "responses"),
    reasoning_effort = , reasoning.effort = , output_config.effort = ,
    thinkingLevel = , thinkingConfig.thinkingLevel =
      c("none", "minimal", "low", "medium", "high", "xhigh", "max"),
    thinking = , thinking.type = c("adaptive", "enabled", "disabled", "between_tools"),
    thinking.display = c("summarized", "omitted"),
    response_mime_type = , responseMimeType = c("text/plain", "application/json"),
    tools.cache_control = "ephemeral", encoding_format = c("float", "base64"),
    tool_choice = c("auto", "required", "any", "none"),
    json_schema.required = "all properties",
    character())
  if (is.character(x) && tolower(x) %in% choices) x else kind
}

# An experiment may keep only the text. Report the final adjustments
# after a hook or retry has had a chance to replace a dropped setting.
.llmr_notify_adjustments <- function(notify, response) {
  if (inherits(response, "llmr_response") && NROW(response$adjustments))
    notify(response$adjustments)
}

.llmr_change <- function(param, action, declared, sent, reason) {
  hook <- reason %in% c("request_modifier", "req_builder")
  list(param = param, action = action, declared = .llmr_describe(param, declared, hook),
       sent = if (action %in% c("renamed", "routed")) sent else .llmr_describe(param, sent, hook),
       reason = reason)
}

# Only request construction commits the decisions to the active call.
.llmr_prepare <- function(config, ...) {
  context <- .llmr_context()
  if (!is.null(context$attempt) && is.null(context$attempt$sent)) context$attempt$sent <- FALSE
  adapted <- if (!is.null(context$adapted) && identical(context$prepared, config))
    context$adapted else .llmr_adapt(config, ...)
  if (!is.null(context)) {
    context$endpoint <- adapted$route
    if (!is.null(context$record$body)) return(adapted)
    if (!is.null(adapted$schema_tool)) context$schema_tool <- adapted$schema_tool
  }
  .llmr_record(config, adapted$adjustments, adapted$structured)
  adapted
}

# Hooks and retries can change the request after the body has been built.
.llmr_adjust <- function(param, action, declared, sent, reason, config = NULL) {
  row <- .llmr_change(param, action, declared, sent, reason)
  if (action == "renamed") {
    # A retry can move a field that a hook supplied.
    prior <- .llmr_adjustments()
    if (any(prior$param == param & prior$reason %in% c("request_modifier", "req_builder")))
      row$declared <- .llmr_describe(param, declared, hook = TRUE)
  }
  .llmr_record(config, tibble::as_tibble(row))
  invisible(row)
}

.llmr_record <- function(config, changes, structured = NULL) {
  if (!nrow(changes)) return(invisible(NULL))
  context <- .llmr_context()
  if (!is.null(context)) context$changes[[length(context$changes) + 1L]] <- changes
  if (!is.null(config) && (is.null(context$adapted) || !isTRUE(context$worker))) {
    if (is.null(structured) && !is.null(context)) changes <- .llmr_adjustments(context$changes)
    .llmr_notes(config, changes, structured)
  }
}

# LLMR's other additions, such as `store = FALSE`, cannot shorten a reply.
.llmr_chosen_limits <- c("max_tokens", "thinking.budget_tokens")

.llmr_notes <- function(config, changes, structured) {
  note <- function(action, rows) {
    .llmr_param_note(config$provider, config$model, changes$param[rows], action, changes$sent[rows])
  }
  dropped <- changes$action == "dropped"
  if (is.null(structured)) {
    # Hooks record replacements as additions with the original value masked.
    fields <- names(config$model_params)
    renamed <- changes$action == "renamed" & sub("[.].*$", "", changes$param) %in% fields
    # A hook can replace the enclosing object of a translated field.
    destinations <- changes$sent[renamed]
    fields <- c(fields, destinations, sub("[.].*$", "", destinations))
    edited <- changes$reason %in% c("request_modifier", "req_builder") &
      changes$param %in% fields
    note("dropped", dropped & edited)
    note("replaced", changes$action == "added" & edited & !is.na(changes$declared))
    return(invisible(NULL))
  }
  if (identical(structured, "json_object")) {
    note("fallback", dropped & changes$param == "json_schema")
    dropped <- dropped & changes$param != "json_schema"
  }
  note("dropped", dropped)
  note("routed", changes$action == "routed")

  note("added", changes$action == "added" & changes$param %in% .llmr_chosen_limits)
}

.llmr_adjustments <- function(rows = .llmr_context()$changes) {
  if (is.null(rows)) return(NULL)
  if (length(rows)) return(dplyr::bind_rows(rows))
  tibble::tibble(param = character(), action = character(), declared = character(),
                 sent = character(), reason = character())
}

.llmr_param_notes <- new.env(parent = emptyenv())

.llmr_param_note <- function(provider, model, params, action, sent) {
  if (!length(params) || isTRUE(getOption("llmr.quiet"))) {
    return(invisible(NULL))
  }
  ids <- paste(provider, model, params, action, sep = "\r")
  show <- !duplicated(ids) & !vapply(ids, exists, logical(1), envir = .llmr_param_notes, inherits = FALSE)
  if (!any(show)) return(invisible(NULL))
  for (id in ids[show]) .llmr_param_notes[[id]] <- TRUE
  fields <- params[show]
  values <- sent[show]
  what <- switch(action,
    dropped = {
      fields[fields == "tools" & !is.na(values)] <- "duplicate tool definitions"
      paste("Dropped", paste(fields, collapse = ", "))
    },
    added = paste("Added", paste(fields, "=", values, collapse = ", ")),
    replaced = paste("Replaced", paste(fields, collapse = ", ")),
    routed = if ("responses" %in% values) "Using the Responses API"
             else "Using native structured output in place of the schema tool",
    fallback = "Using JSON object mode with local schema validation"
  )
  cli::cli_alert_info("{what} for {provider} model {model}.")
  invisible(NULL)
}

.llmr_hook_fields <- function(changes) {
  changes$param[changes$reason %in% c("request_modifier", "req_builder")]
}

# Describe settings without retaining message text, hooks or schema contents.
# Schema identities distinguish different fields even when the shapes agree.
.llmr_settings <- function(params, changes = NULL) {
  hook <- .llmr_hook_fields(changes)
  moved <- changes$action == "renamed" & changes$param %in% hook
  hook <- union(hook, changes$sent[moved])
  if (!is.list(params) || "body" %in% hook) return(NULL)
  if (is.list(params$generationConfig)) {
    params <- c(params[setdiff(names(params), "generationConfig")], params$generationConfig)
  }
  skip <- c("model", "messages", "contents", "input", "instructions", "system",
            "systemInstruction", "system_instruction", "prompt")
  fields <- setdiff(names(params), skip)
  fields <- fields[!.llm_private_field(fields)]
  settings <- list()
  for (field in fields) {
    value <- params[[field]]
    if (field %in% hook) {
      settings[[field]] <- .llmr_describe(field, value, hook = TRUE)
    } else if (field %in% c("thinking", "thinkingConfig", "output_config", "reasoning",
                            "text", "chat_template_kwargs") && is.list(value)) {
      for (key in names(value)) {
        path <- paste(field, key, sep = ".")
        if (.llm_private_field(path)) next
        settings[[path]] <- if (key == "format") paste0("schema ", .llmr_hash_body(value[[key]], digits = NA))
                            else .llmr_describe(path, value[[key]])
      }
    } else if (field %in% c("json_schema", "response_format", "responseSchema", "responseJsonSchema",
                            "response_schema", "response_json_schema", "tools", "tool_choice") &&
               is.list(value)) {
      settings[[field]] <- paste0("id ", .llmr_hash_body(value, digits = NA))
    } else {
      settings[[field]] <- .llmr_describe(field, value)
    }
  }
  if (length(settings)) settings[order(names(settings))] else list()
}
