# Translate tool calls and manage execution, approval and pause state.

#' Define a tool the model may call
#'
#' Describe an R function and its arguments for the model, then pass the tool
#' to [call_llm_tools()] to run it.
#'
#' @param fn The R function to make available to the model. Its arguments are
#'   matched to the model's by name, so use the same parameter names as in
#'   `parameters`.
#' @param name Start the name with a letter. Use letters, digits, `_` or `-`.
#' @param description One or two sentences telling the model what the tool does
#'   and when to use it. It is the only documentation the model sees, so write
#'   it for the model.
#' @param parameters Either a named list of JSON-Schema property definitions,
#'   e.g. `list(city = list(type = "string", description = "City name"))`, or a
#'   complete JSON-Schema object (a list with `type = "object"` and
#'   `properties`). A tool with no arguments may omit it.
#' @param required Character vector of required argument names. Defaults to all
#'   parameter names when `parameters` is a property list.
#' @return An object of class `llmr_tool`.
#' @examples
#' weather <- llm_tool(
#'   fn = function(city) paste0("22C and clear in ", city),
#'   name = "get_weather",
#'   description = "Current weather for a city.",
#'   parameters = list(city = list(type = "string", description = "City name"))
#' )
#' @seealso [call_llm_tools()], [tool_calls()]
#' @export
llm_tool <- function(fn, name, description, parameters = NULL, required = NULL) {
  stopifnot(is.function(fn),
            is.character(name), length(name) == 1L,
            grepl("^[A-Za-z][A-Za-z0-9_-]*$", name),
            is.character(description), length(description) == 1L)
  schema <- if (is.null(parameters)) {
    list(type = "object", properties = stats::setNames(list(), character(0)))
  } else if (!is.null(parameters$type) && !is.null(parameters$properties)) {
    parameters
  } else {
    list(
      type = "object",
      properties = parameters,
      required = as.list(required %||% names(parameters))
    )
  }
  structure(
    list(name = name, description = description, schema = schema, fn = fn),
    class = "llmr_tool"
  )
}

#' @export
print.llmr_tool <- function(x, ...) {
  args <- names(x$schema$properties %||% list())
  cat(sprintf("<llmr_tool %s(%s)>\n  %s\n", x$name,
              paste(args, collapse = ", "), x$description))
  invisible(x)
}

.llmr_tools_check <- function(tools) {
  if (inherits(tools, "llmr_tool")) tools <- list(tools)
  ok <- vapply(tools, inherits, logical(1), what = "llmr_tool")
  if (!length(tools) || !all(ok)) {
    stop("`tools` must be one or more llm_tool() objects.", call. = FALSE)
  }
  nm <- vapply(tools, `[[`, "", "name")
  if (anyDuplicated(nm)) stop("Tool names must be unique.", call. = FALSE)
  tools
}

.llmr_tools_openai <- function(tools) {
  lapply(tools, function(t) {
    list(type = "function",
         "function" = list(name = t$name, description = t$description,
                           parameters = t$schema))
  })
}

.llmr_tools_anthropic <- function(tools) {
  lapply(tools, function(t) {
    list(name = t$name, description = t$description, input_schema = t$schema)
  })
}

# The edit notice belongs only in the message to the model. A result
# check and the tool history both need the value the function returned.
.llmr_tool_message <- function(entry) {
  if (isTRUE(entry$edited)) paste0("The arguments were edited.\n", entry$result)
  else entry$result
}

# Each protocol supplies the declaration, calls, model turn and result turns.
# Only the call used for execution is decoded. The model turn stays intact.
.llmr_tool_protocols <- list(
  chat = list(
    declare = .llmr_tools_openai,
    calls = function(raw) {
      if (!length(raw[["choices"]])) return(list())
      calls <- raw[["choices"]][[1]][["message"]][["tool_calls"]]
      lapply(seq_along(calls), function(i) {
        tc <- calls[[i]]
        fn <- if (is.list(tc)) tc[["function"]]
        if (!is.list(fn)) stop("Expected a function object in the tool call.", call. = FALSE)
        .llmr_tool_call(tc[["id"]], fn[["name"]], fn[["arguments"]], i)
      })
    },
    turn = function(raw, tracked) {
      msg <- raw[["choices"]][[1]][["message"]]
      # Plain chat loops represent an absent text reply as an empty string.
      if (!tracked) msg[["content"]] <- msg[["content"]] %||% ""
      list(msg)
    },
    results = function(entries, raw) {
      lapply(entries, function(x)
        list(role = "tool", tool_call_id = x$id, content = .llmr_tool_message(x)))
    }
  ),
  responses = list(
    declare = function(tools) {
      lapply(tools, function(t) list(type = "function", name = t$name,
        description = t$description, parameters = t$schema, strict = FALSE))
    },
    calls = function(raw) {
      calls <- Filter(function(x) identical(x[["type"]], "function_call"), raw[["output"]])
      lapply(seq_along(calls), function(i) {
        tc <- calls[[i]]
        .llmr_tool_call(tc[["call_id"]], tc[["name"]], tc[["arguments"]], i)
      })
    },
    turn = function(raw, tracked) raw[["output"]],
    results = function(entries, raw) {
      lapply(entries, function(x)
        list(type = "function_call_output", call_id = x$id, output = .llmr_tool_message(x)))
    }
  ),
  anthropic = list(
    declare = .llmr_tools_anthropic,
    calls = function(raw) {
      calls <- Filter(function(x) identical(x[["type"]], "tool_use"), raw[["content"]])
      lapply(seq_along(calls), function(i) {
        tc <- calls[[i]]
        .llmr_tool_call(tc[["id"]], tc[["name"]], tc[["input"]], i, parsed = TRUE)
      })
    },
    turn = function(raw, tracked) list(list(role = "assistant", content = raw[["content"]])),
    results = function(entries, raw) {
      blocks <- lapply(entries, function(x)
        list(type = "tool_result", tool_use_id = x$id, content = .llmr_tool_message(x)))
      list(list(role = "user", content = blocks))
    }
  ),
  gemini = list(
    declare = function(tools) {
      defs <- lapply(tools, function(t) list(name = t$name,
        description = t$description, parametersJsonSchema = t$schema))
      list(list(functionDeclarations = defs))
    },
    calls = function(raw) {
      if (!length(raw[["candidates"]])) return(list())
      turn <- raw[["candidates"]][[1]][["content"]]
      if (!is.list(turn)) return(list())
      calls <- Filter(function(p) !is.null(p[["functionCall"]]), turn[["parts"]])
      lapply(seq_along(calls), function(i) {
        tc <- calls[[i]][["functionCall"]]
        .llmr_tool_call(tc[["id"]], tc[["name"]], tc[["args"]], i, parsed = TRUE)
      })
    },
    turn = function(raw, tracked) {
      msg <- raw[["candidates"]][[1]][["content"]]
      if (is.null(msg[["role"]])) msg[["role"]] <- "model"
      list(msg)
    },
    results = function(entries, raw) {
      parts <- raw[["candidates"]][[1]][["content"]][["parts"]]
      calls <- Filter(function(p) !is.null(p[["functionCall"]]), parts)
      parts <- lapply(seq_along(entries), function(i) {
        x <- entries[[i]]
        reply <- list(name = x$name, response = list(output = .llmr_tool_message(x)))
        reply$id <- calls[[i]][["functionCall"]][["id"]]
        list(functionResponse = reply)
      })
      list(list(role = "user", parts = parts))
    }
  )
)

#' Extract tool calls from a response
#'
#' @param x An [llmr_response] object.
#' @return A list of calls. Each has an `id`, a `name` and a list of
#'   `arguments`. `arguments_raw` holds the original JSON text, or `NA` for
#'   parsed arguments. `arguments_ok` is false for invalid arguments and
#'   numbers that lose precision. In the latter case, `precision_loss` is
#'   true and `arguments_raw` includes the original numeric literal.
#'   The function returns an empty list when the model requested no tools.
#' @seealso [call_llm_tools()], [llm_tool()]
#' @export
tool_calls <- function(x) {
  if (!inherits(x, "llmr_response")) return(list())
  raw <- x$raw
  if (length(raw[["choices"]])) return(.llmr_tool_protocols$chat$calls(raw))
  if (is.list(raw[["output"]])) return(.llmr_tool_protocols$responses$calls(raw))
  if (is.list(raw[["content"]])) return(.llmr_tool_protocols$anthropic$calls(raw))
  .llmr_tool_protocols$gemini$calls(raw)
}

# JSON arrays have no names, even when empty. An empty object has
# character(0) names. Only an object can supply named R arguments.
.llmr_tool_call <- function(id, name, args, i, parsed = FALSE) {
  if (!is.null(name) && !rlang::is_string(name))
    stop("Expected a single tool name.", call. = FALSE)
  if (parsed) {
    ok <- is.null(args) || (is.list(args) && !is.null(names(args)))
    args <- args %||% list()
    raw <- NA_character_
  } else {
    parsed_args <- .llmr_parse_tool_arguments(args)
    args <- parsed_args$arguments
    ok <- parsed_args$ok
    raw <- parsed_args$raw
  }
  call <- list(id = id %||% paste0("call_", i), name = name %||% "",
               arguments = args, arguments_raw = raw, arguments_ok = ok)
  if (.llmr_has_literal(args)) {
    call$arguments_ok <- FALSE
    call$precision_loss <- TRUE
    if (is.na(raw)) call$arguments_raw <- as.character(jsonlite::toJSON(
      args, auto_unbox = TRUE, null = "null", digits = 17, json_verbatim = TRUE))
    call$arguments <- list()
  }
  call
}

.llmr_has_literal <- function(x) {
  if (is.list(x)) return(any(vapply(x, .llmr_has_literal, TRUE)))
  isTRUE(attr(x, "llmr_literal", exact = TRUE))
}

# A large integer can round during parsing, before the tool sees it.
# Walk the parsed numbers in source order, skipping quoted strings. Keep
# only the literals that lose digits as verbatim JSON in the model turn.
.llmr_keep_numbers <- function(text, value) {
  if (!grepl("[0-9.]{16}|[0-9][eE][+-]?[0-9]", text)) return(value)
  pattern <- r'("([^"\\]++|\\.)*+"(*SKIP)(*F)|-?[0-9]+(?:\.[0-9]+)?(?:[eE][+-]?[0-9]+)?)'
  literals <- regmatches(text, gregexpr(pattern, text, perl = TRUE))[[1L]]
  i <- 0L
  visit <- function(x) {
    if (is.list(x)) return(lapply(x, visit))
    if (!is.numeric(x)) return(x)
    i <<- i + 1L
    token <- literals[[i]]
    if (nchar(token) < 16L && !grepl("[eE]", token)) return(x)
    # Compare the significant decimal digits at the supplied precision.
    parts <- strsplit(token, "[eE]")[[1L]]
    digits <- sub("^0+", "", gsub("[-.]", "", parts[1L]))
    if (!nzchar(digits)) return(x)
    exponent <- if (length(parts) == 2L) as.numeric(parts[2L]) else 0
    fraction <- if (grepl(".", parts[1L], fixed = TRUE)) nchar(sub(".*[.]", "", parts[1L])) else 0
    power <- exponent - fraction + nchar(digits) - 1L
    digits <- sub("0+$", "", digits)
    if (is.finite(x) && x != 0) {
      zeros <- power + 1 - nchar(digits)
      if (zeros >= 0 && power <= 308) {
        # Compare all integer digits, including zeros written as an exponent.
        if (sprintf("%.0f", abs(x)) == paste0(digits, strrep("0", zeros))) return(x)
      } else if (nchar(digits) <= 17L) {
        printed <- strsplit(sprintf("%.*e", nchar(digits) - 1L, abs(x)), "e")[[1L]]
        if (gsub("[^0-9]", "", printed[1L]) == digits && as.numeric(printed[2L]) == power)
          return(x)
      }
    }
    structure(token, class = "json", llmr_literal = TRUE)
  }
  visit(value)
}

# Parse OpenAI-compatible tool arguments. Absent, empty, or `null` text means
# no arguments, which tools without parameters depend on. Text that does not
# parse to a JSON object is kept as sent and flagged, so that no caller runs the
# tool with its defaults in place of the arguments the model meant to send.
.llmr_parse_tool_arguments <- function(raw) {
  none <- structure(list(), names = character(0))
  if (is.null(raw)) return(list(arguments = none, raw = NA_character_, ok = TRUE))
  if (is.list(raw))
    return(list(arguments = raw, raw = NA_character_, ok = !is.null(names(raw))))
  if (!is.character(raw) || length(raw) != 1L || is.na(raw)) {
    return(list(arguments = none, raw = paste(format(raw), collapse = " "), ok = FALSE))
  }
  if (!nzchar(trimws(raw)) || identical(trimws(raw), "null")) {
    return(list(arguments = none, raw = raw, ok = TRUE))
  }
  args <- tryCatch(jsonlite::parse_json(raw, simplifyVector = FALSE),
                   error = function(e) NULL)
  is_object <- is.list(args) && !is.null(names(args))
  if (!is_object) return(list(arguments = none, raw = raw, ok = FALSE))
  list(arguments = .llmr_keep_numbers(raw, args), raw = raw, ok = TRUE)
}

# The tool result sent back instead of running a call, or NULL when the call
# may run: a reply cut off by the output-token limit may hold a partial call,
# and arguments that did not parse would leave the tool to its defaults.
.llmr_tool_refusal <- function(call, truncated) {
  if (isTRUE(truncated)) {
    return(paste0("ERROR: the reply was cut off by the output-token limit while ",
                  "this tool call was being written, so the tool was not run. ",
                  "Call it again with complete arguments."))
  }
  if (isTRUE(call$precision_loss)) {
    return("ERROR: R cannot represent a number in these arguments exactly. The tool was not run. Send the number as a string.")
  }
  if (!isTRUE(call$arguments_ok %||% TRUE)) {
    return(paste0("ERROR: the arguments for this tool call are not valid JSON, ",
                  "so the tool was not run. Received: ",
                  substr(call$arguments_raw %||% "", 1L, 500L)))
  }
  NULL
}

# Return an error to the model so it can correct the arguments.
.llmr_run_tool <- function(tool, arguments) {
  res <- tryCatch(
    do.call(tool$fn, arguments),
    error = function(e) paste0("ERROR: ", conditionMessage(e))
  )
  if (is.character(res) && length(res) == 1L) return(as.character(res))
  tryCatch(
    as.character(jsonlite::toJSON(res, auto_unbox = TRUE, null = "null", digits = 17)),
    error = function(e) paste(utils::capture.output(print(res)), collapse = "\n")
  )
}

#' Call a model and run the tools it requests
#'
#' This function supports OpenAI chat and compatible services, OpenAI Responses,
#' Anthropic and Gemini. It sends an error result for an unknown or failed tool
#' and skips calls with invalid arguments or arguments that lose numeric
#' precision in R. It also skips all calls in a truncated reply. Skipped calls
#' receive error results and do not invoke `on_tool_call`.
#'
#' @param config An [llm_config()] for a generative model.
#' @param messages Messages as in [call_llm()]. The function ignores them when
#'   resuming from `state`.
#' @param tools One [llm_tool()] or a list of them.
#' @param max_rounds Maximum number of model turns, including turns before a
#'   pause. At the limit, the function finishes the last turn's tools, warns
#'   and returns the last reply.
#' @param max_tool_calls Limit on calls with usable arguments, including
#'   denials and failures. The next such call raises `llmr_tool_limit`.
#' @param verbose Print tool invocations.
#' @param tries,wait_seconds Retry settings for [call_llm_robust()].
#' @param on_tool_call A function of `call` and `loop`. It receives `NULL`
#'   before each model request and a call from [tool_calls()] before each
#'   tool. `loop` gives the round, totals below and elapsed `seconds`.
#'   Return `NULL` to proceed or `list(action = "pause")` to pause.
#'   For a tool, return `list(action = "deny", message = "Denied")` to deny the
#'   call or `list(action = "edit", arguments = list(...))` to replace its
#'   arguments. The tool result sent to the model starts with
#'   "The arguments were edited." Errors in `on_tool_call` stop the loop.
#'   To record work as it finishes, set the
#'   function's `on_record` attribute to a function of `round = NULL, tool = NULL`.
#'   It receives one completed round or one tool result before the loop continues.
#' @param state Pass the whole saved `tool_loop$state` back with the
#'   same configuration and tools. Its contents are private. `on_tool_call`
#'   runs again at the paused call if you supply it on resume.
#' @return An [llmr_response] with `messages`, `tool_history` and
#'   `tool_loop` as fields and attributes. `messages` holds the conversation
#'   through the tool results. `tool_history` has columns `round`, `name`,
#'   `arguments` (JSON text) and `result`. [tokens()] covers the last turn.
#'   `tool_loop` counts `model_calls` and `tool_calls`. It sums reported
#'   tokens in `sent` and `rec` and counts turns missing either number in
#'   `n_unknown_usage`.
#'
#'   With `on_tool_call` or `state`, `tool_loop` also gives the `round` and
#'   elapsed `seconds` since the loop began, including time spent paused.
#'   Its `status` is `"done"` when the model requests no tools, `"limit"`
#'   when the loop reaches `max_rounds` with more work to do, or `"paused"`
#'   when the hook pauses it. Only a pause returns `state`.
#'
#'   With `on_tool_call` or `state`, each `tool_loop$history` entry holds
#'   `round`, `id`, `name`, `arguments`, `arguments_raw` for invalid arguments,
#'   `result`, `status` and `edited`.
#'   A status of `NA` means no denial, refusal or interruption. Check
#'   `result` for tool errors. Each item in `tool_loop$records` includes
#'   the model request and its [llm_response_record()] row in `record`.
#'   If the function cannot build that row, it warns and sets `record_error`.
#'   With `on_tool_call` or `state`, a failed model round includes
#'   `tool_loop` on the error condition. Errors from your hook pass through unchanged.
#' @examples
#' \dontrun{
#' cfg <- llm_config("groq", "openai/gpt-oss-20b")
#' roll <- llm_tool(function() sample.int(6, 1), "roll", "Roll one die.")
#' ask <- function(call, loop) {
#'   if (!is.null(call) && readline(paste("Run", call$name, "(y/n)? ")) != "y")
#'     return(list(action = "deny", message = "Permission denied."))
#'   NULL
#' }
#' call_llm_tools(cfg, "Roll a die.", roll, on_tool_call = ask)
#'
#' pause <- function(call, loop) if (!is.null(call)) list(action = "pause")
#' r <- call_llm_tools(cfg, "Roll a die.", roll, on_tool_call = pause)
#' if (r$tool_loop$status == "paused") {
#'   saveRDS(r$tool_loop$state, "turn.rds")
#'   call_llm_tools(cfg, NULL, roll, on_tool_call = ask, state = readRDS("turn.rds"))
#' }
#' }
#' @seealso [llm_tool()], [tool_calls()]
#' @export
call_llm_tools <- function(config, messages, tools,
                           max_rounds = 8L,
                           max_tool_calls = Inf,
                           verbose = FALSE,
                           tries = 3L,
                           wait_seconds = 2,
                           on_tool_call = NULL,
                           state = NULL) {
  stopifnot(inherits(config, "llm_config"),
            is.null(on_tool_call) || is.function(on_tool_call))
  tools <- unname(.llmr_tools_check(tools))
  tool_index <- stats::setNames(tools, vapply(tools, `[[`, "", "name"))
  tracked <- !is.null(on_tool_call) || !is.null(state)

  # Tool presence can determine the route. The route determines the
  # format of the tool declarations.
  cfg <- .llmr_local_config(config)
  cfg$model_params$tools <- tools
  route <- .llmr_adapt(cfg, route_only = TRUE)
  if (is.list(state) && !identical(route, state$route)) {
    attr(cfg, "tool_route") <- state$route
    route <- .llmr_adapt(cfg, route_only = TRUE)
  }
  protocol <- .llmr_tool_protocols[[route]]
  if (is.null(protocol)) stop("Tools require a generative model.", call. = FALSE)
  cfg$model_params$tools <- protocol$declare(tools)

  if (is.null(state)) {
    convo <- .normalize_messages(messages)
    # A pause must survive a moved or changed attachment.
    for (i in seq_along(convo)) {
      if (!is.list(convo[[i]]$content)) next
      convo[[i]]$content <- lapply(convo[[i]]$content, function(part) {
        if (!identical(part$type, "file") || is.null(part$path)) return(part)
        list(type = "file", filename = basename(part$path), source = .process_file_content(part),
             attached = part$path)
      })
    }
    pending <- list()
    resp <- NULL
    loop <- list(model_calls = 0L, sent = NA_integer_, rec = NA_integer_,
                 tool_calls = 0L, n_unknown_usage = 0L, round = 0L,
                 seconds = 0, records = list(), history = list())
  } else {
    if (!is.list(state) || !identical(state$version, 1L) ||
        !is.list(state$loop) || !length(state$messages))
      stop("Invalid tool loop state or unsupported version.", call. = FALSE)
    if (!identical(state$route, route) ||
        !is.null(state$tools) && !identical(state$tools, cfg$model_params$tools))
      stop("Use the same tool protocol and declarations to resume.", call. = FALSE)
    if (missing(max_rounds)) max_rounds <- state$max_rounds
    if (missing(max_tool_calls)) max_tool_calls <- state$max_tool_calls
    if (missing(tries)) tries <- state$tries
    if (missing(wait_seconds)) wait_seconds <- state$wait_seconds
    convo <- state$messages
    pending <- state$pending
    resp <- state$response
    first_result <- state$first_result
    loop <- state$loop
  }
  if (length(max_rounds) != 1L || !is.finite(max_rounds) ||
      max_rounds < 1 || max_rounds != floor(max_rounds))
    stop("`max_rounds` must be a positive whole number.", call. = FALSE)

  # Keep automatic additions to the initial messages independent of tool output.
  attr(cfg, "tool_prefix") <- state$prefix %||% length(convo)
  start <- state$started_at %||% (Sys.time() - loop$seconds)
  on_record <- attr(on_tool_call, "on_record", exact = TRUE)
  elapsed <- function() as.numeric(difftime(Sys.time(), start, units = "secs"))
  consult <- function(call) {
    if (is.null(on_tool_call)) return(NULL)
    loop$seconds <- elapsed()
    if (loop$model_calls == 0L) loop$sent <- loop$rec <- 0L
    choice <- on_tool_call(call, loop)
    if (is.null(choice)) return(NULL)
    action <- if (is.list(choice)) choice[["action"]]
    if (identical(action, "pause")) return(choice)
    if (!is.null(call)) {
      if (identical(action, "deny") && rlang::is_string(choice[["message"]])) return(choice)
      if (identical(action, "edit") && is.list(choice[["arguments"]])) return(choice)
    }
    stop("Invalid decision from `on_tool_call`.", call. = FALSE)
  }

  finish <- function(status) {
    info <- loop[c("model_calls", "sent", "rec", "tool_calls", "n_unknown_usage")]
    if (tracked) {
      loop$seconds <- elapsed()
      info <- loop
      info$status <- status
      if (status == "paused") {
        info$state <- list(version = 1L, route = route, tools = cfg$model_params$tools,
          prefix = attr(cfg, "tool_prefix"), messages = convo, pending = pending,
          response = resp, loop = loop, started_at = start,
          first_result = if (length(pending)) first_result,
          max_rounds = max_rounds, max_tool_calls = max_tool_calls,
          tries = tries, wait_seconds = wait_seconds)
      }
    }
    out <- resp %||% new_llmr_response(NA_character_, cfg$provider, cfg$model,
                                      adjustments = NULL)
    # Show completed results at a pause. The saved state keeps them separate
    # so the continuation can send all results together.
    if (status == "paused" && length(pending) && length(loop$history) >= first_result) {
      entries <- loop$history[first_result:length(loop$history)]
      convo <- c(convo, protocol$results(entries, resp$raw))
    }
    out$messages <- attr(out, "messages") <- convo
    out$tool_history <- attr(out, "tool_history") <- .llmr_tool_history(loop$history)
    out$tool_loop <- attr(out, "tool_loop") <- info
    out
  }

  repeat {
    # A pause in a multi-call turn leaves its results in history until
    # every call has an answer. Resume that turn without polling the model.
    if (!length(pending)) {
      if (loop$model_calls >= max_rounds) {
        warning("call_llm_tools() reached max_rounds = ", max_rounds,
                " with tool calls still pending; returning the last response.",
                call. = FALSE)
        return(finish("limit"))
      }
      loop$round <- loop$model_calls + 1L
      if (!is.null(consult(NULL))) return(finish("paused"))
      turn <- .llmr_tool_round(cfg, convo, loop, tries, wait_seconds, tracked, on_record)
      resp <- turn$response
      loop <- turn$loop
      pending <- tryCatch(protocol$calls(resp$raw), error = function(e) {
        if (tracked) e$tool_loop <- loop
        stop(e)
      })
      if (!length(pending)) return(finish("done"))
      convo <- c(convo, protocol$turn(resp$raw, tracked))
      first_result <- length(loop$history) + 1L
    }

    while (length(pending)) {
      step <- .llmr_tool_step(pending[[1L]], is_truncated(resp), loop, tool_index,
                              max_tool_calls, consult, tracked, verbose, on_record)
      if (is.null(step)) return(finish("paused"))
      loop <- step
      pending <- pending[-1L]
    }
    results <- loop$history[first_result:length(loop$history)]
    convo <- c(convo, protocol$results(results, resp$raw))
  }
}

# A failed round still contributes a record to a tracked run.
.llmr_tool_round <- function(cfg, convo, loop, tries, wait_seconds, tracked, on_record) {
  started <- Sys.time()
  resp <- tryCatch(call_llm_robust(cfg, convo, tries = tries,
    wait_seconds = wait_seconds, verbose = FALSE), error = identity, interrupt = identity)
  failed <- inherits(resp, "condition")
  if (failed && !tracked) stop(resp)
  u <- tokens(resp)
  sent <- .llmr_integer_count(u[["sent"]])
  rec <- .llmr_integer_count(u[["rec"]])
  loop$model_calls <- loop$round
  if (!is.na(sent)) loop$sent <- .add0(loop$sent) + sent
  if (!is.na(rec)) loop$rec <- .add0(loop$rec) + rec
  loop$n_unknown_usage <- loop$n_unknown_usage + .usage_unknown(sent, rec)
  if (tracked) {
    ended <- Sys.time()
    row <- tryCatch(llm_response_record(resp, config = cfg, started_at = started, ended_at = ended),
                    error = identity)
    record_error <- NULL
    if (inherits(row, "error")) {
      record_error <- conditionMessage(row)
      row <- NULL
    }
    item <- list(round = loop$round, record = row, record_error = record_error,
      request = convo, tools = cfg$model_params$tools,
      started_at = started, ended_at = ended, usage = u,
      adjustments = resp$adjustments, error_class = if (failed) class(resp)[1L])
    loop$records[[length(loop$records) + 1L]] <- item
    if (!is.null(on_record)) on_record(round = item)
    if (!is.null(record_error))
      warning("Could not record the model call. ", record_error, call. = FALSE)
    if (failed) {
      resp$tool_loop <- loop
      stop(resp)
    }
  }
  list(response = resp, loop = loop)
}

# A refusal bypasses approval and the call limit. Only a pause leaves
# this call pending without an entry in the history.
.llmr_tool_step <- function(cl, truncated, loop, tool_index, max_tool_calls,
                            consult, tracked, verbose, on_record) {
  result <- .llmr_tool_refusal(cl, truncated)
  status <- NA_character_
  edited <- FALSE
  if (!is.null(result)) {
    status <- "refused"
    if (verbose) message(sprintf("[tool] %s not run: %s", cl$name, result))
  } else {
    if (loop$tool_calls + 1L > max_tool_calls) {
      stop(structure(
        class = c("llmr_tool_limit", "error", "condition"),
        list(message = sprintf(
          "call_llm_tools() would exceed max_tool_calls = %s; stopping rather than continuing to spend.",
          format(max_tool_calls)), call = NULL, tool_loop = if (tracked) loop)))
    }
    choice <- consult(cl)
    if (identical(choice$action, "pause")) return(NULL)
    loop$tool_calls <- loop$tool_calls + 1L
    if (identical(choice$action, "deny")) {
      status <- "denied"
      result <- choice$message
    } else {
      edited <- identical(choice$action, "edit")
      if (edited) cl$arguments <- choice$arguments
      tool <- tool_index[[cl$name]]
      if (verbose) message(sprintf("[tool] %s(%s)", cl$name,
        jsonlite::toJSON(cl$arguments, auto_unbox = TRUE, digits = 17)))
      result <- if (is.null(tool)) paste0("ERROR: unknown tool '", cl$name, "'")
                else tryCatch(.llmr_run_tool(tool, cl$arguments), interrupt = identity)
      if (inherits(result, "interrupt")) status <- "interrupted"
    }
  }
  entry <- list(round = loop$round, id = cl$id, name = cl$name, arguments = cl$arguments,
    arguments_raw = if (!isTRUE(cl$arguments_ok)) cl$arguments_raw,
    result = if (inherits(result, "interrupt")) NA_character_ else result,
    status = status, edited = edited)
  loop$history[[length(loop$history) + 1L]] <- entry
  if (!is.null(on_record)) on_record(tool = entry)
  if (inherits(result, "interrupt")) stop(result)
  loop
}

.llmr_tool_history <- function(history) {
  tibble::tibble(
    round = vapply(history, function(h) as.integer(h$round), integer(1)),
    name = vapply(history, function(h) as.character(h$name), character(1)),
    arguments = vapply(history, function(h)
      h$arguments_raw %||%
        as.character(jsonlite::toJSON(h$arguments, auto_unbox = TRUE, null = "null", digits = 17)),
      character(1)),
    result = vapply(history, function(h) as.character(h$result), character(1))
  )
}
