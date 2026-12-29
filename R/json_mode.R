# Build structured requests and extract typed fields from JSON replies.

.auto_fields_from_schema <- function(schema) {
  if (is.null(schema) || !is.list(schema)) return(character(0))
  props <- schema$properties
  if (is.null(props) || !length(props)) return(character(0))
  nm <- names(props)
  if (is.null(nm)) return(character(0))
  nm
}

.llmr_schema_description <- "Return a JSON object that validates against the given schema."

#' Request structured output
#'
#' @param config An [llm_config()] object.
#' @param schema A JSON Schema as an R list. With `NULL`, LLMR requests
#'   JSON on compatible services and leaves Anthropic unchanged.
#' @param name The name of the schema or schema tool.
#' @param strict Set this to `FALSE` to skip strict mode on OpenAI-compatible
#'   services. Strict mode fills in missing `additionalProperties` and
#'   `required` fields on objects. A direct `json_schema` uses the same rules.
#' @return A copy of `config` with structured output enabled.
#'
#' @details
#' OpenAI uses `response_format` on Chat Completions and `text.format` on
#' Responses. Unlisted providers use the OpenAI schema format. On services
#' with JSON object mode only, describe the fields in the message and
#' validate the reply locally. LLMR adds a sentence asking for JSON when
#' JSON object mode requires it and the messages omit the word JSON.
#'
#' LLMR sends `output_config.format` on Claude Opus and Sonnet from
#' version 5.5 and Fable and Mythos from 5.1. Manual thinking on Claude
#' 4.5 and later also selects this format. LLMR sets `additionalProperties`
#' to false on each object and rejects recursive schemas. On other Claude
#' models such as Haiku 5.5, LLMR requests a schema tool. An explicit
#' tool choice takes precedence.
#'
#' Gemini uses `responseJsonSchema` with the JSON media type. Set
#' `gemini_enable_response_schema = FALSE` to request just the media type.
#'
#' @seealso [disable_structured_output()], [llm_parse_structured()],
#'   [llm_parse_structured_col()], [llm_mutate_structured()],
#'   [llm_mutate_tags()]
#' @export
enable_structured_output <- function(config,
                              schema = NULL,
                                     name = "llmr_schema",
                              strict = TRUE) {
  stopifnot(inherits(config, "llm_config"))

  if (!is.null(config$model_params$llmr_schema_tool) && !is.null(schema))
    config <- disable_structured_output(config)
  mp <- config$model_params %||% list()
  prov <- config$provider
  mode <- .llmr_provider(prov)$structured

  if (mode %in% c("json_schema", "json_object")) {
    if (is.null(schema)) {
      mp$response_format <- list(type = "json_object")
    } else if (mode == "json_schema") {
      # Validate locally against the user's original schema.
      sent_schema <- if (isTRUE(strict)) .strict_harden(schema) else schema
      mp$response_format <- list(
        type = "json_schema",
        json_schema = list(
          name   = as.character(name %||% "llmr_schema"),
          schema = sent_schema,
          strict = isTRUE(strict)
        )
      )
      if (!isTRUE(config$no_change)) mp$json_schema <- schema
    } else {
      mp$response_format <- list(type = "json_object")
      if (!isTRUE(config$no_change)) mp$json_schema <- schema
    }
  } else if (mode == "tool") {
    if (!is.null(schema)) {
      tool <- list(
        name         = as.character(name %||% "llmr_schema"),
        description  = .llmr_schema_description,
        input_schema = schema
      )
      if (any(vapply(mp$tools, function(t) identical(t$name, tool$name), TRUE))) {
        stop("Choose a schema name distinct from the other tools.", call. = FALSE)
      }
      mp$tools <- append(mp$tools %||% list(), list(tool))
      if (is.null(mp$tool_choice)) mp$tool_choice <- list(type = "tool", name = tool$name)
      if (!isTRUE(config$no_change)) mp$json_schema <- schema
      # Remember which tool is ours so disable_structured_output() can remove
      # it even when a custom `name` was used.
      mp$llmr_schema_tool <- tool$name
    }
  } else if (mode == "responseJsonSchema") {
    mp$response_mime_type <- "application/json"
    if (!is.null(schema) && !isFALSE(mp$gemini_enable_response_schema)) {
      # responseJsonSchema takes standard JSON Schema (Gemini 2.5+). Set
      # gemini_enable_response_schema = FALSE on the config to skip it.
      mp$response_json_schema <- schema
      if (!isTRUE(config$no_change)) mp$json_schema <- schema
    }
  }

  config$model_params <- mp
  config
}

# Some providers reject JSON object mode unless the messages mention JSON.
.llmr_json_object_instruction <- "Return only a valid JSON object. Do not include prose, Markdown, or code fences."

.ensure_json_object_instruction <- function(messages, record = TRUE, prefix = NULL) {
  text_of <- function(m) {
    ct <- m$content
    if (is.character(ct)) return(paste(ct, collapse = " "))
    if (is.list(ct)) return(paste(vapply(ct, function(p)
      if (!is.null(p$text)) as.character(p$text) else "", character(1)),
      collapse = " "))
    ""
  }
  initial <- if (is.null(prefix)) messages else head(messages, prefix)
  if (any(vapply(initial, function(m) grepl("\\bjson\\b", text_of(m), ignore.case = TRUE),
                 logical(1)))) {
    return(messages)
  }
  if (record) .llmr_adjust("messages", "added", NULL, NULL, "JSON object mode requires a reference to JSON")
  c(list(list(role = "system", content = .llmr_json_object_instruction)), messages)
}

#' Remove structured output settings
#'
#' The function clears `response_format`, `json_schema` and the Gemini
#' response schema and media type settings. It removes the schema tool that
#' [enable_structured_output()] added and any forced choice of that tool.
#' It keeps the other tools.
#' @param config An [llm_config()] object.
#' @return A copy of `config` with those settings removed.
#' @seealso [enable_structured_output()]
#' @export
disable_structured_output <- function(config) {
  stopifnot(inherits(config, "llm_config"))
  mp <- config$model_params %||% list()

  mp$response_format <- NULL
  mp$json_schema <- NULL

  mp$response_mime_type <- NULL
  mp$response_schema <- NULL
  mp$response_json_schema <- NULL

  ours <- mp$llmr_schema_tool
  if (is.null(ours)) {
    config$model_params <- mp
    return(config)
  }
  if (!is.null(mp$tools) && length(mp$tools)) {
    keep <- vapply(mp$tools, function(t) {
      nm <- t$name %||% ""
      !identical(nm, ours)
    }, logical(1))
    mp$tools <- mp$tools[keep]
    if (!length(mp$tools)) mp$tools <- NULL
  }
  if (!is.null(mp$tool_choice) && identical(mp$tool_choice$type, "tool") &&
      identical(mp$tool_choice$name %||% "", ours)) {
    mp$tool_choice <- NULL
  }
  mp$llmr_schema_tool <- NULL

  config$model_params <- mp
  config
}

# Complete object schemas without changing explicit required fields. Claude
# accepts optional properties but requires every object to be closed.
.strict_harden <- function(s, d = NULL, anthropic = FALSE) {
  added <- character()
  walk <- function(node, refs = character()) {
    if (!is.list(node)) return(node)
    ref <- node[["$ref"]]
    if (anthropic && !is.null(ref) && startsWith(ref, "#")) {
      if (ref == "#" || ref %in% refs)
        stop("Claude structured output requires a nonrecursive schema.", call. = FALSE)
      target <- .extract_path(s, substring(ref, 2L))
      if (!is.null(target)) walk(target, c(refs, ref))
    }
    if ("object" %in% node$type || !is.null(node$properties)) {
      if (is.null(node$additionalProperties) || anthropic && !isFALSE(node$additionalProperties)) {
        node$additionalProperties <- FALSE
        added <<- union(added, "additionalProperties")
      }
      if (!anthropic && is.null(node$required) && length(node$properties)) {
        node$required <- as.list(names(node$properties))
        added <<- union(added, "required")
      }
    }
    for (key in intersect(names(node), c("properties", "$defs", "definitions", "anyOf", "oneOf", "allOf"))) {
      node[[key]] <- lapply(node[[key]], walk, refs = refs)
    }
    if (!is.null(node$items)) node$items <- walk(node$items, refs)
    node
  }
  result <- walk(s)
  if (!is.null(d)) for (key in added) {
    value <- if (key == "required") "all properties" else FALSE
    d$add(paste0("json_schema.", key), value, "Complete the output schema")
  }
  result
}

.coerce_int_to_double <- function(x) {
  if (is.integer(x)) return(as.numeric(x))
  if (is.list(x)) return(lapply(x, .coerce_int_to_double))
  x
}

.strip_code_fences <- function(s) {
  s <- trimws(s)
  if (grepl("^```", s) && grepl("```\n?$|```\r?$|```\r\n?$", s)) {
    s <- sub("^```[a-zA-Z0-9_-]*\\s*\\n?", "", s)
    s <- sub("\\n?```\\s*$", "", s)
  }
  s
}

.largest_balanced_segment <- function(s) {
  # Ignore brackets in quoted JSON strings. Quotes in surrounding prose do not count.
  chars <- strsplit(s, "", fixed = TRUE)[[1]]
  n <- length(chars)
  if (!n) return(NULL)
  best_start <- NA_integer_; best_end <- NA_integer_; best_len <- -1L
  for (br in list(c("{", "}"), c("[", "]"))) {
    open <- br[1]; close <- br[2]
    depth <- 0L; start <- NA_integer_
    in_str <- FALSE; esc <- FALSE
    for (i in seq_len(n)) {
      ch <- chars[i]
      if (in_str) {
        if (esc) esc <- FALSE
        else if (ch == "\\") esc <- TRUE
        else if (ch == "\"") in_str <- FALSE
        next
      }
      if (ch == "\"" && depth > 0L) { in_str <- TRUE; next }
      if (ch == open) {
        if (depth == 0L) start <- i
        depth <- depth + 1L
      } else if (ch == close && depth > 0L) {
        depth <- depth - 1L
        if (depth == 0L && !is.na(start)) {
          clen <- i - start + 1L
          if (clen > best_len) { best_start <- start; best_end <- i; best_len <- clen }
          start <- NA_integer_
        }
      }
    }
  }
  if (is.na(best_start)) return(NULL)
  substr(s, best_start, best_end)
}

#' Parse a model's JSON reply
#'
#' The function removes surrounding Markdown code fences and tries to parse
#' the text as JSON. If that yields no list, it tries the largest section
#' enclosed in matching braces \{...\} or brackets \[...\].
#'
#' @param x A character string or an [llmr_response]. The function uses the
#'   first element of a character vector.
#' @param strict_only Set to `TRUE` to parse only the full text after removing
#'   code fences.
#' @param simplify Passed as `simplifyVector` to [jsonlite::fromJSON()].
#'   Leave this `FALSE` to keep JSON arrays as lists.
#' @return A list with integer values converted to doubles, or `NULL` if
#'   parsing fails or yields a value that is not a list.
#'
#' @examples
#' llm_parse_structured('{"score": 5, "label": "good"}')
#'
#' @seealso [llm_parse_structured_col()], [llm_fn_structured()],
#'   [llm_mutate_structured()], [llm_parse_tags()]
#' @export
llm_parse_structured <- function(x, strict_only = FALSE, simplify = FALSE) {
  if (inherits(x, "llmr_response")) x <- x$text %||% ""
  if (!is.character(x) || length(x) == 0) return(NULL)
  s <- as.character(x[[1]])
  if (is.na(s) || !nzchar(s)) return(NULL)

  s0 <- .strip_code_fences(s)
  parse <- function(text) {
    value <- tryCatch(jsonlite::fromJSON(text, simplifyVector = simplify), error = function(e) NULL)
    if (is.list(value)) .coerce_int_to_double(value)
  }
  out <- parse(s0)
  if (!is.null(out) || isTRUE(strict_only)) return(out)
  seg <- .largest_balanced_segment(s0)
  if (!is.null(seg)) parse(seg)
}

.extract_path <- function(obj, path) {
  if (is.null(obj)) return(NULL)
  if (!nzchar(path)) return(NULL)

  # JSON Pointer: /a/b/0/c
  if (substr(path, 1, 1) == "/") {
    parts <- strsplit(substr(path, 2, nchar(path)), "/", fixed = TRUE)[[1]]
    cur <- obj
    for (p in parts) {
      if (identical(p, "")) next
      idx <- suppressWarnings(as.integer(p))
      if (!is.na(idx)) {
        idx <- idx + 1L # JSON pointer uses 0-based
        if (is.list(cur) && length(cur) >= idx) {
          cur <- cur[[idx]]
        } else return(NULL)
      } else {
        if (is.list(cur) && (p %in% names(cur))) {
          cur <- cur[[p]]
        } else return(NULL)
      }
    }
    return(cur)
  }

  # Dot/bracket path: a.b[0].c
  tokens <- strsplit(path, "\\.", fixed = FALSE)[[1]]
  cur <- obj
  for (tok in tokens) {
    m <- regmatches(tok, regexec("^(.*?)\\[(\\d+)\\]$", tok))[[1]]
    if (length(m) == 3L) {
      key <- m[2]; idx <- as.integer(m[3]) + 1L
      if (!is.null(key) && nzchar(key)) {
        if (!(is.list(cur) && (key %in% names(cur)))) return(NULL)
        cur <- cur[[key]]
      }
      if (!is.list(cur) || length(cur) < idx) return(NULL)
      cur <- cur[[idx]]
    } else {
      if (!(is.list(cur) && (tok %in% names(cur)))) return(NULL)
      cur <- cur[[tok]]
    }
  }
  cur
}

#' Parse structured fields from a column into typed vectors
#'
#' Extracts fields from a column of JSON strings or lists and adds them as
#' columns. It also adds `structured_ok` (logical) and `structured_data`
#' (list).
#'
#' Nested fields can use dot/bracket paths (e.g., \code{a.b[0].c}) or JSON
#' Pointer (\code{/a/b/0/c}).
#'
#' @param .data A data frame or tibble.
#' @param fields Character vector of fields, or a named vector with
#'   destination names and paths (dest_name = path).
#' @param structured_col Name of the column to parse. Default "response_text".
#' @param prefix Optional prefix for extracted column names.
#' @param allow_list If `allow_list = TRUE` (the default), extract non-scalar
#'   values (arrays or objects) as list-columns. Otherwise, extract only
#'   scalars and set non-scalars to `NA`.
#' @return `.data` with the two added columns and one column per requested
#'   field.
#'
#' @examples
#' df <- data.frame(response_text = '{"score": 5, "label": "good"}')
#' llm_parse_structured_col(df, fields = c("score", "label"))
#'
#' @seealso [llm_parse_structured()], [llm_mutate_structured()],
#'   [llm_parse_tags_col()]
#' @export
llm_parse_structured_col <- function(.data, fields, structured_col = "response_text", prefix = "", allow_list = TRUE) {
  if (!is.data.frame(.data)) .data <- as.data.frame(.data, stringsAsFactors = FALSE)
  if (identical(fields, FALSE) || !length(fields)) fields <- character()
  n <- nrow(.data)
  src <- .data[[structured_col]]
  parsed <- lapply(seq_len(n), function(i) {
    value <- src[[i]]
    if (is.list(value)) return(value)
    if (is.character(value) && nzchar(value[1])) llm_parse_structured(value[1])
  })
  out <- .data
  out$structured_ok <- vapply(parsed, is.list, TRUE)
  out$structured_data <- parsed
  destinations <- names(fields) %||% fields
  reserved <- c("structured_ok", "structured_data", "structured_valid", "structured_error")
  for (i in seq_along(fields)) {
    dest <- .llm_field_name(prefix, destinations[[i]], names(out), reserved, "hoisted field")
    path <- fields[[i]]
    values <- lapply(parsed, function(x) {
      if (is.null(x)) return(NULL)
      if (grepl("^/|\\[|\\.", path)) .extract_path(x, path) else x[[path]]
    })
    complex <- vapply(values, function(v) !is.null(v) && !(is.atomic(v) && length(v) == 1L), TRUE)
    if (isTRUE(allow_list) && any(complex)) {
      out[[dest]] <- values
    } else {
      values[complex] <- list(NULL)
      out[[dest]] <- .llm_structured_column(values)
    }
  }
  tibble::as_tibble(out)
}

.llm_structured_column <- function(values) {
  # Numeric strings can use exponents in an otherwise numeric column.
  numeric_text <- vapply(values, function(v) {
    is.character(v) && nzchar(trimws(v)) && !is.na(suppressWarnings(as.numeric(v)))
  }, TRUE)
  if (any(vapply(values, is.numeric, TRUE)) || all(numeric_text | vapply(values, is.null, TRUE))) {
    values[numeric_text] <- lapply(values[numeric_text], as.numeric)
  }
  cast <- lapply(values, function(v) {
    if (!is.character(v)) return(v)
    text <- trimws(v)
    if (grepl("^[-+]?(?:\\d+\\.?|\\d*\\.\\d+)$", text)) return(as.numeric(text))
    if (text %in% c("true", "false", "TRUE", "FALSE")) return(tolower(text) == "true")
    v
  })
  .llmr_scalar_column(cast, values)
}

.llm_parse_fields <- function(data, source, fields, schema, validate, prefix = "") {
  if (is.null(fields) && !is.null(schema)) fields <- .auto_fields_from_schema(schema)
  out <- llm_parse_structured_col(data, fields, structured_col = source, prefix = prefix)
  if (!is.null(schema) && isTRUE(validate)) out <- llm_validate_structured_col(out, schema)
  tibble::as_tibble(out)
}

#' Validate structured JSON objects against a JSON Schema locally
#'
#' Validates the parsed JSON in each row against `schema` and adds
#' `structured_valid` (logical) and `structured_error` (character). It makes
#' no provider calls.
#'
#' @param .data A data.frame with a `structured_data` list-column.
#' @param schema A JSON Schema as an R list.
#' @param structured_list_col Column name with parsed JSON. Default
#'   "structured_data".
#' @return `.data` with `structured_valid` (logical) and `structured_error`
#'   (character; `NA` when valid).
#' @seealso [llm_parse_structured_col()], [llm_fn_structured()]
#' @export
llm_validate_structured_col <- function(.data, schema, structured_list_col = "structured_data") {
  stopifnot(is.data.frame(.data))
  if (!structured_list_col %in% names(.data)) {
    warning(sprintf("Column '%s' not found; nothing to validate.", structured_list_col))
    .data$structured_valid <- NA
    .data$structured_error <- NA_character_
    return(.data)
  }
  if (!requireNamespace("jsonvalidate", quietly = TRUE)) {
    warning("Package 'jsonvalidate' is not installed; skipping validation.")
    .data$structured_valid <- NA
    .data$structured_error <- NA_character_
    return(.data)
  }
  sch_json <- jsonlite::toJSON(schema, auto_unbox = TRUE, null = "null")
  validator <- jsonvalidate::json_validator(schema = sch_json, engine = "ajv")
  n <- nrow(.data); valid <- logical(n); err <- character(n)
  for (i in seq_len(n)) {
    obj <- .data[[structured_list_col]][[i]]
    if (is.null(obj)) { valid[i] <- FALSE; err[i] <- "no structured JSON"; next }
    txt <- jsonlite::toJSON(obj, auto_unbox = TRUE, null = "null")
    ok  <- tryCatch(validator(txt, error = FALSE), error = function(e) FALSE)
    valid[i] <- isTRUE(ok)
    if (!ok) {
      err[i] <- tryCatch({ validator(txt, error = TRUE); NA_character_ }, error = function(e) conditionMessage(e))
    } else {
      err[i] <- NA_character_
    }
  }
  .data$structured_valid <- valid
  .data$structured_error <- err
  .data
}

#' Vectorized structured-output LLM
#'
#' Enables structured output on the config, calls the model with
#' [call_llm_broadcast()], parses the JSON, and optionally validates it. This
#' is a variant of [llm_fn()].
#'
#' @inheritParams llm_fn
#' @param .schema Optional JSON Schema. See [enable_structured_output()]
#'   for how each provider handles a missing schema.
#' @param .fields Optional fields to extract from parsed JSON. Supports nested
#'   paths.
#' @param .local_only Set to `TRUE` to use `.config` as supplied when
#'   `.rows_per_prompt = 1`. The function uses `.schema` for local validation.
#' @param .validate_local If TRUE and `.schema` is provided, validate locally.
#' @return A tibble with the diagnostic columns of [llm_fn()] and the parsed
#'   structured columns (`structured_ok`, `structured_data`, one column per
#'   extracted field, and `structured_valid`/`structured_error` when `.schema`
#'   is validated locally).
#' @seealso [llm_fn()], [llm_mutate_structured()], [enable_structured_output()],
#'   [llm_parse_structured_col()]
#' @export
llm_fn_structured <- function(x,
                        prompt,
                        .config,
                        .system_prompt = NULL,
                        ...,
                        .schema = NULL,
                        .fields = NULL,
                              .local_only = FALSE,
                              .validate_local = TRUE,
                              .rows_per_prompt = 1L,
                              .rowpack_payload = c("user", "system"),
                              .rowpack_recovery = c("halve_recursive", "halve_once",
                                                  "singletons", "retry_same", "none")) {
  .batched <- .validate_rows_per_prompt(.rows_per_prompt)
  .rowpack_payload  <- match.arg(.rowpack_payload)
  .rowpack_recovery <- match.arg(.rowpack_recovery)

  if (.batched) {
    out2 <- .llm_structured_batched(
      x = x, prompt = prompt, .config = .config, .system_prompt = .system_prompt,
      .schema = .schema, .fields = .fields, .validate_local = .validate_local,
      .rows_per_prompt = .rows_per_prompt, .rowpack_payload = .rowpack_payload,
      .rowpack_recovery = .rowpack_recovery, dots = rlang::dots_list(...))
    return(out2)
  }

  cfg <- if (isTRUE(.local_only)) .config
         else enable_structured_output(.config, schema = .schema)

  out  <- llm_fn(x, prompt, .config = cfg, .system_prompt = .system_prompt, ..., .return = "columns")
  .llm_parse_fields(out, "response_text", .fields, .schema, .validate_local)
}

#' Data-frame mutate with structured output
#'
#' A drop-in version of [llm_mutate()] that accepts a schema and produces
#' parsed columns.
#'
#' @inheritParams llm_mutate
#' @param .schema Optional JSON Schema. LLMR requests the format the
#'   provider supports. See [enable_structured_output()].
#' @param .fields Optional character vector of fields to extract from parsed JSON.
#'   Use one of the following forms.
#'   \itemize{
#'     \item Character vector: `c("name", "score")` - extract these fields
#'     \item Named vector: `c(person_name = "name", rating = "score")` -
#'       extract and rename
#'     \item Nested paths: `c("user.name", "/data/items/0")` - dot notation
#'       or JSON Pointer
#'     \item `NULL` (default): auto-extracts all top-level properties from
#'       `.schema`
#'     \item `FALSE`: skip field extraction (keep only `structured_data`
#'       list-column)
#'   }
#' @param .validate_local If TRUE (default) and `.schema` is provided, validate
#'   each parsed object locally against the schema using the `jsonvalidate`
#'   package. This adds `structured_valid` and `structured_error` columns, as
#'   in [llm_fn_structured()].
#'
#' @section Shorthand syntax:
#' Like [llm_mutate()], this function supports shorthand syntax.
#'
#' \preformatted{
#' df |> llm_mutate_structured(result = "{text}", .config = cfg,
#'                             .schema = schema)
#' df |> llm_mutate_structured(
#'   result = c(system = "Be brief.", user = "{text}"),
#'   .config = cfg, .schema = schema)
#' }
#'
#' @return `.data` with the output column, the diagnostic columns, and the parsed
#'   structured columns (`structured_ok`, `structured_data`, one column per
#'   extracted field, and `structured_valid`/`structured_error` when `.schema`
#'   is validated locally).
#' @seealso [llm_mutate()], [llm_fn_structured()], [enable_structured_output()],
#'   [llm_parse_structured_col()], [llm_mutate_tags()]
#' @export
llm_mutate_structured <- function(.data,
                            output,
                            prompt = NULL,
                            .messages = NULL,
                            .config,
                            .system_prompt = NULL,
                            .before = NULL,
                            .after  = NULL,
                            .schema = NULL,
                            .fields = NULL,
                            .validate_local = TRUE,
                            .rows_per_prompt = 1L,
                            .rowpack_payload = c("user", "system"),
                            .rowpack_recovery = c("halve_recursive", "halve_once",
                                                "singletons", "retry_same", "none"),
                            ...) {
  output_missing <- missing(output)
  before_name <- .llm_reloc_name(rlang::enquo(.before), .data)
  after_name  <- .llm_reloc_name(rlang::enquo(.after), .data)
  dots <- rlang::dots_list(...)
  .batched <- .validate_rows_per_prompt(.rows_per_prompt)
  .rowpack_payload  <- match.arg(.rowpack_payload)
  .rowpack_recovery <- match.arg(.rowpack_recovery)

  if (.batched) {
    if (!is.null(.messages))
      stop("Structured batched mode supports `prompt`, not `.messages`, yet. ",
           "Use .rows_per_prompt = 1, or pass a single `prompt`.", call. = FALSE)
    out2 <- .llm_structured_batched(
      prompt = prompt, .config = .config, .system_prompt = .system_prompt,
      .schema = .schema, .fields = .fields, .validate_local = isTRUE(.validate_local),
      .rows_per_prompt = .rows_per_prompt, .rowpack_payload = .rowpack_payload,
      .rowpack_recovery = .rowpack_recovery, dots = dots,
      data_df = .data,
      output = if (output_missing) NULL else rlang::ensym(output),
      .before = before_name, .after = after_name)
    return(out2)
  }

  if (!is.null(dots[[".labels"]])) {
    stop("Use `.labels` for free text only.", call. = FALSE)
  }
  args <- list(.data = .data, prompt = prompt, .messages = .messages,
               .config = enable_structured_output(.config, schema = .schema),
               .system_prompt = .system_prompt, .before = before_name,
               .after = after_name, .return = "columns")
  if (output_missing) {
    nm <- .llm_shorthand_name(dots)
    if (is.null(nm)) stop("Could not determine output column name from shorthand syntax")
  } else {
    args$output <- rlang::ensym(output)
    nm <- rlang::as_name(args$output)
  }
  raw <- do.call(llm_mutate, c(args, dots))
  out <- .llm_parse_fields(raw, nm, .fields, .schema, .validate_local)
  attr(out, "llmr_run") <- attr(raw, "llmr_run")
  out
}

#' Parallel experiments with structured parsing
#'
#' Enables structured output on each config that does not already have it,
#' runs the experiments, and parses the JSON.
#'
#' Character messages can refer to metadata columns in `experiments` using
#' `{column}`. Metadata columns are all columns except `config` and
#' `messages`. Each placeholder is replaced by that row's value as text.
#' Nothing inside braces is evaluated. Braces that do not name a column,
#' such as example JSON or LaTeX, are sent as written. So are doubled braces
#' such as `{{column}}`, allowing template text from Jinja, Mustache, or
#' Handlebars to reach the model unchanged. A placeholder that looks like a
#' name but matches no column is sent as written, with a warning.
#'
#' @param experiments Tibble with `config` and `messages` list-columns.
#' @param schema Optional JSON Schema list.
#' @param .fields Optional fields to extract from parsed JSON. Supports nested
#'   paths.
#' @param ... Passed to [call_llm_par()].
#' @return A tibble of class `llmr_experiment`: the [call_llm_par()] result with
#'   structured output parsed by [llm_parse_structured_col()] (adds
#'   `structured_ok`, `structured_data`, and one column per extracted field).
#'   Use [llm_validate_structured_col()] to check the schema locally.
#' @seealso [call_llm_par()], [llm_parse_structured_col()],
#'   [enable_structured_output()]
#' @export
call_llm_par_structured <- function(experiments, schema = NULL, .fields = NULL, ...) {
  stopifnot(is.data.frame(experiments), all(c("config","messages") %in% names(experiments)))
  ex <- experiments
  ex$config <- lapply(ex$config, function(cfg) {
    mp <- cfg$model_params %||% list()
    has_openai_rf <- !is.null(mp$response_format)
    has_gemini    <- !is.null(mp$response_mime_type) || !is.null(mp$response_schema)
    has_anthropic <- !is.null(mp$tools) && !is.null(mp$tool_choice)
    if (has_openai_rf || has_gemini || has_anthropic) return(cfg)
    enable_structured_output(cfg, schema = schema)
  })

  effective_schema <- schema
  if (is.null(effective_schema)) {
    for (cfg in ex$config) {
      mp <- cfg$model_params %||% list()
      found_schema <- mp$json_schema %||% mp$response_schema
      if (!is.null(found_schema)) {
        effective_schema <- found_schema
        break
      }
    }
  }

  ex$messages <- .llmr_fill_experiment_messages(ex)

  res <- call_llm_par(ex, ...)
  fields_auto <- if (is.null(.fields) && !is.null(effective_schema)) .auto_fields_from_schema(effective_schema) else .fields
  out <- llm_parse_structured_col(res, structured_col = "response_text", fields = fields_auto, allow_list = TRUE)
  out2 <- tibble::as_tibble(out)
  class(out2) <- unique(c("llmr_experiment", class(out2)))
  out2
}
