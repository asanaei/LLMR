# Bind chat and embedding requests to a llama.cpp server.

.llmr_local_bind <- function(config, path, context = .llmr_context()) {
  if (isTRUE(config$managed)) {
    if (!is.null(context)) context$local <- config$local
    return(list(config = config, srv = NULL))
  }
  srv <- NULL
  if (is.null(config$model_params$api_url)) {
    srv <- .llmr_local_ensure(config$model, entry = config$local_entry)
    key <- srv$key
  } else {
    key <- Sys.getenv("LLAMACPP_API_KEY", unset = "")
  }
  if (!is.null(srv) || nzchar(key)) {
    prev <- config$model_params$req_builder
    config$model_params$req_builder <- function(req) {
      if (is.function(prev)) req <- prev(req)
      httr2::req_headers(req, Authorization = paste("Bearer", key))
    }
  }
  if (is.null(srv)) return(list(config = config, srv = NULL))
  config$model_params$api_url <- paste0(srv$url, path)
  config$managed <- TRUE
  config$embedding <- config$embedding %||% identical(path, "/v1/embeddings")
  config$local <- .llmr_local_fields(srv)
  if (!is.null(context)) context$local <- config$local
  list(config = config, srv = srv)
}

.llmr_local_fields <- function(srv) {
  list(model_sha256 = srv$sha256 %||% NA_character_,
       runtime_build = srv$build %||% NA_character_, device = srv$device %||% NA_character_)
}

.llmr_local_record <- function(response, local) {
  response$model_sha256 <- local$model_sha256 %||% NA_character_
  response$runtime_build <- local$runtime_build %||% NA_character_
  response$device <- local$device %||% NA_character_
  response
}

# Bind every managed local config in a list once per model and kind, so the
# parallel runners talk to one server per model started in the main session.
.llmr_local_prebind <- function(configs, messages = NULL) {
  local <- which(vapply(configs, function(cfg) inherits(cfg, "llm_config") &&
    identical(cfg$provider, "llamacpp") && is.null(cfg$model_params$api_url), logical(1)))
  # Validate the rows before installing anything. Workers do not inherit
  # the model directory, so pass them the resolved settings.
  for (i in local) {
    cfg <- configs[[i]]
    if (!is.null(messages) && !length(messages[[i]])) stop("Supply at least one message.", call. = FALSE)
    cfg <- .llmr_local_config(cfg)
    cfg$embedding <- .is_embedding_config(cfg)
    if (cfg$embedding) {
      pre <- .llmr_local_prefix(cfg)
      cfg$model_params$prefix <- pre$prefix
      cfg$model_params$task <- NULL
    } else if (!is.null(messages)) {
      .normalize_messages(messages[[i]])
    }
    configs[[i]] <- cfg
  }
  for (i in local) {
    cfg <- configs[[i]]
    path <- if (cfg$embedding) "/v1/embeddings" else "/v1/chat/completions"
    # The worker owns the log entry, even when a hook runs this batch.
    bound <- .llmr_local_bind(cfg, path, context = NULL)
    slots <- bound$srv$parallel %||% bound$srv$settings$parallel
    if (isTRUE(slots > 0L)) bound$config$slots <- slots
    configs[[i]] <- bound$config
  }
  configs
}

# Resolve metadata before choosing a route. Only a call that reaches
# the server binding can install a model.
.llmr_local_config <- function(config, entries = NULL) {
  if (!identical(config$provider, "llamacpp") || !is.null(config$model_params$api_url)) return(config)
  model <- config$model
  address <- grepl("/", model, fixed = TRUE)
  entry <- config$local_entry %||% entries[[model]]
  if (is.null(entry)) {
    addr <- if (isTRUE(address)) .llmr_hf_address(model)
    entry <- .llmr_local_lookup(model, addr = addr)
  }
  if (is.null(entry) && address) {
    if (identical(llm_log_active()$reuse, "only")) return(config)
    if (!.llmr_local_console()) .llmr_local_missing(model)
    entry <- .llmr_local_resolve_spec(model, addr)
    attr(entry, "address") <- model
  }
  if (!is.null(entry) && !is.null(config$embedding) &&
      isTRUE(config$embedding) != identical(entry$kind, "embedding")) {
    stop("The embedding setting conflicts with the local model. Omit embedding in llm_config().",
         call. = FALSE)
  }
  if (!is.null(entries) && !is.null(entry)) entries[[model]] <- entry
  config$local_entry <- entry
  config
}

#' @export
call_llm.llamacpp <- function(config, messages, verbose = FALSE) {
  if (!length(messages)) stop("Supply at least one message.", call. = FALSE)
  config$local_entry <- config$local_entry %||% .llmr_context()$local_entry
  config <- .llmr_local_config(config)
  if (.is_embedding_config(config)) {
    return(.llmr_llamacpp_embedding(config, messages, verbose))
  }
  messages <- .normalize_messages(messages)
  b <- .llmr_local_bind(config, "/v1/chat/completions")
  .openai_compat_chat(b$config, messages, verbose)
}

.llmr_local_prefix <- function(config) {
  mp <- config$model_params %||% list()
  e <- config$local_entry %||% .llmr_local_lookup(config$model)
  dims <- mp$dimensions
  if (!is.null(dims)) {
    allowed <- e$mrl %||% integer()
    if (!length(allowed) || !is.numeric(dims) || length(dims) != 1L || !dims %in% allowed) {
      sizes <- if (length(allowed) > 10L) paste(range(allowed), collapse = " to ") else paste(allowed, collapse = ", ")
      stop(sprintf("`dimensions` must be one of the truncation sizes %s was trained for%s.",
                   config$model,
                   if (length(allowed)) paste0(" (", sizes, ")")
                   else "; it was trained for none"), call. = FALSE)
    }
  }
  if (!is.null(mp$prefix)) {
    if (!is.character(mp$prefix) || length(mp$prefix) != 1L || is.na(mp$prefix)) {
      stop("`prefix` must be one string.", call. = FALSE)
    }
    return(list(prefix = mp$prefix, task = NA_character_))
  }
  prefixes <- e$prefixes %||% character()
  task <- mp$task %||% e$default_task %||% NA_character_
  if (identical(task, "none")) return(list(prefix = "", task = "none"))
  if (!length(prefixes)) {
    if (!is.null(mp$task)) {
      stop(sprintf("%s takes no task prefix; drop `task`, or pass `task = \"none\"`.", config$model),
           call. = FALSE)
    }
    return(list(prefix = "", task = NA_character_))
  }
  if (is.null(names(prefixes))) {
    stop("The saved prefixes have no task names. Set prefix in llm_config() using the model card.",
         call. = FALSE)
  }
  if (is.na(task) || !task %in% names(prefixes)) {
    stop(sprintf("Unknown task \"%s\" for %s; one of: %s, or \"none\".", task, config$model,
                 paste(names(prefixes), collapse = ", ")), call. = FALSE)
  }
  list(prefix = unname(prefixes[[task]]), task = task)
}

.llmr_local_pooling_error <- function(model, msg, status) {
  if (grepl("pooling", msg, ignore.case = TRUE)) {
    .llmr_error(sprintf('The model needs a pooling type. Try llm_local_start(%s, args = c("--pooling", "mean")).',
                        encodeString(model, quote = '"')), category = "param", provider = "llamacpp", model = model,
                status_code = status)
  }
}

.llmr_llamacpp_embedding <- function(config, messages, verbose = FALSE) {
  texts <- if (is.character(messages)) messages else vapply(messages, `[[`, "", "content")
  mp <- config$model_params %||% list()
  if (!is.null(mp$api_url) && !isTRUE(config$managed) && grepl("/", config$model, fixed = TRUE)) {
    config$local_entry <- list()
  }
  config$local_entry <- config$local_entry %||% .llmr_local_lookup(config$model)
  pre <- .llmr_local_prefix(config)
  e <- config$local_entry
  context <- .llmr_context()
  if (!is.null(context)) {
    context$dimensions <- mp$dimensions
    if (isTRUE(e$center)) context$center <- TRUE
  }
  b <- .llmr_local_bind(config, "/v1/embeddings")
  body <- list(model = config$model, input = as.list(paste0(pre$prefix, texts)))
  body <- c(body, .llmr_prepare(config, embedding = TRUE)$params)
  req <- httr2::request(b$config$model_params$api_url) |>
    httr2::req_headers("Content-Type" = "application/json") |>
    httr2::req_body_json(body, auto_unbox = TRUE)
  tryCatch(
    perform_request(req, verbose, config$provider, config$model, b$config, embedding = TRUE),
    llmr_api_error = function(e) {
      .llmr_local_pooling_error(config$model, conditionMessage(e), e$status_code)
      # llama.cpp refuses an over-long input with HTTP 400 ("exceeds the
      # available context") or 500 ("too large to process"); either way the
      # request cannot succeed on retry, so name the inputs instead.
      if (!grepl("exceed|too large", conditionMessage(e), ignore.case = TRUE) || is.null(b$srv)) stop(e)
      b$srv$timeout <- .llmr_request_timeout(config)
      n <- vapply(paste0(pre$prefix, texts), function(t)
        length(.llmr_local_request(b$srv, "/tokenize", list(content = t, add_special = TRUE))[["tokens"]]), 0L)
      limit <- b$srv$ctx
      over <- which(n > limit)
      .llmr_error(sprintf("%s the %d-token context of %s (positions %s, with %s tokens). Shorten the input or start the server with a larger `ctx` in llm_local_start().",
                          .llmr_count(length(over), "input exceeds", "inputs exceed"), limit, config$model,
                          paste(utils::head(over, 10L), collapse = ", "),
                          paste(utils::head(unname(n[over]), 10L), collapse = ", ")),
                  category = "param", provider = "llamacpp", model = config$model)
    })
}

.llmr_local_vectors <- function(res, n, managed, dims, center) {
  if (managed) {
    aligned <- .llmr_order_embeddings(res[["data"]], n)
    if ("error" %in% names(res) || length(aligned) != n)
      stop("The server did not return one embedding per input. Check its log.", call. = FALSE)
    if (length(res[["data"]]) < n) res$data <- aligned
  }
  if ((!is.null(dims) || isTRUE(center)) && length(res[["data"]])) {
    res$data <- lapply(res[["data"]], function(d) {
      if (is.null(d)) return(NULL)
      v <- as.numeric(unlist(d[["embedding"]]))
      # Nomic v1.5 centers the full vector before truncation. The scale
      # factor cancels when the shortened vector is normalized.
      if (isTRUE(center)) v <- v - mean(v)
      if (!is.null(dims)) v <- v[seq_len(dims)]
      if (managed && (!length(v) || any(!is.finite(v)) || sum(v^2) == 0)) {
        stop("The server returned an embedding that cannot be normalized.", call. = FALSE)
      }
      v <- v / sqrt(sum(v^2))
      d$embedding <- if (is.list(d$embedding)) as.list(v) else v
      d
    })
  }
  res[["data"]]
}
