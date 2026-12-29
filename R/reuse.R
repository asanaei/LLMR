# Index recorded replies by request and draw number.

# An interrupted stream can have both an HTTP success and a partial body.
.llmr_eligible <- function(r) {
  if (!is.list(r)) return(FALSE)
  status <- r[["status"]]
  if (!is.null(status)) {
    if (is.character(status)) status <- suppressWarnings(as.integer(status))
    if (!is.numeric(status) || length(status) != 1L || is.na(status) ||
        status < 200 || status >= 300) return(FALSE)
  }
  body <- r[["response"]]
  hash <- r[["reuse_hash"]]
  draw <- r[["draw"]]
  isTRUE(r[["kind"]] %in% c("call", "batch", "stream", "embedding", "local")) &&
    is.null(r[["error"]]) &&
    (is.null(r[["success"]]) || isTRUE(r[["success"]])) &&
    is.character(body) && length(body) == 1L && !is.na(body) && nzchar(body) &&
    is.character(hash) && length(hash) == 1L && nzchar(hash) &&
    is.numeric(draw) && length(draw) == 1L && is.finite(draw) &&
    draw >= 1 && draw <= .Machine$integer.max && draw == floor(draw)
}

# Appends take precedence over the sorted file index. Search for the last
# equal pair so that repeated runs give the last reply in file order.
#' @export
`[[.llmr_log_index` <- function(x, i, ...) {
  pair <- strsplit(i, " ", fixed = TRUE)[[1L]]
  hash <- pair[1L]
  draw <- as.integer(pair[2L])
  location <- x$added[[i]]
  if (is.null(location)) {
    lo <- 0L
    hi <- length(x$draw) + 1L
    while (hi - lo > 1L) {
      mid <- lo + (hi - lo) %/% 2L
      h <- x$hash[mid]
      before <- if (h == hash) x$draw[mid] <= draw else
        order(c(h, hash), method = "radix")[1L] == 1L
      if (before) lo <- mid else hi <- mid
    }
    if (!lo || x$hash[lo] != hash || x$draw[lo] != draw) return(NULL)
    location <- c(x$pos[lo], x$size[lo])
  }
  list(hash = hash, draw = draw, pos = location[1L], size = location[2L])
}

# Parse a block of envelopes in one pass. The provider bodies stay strings.
# Byte offsets count CRLF and UTF-8 exactly as a binary seek does.
.llmr_index_log <- function(session, start = 0) {
  con <- file(session$path, "rb")
  on.exit(close(con))
  seek(con, start, origin = "start")
  chunks <- list()
  rest <- raw()
  line <- 0L
  repeat {
    part <- readBin(con, "raw", 1024L * 1024L)
    bytes <- c(rest, part)
    if (!length(bytes)) break
    end <- which(bytes == as.raw(10L))
    if (!length(part)) end <- length(bytes) + 1L
    if (!length(end)) {
      rest <- bytes
      next
    }
    used <- min(length(bytes), tail(end, 1L))
    rest <- if (used < length(bytes)) bytes[(used + 1L):length(bytes)] else raw()
    begin <- c(0L, head(end, -1L))
    size <- end - begin - 1L
    # Invalid bytes go through the same line-by-line recovery as broken JSON.
    bytes[bytes == as.raw(0L)] <- as.raw(255L)
    text <- rawToChar(bytes[seq_len(used)])
    lines <- strsplit(text, "\n", fixed = TRUE, useBytes = TRUE)[[1L]]
    Encoding(lines) <- "UTF-8"
    keep <- grep("[^ \r\t]", lines, useBytes = TRUE)
    records <- tryCatch({
      if (all(validUTF8(lines[keep])))
        jsonlite::parse_json(paste0("[", paste(lines[keep], collapse = ","), "]"),
                             simplifyVector = FALSE)
    }, error = function(e) NULL)
    if (is.null(records) || length(records) != length(keep)) {
      # A partial line must not discard the other replies in its block.
      records <- lapply(keep, function(i) {
        tryCatch(.llmr_parse_line(lines[i], line + i), error = function(e) {
          warning("Skipping unreadable log line ", line + i, " at byte ",
                  start + begin[i], ".", call. = FALSE)
          NULL
        })
      })
    }
    hash <- character(length(keep))
    draw <- integer(length(keep))
    for (j in seq_along(records)) {
      r <- records[[j]]
      if (!is.list(r)) next
      version <- r[["llmr_version"]]
      if (is.character(version) && length(version) == 1L) session$version <- version
      if (!.llmr_eligible(r)) next
      if (!is.null(r[["preparation"]])) {
        prep <- r[["preparation"]]
        session$inputs[[prep$key]] <- prep
      }
      hash[j] <- r[["reuse_hash"]]
      draw[j] <- r[["draw"]]
    }
    ok <- draw > 0L
    rows <- keep[ok]
    chunks[[length(chunks) + 1L]] <- list(hash = hash[ok], draw = draw[ok],
      pos = start + begin[rows], size = size[rows])
    line <- line + length(end)
    start <- start + used
  }

  column <- function(name) unlist(lapply(chunks, `[[`, name), use.names = FALSE)
  hash <- column("hash")
  draw <- column("draw")
  pos <- column("pos")
  size <- column("size")
  index <- session$index
  # Small appends stay in a lookup table until there is enough to sort.
  if (!is.null(index)) {
    added <- index$added
    if (length(draw) + length(added) < 4096L) {
      for (i in seq_along(draw)) added[[paste(hash[i], draw[i])]] <- c(pos[i], size[i])
      return(invisible(NULL))
    }
    if (length(added)) {
      keys <- ls(added, all.names = TRUE, sorted = FALSE)
      locations <- mget(keys, added, inherits = FALSE)
      hash <- c(sub(" .*", "", keys), hash)
      draw <- c(as.integer(sub(".* ", "", keys)), draw)
      pos <- c(vapply(locations, `[[`, 0, 1L, USE.NAMES = FALSE), pos)
      size <- c(vapply(locations, `[[`, 0, 2L, USE.NAMES = FALSE), size)
    }
    hash <- c(index$hash, hash)
    draw <- c(index$draw, draw)
    pos <- c(index$pos, pos)
    size <- c(index$size, size)
  }
  idx <- if (length(draw)) order(hash, draw, method = "radix") else integer()
  session$index <- structure(list(hash = hash[idx], draw = draw[idx],
    pos = pos[idx], size = size[idx], added = new.env(parent = emptyenv())),
    class = "llmr_log_index")
  invisible(NULL)
}

# Keep every turn and part in place, including tool calls and signatures.
# Only the path of an attachment is local to the machine making the call.
.llmr_reuse_hash <- function(config, messages, body = NULL, stream = FALSE) {
  mp <- config$model_params
  omit <- c("api_key", "timeout", "verbose", "cache", "cache_prompt", "project",
            "vertex_project", "location", "region", "organization", "account",
            "request_modifier", "response_modifier", "req_builder")
  params <- mp[!names(mp) %in% omit]
  if (!is.null(attr(config, "tool_route"))) params$llmr_tool_route <- attr(config, "tool_route")
  # Removing the only setting can leave a named empty list, which JSON
  # encodes differently from an empty argument list.
  if (!length(params)) params <- list()
  embedding <- .is_embedding_config(config) || endsWith(config$provider, "_embedding")
  if (!embedding) {
    messages <- .normalize_messages(messages)
    for (i in seq_along(messages)) {
      parts <- messages[[i]][["content"]]
      if (!is.list(parts)) next
      for (j in seq_along(parts)) {
        part <- parts[[j]]
        if (!is.list(part)) next
        part$attached <- NULL
        if (!is.null(part$path) &&
            isTRUE(part$type %in% c("file", "image", "document", "input_file"))) {
          file <- path.expand(part$path)
          part$sha256 <- .llmr_sha256(file)
          part$media_type <- mime::guess_type(file, empty = "application/octet-stream")
          if (part$media_type == "application/pdf" && .llmr_provider(config$provider)$wire == "chat")
            part$filename <- basename(file)
          part$path <- NULL
        }
        parts[[j]] <- part
      }
      messages[[i]]$content <- parts
    }
  }
  sha <- .llmr_model_sha(config)
  .llmr_hash_body(list(provider = config$provider, model = config$model,
            messages = unname(messages), params = params,
            no_change = isTRUE(config$no_change), embedding = embedding,
            stream = stream, req_builder = is.function(mp$req_builder),
            model_sha256 = sha, modified = if (!is.null(body)) .llmr_hash_body(body)))
}

# Radix order keeps the hash independent of locale. Atomic classes
# determine the JSON value, including the string representation of dates.
.llmr_canonical <- function(x) {
  if (is.function(x)) return(paste(deparse(x), collapse = "\n"))
  if (is.list(x)) {
    x <- unclass(x)
    nm <- names(x)
    if (!is.null(nm) && all(nzchar(nm))) x <- x[order(nm, method = "radix")]
    return(lapply(x, .llmr_canonical))
  }
  x
}

# Requests use wire precision. Local input keys and settings use the precision
# of the saved values.
.llmr_hash_body <- function(x, digits = 22) {
  json <- jsonlite::toJSON(.llmr_canonical(x), auto_unbox = TRUE, null = "null", digits = digits,
                           json_verbatim = !is.na(digits) && .llmr_has_literal(x))
  digest::digest(as.character(json), algo = "sha256", serialize = FALSE)
}

.llmr_model_sha <- function(config) {
  if (!identical(config$provider, "llamacpp") || !is.null(config$model_params$api_url)) return(NULL)
  source <- .llmr_local_source(config$model)
  # On first use the selected file has a digest before it is downloaded.
  sha <- source$srv$sha256 %||% source$record$sha256 %||% config$local_entry$sha256
  if (is.null(sha) || is.na(sha)) stop("The local model file digest is unavailable.")
  sha
}

# A parent numbers parallel rows in order. A single call reserves its
# number before dispatch, including while its response hook runs.
.llmr_identify <- function(config, messages, reserved = NULL, resume = FALSE,
                           stream = FALSE, batch = FALSE, nested = FALSE) {
  context <- .llmr_context()
  id <- list()
  id$files <- .llmr_files(config, messages)
  modified <- is.function(config$model_params$request_modifier)
  if (batch || (modified && !.is_embedding_config(config))) {
    adapted <- .llmr_prepare(config)
    id$body <- .llmr_chat_body(config, messages, adapted)
    context$prepared <- config
    context$adapted <- adapted
    id$changes <- context$changes
    id$endpoint <- adapted$route
    id$schema_tool <- context$schema_tool
  }
  if (identical(config$provider, "gemini_embedding") ||
      (identical(config$provider, "gemini") && .is_embedding_config(config))) {
    groups <- .llmr_gemini_groups(config, messages)
    if (length(groups) > 1L) {
      id$parts <- lapply(groups, function(group)
        .llmr_identify(config, group, reserved, resume, nested = nested))
      id$draw <- id$parts[[1]]$draw
      if (all(vapply(id$parts, function(x) !is.null(x$position), TRUE))) id$position <- TRUE
      return(id)
    }
  }
  hash <- tryCatch(.llmr_reuse_hash(config, messages, if (modified) id$body, stream),
                   error = function(e) NULL)
  if (is.null(hash)) {
    if (is.null(reserved)) warning("Cannot hash this request. It will have no draw number.",
                                   call. = FALSE)
    return(id)
  }
  id$reuse_hash <- hash
  if (nested) return(id)
  .llmr_draw(id, reserved, resume, batch || is.function(config$model_params$req_builder))
}

.llmr_draw <- function(id, reserved = NULL, resume = FALSE, live = FALSE) {
  session <- .llmr_log_state$session
  hash <- id$reuse_hash
  counts <- session$counts
  available <- counts[[hash]]
  draw <- if (resume) 1L else (available %||% 1L)[1L]
  if (!is.null(reserved)) draw <- reserved[[hash]] %||% draw
  if (resume) {
    while (!is.null(session$index[[paste(hash, draw)]])) draw <- draw + 1L
  }
  id$draw <- draw
  if (is.null(reserved)) {
    .llmr_count_draw(id)
  } else {
    next_draw <- if (length(available) > 1L && draw < tail(available, 1L))
      min(available[available > draw]) else draw + 1L
    reserved[[hash]] <- next_draw
  }
  if (!resume && !live && !isFALSE(session$reuse %||% FALSE)) {
    id$position <- session$index[[paste(hash, draw)]]
  }
  id
}

# Usually only the next number is needed. If an outer call fails after
# a nested call succeeded, its number is available ahead of the next one.
.llmr_count_draw <- function(id, counts = .llmr_log_state$session$counts) {
  if (length(id$parts)) return(invisible(lapply(id$parts, .llmr_count_draw, counts)))
  if (is.null(counts) || is.null(id$draw)) return(invisible(NULL))
  hash <- id$reuse_hash
  available <- counts[[hash]] %||% 1L
  if (id$draw >= tail(available, 1L)) available[length(available)] <- id$draw + 1L
  else available <- available[available != id$draw]
  counts[[hash]] <- available
}

.llmr_release_draw <- function(counts, id) {
  if (length(id$parts)) return(invisible(lapply(rev(id$parts), function(x) {
    if (is.null(x$complete)) .llmr_release_draw(counts, x)
  })))
  if (is.null(counts) || is.null(id$draw)) return(invisible(NULL))
  available <- counts[[id$reuse_hash]]
  if (id$draw + 1L == available[1L]) available[1L] <- id$draw
  else available <- sort(c(id$draw, available))
  counts[[id$reuse_hash]] <- available
}

.llmr_reuse_miss <- function(config, id = NULL, reason = NULL) {
  session <- .llmr_log_state$session
  mp <- config$model_params
  if (is.null(reason)) reason <- if (is.function(mp$req_builder)) {
    "Calls with req_builder require a live request."
  } else if (is.null(id$draw)) {
    "LLMR could not identify this request."
  } else "Check the messages and settings, or allow live calls with reuse = TRUE."
  rlang::abort(paste0("No logged reply for ", config$provider, " model ", config$model,
                      if (!is.null(id$draw)) paste0(", draw ", id$draw),
                      if (is.numeric(mp$temperature)) paste0(", temperature ", mp$temperature),
                      ". ", reason, " LLMR version in the log: ", session$version %||% "unknown",
                      ". Installed version: ", as.character(utils::packageVersion("LLMR")), "."),
               class = "llmr_reuse_miss", provider = config$provider, model = config$model,
               draw = id$draw, call = NULL)
}

.llmr_read_record <- function(position) {
  session <- .llmr_log_state$session
  read_at <- function(at) {
    if (is.null(at)) return(NULL)
    con <- file(getOption("llmr.log_file"), "rb")
    on.exit(close(con))
    seek(con, at$pos, origin = "start")
    bytes <- readBin(con, "raw", at$size)
    if (length(bytes) != at$size) return(NULL)
    line <- rawToChar(bytes)
    Encoding(line) <- "UTF-8"
    r <- jsonlite::parse_json(line, simplifyVector = FALSE)
    .llmr_check_log_record(r, 1L)
    if (.llmr_eligible(r) && identical(r[["reuse_hash"]], position$hash) &&
        r[["draw"]] == position$draw) r
  }
  key <- paste(position$hash, position$draw)
  # An earlier row may already have refreshed the index.
  current <- if (is.null(session)) position else session$index[[key]]
  if (is.null(current)) return(NULL)
  rec <- tryCatch(read_at(current), error = function(e) NULL)
  if (is.null(rec)) {
    if (is.null(session)) stop("Cannot read the logged reply in this worker.", call. = FALSE)
    warning("The log changed at the recorded position. LLMR will look up the reply again.",
            call. = FALSE)
    session$index <- NULL
    session$version <- NULL
    if (!file.exists(session$path)) return(NULL)
    tryCatch(.llmr_index_log(session), error = function(e) {
      warning("Cannot reopen the log. ", conditionMessage(e), call. = FALSE)
    })
    rec <- tryCatch(read_at(session$index[[key]]), error = function(e) NULL)
    if (is.null(rec)) return(NULL)
  }
  rec
}

.llmr_read_reply <- function(config, position, verbose, callback = NULL) {
  rec <- .llmr_read_record(position)
  if (is.null(rec)) return(NULL)
  if (identical(rec$kind, "embedding")) {
    value <- .llmr_parse_response(rec[["response"]], embedding = TRUE, verbose = verbose,
                                  response_modifier = config$model_params$response_modifier)
    out <- if (rec$provider %in% c("gemini", "gemini_embedding")) list() else value
    out$data <- .llmr_embedding_data(value, rec)
  } else out <- .llmr_logged_response(rec, config, verbose, callback)
  if (!is.null(rec$model_sha256) || !is.null(rec$runtime_build)) out <- .llmr_local_record(out, rec)
  out$reused <- TRUE
  out
}

.llmr_logged_changes <- function(rec) {
  if (is.null(rec$adjustments)) return(NULL)
  changes <- .llmr_adjustments(lapply(rec$adjustments, function(row) {
    row[vapply(row, is.null, TRUE)] <- NA_character_
    row
  }))
  attr(changes, "settings") <- if (is.list(rec$request)) .llmr_settings(rec$request, changes) else rec$settings
  changes
}

# Chat and streams use the same parsers as live requests.
.llmr_logged_response <- function(rec, config = NULL, verbose = FALSE, callback = NULL) {
  changes <- .llmr_logged_changes(rec)
  ts <- as.POSIXct(rec$ts %||% NA_character_, format = "%Y-%m-%dT%H:%M:%OS%z", tz = "UTC")
  duration <- rec$duration_s %||% NA_real_
  if (identical(rec$kind, "stream")) {
    if (!is.null(config)) {
      ts <- .POSIXct(as.numeric(ts))
      attr(changes, "settings") <- NULL
    }
    return(.stream_events(NULL, rec, callback, route = rec$endpoint, replay = rec[["response"]],
                          ts = ts, duration = duration, changes = changes))
  }
  out <- .llmr_parse_response(rec[["response"]], rec$provider %||% config$provider, rec$model %||% config$model,
    config$model_params$response_modifier, verbose, duration, changes, ts,
    rec$schema_tool %||% .llmr_schema_tool(config, changes))
  if (is.list(rec$usage)) out$usage <- utils::modifyList(out$usage, lapply(rec$usage, .llmr_integer_count))
  out
}

.llmr_schema_tool <- function(config, changes) {
  tool <- config$model_params$llmr_schema_tool
  if ("output_config.format" %in% changes$sent) tool <- NULL
  if ("tools.input_schema" %in% changes$sent) tool <- "llmr_schema"
  tool
}
