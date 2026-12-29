# Pack rows into a shared request and recover missing answers.

.validate_rows_per_prompt <- function(rows_per_prompt) {
  if (!is.numeric(rows_per_prompt) || length(rows_per_prompt) != 1L ||
      is.na(rows_per_prompt) || rows_per_prompt < 1) {
    stop("`.rows_per_prompt` must be a single number >= 1, or Inf.", call. = FALSE)
  }
  is.infinite(rows_per_prompt) || rows_per_prompt > 1
}

.assert_batch_not_embedding <- function(config) {
  if (.is_embedding_config(config)) {
    stop(".rows_per_prompt controls generative row batching and does not apply to ",
         "embeddings; use get_batched_embeddings(batch_size = ) for ",
         "embedding-call chunking.", call. = FALSE)
  }
  invisible(TRUE)
}

.batch_partition <- function(n, k) {
  n <- as.integer(n)
  if (is.na(n) || n <= 0L) return(list())
  if (is.infinite(k)) return(list(seq_len(n)))
  k <- max(1L, as.integer(k))
  starts <- seq.int(1L, n, by = k)
  lapply(starts, function(s) seq.int(s, min(s + k - 1L, n)))
}

.xml_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;",  x, fixed = TRUE)
  gsub(">", "&gt;",  x, fixed = TRUE)
}

.assemble_payload <- function(texts) {
  idx <- seq_along(texts)
  paste0("<row_", idx, ">\n", .xml_escape(texts), "\n</row_", idx, ">",
         collapse = "\n")
}

.batch_instruction_plain <- function(m) {
  paste(
    sprintf("You are answering %d independent items in ONE response.", m),
    "The items are wrapped in numbered tags <row_1> ... </row_1>,",
    sprintf("<row_2> ... </row_2>, and so on, up to <row_%d>.", m),
    "Return your answer for EVERY item inside a matching tag with the SAME",
    "number, like:",
    "<row_1>",
    "your full answer to item 1",
    "</row_1>",
    "Rules:",
    sprintf("- Emit exactly %d <row_i> blocks, one per item, using the SAME", m),
    sprintf("  numbers 1..%d you were given.", m),
    "- Put ONLY the answer inside each block. No prose, headings, Markdown, or",
    "  code fences outside the blocks.",
    "- Do not merge, skip, reorder by content, renumber, or invent items.",
    "- If an item's answer is empty, still emit an empty block: <row_i></row_i>.",
    sep = "\n"
  )
}

.batch_tag_prompt <- function(tags, m) {
  tag_lines <- paste0("<", tags, ">...</", tags, ">")
  paste(
    c(
      sprintf("You are answering %d independent items in ONE response.", m),
      "The items are wrapped in numbered tags <row_1> ... </row_1>,",
      sprintf("<row_2> ... </row_2>, and so on, up to <row_%d>.", m),
      sprintf("For EACH of the %d items, return one <row_i> block using the SAME", m),
      "number, and INSIDE that block place these field tags exactly (this one",
      "level of nesting is REQUIRED here):",
      "<row_1>",
      tag_lines,
      "</row_1>",
      "Rules:",
      "- The outer <row_i> wraps the inner field tags. Nest only this one level.",
      sprintf("- Use the SAME numbers 1..%d you were given; do not skip, reorder by", m),
      "  content, renumber, or invent items.",
      paste0("- Inside each block use ONLY the field tags ",
             paste0("<", tags, ">", collapse = ", "),
             "; do not nest field tags inside one another, and do not emit a",
             " field tag outside a <row_i> block."),
      "- If a field is unknown, emit empty tags, e.g. <age></age>.",
      "- No prose, Markdown, or code fences outside the blocks."
    ),
    collapse = "\n"
  )
}

.batch_struct_instruction <- function(m) {
  paste(
    sprintf("You extract structured data for %d independent items in ONE response.", m),
    sprintf("The items are wrapped in numbered tags <row_1> ... </row_1> up to <row_%d>.", m),
    "Return ONLY a single JSON object of the form",
    '{"results": [ {"row": <int>, ...fields... }, ... ]}',
    sprintf("with exactly %d array elements, one per item, and \"row\" set to the SAME", m),
    "integer i from <row_i>. Each element must otherwise satisfy the requested",
    "schema. Do not skip, reorder by content, renumber, or invent items. If a",
    "value is unknown use null. No prose, no code fences.",
    sep = "\n"
  )
}

.compose_batch_message <- function(per_row_texts, system_text, instruction,
                                   payload_where = c("user", "system")) {
  payload_where <- match.arg(payload_where)
  payload <- .assemble_payload(per_row_texts)
  sys <- paste(c(system_text, instruction), collapse = "\n\n")

  if (payload_where == "user") {
    c(system = sys, user = payload)
  } else {
    c(system = paste(sys, payload, sep = "\n\n"),
      user   = "The items are listed in the system message above.")
  }
}

.rowpack_system <- function(messages, system) {
  if (length(messages) && "system" %in% names(messages[[1]])) messages[[1]][["system"]] else system
}

.rowpack_text <- function(messages) {
  vapply(messages, function(m) {
    if (is.null(names(m))) return(m[[1L]])
    paste(m[names(m) == "user"], collapse = "\n\n")
  }, "")
}

.assert_batchable <- function(eval_msgs) {
  has_file <- any(vapply(eval_msgs, function(m) {
    !is.null(names(m)) && any(names(m) == "file")
  }, logical(1)))
  if (isTRUE(has_file)) {
    stop("Batched generative mode does not support file/multimodal content. ",
         "Use .rows_per_prompt = 1 for multimodal rows.", call. = FALSE)
  }
  # Assistant turns have no representation in a packed row.
  has_assistant <- any(vapply(eval_msgs, function(m) {
    !is.null(names(m)) && any(names(m) == "assistant")
  }, logical(1)))
  if (isTRUE(has_assistant)) {
    stop("Batched generative mode does not support assistant turns in message ",
         "templates. Use .rows_per_prompt = 1 for multi-turn messages.", call. = FALSE)
  }
  # One packed request has only one system message.
  nonuser <- lapply(eval_msgs, function(m) {
    if (is.null(names(m))) return(character(0))
    m[names(m) %in% "system"]
  })
  uniq <- unique(lapply(nonuser, unname))
  if (length(uniq) > 1L) {
    stop("Batched generative mode requires a single shared system prompt. ",
         "Use .rows_per_prompt = 1 for per-row system prompts.", call. = FALSE)
  }
  invisible(TRUE)
}

# Commit only closed blocks. A different opening tag marks the
# unfinished block as missing, even if the provider reported a normal stop.
.batch_split_rows <- function(text, m) {
  empty <- list(blocks = vector("list", m),
                report = list(found = integer(0), nesting = FALSE))
  if (is.null(text) || length(text) == 0L) return(empty)
  s <- text[[1]]
  if (is.na(s) || !nzchar(s)) return(empty)
  s <- .strip_code_fences(s)

  pat <- "(?i)<\\s*(/?)\\s*row[_-]?(\\d+)\\s*(?:[^>]*)>"
  g   <- gregexpr(pat, s, perl = TRUE)[[1]]
  if (g[1] == -1L) return(empty)

  starts <- as.integer(g)
  lens   <- attr(g, "match.length")
  ends   <- starts + lens - 1L
  caps   <- regmatches(s, list(g))[[1]]
  is_close <- grepl("<\\s*/", caps)
  ids <- suppressWarnings(as.integer(sub(pat, "\\2", caps, perl = TRUE)))

  blocks <- vector("list", m)
  nesting_hit <- FALSE
  open_id <- NA_integer_
  content_start <- NA_integer_

  for (t in seq_along(caps)) {
    id <- ids[t]
    if (is.na(id)) next                       # malformed/overflow id -> ignore
    if (!is_close[t]) {
      if (!is.na(open_id)) {
        if (id == open_id) next               # duplicate opener: ignore stutter
        nesting_hit <- TRUE                   # implicit close / accidental nest
        if (open_id >= 1L && open_id <= m) blocks[[open_id]] <- NA_character_
      }
      open_id <- id
      content_start <- ends[t] + 1L
    } else {
      if (!is.na(open_id) && id == open_id) {
        if (id >= 1L && id <= m && content_start <= starts[t]) {
          val <- substr(s, content_start, starts[t] - 1L)
          prev <- blocks[[id]]
          empty_prev <- is.null(prev) || is.na(prev) || !nzchar(trimws(prev))
          if (empty_prev) blocks[[id]] <- val   # first-complete (non-empty) wins
        }
        open_id <- NA_integer_
        content_start <- NA_integer_
      }
    }
  }
  if (!is.na(open_id) && open_id >= 1L && open_id <= m) {
    blocks[[open_id]] <- NA_character_        # EOF with frame open -> truncated
  }

  found <- which(vapply(blocks, function(b) {
    !(is.null(b) || (length(b) == 1L && is.na(b)))
  }, logical(1)))
  list(blocks = blocks, report = list(found = found, nesting = nesting_hit))
}

.batch_split_struct <- function(text, m) {
  out <- rep(NA_character_, m)
  if (is.null(text) || length(text) == 0L) return(out)
  s <- text[[1]]
  if (is.na(s) || !nzchar(s)) return(out)
  s <- .strip_code_fences(s)
  obj <- tryCatch(jsonlite::fromJSON(s, simplifyVector = FALSE),
                  error = function(e) NULL)
  if (is.null(obj)) return(out)

  # Some providers return the results array without its wrapper.
  items <- if (is.list(obj) && !is.null(obj[["results"]])) obj[["results"]] else
    if (is.null(names(obj))) obj else NULL
  if (is.null(items) || !length(items)) return(out)

  seen <- logical(m)
  for (el in items) {
    if (!is.list(el)) next
    r <- suppressWarnings(as.integer(el[["row"]] %||% NA))
    if (is.na(r) || r < 1L || r > m) next
    if (seen[r]) next                       # first occurrence wins
    seen[r] <- TRUE
    el[["row"]] <- NULL                          # the row key is protocol, not data
    out[r] <- jsonlite::toJSON(el, auto_unbox = TRUE, null = "null")
  }
  out
}

# A final group of one row uses the ordinary answer format.
.rowpack_instruction <- function(n, mode, tags, no_change = FALSE) {
  if (n == 1L) {
    return(switch(mode, plain = NULL, tags = .tag_prompt(tags),
                  structured = if (!isTRUE(no_change)) .llmr_json_object_instruction))
  }
  switch(mode, plain = .batch_instruction_plain(n), tags = .batch_tag_prompt(tags, n),
         structured = .batch_struct_instruction(n))
}

.rowpack_message <- function(texts, system, extra, payload = "user") {
  if (length(texts) > 1L) return(.compose_batch_message(texts, system, extra, payload))
  sys <- paste(c(system, extra), collapse = "\n\n")
  if (!nzchar(sys)) return(texts)
  c(system = sys, user = unname(texts))
}

# A packed response wraps all rows in one JSON object.
.rowpack_config <- function(config) {
  mp <- config$model_params
  if (is.null(mp$response_format) && is.null(mp$json_schema))
    config$model_params$response_format <- list(type = "json_object")
  config
}

# Only complete rows can be committed. A length stop leaves even the
# last closed block in doubt. Singletons use the ordinary reply format.
.rowpack_answers <- function(reply, n, mode, preserve_raw) {
  if (!isTRUE(reply$success[1])) {
    context <- grepl("context_length|maximum context|too many tokens|context window",
                     paste(reply$error_message[1], reply$error_code[1]), ignore.case = TRUE)
    return(list(index = integer(), singletons = context))
  }
  text <- reply$response_text[1]
  if (n == 1L) {
    answers <- text
    found <- 1L
  } else if (mode == "structured") {
    answers <- .batch_split_struct(text, n)
    found <- which(!is.na(answers))
  } else {
    split <- .batch_split_rows(text, n)
    found <- split$report$found
    answers <- vapply(split$blocks, function(x) x %||% NA_character_, "")
  }
  singletons <- length(found) <= 1L
  if (n > 1L && identical(reply$finish_reason[1], "length")) found <- head(found, -1L)
  if (!preserve_raw && (mode == "plain" || (n == 1L && mode == "structured")))
    answers <- .decode_tag_entities(trimws(answers))
  if (n > 1L && mode == "plain")
    found <- found[!grepl("</?row[_-]?\\d+", answers[found])]
  list(index = found, text = answers[found], singletons = singletons)
}

# Each queue entry owns disjoint rows. A retry takes only unresolved rows.
.rowpack_queue <- function(rows, size, depth = 0L, parent = NULL) {
  parts <- .batch_partition(length(rows), size)
  lapply(seq_along(parts), function(i) {
    id <- if (is.null(parent)) as.character(i) else paste0(parent, ".", i)
    list(rows = rows[parts[[i]]], depth = depth, bid = id)
  })
}

.run_batched <- function(config, per_row_texts, system_text = NULL,
                         mode = c("plain", "tags", "structured"),
                         tags = NULL,
                         rows_per_prompt = 1L,
                         rowpack_payload = "user",
                         rowpack_recovery = "halve_recursive",
                         dots = list(),
                         .broadcast = call_llm_broadcast, record = FALSE, preserve_raw = FALSE) {
  mode <- match.arg(mode)
  n <- length(per_row_texts)

  out <- .llmr_result_columns(n)
  out$success <- logical(n)
  pack_id <- rep(NA_character_, n)
  pack_size <- position <- rep(NA_integer_, n)
  if (!n) {
    empty <- tibble::as_tibble(out)
    if (!record) return(empty)
    return(list(rows = empty, calls = empty, instructions = character()))
  }

  if (identical(config$provider, "llamacpp")) {
    config <- .llmr_local_config(config)
    .assert_batch_not_embedding(config)
  }

  if (isTRUE(dots$memoize)) {
    if (!isFALSE(llm_log_active()$reuse))
      stop("Set memoize = FALSE when reading replies from a log.", call. = FALSE)
    warning("Memoization is disabled for batched calls (multi-row payloads ",
            "are not safely cacheable).", call. = FALSE)
  }
  dots$memoize <- FALSE

  queue <- .rowpack_queue(seq_len(n), rows_per_prompt)
  max_depth <- ceiling(log2(max(if (is.infinite(rows_per_prompt)) n else rows_per_prompt, 2))) + 2L
  if (rowpack_recovery == "none") max_depth <- 0L
  if (rowpack_recovery %in% c("retry_same", "halve_once")) max_depth <- 1L
  calls <- list()
  instructions <- character()
  count <- 0L
  shared <- c("raw_response_json", "error_message", "response_id", "status_code",
              "error_code", "bad_param")
  totals <- c("sent_tokens", "rec_tokens", "total_tokens", "reasoning_tokens", "cached_tokens", "duration")

  while (length(queue)) {
    batch <- queue[[1L]]
    queue[[1L]] <- NULL
    rows <- batch$rows
    size <- length(rows)
    if (count >= 3L * n) {
      out$finish_reason[rows] <- "error:rowpack_budget"
      next
    }
    count <- count + 1L
    added <- .rowpack_instruction(size, mode, tags, config$no_change)
    msg <- .rowpack_message(per_row_texts[rows], system_text, added, rowpack_payload)
    reply <- do.call(.broadcast, c(list(config = config, messages = list(msg)), dots))
    if (record) {
      # A recovery still counts the request that failed to resolve any row.
      response <- reply[["response"]][[1L]]
      calls[[count]] <- list(
        success = reply$success, finish_reason = reply$finish_reason, error_code = reply[["error_code"]],
        response = list(response[c("model_version", "ts", "adjustments", "reused")]))
      if (size > 1L && rowpack_payload == "system") added <- c(added, msg[["user"]])
      instructions <- union(instructions, added)
    }

    answers <- .rowpack_answers(reply, size, mode, preserve_raw)
    resolved <- rows[answers$index]
    missing <- setdiff(rows, resolved)
    if (length(resolved)) {
      out$response_text[resolved] <- answers$text
      out$success[resolved] <- TRUE
      out$finish_reason[resolved] <- if (size == 1L) reply$finish_reason[1] else "stop"
      pack_size[resolved] <- size
      position[resolved] <- answers$index
    }
    committed <- resolved
    if (length(missing)) {
      if (size == 1L || batch$depth >= max_depth) {
        out$finish_reason[missing] <- .terminal_reason(reply)
        committed <- c(resolved, missing)
      } else if (rowpack_recovery == "retry_same") {
        queue[[length(queue) + 1L]] <- list(rows = missing, depth = 1L, bid = paste0(batch$bid, ".r"))
      } else {
        size <- if (rowpack_recovery == "singletons" || answers$singletons) 1L else ceiling(size / 2)
        queue <- c(queue, .rowpack_queue(missing, size, batch$depth + 1L, batch$bid))
      }
    }
    # Attribute spend to the first resolved row, or the first terminal failure.
    if (length(committed)) {
      pack_id[committed] <- batch$bid
      for (field in intersect(shared, names(reply))) out[[field]][committed] <- reply[[field]][1L]
      for (field in intersect(totals, names(reply))) out[[field]][committed[1L]] <- reply[[field]][1L]
    }
  }

  if (any(pack_size > 1L, na.rm = TRUE)) {
    out$rowpack_id <- pack_id
    out$rows_per_prompt <- pack_size
    out$rowpack_row <- position
  }
  rows <- tibble::as_tibble(out)
  if (!record) return(rows)
  list(rows = rows, calls = dplyr::bind_rows(calls), instructions = instructions)
}

.llm_structured_batched <- function(x = NULL, prompt, .config, .system_prompt,
                                    .schema, .fields, .validate_local = TRUE,
                                    .rows_per_prompt, .rowpack_payload, .rowpack_recovery,
                                    dots,
                                    data_df = NULL, output = NULL,
                                    .before = NULL, .after = NULL) {
  .assert_batch_not_embedding(.config)
  warning("Structured output with .rows_per_prompt > 1 packs rows into one JSON ",
          "object {\"results\":[{\"row\":i, ...}]} and relies on the model ",
          "honoring that protocol; per-element results are parsed and ",
          "validated locally. Use .rows_per_prompt = 1 for strict provider-side ",
          "schema enforcement.", call. = FALSE, immediate. = FALSE)

  cfg <- .rowpack_config(.config)

  if (!is.null(data_df)) {
    per_row <- .llm_glue_rows(data_df, prompt, nrow(data_df))
  } else {
    per_row <- if (is.data.frame(x)) .llm_glue_rows(x, prompt, nrow(x))
               else .llm_glue_rows(list(x = x), prompt, length(x))
  }

  packed <- .run_batched(
    config = cfg, per_row_texts = per_row, system_text = .system_prompt,
    mode = "structured", rows_per_prompt = .rows_per_prompt,
    rowpack_payload = .rowpack_payload, rowpack_recovery = .rowpack_recovery, dots = dots,
    record = !is.null(data_df))
  res <- if (is.null(data_df)) packed else packed$rows

  if (is.null(data_df)) return(.llm_parse_fields(res, "response_text", .fields, .schema, .validate_local))
  out_sym <- output %||% rlang::sym("llm_structured")
  res_df <- .assemble_mutate_columns(data_df, res, out_sym, .before, .after)
  out2 <- .llm_parse_fields(res_df, rlang::as_name(out_sym), .fields, .schema, .validate_local)
  .llm_record_run(out2, data_df, rlang::as_name(out_sym), cfg, packed$calls,
                  prompt, NULL, .system_prompt, added = packed$instructions)
}

.llm_mutate_tags_batched <- function(.data, output, prompt, .messages, .config,
                                     .system_prompt, .before, .after,
                                     tags, .fields,
                                     .rows_per_prompt, .rowpack_payload,
                                     .rowpack_recovery, dots) {
  n <- nrow(.data)
  out_name <- if (is.null(output)) "llm_tags" else rlang::as_name(output)

  if (!is.null(.messages)) {
    stopifnot(is.character(.messages), length(.messages) > 0)
    eval_msgs <- lapply(seq_len(n), function(i)
      .llm_eval_messages_one_row(.data[i, , drop = FALSE], .messages))
    .assert_batchable(eval_msgs)
    sys_shared <- .rowpack_system(eval_msgs, .system_prompt)
    per_row <- .rowpack_text(eval_msgs)
  } else {
    if (is.null(prompt)) stop("Either 'prompt' or '.messages' must be provided.")
    per_row <- .llm_glue_rows(.data, prompt, nrow(.data))
    sys_shared <- .system_prompt
  }

  packed <- .run_batched(
    config = .config, per_row_texts = per_row, system_text = sys_shared,
    mode = "tags", tags = tags, rows_per_prompt = .rows_per_prompt,
    rowpack_payload = .rowpack_payload, rowpack_recovery = .rowpack_recovery, dots = dots, record = TRUE)

  out_sym <- rlang::sym(out_name)
  res_df <- .assemble_mutate_columns(.data, packed$rows, out_sym, .before, .after)

  out <- llm_parse_tags_col(res_df, tags = tags, tags_col = out_name, fields = .fields)
  .llm_record_run(out, .data, out_name, .config, packed$calls, prompt, .messages,
                  .system_prompt, added = packed$instructions)
}

.terminal_reason <- function(res_b) {
  if (!isTRUE(res_b$success[1])) {
    return(res_b$finish_reason[1] %||% "error:rowpack_call")
  }
  if (identical(res_b$finish_reason[1], "length")) return("error:rowpack_truncated")
  "error:rowpack_missing_row"
}
