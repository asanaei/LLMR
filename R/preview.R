# Render messages and flag problems without making a request.

#' Render tidy messages without calling any API
#'
#' Builds the messages that [llm_fn()] or [llm_mutate()] would create from
#' `prompt` or `.messages`, one object per row. It sends no request and does
#' not read or encode files; a `"file"` role remains a path string after
#' `glue` substitution.
#'
#' @param .data A data frame or tibble whose columns fill the `glue` templates.
#' @param prompt A single `glue` template string (mutually exclusive with
#'   `.messages`).
#' @param .messages A character vector of `glue` templates, optionally named by
#'   role (`"system"`, `"user"`, `"assistant"`, `"file"`). Unnamed entries
#'   default to `"user"`.
#' @param .system_prompt Optional system string, prepended when a row has no
#'   `"system"` message.
#' @param rows Optional integer vector selecting which rows to render; all rows
#'   by default.
#'
#' @return A list of length `length(rows)` (default `nrow(.data)`). Each element
#'   is either a single character string (prompt only, no system) or a
#'   role-named character vector, as passed to the call.
#'
#' @seealso [llm_preview()] for a row-level summary with issue flags and the
#'   batch plan; [llm_fn()], [llm_mutate()].
#'
#' @examples
#' df <- data.frame(text = c("good", "bad"), stringsAsFactors = FALSE)
#' llm_render_messages(df, prompt = "Sentiment of: {text}")
#' llm_render_messages(
#'   df,
#'   .messages = c(system = "Be terse.", user = "Rate: {text}")
#' )
#' @export
llm_render_messages <- function(.data,
                                prompt = NULL,
                                .messages = NULL,
                                .system_prompt = NULL,
                                rows = NULL) {
  if (!is.data.frame(.data)) {
    stop("`.data` must be a data.frame or tibble; got: ",
         paste(class(.data), collapse = "/"), call. = FALSE)
  }
  if (is.null(prompt) && is.null(.messages)) {
    stop("Provide either `prompt` or `.messages`.", call. = FALSE)
  }
  if (!is.null(prompt) && !is.null(.messages)) {
    warning("Both '.messages' and 'prompt' supplied; 'prompt' will be ignored.")
    prompt <- NULL
  }

  msgs <- .llm_build_messages_df(.data, prompt, .messages, .system_prompt)

  msgs[.llm_selected_rows(rows, length(msgs))]
}

.llm_selected_rows <- function(rows, n) {
  if (is.null(rows)) return(seq_len(n))
  rows <- as.integer(rows)
  rows[!is.na(rows) & rows >= 1L & rows <= n]
}

#' Preview a tidy LLM call
#'
#' `llm_preview()` shows each row's messages, including text LLMR adds for
#' tags and JSON, before any request. Rows packed together show the same
#' numbered message, including rows outside the selection. By default, packed
#' rows appear in the user message, as in [llm_mutate()]. The preview checks
#' file paths without reading the files and skips hooks.
#'
#' @inheritParams llm_render_messages
#' @param .config An optional [llm_config()]. The preview uses it to check
#'   row packing and show omitted settings in `issues`.
#' @param .structured Set to `TRUE` to preview a structured JSON request.
#' @param .schema Optional JSON schema (list). Flagged if supplied without
#'   `.structured = TRUE`.
#' @param .tags Optional character vector of tag names. Flagged if combined with
#'   `.structured = TRUE` (structured takes precedence).
#' @param .return One of `"columns"`, `"text"`, `"object"`. Used only to flag
#'   the unsupported combination of `"object"` and batching.
#' @param .rows_per_prompt Rows per call. `1` (default) means one call per row;
#'   `> 1` or `Inf` packs rows into batched calls.
#' @param .rowpack_payload Put the numbered rows in the user message
#'   (the default) or the system message.
#' @param max_chars Truncate each row's rendered preview to this many characters
#'   (default 500). Set higher to see full prompts.
#' @param .labels Labels for [llm_mutate()]. The preview lists labels missing
#'   from each row's full message text. It ignores case and skips file paths.
#'
#' @return A tibble of class `llmr_preview`, one row per previewed input row,
#'   with columns: `row`, `ok` (no issues), `roles`, `rendered_preview`,
#'   `chars`, `has_file`, `file_ok`, `rowpack_id`, `rows_per_prompt`,
#'   `rowpack_row`, and `issues` (a list-column of character vectors).
#'
#' @seealso [llm_render_messages()], [llm_usage()], [llm_failures()].
#'
#' @examples
#' df <- data.frame(text = c("a", "b", "c"), stringsAsFactors = FALSE)
#' llm_preview(df, prompt = "Classify: {text}", .rows_per_prompt = 2)
#' @export
llm_preview <- function(.data,
                        prompt = NULL,
                        .messages = NULL,
                        .system_prompt = NULL,
                        .config = NULL,
                        .structured = FALSE,
                        .schema = NULL,
                        .tags = NULL,
                        .return = c("columns", "text", "object"),
                        .rows_per_prompt = 1L,
                        rows = NULL,
                        max_chars = 500L,
                        .labels = NULL,
                        .rowpack_payload = c("user", "system")) {
  if (!is.data.frame(.data)) {
    stop("`.data` must be a data.frame or tibble; got: ",
         paste(class(.data), collapse = "/"), call. = FALSE)
  }
  .return <- match.arg(.return)
  .rowpack_payload <- match.arg(.rowpack_payload)
  if (!is.null(.config) && !inherits(.config, "llm_config")) {
    stop("`.config` must be an `llm_config` object (or NULL).", call. = FALSE)
  }

  batch_active <- .validate_rows_per_prompt(.rows_per_prompt)
  if (!is.null(.labels)) .llm_label_keys(.labels)

  mode <- if (isTRUE(.structured)) "structured" else if (!is.null(.tags)) "tags" else "plain"
  if (!is.null(.messages)) prompt <- NULL
  if (mode == "tags") {
    .tags <- .validate_tags(.tags)
    if (!batch_active) {
      tagged <- .add_tag_prompt(.messages, .system_prompt, .tags)
      .messages <- tagged$.messages
      .system_prompt <- tagged$.system_prompt
    }
  }
  msgs <- .llm_build_messages_df(.data, prompt, .messages, .system_prompt)
  n <- length(msgs)
  dropped <- character()
  json_sentence <- FALSE
  if (!is.null(.config)) {
    cfg <- .config
    if (mode == "structured") {
      cfg <- if (batch_active) .rowpack_config(cfg) else enable_structured_output(cfg, .schema)
    }
    adapted <- .llmr_adapt(cfg)
    changes <- adapted$adjustments
    dropped <- changes$param[changes$action == "dropped"]
    json_sentence <- adapted$json_sentence
  }

  packs <- .llm_preview_packs(msgs, .system_prompt, .rows_per_prompt, .rowpack_payload,
                              mode, .tags, .config$no_change, !is.null(.messages))
  is_embedding <- !is.null(.config) && .is_embedding_config(.config)

  na_rows <- .llm_na_rows(.data, prompt, .messages)

  rowlike_tags <- if (mode == "tags" && batch_active) .llm_rowlike_tags(.tags)
  show_rows <- .llm_selected_rows(rows, n)
  common <- if (length(show_rows)) c(
    if (is_embedding && batch_active)
      ".rows_per_prompt controls generative row batching and does not apply to embeddings; use get_batched_embeddings(batch_size = )",
    if (.return == "object" && batch_active && is.null(.tags))
      ".return = \"object\" is not supported with .rows_per_prompt > 1 (except in tag mode)"
  )
  schema_issues <- if (length(show_rows)) c(
    if (!is.null(.schema) && !isTRUE(.structured)) ".schema is ignored unless .structured = TRUE",
    if (isTRUE(.structured) && !is.null(.tags)) ".structured takes precedence over .tags"
  )

  check <- function(i) {
    m  <- msgs[[i]]
    nm <- names(m) %||% rep("user", length(m))

    file_vals <- unname(m[nm == "file"])
    has_file  <- length(file_vals) > 0L
    file_ok   <- if (!has_file) NA else all(file.exists(path.expand(file_vals)))

    label_issue <- NULL
    if (!is.null(.labels) && (mode != "plain" || is_embedding)) {
      label_issue <- "Use `.labels` for free text only."
    } else if (!is.null(.labels)) {
      missing <- vapply(as.character(.labels), function(label) {
        !any(grepl(.escape_regex(label), m[nm != "file"], ignore.case = TRUE, perl = TRUE))
      }, NA)
      if (any(missing)) {
        label_issue <- paste0("The messages omit these labels: ", paste(.labels[missing], collapse = ", "))
      }
    }
    issues <- c(
      if (length(dropped)) paste("Parameter not sent -", dropped) else character(),
      if (!has_file) packs$issue,
      label_issue,
      if (has_file && batch_active)
        "file/multimodal rows are not supported with .rows_per_prompt > 1 (use .rows_per_prompt = 1)",
      common,
      if (has_file && !file_ok) "one or more file paths do not exist on disk",
      schema_issues,
      if (isTRUE(na_rows[i])) "template references NA values (rendered as empty strings; see .na_action)",
      if (!has_file && sum(nchar(m[nm == "user"])) == 0L)
        "rendered user prompt is empty; this row would still be sent and billed",
      if (has_file && !any(nm == "user" & nzchar(m)))
        "a file part needs at least one non-empty user text in the same message",
      if (length(rowlike_tags)) paste0("tag name(s) ", paste(rowlike_tags, collapse = ", "),
                                       " collide with the <row_N> markers used by batched mode")
    )
    list(has_file = has_file, file_ok = file_ok, issues = issues)
  }

  checks <- lapply(show_rows, check)
  display <- lapply(packs$messages[show_rows], .llm_preview_text, json_sentence, max_chars)
  problems <- lapply(checks, "[[", "issues")
  out <- tibble::tibble(
    row = show_rows, ok = lengths(problems) == 0L,
    roles = vapply(display, "[[", "", "roles"),
    rendered_preview = vapply(display, "[[", "", "text"),
    chars = vapply(display, "[[", 0L, "chars"),
    has_file = vapply(checks, "[[", TRUE, "has_file"),
    file_ok = vapply(checks, "[[", TRUE, "file_ok"),
    rowpack_id = packs$id[show_rows], rows_per_prompt = packs$size[show_rows],
    rowpack_row = packs$row[show_rows], issues = problems
  )
  class(out) <- c("llmr_preview", class(out))
  out
}

# Pack the full input before selecting rows so each preview shows its neighbors.
.llm_preview_packs <- function(msgs, .system_prompt, .rows_per_prompt, .rowpack_payload,
                               mode, .tags, no_change, multi) {
  n <- length(msgs)
  shown <- msgs
  parts <- .batch_partition(n, .rows_per_prompt)
  sizes <- lengths(parts)
  rowpack_id <- rep(seq_along(parts), sizes)
  rowpack_row <- sequence(sizes)
  batch_n <- rep(sizes, sizes)
  batch_issue <- NULL
  if (.rows_per_prompt > 1L && n) {
    batch_issue <- tryCatch({
      .assert_batchable(msgs)
      NULL
    }, error = conditionMessage)
    if (mode == "structured" && multi)
      batch_issue <- "Structured row packing requires a single template."
    if (is.null(batch_issue)) {
      for (idx in parts) {
        system <- .rowpack_system(msgs[idx], .system_prompt)
        texts <- .rowpack_text(msgs[idx])
        extra <- .rowpack_instruction(length(idx), mode, .tags, no_change)
        shown[idx] <- list(.rowpack_message(texts, system, extra, .rowpack_payload))
      }
    }
  }

  list(messages = shown, issue = batch_issue, id = rowpack_id, size = batch_n, row = rowpack_row)
}

# File paths remain visible, but do not count as a mention of JSON.
.llm_preview_text <- function(m, json_sentence, max_chars) {
  nm <- names(m) %||% rep("user", length(m))
  if (json_sentence) {
    turns <- Map(function(role, text) list(role = role, content = text),
                 nm[nm != "file"], unname(m[nm != "file"]))
    sent <- .ensure_json_object_instruction(turns, record = FALSE)
    if (length(sent) > length(turns)) {
      m <- c(sent[[1]]$content, m)
      nm <- c("system", nm)
    }
  }
  collapsed <- paste0(nm, ": ", unname(m), collapse = "\n---\n")
  if (nchar(collapsed) > max_chars) {
    collapsed <- paste0(substr(collapsed, 1L, max_chars), "...")
  }

  list(roles = paste(nm, collapse = ","), text = collapsed, chars = sum(nchar(unname(m))))
}

#' @exportS3Method print llmr_preview
print.llmr_preview <- function(x, ...) {
  n_rows  <- nrow(x)
  n_bad   <- sum(!x$ok)
  n_calls <- length(unique(stats::na.omit(x$rowpack_id)))
  cat(sprintf("# llmr_preview: %d row%s, %d call%s, %d row%s with issues\n",
              n_rows, if (n_rows == 1L) "" else "s",
              n_calls, if (n_calls == 1L) "" else "s",
              n_bad, if (n_bad == 1L) "" else "s"))
  if (n_bad > 0L) {
    bad <- which(!x$ok)
    for (i in bad) {
      cat(sprintf("  row %d: %s\n", x$row[i],
                  paste(x$issues[[i]], collapse = "; ")))
    }
  }
  y <- x
  class(y) <- setdiff(class(y), "llmr_preview")
  print(y, ...)
  invisible(x)
}
