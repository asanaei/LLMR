# Apply models to vectors and data frames and match free text to labels.

# Ask glue to propagate missing values without guessing column names.
.llm_na_rows <- function(df, prompt = NULL, .messages = NULL) {
  n <- nrow(df)
  templates <- c(
    if (!is.null(prompt)) as.character(prompt),
    if (!is.null(.messages)) as.character(unname(.messages))
  )
  if (!length(templates)) return(rep(FALSE, n))
  out <- rep(FALSE, n)
  for (tpl in templates) {
    probe <- tryCatch(
      as.character(glue::glue_data(df, tpl, .na = NULL)),
      error = function(e) NULL
    )
    if (!is.null(probe) && length(probe) == n) out <- out | is.na(probe)
  }
  out
}

.llm_complete_rows <- function(res, keep) {
  if (!all(keep)) {
    out <- res[rep(NA_integer_, length(keep)), , drop = FALSE]
    out[which(keep), ] <- res
    if ("finish_reason" %in% names(out)) out$finish_reason[!keep] <- "skipped"
    if ("success" %in% names(out)) out$success[!keep] <- NA
    res <- out
  }
  .llm_outcome_note(res)
  res
}

.llm_outcome_note <- function(res) {
  if (isTRUE(getOption("llmr.quiet"))) return(invisible(NULL))
  if (!is.data.frame(res) || !"success" %in% names(res)) return(invisible(NULL))
  skipped <- if ("finish_reason" %in% names(res)) res$finish_reason %in% "skipped" else rep(FALSE, nrow(res))
  n_fail  <- sum(!(res$success %in% TRUE) & !skipped)
  n_trunc <- if ("finish_reason" %in% names(res)) sum(res$finish_reason %in% "length") else 0L
  n_skip  <- sum(skipped)
  if (n_fail + n_trunc + n_skip == 0L) return(invisible(NULL))
  parts <- c(
    if (n_fail)  sprintf("%d call%s failed", n_fail, if (n_fail > 1L) "s" else ""),
    if (n_trunc) sprintf("%d response%s truncated (finish_reason = \"length\")",
                         n_trunc, if (n_trunc > 1L) "s" else ""),
    if (n_skip)  sprintf("%d row%s skipped (.na_action)", n_skip, if (n_skip > 1L) "s" else "")
  )
  message("LLMR: ", paste(parts, collapse = "; "),
          ". Inspect with llm_failures().")
  invisible(NULL)
}

# Resolve bare column names before forwarding them through another verb.
.llm_reloc_name <- function(quo, data) {
  if (rlang::quo_is_null(quo)) return(NULL)
  nm <- names(tidyselect::eval_select(quo, data))
  if (!length(nm)) NULL else nm
}

# With neither position supplied, relocate() would move the columns to the front.
.llm_relocate_added <- function(df, added_names, before_name, after_name) {
  if (is.null(before_name) && is.null(after_name)) return(df)
  if (!is.null(before_name)) {
    dplyr::relocate(df, tidyselect::all_of(added_names),
                    .before = tidyselect::all_of(before_name))
  } else {
    dplyr::relocate(df, tidyselect::all_of(added_names),
                    .after = tidyselect::all_of(after_name))
  }
}

.llm_shorthand_name <- function(dots) {
  nm <- names(dots)
  if (is.null(nm)) return(NULL)
  cand <- which(nzchar(nm) &
                  vapply(dots, function(v) is.character(v) && length(v) >= 1L, logical(1)))
  if (!length(cand)) NULL else nm[[cand[[1]]]]
}

# Drop replaced columns first so bind_cols() keeps the requested names.
.llm_drop_clobbered <- function(.data, new_names, context = "llm_mutate()") {
  clobber <- intersect(new_names, names(.data))
  if (length(clobber)) {
    if (!isTRUE(getOption("llmr.quiet"))) {
      message(sprintf("%s is replacing existing column%s: %s",
                      context, if (length(clobber) > 1L) "s" else "",
                      paste(clobber, collapse = ", ")))
    }
    .data <- .data[, setdiff(names(.data), clobber), drop = FALSE]
  }
  .data
}

#' @title Apply an LLM prompt to a vector or data frame
#' @name llm_fn
#' @rdname llm_fn
#' @export
#' @param x A character vector, data frame, or tibble.
#' @param prompt A glue template string. For a data frame, use column names
#'   (`{col}`); for a vector, use `{x}`.
#' @param .config An [llm_config] object.
#' @param .system_prompt Optional system message (character scalar).
#' @param ... Arguments for [call_llm_broadcast()] with chat models or
#'   [get_batched_embeddings()] with embedding models.
#' @param .tags Optional character vector of XML-like tag names to request
#'   and parse. Uses [llm_fn_tags()] to extract the tags.
#' @param .fields Optional field selector for tag extraction (see [llm_fn_tags()]).
#' @param .return One of \code{c("text","columns","object")}. `"columns"`
#'   returns a tibble of diagnostic columns; `"text"` returns a character
#'   vector; `"object"` returns a list of `llmr_response` (or `NA` on failure).
#' @param .na_action `"send"` replaces missing values with empty strings.
#'   `"skip"` omits those requests and leaves missing answers with
#'   `finish_reason = "skipped"` in columns mode. `"error"` stops before
#'   sending. Tags require `"send"`.
#' @param .rows_per_prompt Integer scalar, or `Inf`. Number of input elements
#'   per generative request. The default, `1`, sends one request per element.
#'   Use `Inf` for one initial group. Embeddings require the default value.
#'   Use [get_batched_embeddings()] for embedding batches.
#' @param .rowpack_payload Put the numbered rows in the user message
#'   (the default) or the system message.
#' @param .rowpack_recovery How to handle unresolved rows (dropped, malformed,
#'   or truncated) from a batched call. One of:
#'   \describe{
#'     \item{`"halve_recursive"`}{The default resends unresolved rows in
#'       smaller groups as needed, down to single rows.}
#'     \item{`"halve_once"`}{Resend in smaller groups once.}
#'     \item{`"singletons"`}{resend each unresolved row separately.}
#'     \item{`"retry_same"`}{Retry the unresolved rows together once.}
#'     \item{`"none"`}{do not recover; unresolved rows are returned as `NA`.}
#'   }
#'   With either halving method, LLMR normally halves the group size and
#'   rounds up. It can go straight to single rows, for example if the
#'   request exceeds the model's context limit. Recovery has a call limit.
#'
#' @return In generative mode:
#' - `.return = "text"`: character vector
#' - `.return = "columns"`: tibble with diagnostics
#' - `.return = "object"`: list of `llmr_response` (or `NA` on failure;
#'   unavailable for plain text when `.rows_per_prompt > 1`)
#'
#' With `.tags`, `"object"` returns parsed tag lists and `"text"` returns
#' `NA` for incomplete tags. Embedding calls return a matrix or `NULL`
#' when there are no texts to embed.
#'
#' @section Batching, chunking, and row packing:
#' [llm_batch_submit()] sends the job to the provider to process in the
#' background. Use [llm_batch_fetch()] to retrieve the results after it finishes.
#' [get_batched_embeddings()] groups texts by `batch_size`.
#' For chat, `.rows_per_prompt` groups rows in a request to save repeated
#' text. Grouping changes the number of requests. The provider sets the
#' price per token.
#'
#' @section Row packing:
#' LLMR wraps each item in a numbered tag such as `<row_1>...</row_1>` and
#' matches replies by number, even if they arrive out of order.
#' With tag output, the field tags go inside each numbered block.
#' Single rows use the ordinary format. Only unresolved rows need recovery.
#' A column result includes `rowpack_id`, `rows_per_prompt` and `rowpack_row`
#' if a multirow request resolves at least one row. Token counts and
#' duration appear once on the first resolved row or a terminal failure.
#' Totals can miss requests that resolved no rows before a retry.
#'
#' @seealso [llm_mutate()], [llm_fn_structured()], [llm_fn_tags()],
#'   [setup_llm_parallel()], [call_llm_broadcast()],
#'   [get_batched_embeddings()]
#'
#' @examples
#' \dontrun{
#' words <- c("excellent", "awful")
#' cfg <- llm_config("groq", "openai/gpt-oss-20b", temperature = 0)
#' llm_fn(words, "Classify '{x}' as Positive/Negative.", cfg, .return = "text")
#'
#' df <- tibble::tibble(text = words, source = c("review", "review"))
#' llm_fn(df, "Classify '{text}' from {source}.", cfg, .return = "columns")
#' }
llm_fn <- function(x,
                   prompt,
                   .config,
                   .system_prompt = NULL,
                   ...,
                   .tags = NULL,
                   .fields = NULL,
                   .return = c("text","columns","object"),
                   .na_action = c("send", "skip", "error"),
                   .rows_per_prompt = 1L,
                   .rowpack_payload = c("user", "system"),
                   .rowpack_recovery = c("halve_recursive", "halve_once",
                                       "singletons", "retry_same", "none")) {
  stopifnot(inherits(.config, "llm_config"))
  .return <- match.arg(.return)
  .na_action <- match.arg(.na_action)
  .batched <- .validate_rows_per_prompt(.rows_per_prompt)
  .rowpack_payload  <- match.arg(.rowpack_payload)
  .rowpack_recovery <- match.arg(.rowpack_recovery)

  data <- if (is.data.frame(x)) x else data.frame(x = x, stringsAsFactors = FALSE)
  keep <- if (.na_action == "send") rep(TRUE, nrow(data)) else !.llm_na_rows(data, prompt)
  if (.na_action == "error") .llm_check_missing(keep)
  if (any(keep)) .config <- .llmr_local_config(.config)
  if (.batched) .assert_batch_not_embedding(.config)

  if (!is.null(.tags)) {
    if (.na_action != "send") {
      stop("`.na_action` values other than \"send\" are not supported together with `.tags`.",
           call. = FALSE)
    }
    return(llm_fn_tags(x, prompt,
                       .config = .config,
                       .system_prompt = .system_prompt,
                       ...,
                       .tags = .tags,
                       .fields = .fields,
                       .return = .return,
                       .rows_per_prompt = .rows_per_prompt,
                       .rowpack_payload = .rowpack_payload,
                       .rowpack_recovery = .rowpack_recovery))
  }

  user <- .llm_glue_rows(data, prompt, nrow(data))
  if (.is_embedding_config(.config))
    return(.llm_embed_rows(user, keep, .config, ...))

  if (.batched) {
    if (.return == "object")
      stop(".return = \"object\" is not supported with .rows_per_prompt > 1.", call. = FALSE)
    res <- .run_batched(.config, user[keep], .system_prompt, mode = "plain",
                        rows_per_prompt = .rows_per_prompt, rowpack_payload = .rowpack_payload,
                        rowpack_recovery = .rowpack_recovery, dots = rlang::dots_list(...))
  } else {
    msgs <- .llm_build_messages_df(data[keep, , drop = FALSE], prompt = prompt,
                                    .system_prompt = .system_prompt)
    res <- call_llm_broadcast(config = .config, messages = msgs, ...)
  }
  res <- .llm_complete_rows(res, keep)
  if (.return == "text") return(ifelse(res$success %in% TRUE, res$response_text, NA_character_))
  if (.return == "object") {
    # A text-only provider leaves a NULL response. Assigning NULL here
    # drops an element, while a data frame must retain its row positions.
    out <- vector("list", nrow(res))
    for (i in seq_len(nrow(res))) {
      out[[i]] <- if (isTRUE(res$success[i])) res$response[[i]] else NA
    }
    return(out)
  }
  fields <- c("response_text", "finish_reason", "sent_tokens", "rec_tokens", "total_tokens",
              "reasoning_tokens", "cached_tokens", "success", "error_message", "status_code",
              "error_code", "bad_param", "response_id", "duration", "raw_response_json",
              if (.batched) c("rowpack_id", "rows_per_prompt", "rowpack_row"))
  tibble::as_tibble(res[, intersect(fields, names(res))])
}

.llm_embed_rows <- function(texts, keep, config, ...) {
  emb <- get_batched_embeddings(texts = texts[keep], embed_config = config, ...)
  if (all(keep) || is.null(emb)) return(emb)
  full <- matrix(NA_real_, nrow = length(keep), ncol = ncol(emb),
                 dimnames = list(NULL, colnames(emb)))
  full[which(keep), ] <- emb
  full
}

# label-match-v1 compares the whole reply with each allowed label.
.llm_label_key <- function(x) {
  x <- enc2utf8(as.character(x))
  x <- gsub("[\u200b-\u200f\u202a-\u202e\u2060-\u2069\ufeff\u061c\u00ad\u0640\u064b-\u0652\u0670]",
            "", x, perl = TRUE)
  x <- gsub("[\\h\\v]", "", x, perl = TRUE)
  x <- chartr("\u064a\u0649\u0643\u06f0-\u06f9\u0660-\u0669",
              "\u06cc\u06cc\u06a90-90-9", x)
  # Only the right edge can lose a full stop. Each run can mix wrappers.
  edge <- "][(){}\"'\u0060*_\u2018-\u201f\u00ab\u00bb\u2039\u203a"
  x <- gsub(paste0("^[", edge, "]+|[", edge, ".\u06d4\u3002\u0964]+$"),
            "", x, perl = TRUE)
  tolower(x)
}

.llm_label_keys <- function(labels) {
  if (is.null(labels)) return(NULL)
  if (!(is.character(labels) || is.factor(labels) || is.numeric(labels)) ||
      !is.null(dim(labels)) || !length(labels) || anyNA(labels)) {
    stop("Supply a nonempty vector of labels without missing values.", call. = FALSE)
  }
  keys <- if (is.numeric(labels)) labels else .llm_label_key(labels)
  if ((is.numeric(keys) && any(!is.finite(keys))) || any(!nzchar(keys)) ||
      anyDuplicated(keys)) {
    stop("Labels must be finite, nonempty and distinct under label-match-v1.", call. = FALSE)
  }
  keys
}

.llm_match_labels <- function(x, labels, keys) {
  if (is.numeric(x) && is.numeric(labels)) return(unname(labels[match(x, keys)]))
  key <- .llm_label_key(x)
  if (is.numeric(labels)) {
    # Restrict conversion to signed decimals. R also accepts hex and exponents.
    decimal <- grepl("^[+-]?([0-9]+(\\.[0-9]+)?|\\.[0-9]+)$", key, perl = TRUE)
    key[!decimal] <- NA_character_
    key <- as.numeric(key)
  }
  if (is.character(labels)) labels <- factor(labels, levels = labels)
  unname(labels[match(key, keys)])
}

#' Mutate a data frame with LLM output
#'
#' Run a model on each row and add its answers to the data frame.
#'
#' @param .data A data frame or tibble.
#' @param output The unquoted name of the reply column or the prefix for
#'   embedding columns. To use the shorthand, omit this argument
#'   and pass `newcol = "<glue prompt>"` or
#'   `newcol = c(system = "...", user = "...")` through `...`.
#' @param prompt A glue template for a single user turn. You can refer to
#'   columns in `.data` (e.g. `"{id}. {question}\nContext: {context}"`).
#'   LLMR uses `.messages` if you supply both.
#' @param .messages A character vector of glue templates for the conversation.
#'   Use role names from `c("system","user","assistant","file")`. LLMR treats
#'   unnamed entries as user messages. It fills the templates from each row.
#'   Use the role `"file"` for a template that gives a local file path.
#' @param .config An [llm_config] object for chat or embeddings.
#' @param .system_prompt Optional system message sent with every request when
#'   `.messages` does not include a `system` entry.
#' @param .before,.after Column positions for the results. Use names or
#'   selection helpers as in [dplyr::relocate].
#' @param .return The columns to add for text replies. The default
#'   `"columns"` adds the reply and diagnostics. `"text"` adds the reply column.
#'   `"object"` adds a list-column of [llmr_response] objects named
#'   `<output>_obj`. It requires `.rows_per_prompt = 1` for text replies.
#'   For JSON or tags, LLMR adds parsed columns and warns if you request
#'   a value other than `"columns"`.
#' @param .na_action `"send"` replaces missing values with empty strings.
#'   `"skip"` leaves a missing answer with `<output>_finish = "skipped"`
#'   in columns mode. `"error"` stops before sending. For JSON and tags,
#'   use `"send"` or `"error"`.
#' @param .structured Set to `TRUE` to request and parse JSON as in
#'   [llm_mutate_structured()]. The default is `FALSE`.
#' @param .schema A JSON Schema as an R list. With `.structured = TRUE`,
#'   LLMR requests the format the provider supports and checks the schema
#'   locally with jsonvalidate. See [enable_structured_output()].
#' @param .fields A character vector of fields to extract from JSON or tag
#'   replies. JSON fields can use nested paths such as `"user.name"` or
#'   `"/data/items/0"`. The default `NULL` extracts the top-level properties
#'   from `.schema` or all requested tags. Use `FALSE` to skip field extraction.
#' @param .tags XML-like tag names to request and parse, such as
#'   `c("age", "job")`. LLMR adds `tags_ok` and `tags_data`.
#'   Use `.fields` to control which tags get their own columns.
#' @param .rows_per_prompt Number of rows to group in one chat request.
#'   Use a whole number or `Inf`. Embeddings and file attachments require
#'   the default of `1`. Use `Inf` to group all rows in the first request.
#' @param .rowpack_payload Put numbered rows in the user message
#'   (the default) or the system message.
#' @param .rowpack_recovery How LLMR handles rows it could not resolve from a
#'   grouped request. See [llm_fn()] for the choices and the default.
#' @param .labels Allowed answers for a free-text reply. Character labels give
#'   a factor in the order supplied. Numeric labels give numbers. An ordered
#'   factor retains its order. Write the choices in the message yourself.
#'   Use [llm_preview()] to check that each choice appears. Use a schema
#'   enum for a JSON field. Use `.labels` for free-text chat replies without
#'   `.structured` or `.tags`.
#' @param ... Arguments for [call_llm_broadcast()] with chat models or
#'   [get_batched_embeddings()] with embedding models.
#'
#' @details
#' - Templates can name several columns. A message vector can repeat a
#'   role, for example to supply two user turns.
#' - By default [call_llm_broadcast()] sends one request per row with
#'   retries through [call_llm_robust()]. See [setup_llm_parallel()] to
#'   set a worker count.
#' - [get_batched_embeddings()] turns each row's text into a vector.
#'   LLMR numbers the columns from `<output>1`. If every row is skipped,
#'   `<output>1` contains `NA`. If no batch yields a usable vector,
#'   [get_batched_embeddings()] stops.
#' - Diagnostic columns use the suffixes `_finish`, `_sent`, `_rec`, `_tot`,
#'   `_reason`, `_cached`, `_ok`, `_err`, `_id`, `_status`, `_ecode`, `_param`, `_t`.
#' - With `.return = "columns"`, LLMR adds `_rowpack`, `_rpn` and `_rpi`
#'   suffixes if a request resolves at least one row in a group of several
#'   rows. These columns give the request ID, group size and position of
#'   the row within the group.
#'
#' @return The input frame with output columns and a small `llmr_run`
#'   attribute for [report()]. With `.labels`, `<output>` holds the matched
#'   label or `NA` and `<output>_raw` holds the reply. For grouped rows,
#'   `<output>_raw` keeps the exact text between the row tags. These columns
#'   also accompany object results. In columns mode, `<output>_ok` marks a
#'   successful call even when the reply matches no label.
#'
#' @section How label-match-v1 compares replies:
#' LLMR compares the entire reply with each label. It applies these steps
#' to both strings in order.
#' \enumerate{
#'   \item Remove invisible format characters (U+200B to U+200F, U+202A to
#'     U+202E, U+2060 to U+2069, U+FEFF, U+061C and U+00AD), Arabic tatweel,
#'     and vowel marks U+064B to U+0652 and U+0670.
#'   \item Remove all whitespace, including nonbreaking spaces.
#'   \item Map Arabic Yeh and Alef Maksura to Persian Yeh and Arabic Kaf
#'     to Keheh. Map Persian and Arabic-Indic digits to ASCII digits.
#'   \item Strip quotes, guillemets, backticks, asterisks, underscores,
#'     brackets and parentheses from both ends. Strip full stops (period,
#'     U+06D4, U+3002 and U+0964) from the right. Repeat until neither end
#'     changes. Question marks stay in place.
#'   \item Convert the result to lowercase with [base::tolower()].
#' }
#' LLMR does no Unicode normalization. Empty or duplicate keys cause an
#' error. A numeric label accepts a plain decimal number of equal value,
#' with an optional sign. For example, `"1.0"` matches the number 1.
#' The replies `"1 kg"` and `"1?"` remain unmatched.
#'
#' @section Row packing:
#' See [llm_fn()] for the numbering and recovery rules. You can use a
#' shared system message. Grouped requests require user text without
#' files or assistant turns. For JSON, use `prompt` and name the fields in
#' the message. LLMR warns when it uses this format and asks for one object
#' with a `results` array indexed by `row`. By default, it checks each answer
#' locally when you supply a schema.
#'
#' @section Shorthand:
#' You can supply the output column and prompt in one argument:
#'
#' \preformatted{
#' df |> llm_mutate(answer = "{question} (hint: {hint})", .config = cfg)
#' df |> llm_mutate(answer = c(system = "One word.", user = "{question}"), .config = cfg)
#' df |> llm_mutate(country = "Where is {city}? Answer with only the country.", .config = cfg)
#' }
#'
#' This is equivalent to:
#' \preformatted{
#' df |> llm_mutate(answer, prompt = "{question} (hint: {hint})", .config = cfg)
#' df |> llm_mutate(answer, .messages = c(system = "One word.", user = "{question}"), .config = cfg)
#' }
#'
#' @section Structured modes:
#' - `.structured = TRUE` requests JSON as in [llm_mutate_structured()].
#' - `.tags` requests XML-like tags as in [llm_mutate_tags()].
#' If both are supplied, `.structured` takes precedence.
#'
#' @seealso [llm_fn()], [llm_mutate_structured()], [llm_mutate_tags()],
#'   [llm_parse_structured_col()], [llm_parse_tags_col()],
#'   [call_llm_broadcast()], [setup_llm_parallel()]
#' @examples
#' # An offline provider returns each example reply as written.
#' call_llm.echo <- function(config, messages, verbose = FALSE) messages[[1]]
#' df <- data.frame(reply = c("Yes.", "no", "Yes?"))
#' coded <- llm_mutate(df, vote, "{reply}", .config = llm_config("echo", "demo"),
#'                     .labels = c("Yes", "No"), max_workers = 1)
#' coded[c("vote", "vote_raw", "vote_ok")]
#'
#' \dontrun{
#' library(dplyr)
#'
#' df <- tibble::tibble(
#'   id       = 1:2,
#'   question = c("Capital of France?", "Author of 1984?"),
#'   hint     = c("European city", "English novelist")
#' )
#'
#' cfg <- llm_config("groq", "openai/gpt-oss-20b",
#'                   temperature = 0)
#'
#' # Generative: single-turn with multi-column injection
#' df |>
#'   llm_mutate(
#'     answer,
#'     prompt = "{question} (hint: {hint})",
#'     .config = cfg,
#'     .system_prompt = "Respond in one word."
#'   )
#'
#' # Generative: multi-turn via .messages (system + user)
#' df |>
#'   llm_mutate(
#'     advice,
#'     .messages = c(
#'       system = "You are a helpful zoologist. Keep answers short.",
#'       user   = "What is a key fact about this? {question} (hint: {hint})"
#'     ),
#'     .config = cfg
#'   )
#'
#' # Multimodal: include an image path with role 'file'
#' pics <- tibble::tibble(
#'   img    = c("path/to/cat.png", "path/to/dog.jpg"),
#'   prompt = c("Describe the image.", "Describe the image.")
#' )
#' pics |>
#'   llm_mutate(
#'     vision_desc,
#'     .messages = c(user = "{prompt}", file = "{img}"),
#'     .config = llm_config("openai","gpt-6-luna")
#'   )
#'
#' # Embeddings: output name becomes the prefix of embedding columns
#' emb_cfg <- llm_config("voyage", "voyage-3.5-lite",
#'                       embedding = TRUE)
#' df |>
#'   llm_mutate(
#'     vec,
#'     prompt  = "{question}",
#'     .config = emb_cfg,
#'     .after  = id
#'   )
#'
#' # Structured output: using .structured = TRUE (equivalent to llm_mutate_structured)
#' schema <- list(
#'   type = "object",
#'   properties = list(
#'     answer = list(type = "string"),
#'     confidence = list(type = "number")
#'   ),
#'   required = list("answer", "confidence")
#' )
#'
#' df |>
#'   llm_mutate(
#'     result,
#'     prompt = "{question}",
#'     .config = cfg,
#'     .structured = TRUE,
#'     .schema = schema
#'   )
#'
#' # Structured with shorthand
#' df |>
#'   llm_mutate(
#'     result = "{question}",
#'     .config = cfg,
#'     .structured = TRUE,
#'     .schema = schema
#'   )
#'
#' # Soft structured output with XML-like tags
#' df |>
#'   llm_mutate(
#'     result = "Extract the person's age and job from: {question}",
#'     .config = cfg,
#'     .tags = c("age", "job")
#'   )
#'
#' cities <- tibble::tibble(city = c("Cairo", "Lima"))
#' cities |>
#'   llm_mutate(
#'     geo = "Where is {city}? Give country and continent in their own tags.",
#'     .config = cfg,
#'     .system_prompt = paste(
#'       "Use XML tags for different parts of the answer, but do not nest tags.",
#'       "Return <country>...</country> and <continent>...</continent>."
#'     ),
#'     .tags = c("country", "continent")
#'   )
#' }
#' @export
#' @importFrom glue glue_data
llm_mutate <- function(.data,
                       output,
                       prompt = NULL,
                       .messages = NULL,
                       .config,
                       .system_prompt = NULL,
                       .before = NULL,
                       .after  = NULL,
                       .return = c("columns","text","object"),
                       .na_action = c("send", "skip", "error"),
                       .structured = FALSE,
                       .schema = NULL,
                       .fields = NULL,
                       .tags = NULL,
                       .rows_per_prompt = 1L,
                       .rowpack_payload = c("user", "system"),
                       .rowpack_recovery = c("halve_recursive", "halve_once",
                                           "singletons", "retry_same", "none"),
                       ..., .labels = NULL) {
  stopifnot(inherits(.config, "llm_config"))
  .na_action <- match.arg(.na_action)
  .ret_requested <- match.arg(.return)
  .batched <- .validate_rows_per_prompt(.rows_per_prompt)
  .rowpack_payload  <- match.arg(.rowpack_payload)
  .rowpack_recovery <- match.arg(.rowpack_recovery)

  before_name <- .llm_reloc_name(rlang::enquo(.before), .data)
  after_name  <- .llm_reloc_name(rlang::enquo(.after), .data)

  dots <- rlang::dots_list(...)

  if (missing(output)) {
    nm <- if (is.null(prompt) && is.null(.messages)) .llm_shorthand_name(dots)
    if (is.null(nm)) {
      stop("llm_mutate() requires an output column name, e.g. llm_mutate(score, ...) or use the shorthand llm_mutate(score = '<prompt>', ...).")
    }
    mapping <- dots[[nm]]
    dots[[nm]] <- NULL
    if (is.null(names(mapping))) {
      prompt <- as.character(mapping)[1L]
    } else {
      .messages <- mapping
      bad <- setdiff(names(.messages), .llmr_roles_allowed)
      if (length(bad)) {
        stop("Unsupported roles in shorthand mapping: ", paste(bad, collapse = ", "))
      }
    }
  } else {
    nm <- rlang::as_name(rlang::enquo(output))
  }

  if (!is.data.frame(.data)) stop("`.data` must be a data.frame or tibble; got: ", paste(class(.data), collapse = "/"))

  parsed <- isTRUE(.structured) || !is.null(.tags)
  address <- identical(.config$provider, "llamacpp") && is.null(.config$model_params$api_url) &&
    grepl("/", .config$model, fixed = TRUE)
  embedding <- .is_embedding_config(.config)
  if (address || (.batched && parsed) || embedding) {
    keep <- if (.na_action == "send") rep(TRUE, nrow(.data))
            else !.llm_na_rows(.data, prompt, .messages)
    if (.na_action == "error") .llm_check_missing(keep)
    if (address && any(keep)) {
      .config <- .llmr_local_config(.config)
      embedding <- .is_embedding_config(.config)
    }
  }
  if (.batched) .assert_batch_not_embedding(.config)
  if (!is.null(.labels) && (parsed || embedding)) {
    stop("Use `.labels` for free text only. For a JSON field, set an enum in `.schema`.",
         call. = FALSE)
  }
  if (parsed && .na_action == "skip") {
    stop("`.na_action = \"skip\"` is not supported together with `.structured` or `.tags`; ",
         "use \"error\" or filter the rows first.", call. = FALSE)
  }
  if (parsed && .ret_requested != "columns") {
    warning(if (isTRUE(.structured))
      "`.return` is ignored when `.structured = TRUE`; parsed columns are returned."
      else "`.return` is ignored when `.tags` is supplied; parsed columns are returned.",
      call. = FALSE)
    .ret_requested <- "columns"
  }

  if (.batched && parsed) {
    args <- list(.data = .data, output = rlang::sym(nm), prompt = prompt,
                 .messages = .messages, .config = .config, .system_prompt = .system_prompt,
                 .before = before_name, .after = after_name, .fields = .fields,
                 .rows_per_prompt = .rows_per_prompt, .rowpack_payload = .rowpack_payload,
                 .rowpack_recovery = .rowpack_recovery)
    if (isTRUE(.structured)) {
      args$.schema <- .schema
      return(do.call(llm_mutate_structured, c(args, dots)))
    }
    args$.tags <- .tags
    return(do.call(llm_mutate_tags, c(args, dots)))
  }

  if (embedding) {
    texts <- .llm_embedding_text(.data, prompt, .messages)
    mat <- do.call(.llm_embed_rows, c(list(texts = texts, keep = keep, config = .config), dots))
    if (!is.matrix(mat) || !ncol(mat)) mat <- matrix(NA_real_, nrow(.data), 1L)
    colnames(mat) <- paste0(nm, seq_len(ncol(mat)))
    added <- tibble::as_tibble(as.data.frame(mat, stringsAsFactors = FALSE))
    out <- dplyr::bind_cols(.llm_drop_clobbered(.data, names(added)), added)
    out <- .llm_relocate_added(out, names(added), before_name, after_name)
    return(.llm_record_run(out, .data, nm, .config, NULL, prompt, .messages, .system_prompt))
  }

  .llm_run_rows(.data, nm, prompt, .messages, .config, .system_prompt, dots,
                .structured, .schema, .fields, .tags, .labels,
                before = before_name, after = after_name, ret = .ret_requested,
                na_action = .na_action, rows_per_prompt = .rows_per_prompt,
                payload = .rowpack_payload, recovery = .rowpack_recovery)
}

# Embed the last user turn. Without one, combine the non-file text.
.llm_embedding_text <- function(data, prompt, .messages) {
  if (is.null(.messages)) {
    if (is.null(prompt)) stop("For embeddings, provide 'prompt' or '.messages' that yields a user text.")
    return(.llm_glue_rows(data, prompt, nrow(data)))
  }
  stopifnot(is.character(.messages), length(.messages) > 0)
  roles <- names(.messages) %||% rep("user", length(.messages))
  bad <- setdiff(roles, .llmr_roles_allowed)
  if (length(bad)) stop(sprintf("Unsupported roles in .messages: %s", paste(bad, collapse = ", ")))
  vapply(seq_len(nrow(data)), function(i) {
    msg <- .llm_eval_messages_one_row(data[i, , drop = FALSE], .messages)
    if ("user" %in% roles) as.character(tail(msg[roles == "user"], 1L))
    else paste(msg[roles != "file"], collapse = "\n\n")
  }, "")
}

.llm_check_missing <- function(keep) {
  if (all(keep)) return(invisible(NULL))
  stop("Rows with NA in their prompt template: ",
       paste(utils::head(which(!keep), 10L), collapse = ", "),
       if (sum(!keep) > 10L) " ..." else "",
       ". Use .na_action = \"skip\" or clean the data first.", call. = FALSE)
}

# Render before repeating so expressions see the original rows on every draw.
.llm_run_rows <- function(data, nm, prompt, messages, config, system, dots,
                          structured, schema, fields, tags, labels,
                          times = 1L, before = NULL, after = NULL, ret = "columns",
                          na_action = "send", rows_per_prompt = 1L,
                          payload = "user", recovery = "halve_recursive") {
  if (!is.null(messages) && !is.null(prompt)) {
    warning("Both '.messages' and 'prompt' supplied; 'prompt' will be ignored.")
    prompt <- NULL
  }
  structured <- isTRUE(structured)
  if (structured) tags <- NULL
  keys <- .llm_label_keys(labels)
  added <- character()
  templates <- list(.messages = messages, .system_prompt = system)
  if (structured) {
    config <- enable_structured_output(config, schema)
    validate <- dots[[".validate_local"]] %||% TRUE
    dots$.validate_local <- NULL
    if (is.null(fields) && !is.null(schema)) fields <- .auto_fields_from_schema(schema)
  } else if (!is.null(tags)) {
    tags <- .validate_tags(tags)
    templates <- .add_tag_prompt(messages, system, tags)
    added <- .tag_prompt(tags)
    fields <- fields %||% tags
  }
  msgs <- .llm_build_messages_df(data, prompt, templates$.messages, templates$.system_prompt,
                                  .na = if (na_action == "send") "" else NULL)
  n <- nrow(data)
  keep <- if (na_action == "send") rep(TRUE, n) else !vapply(msgs, anyNA, NA)
  if (na_action == "error") .llm_check_missing(keep)

  if (rows_per_prompt > 1L) {
    if (ret == "object") {
      stop(".return = \"object\" is not supported with .rows_per_prompt > 1.", call. = FALSE)
    }
    .assert_batchable(msgs)
    shared <- .rowpack_system(msgs, system)
    user <- .rowpack_text(msgs)
    packed <- .run_batched(config, user[keep], shared, mode = "plain",
                           rows_per_prompt = rows_per_prompt, rowpack_payload = payload,
                           rowpack_recovery = recovery, dots = dots, record = TRUE,
                           preserve_raw = !is.null(labels))
    res <- packed$rows
    added <- union(added, packed$instructions)
  } else if (times == 1L) {
    res <- do.call(call_llm_broadcast, c(list(config = config, messages = msgs[keep]), dots))
  } else {
    experiments <- tibble::tibble(
      .rep = rep(seq_len(times), each = n), .row = rep(seq_len(n), times),
      config = rep(list(config), n * times), messages = rep(msgs, times)
    )
    res <- do.call(call_llm_par, c(list(experiments), dots))
    res <- res[order(res$.rep, res$.row), , drop = FALSE]
  }
  if (times == 1L) res <- .llm_complete_rows(res, keep)

  raw <- ifelse(res$success %in% TRUE, res$response_text, NA_character_)
  if (!is.null(labels)) raw <- as.character(raw)
  value <- if (is.null(labels)) raw else .llm_match_labels(raw, labels, keys)
  unmatched <- if (!is.null(labels)) sum(res$success %in% TRUE & is.na(value)) else NA_integer_

  source <- nm
  if (times > 1L) {
    # Parse fields on their own so a source column cannot rename a field.
    if (structured || !is.null(tags)) {
      source <- ".reply"
      out <- tibble::tibble(!!source := raw)
    }
  } else if (ret == "columns") {
    out <- .assemble_mutate_columns(data, res, rlang::sym(nm), before, after,
                                    value = value, raw = if (!is.null(labels)) raw)
  } else {
    cols <- list()
    if (ret == "text" || !is.null(labels)) cols[[nm]] <- value
    if (!is.null(labels)) cols[[paste0(nm, "_raw")]] <- raw
    if (ret == "object") {
      cols[[paste0(nm, "_obj")]] <- lapply(seq_len(n), function(i) {
        if (isTRUE(res$success[i])) res$response[[i]] else NA
      })
    }
    out <- .llm_relocate_added(dplyr::mutate(data, !!!cols), names(cols), before, after)
  }

  prefix <- if (times > 1L) ".field." else ""
  if (structured) {
    out <- .llm_parse_fields(out, source, fields, schema, validate, prefix)
  } else if (!is.null(tags)) {
    out <- llm_parse_tags_col(out, tags, tags_col = source, fields = fields, prefix = prefix)
  }

  if (times > 1L) {
    if ((structured || !is.null(tags)) && length(fields) && !identical(fields, FALSE)) {
      # Keep user fields separate from parsing and validation diagnostics.
      dest <- names(fields) %||% fields
      values <- out[paste0(prefix, dest)]
      names(values) <- dest
      # Replicate columns have no separate validation flag.
      if (structured && !is.null(schema) && isTRUE(validate)) {
        invalid <- which(!out$structured_valid)
        if (length(invalid)) {
          for (field in names(values)) values[[field]][invalid] <- NA
        }
      }
    } else {
      values <- stats::setNames(list(value), nm)
      if (!is.null(labels)) values[[paste0(nm, "_raw")]] <- raw
    }
    out <- data
    for (field in names(values)) {
      for (i in seq_len(times)) {
        idx <- (i - 1L) * n + seq_len(n)
        out[[paste0(field, "_", i)]] <- values[[field]][idx]
      }
    }
  }
  calls <- if (rows_per_prompt > 1L) packed$calls else res
  .llm_record_run(out, data, nm, config, calls, prompt, messages, system,
                  added, labels, unmatched)
}
