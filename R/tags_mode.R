# Request and parse fields wrapped in XML-like tags.

.validate_tags <- function(tags) {
  tags <- as.character(tags)
  bad <- !length(tags) || anyNA(tags) || any(!nzchar(tags)) ||
    any(!grepl("^[A-Za-z][A-Za-z0-9_.-]*$", tags))
  if (isTRUE(bad)) {
    stop("`.tags` must be a non-empty character vector of simple tag names.")
  }
  unique(tags)
}

# A field named like a row marker would split the reply at the wrong place.
.llm_rowlike_tags <- function(tags) {
  tags[grepl("^row[_-]?[0-9]+$", tags, ignore.case = TRUE)]
}

.assert_tags_not_rowlike <- function(tags) {
  bad <- .llm_rowlike_tags(tags)
  if (length(bad)) {
    stop("Tag name(s) ", paste(shQuote(bad), collapse = ", "),
         " collide with the <row_N> markers used by batched mode ",
         "(.rows_per_prompt > 1). Rename the tag or use .rows_per_prompt = 1.",
         call. = FALSE)
  }
  invisible(tags)
}

.escape_regex <- function(x) {
  gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", x, perl = TRUE)
}

.tag_prompt <- function(tags) {
  tag_lines <- paste0("<", tags, ">...</", tags, ">")
  paste(
    c(
      "Return only XML-like tags with these tag names.",
      tag_lines,
      "Do not include prose, Markdown, or code fences outside the tags."
    ),
    collapse = "\n"
  )
}

.add_tag_prompt <- function(.messages, .system_prompt, tags) {
  instruction <- .tag_prompt(tags)

  if (!is.null(.messages)) {
    if (is.list(.messages) && length(.messages) > 0 &&
        is.list(.messages[[1]]) && !is.null(.messages[[1]]$role)) {
      is_sys <- vapply(.messages, function(x) identical(x$role, "system"), logical(1))
      if (any(is_sys)) {
        idx <- which(is_sys)[1]
        .messages[[idx]]$content <- paste(.messages[[idx]]$content, instruction, sep = "\n\n")
      } else {
        .messages <- c(list(list(role = "system", content = instruction)), .messages)
      }
      return(list(.messages = .messages, .system_prompt = .system_prompt))
    }

    if (is.character(.messages)) {
      if (is.null(names(.messages))) {
        names(.messages) <- rep("user", length(.messages))
      }
      sys <- which(names(.messages) == "system")
      if (length(sys)) {
        .messages[[sys[[1]]]] <- paste(.messages[[sys[[1]]]], instruction, sep = "\n\n")
      } else {
        .messages <- c(system = instruction, .messages)
      }
      return(list(.messages = .messages, .system_prompt = .system_prompt))
    }
  }

  list(
    .messages = NULL,
    .system_prompt = paste(c(.system_prompt, instruction), collapse = "\n\n")
  )
}

.decode_tag_entities <- function(x) {
  x <- gsub("&lt;", "<", x, fixed = TRUE)
  x <- gsub("&gt;", ">", x, fixed = TRUE)
  x <- gsub("&quot;", "\"", x, fixed = TRUE)
  x <- gsub("&apos;", "'", x, fixed = TRUE)
  gsub("&amp;", "&", x, fixed = TRUE)
}

.coerce_tag_col <- function(vals, n) {
  nonnull <- vals[!vapply(vals, is.null, logical(1))]
  if (!length(nonnull)) return(rep(NA_character_, n))

  scalar <- vapply(nonnull, function(x) is.atomic(x) && length(x) == 1L, logical(1))
  if (!all(scalar)) return(vals)

  chr <- vapply(vals, function(x) {
    if (is.null(x)) NA_character_ else as.character(x)
  }, character(1))

  ok_num <- !is.na(chr) & nzchar(trimws(chr))
  if (any(ok_num) && all(!ok_num | !is.na(suppressWarnings(as.numeric(chr))))) {
    return(suppressWarnings(as.numeric(chr)))
  }

  low <- tolower(chr)
  ok_log <- !is.na(low) & low %in% c("true", "false")
  if (any(ok_log) && all(is.na(low) | ok_log)) {
    out <- rep(NA, n)
    out[ok_log] <- low[ok_log] == "true"
    return(out)
  }

  chr
}

#' Parse XML-like tags emitted by an LLM
#'
#' Extracts simple XML-like tags from a single string or [llmr_response], such
#' as `<age>21</age>` and `<job>student</job>`. Use it for simple structured
#' output; it is not intended for full XML validation.
#'
#' @param x A single string or [llmr_response].
#' @param tags Character vector of tag names to extract.
#' @return A named list of extracted tag values, or `NULL` when no requested tag
#'   is found.
#'
#' @examples
#' llm_parse_tags("<age>21</age><job>student</job>", tags = c("age", "job"))
#'
#' @seealso [llm_parse_tags_col()], [llm_mutate_tags()]
#' @export
llm_parse_tags <- function(x, tags) {
  tags <- .validate_tags(tags)
  if (inherits(x, "llmr_response")) x <- x$text %||% ""
  if (!is.character(x) || length(x) == 0) return(NULL)

  s <- as.character(x[[1]])
  if (is.na(s) || !nzchar(s)) return(NULL)

  s <- .strip_code_fences(s)
  out <- list()
  for (tag in tags) {
    tag_pat <- .escape_regex(tag)
    pat <- paste0("(?is)<\\s*", tag_pat, "(?:\\s+[^>]*)?>\\s*(.*?)\\s*</\\s*", tag_pat, "\\s*>")
    hit <- regmatches(s, regexec(pat, s, perl = TRUE))[[1]]
    if (length(hit) >= 2L) {
      out[[tag]] <- .decode_tag_entities(trimws(hit[[2]]))
    }
  }

  if (!length(out)) NULL else out
}

#' Parse XML-like tag fields from a column
#'
#' Appends `tags_ok`, `tags_data`, and one column per requested tag or field.
#'
#' @param .data data.frame/tibble.
#' @param tags Character vector of tag names to parse.
#' @param tags_col Column name to parse from. Default `"response_text"`.
#' @param fields `NULL` to extract all tags, a character vector of tags, a named
#'   vector such as `c(person_age = "age")`, or `FALSE` to skip field extraction.
#' @param prefix Optional prefix for extracted columns.
#' @return `.data` with tag diagnostics and extracted columns.
#'
#' @examples
#' df <- data.frame(response_text = "<age>21</age><job>student</job>")
#' llm_parse_tags_col(df, tags = c("age", "job"))
#' llm_parse_tags_col(df, tags = c("age", "job"), fields = c(person_age = "age"))
#'
#' @seealso [llm_parse_tags()], [llm_mutate_tags()], [llm_parse_structured_col()]
#' @export
llm_parse_tags_col <- function(.data, tags, tags_col = "response_text", fields = NULL, prefix = "") {
  tags <- .validate_tags(tags)
  if (!is.data.frame(.data)) {
    .data <- as.data.frame(.data, stringsAsFactors = FALSE)
  }
  n <- nrow(.data)
  out <- .data
  fields <- if (is.null(fields)) tags else fields

  src <- .data[[tags_col]]
  parsed <- lapply(seq_len(n), function(i) llm_parse_tags(src[[i]], tags = tags))
  out$tags_ok <- vapply(parsed, function(x) !is.null(x) && all(tags %in% names(x)), TRUE)
  out$tags_data <- parsed
  if (!identical(fields, FALSE)) {
    dest <- names(fields) %||% fields
    for (i in seq_along(fields)) {
      col <- .llm_field_name(prefix, dest[[i]], names(out), c("tags_ok", "tags_data"), "extracted tag")
      vals <- lapply(parsed, function(x) x[[fields[[i]]]])
      out[[col]] <- .coerce_tag_col(vals, n)
    }
  }
  tibble::as_tibble(out)
}

#' Data-frame mutate with XML-like tag output
#'
#' This variant of [llm_mutate()] asks the model to return simple XML-like tags
#' and parses them into columns.
#'
#' @inheritParams llm_mutate
#' @param .tags Character vector of tag names to request and parse.
#' @param .fields `NULL` to extract all tags, a character vector of tags, a named
#'   vector such as `c(person_age = "age")`, or `FALSE` to keep only `tags_data`.
#'
#' @details
#' The returned data frame includes these columns.
#' \describe{
#'   \item{`tags_ok`}{`TRUE` when all requested tags were found.}
#'   \item{`tags_data`}{A list-column of parsed tag lists.}
#'   \item{tag columns}{One column per requested tag or field. The function
#'   converts scalar columns to numeric or logical when all non-missing values
#'   allow it.}
#' }
#'
#' @section Shorthand syntax:
#' \preformatted{
#' df |> llm_mutate_tags(result = "{text}", .tags = c("age", "job"),
#'                       .config = cfg)
#' }
#'
#' @examples
#' \dontrun{
#' df <- tibble::tibble(city = c("Cairo", "Lima"))
#' cfg <- llm_config("groq", "openai/gpt-oss-20b", temperature = 0)
#'
#' df |>
#'   llm_mutate_tags(
#'     geo = "Where is {city}? Give country and continent in their own tags.",
#'     .config = cfg,
#'     .system_prompt = paste(
#'       "Use XML tags for different parts of the answer, but do not nest tags.",
#'       "Return <country>...</country> and <continent>...</continent>."
#'     ),
#'     .tags = c("country", "continent")
#'   )
#' }
#'
#' @return `.data` with the output column, the diagnostic columns, `tags_ok`,
#'   `tags_data`, and one column per requested tag or field.
#' @seealso [llm_mutate()], [llm_parse_tags()], [llm_parse_tags_col()],
#'   [llm_mutate_structured()], [llm_parse_structured_col()]
#' @export
llm_mutate_tags <- function(.data,
                            output,
                            prompt = NULL,
                            .messages = NULL,
                            .config,
                            .system_prompt = NULL,
                            .before = NULL,
                            .after = NULL,
                            .tags,
                            .fields = NULL,
                            .rows_per_prompt = 1L,
                            .rowpack_payload = c("user", "system"),
                            .rowpack_recovery = c("halve_recursive", "halve_once",
                                                "singletons", "retry_same", "none"),
                            ...) {
  tags <- .validate_tags(.tags)
  output_missing <- missing(output)
  before_name <- .llm_reloc_name(rlang::enquo(.before), .data)
  after_name  <- .llm_reloc_name(rlang::enquo(.after), .data)
  dots <- rlang::dots_list(...)
  .batched <- .validate_rows_per_prompt(.rows_per_prompt)
  .rowpack_payload  <- match.arg(.rowpack_payload)
  .rowpack_recovery <- match.arg(.rowpack_recovery)

  if (.batched) {
    .assert_batch_not_embedding(.config)
    .assert_tags_not_rowlike(tags)
    return(.llm_mutate_tags_batched(
      .data = .data,
      output = if (output_missing) NULL else rlang::ensym(output),
      prompt = prompt, .messages = .messages, .config = .config,
      .system_prompt = .system_prompt,
      .before = before_name, .after = after_name,
      tags = tags, .fields = .fields,
      .rows_per_prompt = .rows_per_prompt, .rowpack_payload = .rowpack_payload,
      .rowpack_recovery = .rowpack_recovery, dots = dots))
  }

  if (!is.null(dots[[".labels"]])) {
    stop("Use `.labels` for free text only.", call. = FALSE)
  }
  turns <- .add_tag_prompt(.messages, .system_prompt, tags)
  args <- list(.data = .data, prompt = prompt, .messages = turns$.messages,
               .config = .config, .system_prompt = turns$.system_prompt,
               .before = before_name, .after = after_name, .return = "columns")
  if (output_missing) {
    nm <- .llm_shorthand_name(dots)
    if (is.null(nm)) stop("Could not determine output column name from shorthand syntax")
  } else {
    args$output <- rlang::ensym(output)
    nm <- rlang::as_name(args$output)
  }
  raw <- do.call(llm_mutate, c(args, dots))
  out <- llm_parse_tags_col(raw, tags, tags_col = nm, fields = .fields)
  runs <- attr(raw, "llmr_run")
  # In shorthand, an inline system turn takes precedence over the separate
  # system text that carries the tags.
  inline <- output_missing && "system" %in% names(runs[[nm]]$messages)
  if (!output_missing) runs[[nm]]["messages"] <- list(.messages)
  runs[[nm]]["system_prompt"] <- list(.system_prompt)
  if (!inline) runs[[nm]]$instructions <- union(.tag_prompt(tags), runs[[nm]]$instructions)
  attr(out, "llmr_run") <- runs
  out
}

#' Vectorized LLM with tag extraction
#'
#' This variant of [llm_fn()] adds tag instructions, calls the model with
#' [call_llm_broadcast()], and parses XML-like tags from each response.
#'
#' @inheritParams llm_fn
#' @param .tags Character vector of tag names to request and parse.
#' @param .fields `NULL` to extract all tags, a character vector of tags, a named
#'   vector such as `c(person_age = "age")`, or `FALSE` to skip field extraction.
#' @param .return One of `c("columns","text","object")`. `"columns"` returns a
#'   tibble with the parsed tag columns and diagnostics; `"text"` returns the
#'   raw response text or `NA` if any requested tag is missing. `"object"`
#'   returns a list of parsed tags per row, even when `.rows_per_prompt`
#'   groups several rows in one request. See [llm_fn()] for how LLMR
#'   matches those replies to rows.
#' @return A tibble with parsed tag columns and diagnostics when `.return` is
#'   `"columns"` (the default), a character vector of raw responses when it is
#'   `"text"`, or a list of parsed tag data with one element per row when it is
#'   `"object"`.
#' @seealso [llm_fn()], [llm_mutate_tags()], [llm_parse_tags_col()],
#'   [call_llm_par_tags()]
#' @export
llm_fn_tags <- function(x,
                        prompt,
                        .config,
                        .system_prompt = NULL,
                        ...,
                        .tags,
                        .fields = NULL,
                        .return = c("columns", "text", "object"),
                        .rows_per_prompt = 1L,
                        .rowpack_payload = c("user", "system"),
                        .rowpack_recovery = c("halve_recursive", "halve_once",
                                            "singletons", "retry_same", "none")) {
  tags <- .validate_tags(.tags)
  .return <- match.arg(.return)
  .batched <- .validate_rows_per_prompt(.rows_per_prompt)
  .rowpack_payload  <- match.arg(.rowpack_payload)
  .rowpack_recovery <- match.arg(.rowpack_recovery)

  if (.batched) {
    .assert_batch_not_embedding(.config)
    .assert_tags_not_rowlike(tags)
    user_txt <- if (is.data.frame(x)) .llm_glue_rows(x, prompt, nrow(x)) else
      .llm_glue_rows(list(x = x), prompt, length(x))
    out <- .run_batched(
      config = .config, per_row_texts = as.character(user_txt),
      system_text = .system_prompt, mode = "tags", tags = tags,
      rows_per_prompt = .rows_per_prompt, rowpack_payload = .rowpack_payload,
      rowpack_recovery = .rowpack_recovery, dots = rlang::dots_list(...))
  } else {
    prompted <- .add_tag_prompt(NULL, .system_prompt, tags)
    out <- llm_fn(x, prompt, .config = .config, .system_prompt = prompted$.system_prompt,
                  ..., .return = "columns")
  }
  out2 <- llm_parse_tags_col(out, tags = tags,
                             tags_col = "response_text",
                             fields = .fields)

  if (.return == "text") {
    return(ifelse(out2$tags_ok,
                  out2$response_text,
                  NA_character_))
  }
  if (.return == "object") return(out2$tags_data)
  out2
}

#' Parallel experiments with tag parsing
#'
#' Adds tag instructions to each experiment row, runs [call_llm_par()], and
#' parses XML-like tags from each response with [llm_parse_tags_col()].
#'
#' Character messages may use `{column}` to refer to metadata columns in
#' `experiments` (all columns except `config` and `messages`). Each placeholder
#' is replaced with the row's value as text. Nothing inside braces is evaluated.
#' Braces that do not name a column, such as those in example JSON or LaTeX,
#' are sent as written. Doubled braces such as `{{column}}` are also sent as
#' written, so templates from Jinja, Mustache, or Handlebars reach the model
#' unchanged. If a placeholder looks like a name but matches no column, it is
#' sent as written and a warning is issued.
#'
#' @param experiments Tibble with `config` and `messages` list-columns.
#' @param .tags Character vector of tag names to request and parse.
#' @param .fields `NULL` to extract all tags, a character vector of tags, a named
#'   vector such as `c(person_age = "age")`, or `FALSE` to skip field extraction.
#' @param ... Passed to [call_llm_par()].
#' @return A tibble of class `llmr_experiment`, containing the [call_llm_par()]
#'   result with XML-like tags parsed by [llm_parse_tags_col()]. It adds
#'   `tags_ok`, `tags_data`, and one column per requested tag or field.
#' @seealso [call_llm_par()], [llm_parse_tags_col()], [llm_fn_tags()],
#'   [llm_mutate_tags()]
#' @export
call_llm_par_tags <- function(experiments, .tags, .fields = NULL, ...) {
  stopifnot(is.data.frame(experiments),
            all(c("config", "messages") %in% names(experiments)))
  tags <- .validate_tags(.tags)

  ex <- experiments
  filled <- .llmr_fill_experiment_messages(ex)
  ex$messages <- lapply(filled, function(msg) {
    prompted <- .add_tag_prompt(msg, NULL, tags)
    prompted$.messages %||% msg
  })

  res <- call_llm_par(ex, ...)
  out <- llm_parse_tags_col(res, tags = tags,
                            tags_col = "response_text",
                            fields = .fields)

  class(out) <- unique(c("llmr_experiment", class(out)))
  out
}
