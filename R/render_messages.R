# Render message templates on input rows and fill experiment placeholders.

.llm_roles <- function(messages) {
  roles <- names(messages) %||% rep("user", length(messages))
  roles[is.na(roles) | roles == ""] <- "user"
  roles
}

.llmr_roles_allowed <- c("system", "user", "assistant", "file")

.llm_eval_messages_one_row <- function(row_df, tpl_vec, .na = "") {
  out <- vapply(unname(tpl_vec), function(s)
    as.character(glue::glue_data(row_df, s, .na = .na)), "")
  names(out) <- .llm_roles(tpl_vec)
  out
}

# A constant template returns one string even when the frame has many rows.
.llm_glue_rows <- function(data, template, n, .na = "") {
  out <- as.character(glue::glue_data(data, template, .na = .na))
  if (length(out) == 1L && n != 1L) out <- rep(out, n)
  out
}

.llm_build_messages_df <- function(df, prompt = NULL, .messages = NULL,
                                   .system_prompt = NULL, .na = "") {
  n <- nrow(df)
  if (is.null(n) || is.na(n)) {
    stop("Internal: `.data` has no rows; ensure you pass a data.frame/tibble.")
  }

  msgs <- vector("list", n)

  if (!is.null(.messages)) {
    stopifnot(is.character(.messages), length(.messages) > 0)
    bad <- setdiff(.llm_roles(.messages), .llmr_roles_allowed)
    if (length(bad)) {
      stop(sprintf("Unsupported roles in .messages: %s",
                   paste(bad, collapse = ", ")))
    }
    for (i in seq_len(n)) {
      row_msg <- .llm_eval_messages_one_row(df[i, , drop = FALSE], .messages, .na)
      if (!is.null(.system_prompt) && !"system" %in% names(row_msg)) {
        row_msg <- c(system = .system_prompt, row_msg)
      }
      msgs[[i]] <- row_msg
    }
  } else {
    if (is.null(prompt)) stop("Either 'prompt' or '.messages' must be provided.")
    user_txt <- .llm_glue_rows(df, prompt, n, .na)
    for (i in seq_len(n)) {
      if (is.null(.system_prompt)) {
        msgs[[i]] <- as.character(user_txt[i])
      } else {
        msgs[[i]] <- c(system = .system_prompt, user = as.character(user_txt[i]))
      }
    }
  }

  msgs
}

# An experiment message may contain JSON or code. Replace only names
# found in the row, without evaluating expressions or inserted text.
.llmr_fill_columns <- function(s, row) {
  none <- character(0)
  if (length(s) != 1L || is.na(s) || !grepl("{", s, fixed = TRUE)) {
    return(list(text = s, unmatched = none))
  }
  hits <- gregexpr("\\{\\{[^{}]*\\}\\}|\\{[^{}]*\\}", s, perl = TRUE)
  tokens <- regmatches(s, hits)[[1]]
  if (!length(tokens)) return(list(text = s, unmatched = none))
  unmatched <- none
  filled <- vapply(tokens, function(tok) {
    # Doubled braces protect the inner name.
    if (startsWith(tok, "{{") && endsWith(tok, "}}")) return(tok)
    name <- trimws(substr(tok, 2L, nchar(tok) - 1L))
    if (name %in% names(row)) {
      v <- row[[name]]
      if (is.list(v)) v <- v[[1L]]
      if (is.atomic(v) && length(v) == 1L) {
        return(if (is.na(v)) "" else as.character(v))
      }
    }
    if (grepl("^[A-Za-z.][A-Za-z0-9._]*$", name)) unmatched <<- c(unmatched, name)
    tok
  }, character(1), USE.NAMES = FALSE)
  regmatches(s, hits) <- list(filled)
  list(text = s, unmatched = unmatched)
}

.llmr_fill_experiment_messages <- function(ex) {
  meta <- setdiff(names(ex), c("config", "messages"))
  unmatched <- character(0)
  msgs <- lapply(seq_len(nrow(ex)), function(i) {
    msg <- ex$messages[[i]]
    if (!is.character(msg)) return(msg)
    row <- ex[i, meta, drop = FALSE]
    for (k in seq_along(msg)) {
      r <- .llmr_fill_columns(msg[[k]], row)
      msg[[k]] <- r$text
      unmatched <<- c(unmatched, r$unmatched)
    }
    msg
  })
  unmatched <- unique(unmatched)
  if (length(unmatched)) {
    shown <- paste0("{", utils::head(unmatched, 5L), "}", collapse = ", ")
    more <- if (length(unmatched) > 5L) sprintf(" and %d more", length(unmatched) - 5L) else ""
    warning(sprintf(paste0(
      "Placeholder(s) %s%s match no metadata column of `experiments` and were ",
      "sent as written."), shown, more), call. = FALSE)
  }
  msgs
}
