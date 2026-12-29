# Turn a multi-speaker transcript into alternating chat messages.

.llm_sanitize_turn <- function(text) {
  x <- as.character(text)
  x <- gsub("(?i)<\\|?im_(start|end|sep)\\|?>", " ", x, perl = TRUE)
  x <- gsub("(?im)^\\s*(system|assistant|user|developer|tool)\\s*:", "\\1 -",
            x, perl = TRUE)
  x
}

#' Make message roles alternate
#'
#' Some providers (Anthropic, Gemini) reject message arrays that start with a
#' non-system role other than `user` or have consecutive messages with the same
#' role. `ensure_alternating_messages()` merges leading `system` messages into
#' one system block and joins the content of adjacent messages with the same
#' role. It also makes sure the first non-system message has role `"user"`.
#'
#' Use it to prepare hand-built multi-turn arrays, such as those from
#' [transcript_as_messages()], for any supported provider. It does not use the
#' network or read or write files.
#'
#' To merge messages, their content must be scalar character values. If two
#' adjacent messages with the same role contain non-scalar content (for example
#' multimodal/list content), the function errors. Supply an array that is
#' already alternating in that case.
#'
#' @param messages A list of message objects, each `list(role=, content=)`. Any
#'   number of leading `system` messages is allowed. They are merged into one
#'   system block; most providers take system as a single top-level field.
#' @return A list of message objects that strictly alternates roles after the
#'   merged leading `system` block, beginning with `user`.
#' @seealso [transcript_as_messages()], [call_llm()]
#' @examples
#' msgs <- list(
#'   list(role = "system", content = "be terse"),
#'   list(role = "user",   content = "Ana: hello"),
#'   list(role = "user",   content = "Ben: hi"),     # adjacent user -> merged
#'   list(role = "assistant", content = "my prior reply"),
#'   list(role = "user",   content = "your turn")
#' )
#' ensure_alternating_messages(msgs)
#' @export
ensure_alternating_messages <- function(messages) {
  if (!is.list(messages) || length(messages) == 0L) return(messages)

  # Concatenating lists of multimodal parts as text would corrupt them.
  merge_two <- function(a, b) {
    if (!is.character(a) || length(a) != 1L || !is.character(b) || length(b) != 1L) {
      stop("ensure_alternating_messages(): cannot merge adjacent same-role ",
           "messages with non-scalar (e.g. multimodal/list) content. Supply a ",
           "message array that is already alternating, or use scalar text content.",
           call. = FALSE)
    }
    paste(a, b, sep = "\n")
  }

  # Anthropic and Gemini take one system block.
  sys <- NULL
  i <- 1L
  while (i <= length(messages) && identical(messages[[i]]$role, "system")) i <- i + 1L
  if (i > 1L) {
    sys_content <- messages[[1L]]$content
    if (i > 2L) for (j in 2L:(i - 1L)) sys_content <- merge_two(sys_content, messages[[j]]$content)
    sys <- list(role = "system", content = sys_content)
  }
  body <- if (i > length(messages)) list() else messages[i:length(messages)]
  if (length(body) == 0L) return(if (!is.null(sys)) list(sys) else messages)

  merge_runs <- function(msgs) {
    out <- list()
    for (m in msgs) {
      if (length(out) > 0L && identical(out[[length(out)]]$role, m$role)) {
        out[[length(out)]]$content <- merge_two(out[[length(out)]]$content, m$content)
      } else {
        out[[length(out) + 1L]] <- m
      }
    }
    out
  }

  out <- merge_runs(body)

  # A conversation containing only this speaker may begin with an assistant turn.
  if (!identical(out[[1]]$role, "user")) {
    out <- merge_runs(c(list(list(role = "user", content = "(continue)")), out))
  }

  if (!is.null(sys)) c(list(sys), out) else out
}

#' Convert a transcript to messages from one speaker's perspective
#'
#' The selected speaker's past turns become `assistant` messages. Other
#' speakers' turns become `user` messages labeled with their names.
#'
#' You can add a `system` message at the start and an `instruction` at the
#' end. [ensure_alternating_messages()] joins adjacent turns with the same
#' role and adds a leading user message when the first turn is an assistant
#' turn.
#'
#' @param transcript A data frame or tibble with character columns `speaker`
#'   and `text`, in chronological order. The function replaces missing text
#'   with `""` and stops if a speaker is missing.
#' @param speaker The current speaker's ID, matched against
#'   `transcript$speaker`. Rows with this speaker become `assistant` turns;
#'   all others become labeled `user` turns.
#' @param system Optional system text, such as a persona and standing
#'   instructions, placed as the leading `system` message. `NULL` to omit.
#' @param instruction Optional trailing instruction, such as the current
#'   question or a "your turn" cue, placed as the final `user` message.
#'   `NULL` to omit.
#' @param label A function `(speaker_id) -> prefix` that supplies the text
#'   label for other speakers' turns. The default labels turns as `"<id>: "`.
#'   The speaker's own turns are never labeled.
#' @param sanitize If `TRUE` (default), replace the colon in role headers
#'   and remove chat control tokens such as `<|im_start|>` from other
#'   speakers' text.
#' @param ensure_final_user The default `TRUE` appends a `user` message
#'   containing `"(continue)"` when the last turn is the selected speaker's
#'   and `instruction` is `NULL` or empty. Set `FALSE` to leave off this cue.
#' @return A list of message objects (`list(role=, content=)`) for
#'   [call_llm()]. After any system message, the conversation starts with
#'   a user message and alternates user and assistant roles.
#' @seealso [ensure_alternating_messages()], [call_llm()]
#' @examples
#' tx <- data.frame(
#'   speaker = c("Ana", "Ben", "Cy"),
#'   text    = c("I think we ban it.", "Too costly for renters.", "Phase it in."),
#'   stringsAsFactors = FALSE
#' )
#' # From Ben's perspective: his line is assistant, Ana's and Cy's are user.
#' transcript_as_messages(tx, speaker = "Ben",
#'                        system = "You are Ben, a renter.",
#'                        instruction = "Your turn, Ben.")
#' @export
transcript_as_messages <- function(transcript, speaker,
                                   system = NULL, instruction = NULL,
                                   label = function(id) paste0(id, ": "),
                                   sanitize = TRUE,
                                   ensure_final_user = TRUE) {
  if (!is.data.frame(transcript))
    stop("`transcript` must be a data.frame/tibble with `speaker` and `text` columns.",
         call. = FALSE)
  if (!all(c("speaker", "text") %in% names(transcript)))
    stop("`transcript` must have columns `speaker` and `text`.", call. = FALSE)
  if (length(speaker) != 1L || is.na(speaker))
    stop("`speaker` must be a single non-NA value.", call. = FALSE)

  spk <- as.character(transcript$speaker)
  txt <- as.character(transcript$text)
  # A missing speaker cannot be labeled or matched against `speaker`; reject it.
  # Missing text is coerced to "" so it does not become the literal string "NA".
  if (any(is.na(spk)))
    stop("`transcript$speaker` has missing values; every turn needs a speaker.",
         call. = FALSE)
  txt[is.na(txt)] <- ""

  msgs <- list()
  if (!is.null(system) && nzchar(system))
    msgs[[length(msgs) + 1L]] <- list(role = "system", content = as.character(system))

  clean <- if (sanitize) .llm_sanitize_turn else identity
  for (i in seq_along(spk)) {
    if (identical(spk[i], as.character(speaker))) {
      # own turn -> assistant, verbatim, no label
      msgs[[length(msgs) + 1L]] <- list(role = "assistant", content = txt[i])
    } else {
      msgs[[length(msgs) + 1L]] <- list(role = "user",
        content = paste0(label(spk[i]), clean(txt[i])))
    }
  }

  if (!is.null(instruction) && nzchar(instruction))
    msgs[[length(msgs) + 1L]] <- list(role = "user", content = as.character(instruction))

  # A final assistant turn needs a user cue to start another turn.
  if (isTRUE(ensure_final_user) && length(msgs) &&
      identical(msgs[[length(msgs)]]$role, "assistant")) {
    msgs[[length(msgs) + 1L]] <- list(role = "user", content = "(continue)")
  }

  ensure_alternating_messages(msgs)
}
