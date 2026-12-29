example_config <- function(provider = "openai", model = "gpt-4.1-mini", ...) {
  llm_config(provider, model, api_key = llm_api_key_env("LLMR_EXAMPLE"), ...)
}

json_reply <- function(body, status = 200) {
  if (is.list(body)) {
    body <- jsonlite::toJSON(body, auto_unbox = TRUE, null = "null", digits = NA)
  }
  httr2::response(status_code = status, headers = list(`Content-Type` = "application/json"),
                  body = charToRaw(enc2utf8(body)))
}

chat_reply <- function(text, finish = "stop",
                       usage = list(prompt_tokens = 8, completion_tokens = 2)) {
  message <- list(role = "assistant", content = text)
  json_reply(list(id = "reply-1", model = "served-model", usage = usage,
                  choices = list(list(message = message, finish_reason = finish))))
}

# Supply one reply per request and let the test inspect the bodies sent.
# Sequential execution keeps the HTTP mock in scope for each row.
local_replies <- function(..., env = parent.frame()) {
  replies <- list(...)
  sent <- list()
  withr::local_envvar(LLMR_EXAMPLE = "fixture-value", .local_envir = env)
  previous <- setup_llm_parallel(strategy = "sequential")
  withr::defer(future::plan(previous), envir = env)
  old_log <- llm_log_disable()
  withr::defer(llm_log_enable(old_log), envir = env)
  httr2::local_mocked_responses(function(req) {
    i <- length(sent) + 1L
    sent[i] <<- list(req$body$data)
    if (length(replies) == 1L && is.function(replies[[1]])) return(replies[[1]](req))
    if (i > length(replies)) stop("Unexpected HTTP request")
    reply <- replies[[i]]
    if (is.character(reply)) return(chat_reply(reply))
    reply
  }, env = env)
  function() sent
}

tool_reply <- function(arguments, finish = "tool_calls") {
  request <- list(id = "call-1", type = "function",
                  `function` = list(name = "lookup", arguments = arguments))
  turn <- list(role = "assistant", content = NULL, tool_calls = list(request))
  json_reply(list(choices = list(list(message = turn, finish_reason = finish)),
                  usage = list(prompt_tokens = 6, completion_tokens = 3)))
}

# The server assigns A and B probabilities of 0.6 and 0.2. Other tokens
# account for the remaining mass outside this pair of choices.
local_token_model <- function(env = parent.frame()) {
  withr::local_envvar(LLAMACPP_API_KEY = "", .local_envir = env)
  top <- list(list(id = 1, token = "A", bytes = list(65), logprob = log(0.6)),
              list(id = 2, token = "B", bytes = list(66), logprob = log(0.2)))
  local_replies(function(req) {
    body <- req$body$data
    switch(basename(req$url),
      "models" = json_reply('{"data":[{"meta":{"n_ctx":512}}]}'),
      "apply-template" = json_reply(list(prompt = paste0(body$messages[[1]]$content, ": "))),
      "tokenize" = {
        if (!isTRUE(body$with_pieces)) return(json_reply('{"tokens":[3]}'))
        pieces <- strsplit(body$content, "")[[1]]
        tokens <- lapply(pieces, function(x) list(id = match(x, c("A", "B")), piece = x))
        json_reply(list(tokens = tokens))
      },
      "detokenize" = {
        pieces <- c("A", "B")[unlist(body$tokens)]
        json_reply(list(content = paste0(pieces, collapse = "")))
      },
      "completion" = {
        id <- if (length(body$logit_bias)) body$logit_bias[[1]][[1]] else 1
        token <- list(id = id, top_logprobs = top, logprob = if (id == 2) log(0.2) else log(0.6))
        json_reply(list(content = "A", stop_type = "eos", tokens_predicted = 1,
                        completion_probabilities = list(token)))
      },
      stop("Unexpected local endpoint")
    )
  }, env = env)
  llm_config("llamacpp", "demo", api_url = "https://example.invalid/v1/chat/completions")
}
