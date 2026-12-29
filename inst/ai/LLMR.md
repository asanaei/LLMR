---
name: llmr
description: Code text, compare models and repeat studies with language models in R.
---

# LLMR in R

Install with `install.packages("LLMR")`. A hosted call sends data to a
provider and may cost money. Keep keys in `~/.Renviron`. LLMR looks for
`<PROVIDER>_API_KEY` and then `<PROVIDER>_KEY` at call time. A missing key
is an error. Never put a key in code or print it. See `vignette("setup")`.

## Ask one question

```r
library(LLMR)
cfg <- llm_config("groq", "openai/gpt-oss-20b", reasoning_effort = "low")
r <- call_llm(cfg, c(system = "One word only.", user = "Capital of Chile?"))
as.character(r)
finish_reason(r)
tokens(r)
r$adjustments
r$model_version
```

`call_llm()` accepts a string, a vector named by role, or a list of
`list(role = ..., content = ...)` turns. For a model that reads images,
try `call_llm(llm_config("openai", "gpt-6-luna"), c(user = "Describe the plot.", file = "plot.png"))`.
A chat reply is an `llmr_response`. `r$ts` gives its original time.

Thinking counts against `max_tokens`. Set `reasoning_effort` on models
that take it. Use `thinking = FALSE` where the model can turn it off.
Claude models that think by default get a 16000-token cap unless you
set one. Check `adjustments` for omitted settings. If you vary a setting
the model rejects, rejected rows fail before sending. With a custom
`api_url`, supply settings your server accepts.

## Code a data frame

```r
rides <- data.frame(text = c("Fares doubled.", "Add a night bus.", "Too late."),
                    human = c("fare", "timing", NA))
ask <- "Classify this comment. Reply fare or timing. {text}"
labels <- c("fare", "timing")
llm_preview(rides, ask, .config = cfg, .labels = labels)
llm_log_enable("rides.jsonl", reuse = TRUE)
coded <- llm_mutate(rides, topic, ask, .config = cfg, .labels = labels)
llm_log_disable()
coded[c("topic", "topic_raw", "topic_ok", "topic_finish")]
llm_usage(coded)
llm_failures(coded)
diagnostics(coded)
cat(report(coded))
llm_agreement(coded, cols = "topic", reference = "human")$reference
```

Write the choices in the message. `.labels` matches whole replies.
Character choices give a factor and numeric choices give numbers.
An unmatched reply gives `NA` even when `topic_ok` is true.
`accuracy` counts unresolved replies as errors. `accuracy_resolved`
excludes them. Both exclude missing hand codes.

For a vector, use `llm_fn(rides$text, "Summarize {x}", cfg)`.
For a data frame, `llm_mutate(rides, short = "Summarize {text}", .config = cfg)`
adds diagnostics by default. Set `.na_action = "skip"` for missing
inputs in plain text mode. `.rows_per_prompt = 2` groups rows. Look for
`short_rowpack`, `short_rpn` and `short_rpi` when rows share a reply.

## Reuse the log

```r
calls <- llm_log_read("rides.jsonl")
llm_usage(calls)
llm_failures(calls)
cat(report(calls))
llm_log_enable("rides.jsonl", reuse = "only")
again <- llm_mutate(rides, topic, ask, .config = cfg, .labels = labels)
llm_log_disable()
diagnostics(again)$n_reused
```

Each row represents a reply or a failed call. `calls$record[[1]]` holds all
the log has about the first one: `request`, `response`, and `files` for
attachments. Protect the log. It stores messages and raw replies by default.
`include_messages = FALSE` omits both and prevents reuse. Each time you
open the path, identical requests start at draw one. `reuse = FALSE`
sends every call. `TRUE` sends only missing calls. `"only"` sends none
and reports a miss as `llmr_reuse_miss` or a failed row. A reused reply
keeps its original usage. Chat replies have `reused = TRUE`. Streams
repeat the callback with the saved chunks. Local token calls can reuse
replies without a running server. Keep the same batch size for embeddings.
At 12 bytes per number, 1,000 vectors of length 1,536 take about 18 MB.
Use `parse_embeddings(calls)` on rows for one embedding model.

Pass `calls` to `llm_parse_structured_col()` or `llm_parse_tags_col()` to
parse text again. To ask another model, select the `messages` column of
complete text requests, add a `config` list-column and call `call_llm_par()`.
Leave `memoize` off for reuse. See `?llm_log_enable` for limits and for
logging in workers you start yourself.

## Extract fields and repeat measurements

```r
schema <- list(type = "object", properties = list(
  topic = list(type = "string", enum = as.list(labels))),
  required = list("topic"), additionalProperties = FALSE)
draws <- llm_replicate(rides, answer, ask, cfg, .times = 3,
                       .structured = TRUE, .schema = schema)
scores <- llm_agreement(draws, prefix = "topic", reference = "human", levels = labels)
scores$summary
scores$by_label
scores$confusion
tagged <- llm_mutate(rides, answer = "Give a topic and reason. {text}",
                     .tags = c("topic", "reason"), .config = cfg)
```

For one draw, use `llm_mutate()` with `.structured = TRUE` and `.schema`.
Check `structured_ok` for parsing and `structured_valid` for validation
with jsonvalidate. Use `enum` for JSON fields. Reserve `.labels` for
free text. For tags, inspect `tags_ok` and the extracted values.

OpenAI accepts schemas on Chat and Responses. Claude uses native JSON
on Sonnet and Opus from 5.5 and a schema tool on Haiku 5.5. Gemini uses
`responseJsonSchema`. On DeepSeek, describe every JSON field in the
message and validate locally. See `vignette("about-schema")`.

## Compare models and manage costs

```r
cfg2 <- llm_config("deepseek", "deepseek-flash", thinking = FALSE)
design <- build_factorial_experiments(
  list(cfg, cfg2), c("Name a city in Peru.", "Name a city in Chile."),
  repetitions = 2)
study <- call_llm_par(design, max_workers = 2)
llm_failures(study)
llm_usage(study)
cat(report(study))
call_llm_sweep(cfg2, "temperature", c(0, 0.5), "Describe Lima.")
```

`llm_par_resume(study)` retries failed rows. Successful truncated replies
stay. `llm_usage()` accepts a `price_table` with `model`, `input` and
`output` per million tokens and optional `cached`. Check `n_unknown_tokens`.
For deferred work, use `job <- llm_batch_submit(cfg, llm_render_messages(rides, ask), state_path = "rides.rds")`,
check `llm_batch_status(job)` and collect `llm_batch_fetch(job)` after completion.

## Chat, streaming and tools
```r
chat <- chat_session(cfg, system = "Be brief.")
chat$send("Explain random sampling.")
call_llm_stream(cfg, "Describe a panel survey.")
size <- llm_tool(function() nrow(rides), "size", "Count comments.")
approve <- function(call, loop) {
  if (!is.null(call) && readline("Share the count? [y/N] ") != "y")
    return(list(action = "deny", message = "Permission denied."))
  NULL
}
r <- call_llm_tools(cfg, "Count comments with size.", size, on_tool_call = approve)
r$tool_history
r$tool_loop$status
```

`tokens(r)` covers the last turn. `r$tool_loop` gives totals.
Pass a paused `r$tool_loop$state` back whole as `state` with the same
tools and configuration. Tools can run again during log reuse.
The default 600-second timeout limits silence for streams and total
request time otherwise. LLMR does not retry `llmr_api_timeout_error`.

## Work locally
```r
llm_local_models()
llm_local_install("gemma-3-270m")
local <- llm_config("llamacpp", "gemma-3-270m")
llm_local_status()
llm_next_token(local, prompt = "The capital of Peru is", top_n = 5)
llm_continue(local, messages = "Name a city.", prefill = "I chose", n = 2)
llm_score(local, " Lima.", prompt = "The capital of Peru is")
llm_choice_probs(local, c(" Lima", " Quito"), prompt = "The capital of Peru is")
emb <- llm_config("llamacpp", "mxbai-embed-xsmall")
get_batched_embeddings(rides$text, emb)
llm_local_stop()
```

The console asks before a download. Use `accept_license = TRUE` only
with the user's agreement. See `vignette("local-models")` for Hugging
Face addresses and device selection.
