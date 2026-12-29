# LLMR 0.10.0

* Current Claude, GPT, and Gemini models work, with effort, thinking, schemas, and tools.
* A setting the model rejects is left out and recorded. A sweep over it fails.
* The log keeps every reply in full: chat, streams, embeddings, batches, local models. `llm_log_read()` returns a data frame.
* `llm_log_enable(reuse = TRUE)` reads logged replies instead of calling again.
* `llm_mutate(.labels = )` codes into a closed set.
* `llm_agreement(reference = )` compares with human labels.
* `llm_replicate()` takes messages, schemas, tags, and labels.
* `report()` describes coded data.
* `call_llm_tools()` can ask, pause, and resume. It works with Gemini.
* Local models: fifteen by name, others by Hugging Face address, on GPU or CPU.
* `smollm2-135m`, `multilingual-e5-small`, and `granite-embedding-311m` left the list. Installed copies still work.
* `anes_2024_personas` is the corrected build of FocusGroup and LLMRpanel. Respondents and some questions differ.
* Defaults: `max_tokens` 16000 on Claude models that think, `store = FALSE` on OpenAI, eight or more workers, no retry after a timeout.
* Results of `call_llm_par()` print their rows.
* An empty reply is a failed call and is tried again.
* Removed `llm_hash()`, `llm_request_hash()`, `llm_tool_signature()`, `llm_request_from_log()` and request hash columns.
* Fixed: embeddings keep their rows; calls leave R's random numbers alone.
* New guide: "Set up a model". Gemini also reads `GOOGLE_API_KEY`.

# LLMR 0.9.0

## Local models

* LLMR can run small open models on the user's computer through llama.cpp.
  `llm_local_install()` downloads, on request, the llama.cpp server program
  for the platform and a model's GGUF file from Hugging Face; it lists each
  file with its size, source, and license and asks for agreement first, pins
  every file to an exact version, checks its sha256, and makes no network
  request when the files are present. `llm_local_models()` lists the models
  available by name (Qwen3 0.6B, Qwen3.5 0.8B in 8 and 4 bits and its base model, IBM
  Granite 4.0 350M and its base model, SmolLM2 135M and 360M, and the
  multilingual embedding models multilingual-e5-small, Granite Embedding
  311M, EmbeddingGemma 2, and bge-m3); `llm_local_model()` adds any GGUF
  file on Hugging Face. `llm_local_status()`, `llm_local_start()`,
  `llm_local_stop()`, `llm_local_ready()`, `llm_local_dir()`, and
  `llm_local_uninstall()` manage the files and servers.

* New provider `"llamacpp"`: `llm_config("llamacpp", model)` runs an
  installed model, starting its server on first use and stopping it when R
  exits. Chat, streaming, structured output, tools, log-probabilities, and
  embeddings work as for hosted providers. `thinking = FALSE` turns off the
  reasoning step of models such as Qwen3. For embedding models, `task =`
  adds the model's task prefix and `dimensions =` truncates to a trained
  size. With `api_url`, a llama.cpp server the user runs is used instead.

* Token-level functions for local models: `llm_next_token()` returns the
  next-token distribution (the top tokens, or the whole vocabulary) after a
  chat or a raw prompt; `llm_continue()` continues a reply whose beginning
  the user writes, any number of times, sampling from the model's full
  distribution unless told otherwise; `llm_score()` gives the
  log-probability of each token of a text the model did not write;
  `llm_choice_probs()` compares the probabilities of several options;
  `llm_tokenize()`, `llm_detokenize()`, and `llm_render_template()` expose
  the tokenizer and the exact text the model reads. Each result records the
  model, the sha256 of its file, the llama.cpp build, the device, and the
  context.

* LLMR now imports processx, which supervises the local servers, and
  requires curl 5.0.0 or later, whose `multi_download()` resumes interrupted
  downloads.

## Other changes

* `parse_embeddings()` returns rows in the order of the response's `index`
  fields when the provider reports them.

# LLMR 0.8.14

* Gemini replies without a `candidatesTokenCount` (Gemini omits zero counts)
  now record `rec_tokens = 0`, streamed or not; a non-streamed reply used to
  record its thought tokens there instead. Gemini's tool-use prompt tokens
  (`toolUsePromptTokenCount`) now count in `sent_tokens`, so the cost
  estimate bills them at the input rate; they used to be billed as output.
  `?tokens` describes how each provider counts reasoning and cached tokens.

* `call_llm_par_structured()` and `call_llm_par_tags()` send doubled braces
  as written: `{{name}}` stays `{{name}}`, so template text from Jinja,
  Mustache, or Handlebars and LaTeX groups such as `\frac{{a}}{2}` reach the
  model unchanged. LLMR 0.8.11 passed these messages through glue, which
  turned each doubled brace into a single one.

* `llm_usage()` counts a row in `n_unknown_tokens` when any of its sent,
  received, or total counts is missing, failed calls included; it used to
  count only successful rows without a total, so a row with a total but no
  parts, or one part only, passed as known. A row with both parts and no
  total now adds their sum to `total_tokens`. Skipped rows and batch
  follow-on rows are not counted as unknown.

* `llm_config(timeout = )` must be one positive number of seconds, with
  `Inf` for no limit; any other value is refused with an error that names
  it. A value such as `"30s"`, `0`, `NA`, or `c(5, 10)` used to leave the
  request with no timeout at all, not even the 600-second default. The same
  check applies at request time to saved configs and to
  `options(llmr.timeout = )`.

* `call_llm_par(.request_hash = TRUE)` warns, naming the rows, when a
  request hash cannot be computed (for example, a file part that no longer
  exists); those rows used to get `NA` silently.

* `llm_log_read()` reports a malformed record by its line in the file; blank
  lines used to be dropped before numbering, so the reported line could be
  wrong. A record that is not a JSON object, a metadata field that is not a
  single value, a non-numeric `status`, or a `request` that is not an object
  now stops with an error naming the line and field; such records used to
  fail later with an unrelated error. The manifest gains a `line` column.

* `llm_judge()` warns when its prompt contains neither `{.target}` nor the
  target column's own placeholder. Such a prompt used to run silently, and
  the judge scored text it never saw.

* `llm_log_status()` reports the log's state with `message()` rather than
  printing it to standard output, and the count of failed log writes is
  kept inside the package instead of in a global option
  (`llmr.log_failures`, which 0.8.13 introduced).

* `llm_usage(price_table = )` accepts an optional `provider` column, which
  prices Anthropic's cached tokens correctly for results that carry no
  provider of their own (`llm_mutate()`, `llm_fn()`, `llm_batch_fetch()`).
  Such rows used to have their cache reads subtracted from the prompt a
  second time, understating the cost. Rows with cached tokens and no known
  provider now draw a warning that names the assumption used.

# LLMR 0.8.13

* New provider `"meta"` for the Muse models on the Meta Model API: chat,
  streaming, tool calling, and structured output. The key is read from
  `META_API_KEY`, falling back to `MODEL_API_KEY`. Contributor mode is
  reached by naming a `-contributor` model, such as
  `"muse-spark-1.3-contributor"`; it costs less because Meta may train on the
  prompts and replies, and a once-per-session notice says so. Meta has no
  embeddings or batch API.

* `call_llm_par_structured()` and `call_llm_par_tags()` fill `{column}`
  placeholders without evaluating anything inside braces, and send other
  braces as written. They used to pass every message through glue, so
  `{T}` became `TRUE`, `{pi}` a number, LaTeX such as `\frac{1}{2}` lost
  its braces, R code inside the data was run, and a message with example
  JSON went out with its placeholders unfilled. A placeholder that looks
  like a name but matches no metadata column is sent as written, with a
  warning.

* `call_llm_stream()` raises a typed error, with the text received so far in
  `partial_text`, when the provider reports an error inside the stream or the
  stream ends before the provider signals completion; both used to return the
  partial text as a finished reply. Unparseable events now draw a warning
  that gives their number, and streamed calls are logged with their request.
  Cached-token counts reported in Anthropic-style or DeepSeek-style usage
  fields are read on OpenAI-compatible streams as they are for other calls.

* `call_llm_tools()` no longer runs a tool whose arguments are not valid JSON,
  or any tool called in a reply cut off by the token limit; such calls used to
  run with the tool's default arguments. `tool_calls()` reports the argument
  text as sent in `arguments_raw` and its validity in `arguments_ok`.

* Gemini totals include thinking tokens: `total_tokens` comes from the
  provider's `totalTokenCount`, in ordinary and streamed calls. The cost
  estimate bills everything beyond the prompt as output, for every provider
  whose total exceeds sent plus received tokens. Both used to leave Gemini's
  thinking tokens out. `rec_tokens` remains the visible output.

* Unknown usage stays unknown. A total is recorded only when the provider
  reports one or both counts are known; batch replies without usage, streams
  that report one count, and partial Gemini records used to show a total
  anyway, sometimes 0. Chat sessions count replies with unknown usage
  (`$usage_unknown()`, also in `summary()`), and the tool loop reports
  `n_unknown_usage`.

* `llm_usage(price_table = )` refuses missing, negative, non-finite, and
  non-numeric rates and duplicated models, which used to shrink the estimate
  silently, and prices Anthropic's cached tokens once; their sent count already
  excludes cache reads, which the estimate used to subtract again.

* `llm_batch_fetch()` labels requests the provider did not return ("not
  returned by provider"), turns an unreadable reply into a failed row instead
  of a success without text or an aborted fetch, keeps the first of duplicate
  results instead of merging them, and reports skipped lines, unknown ids, and
  duplicates in one warning.

* `llm_request_from_log()` adds `reissuable`, which is `FALSE` when the rebuilt
  messages cannot be sent again as the original request: attachments survive
  only as hashes, tool calls and results are dropped, and some roles are mapped
  with loss. `complete` and request hashes are unchanged; the help now says
  what each means.

* The help for `llm_failures()` and `llm_par_resume()` no longer implies that
  truncated or filtered rows are re-run; they are listed but kept as they are.
  It describes the guards against overwriting existing columns and how to
  replace extracted fields after a resume.

* LLMR requires httr2 1.1.1 or later. Streaming uses functions added in httr2
  1.0.4 and relies on `resp_stream_sse()` returning event data as one string,
  as it does from 1.1.1.

* The deprecated `llm_methods_text()` is removed; `report()` drafts the same
  methods paragraph.

# LLMR 0.8.12

* Uncaught API errors print their message again. The parsed provider payload
  now travels on the condition as `response_body`; the previous field name,
  `body`, is reserved by rlang for message bullets, and storing a list there
  made top-level display fail with "`body` field must be a character vector
  or a function" while hiding the provider's reason. Error headers now show
  the raising call instead of the internal constructor, and the
  model-params tip appears only for parameter errors, with the flagged
  parameter named when the provider identifies one.

* The audit log keeps its documented contract when `include_messages =
  FALSE`: generation parameters now land in a `parameters` field (the
  request body minus its message-bearing fields), where previously nothing
  of the body survived. A failed log write warns once and is counted;
  `llm_log_status()` reports the count, since a silently unlogged call
  defeats an audit log. The `llm_hash()` documentation states its
  portability claim as the stable canonicalization it is (hash schema v1)
  rather than as a promise about all machines forever.

* API failures are classified against a catalog of each provider's documented
  error codes (R/errors_catalog.R) rather than by HTTP status alone. A new
  `llmr_api_billing_error` class marks empty balances and spend caps, and
  `call_llm_robust()` fails fast on it instead of retrying: OpenAI's
  `insufficient_quota` (a 429) is an account block, while DashScope's
  same-named code is throttling, and Moonshot separates quota, rate limit,
  and overload behind one 429. Ollama's bare-string errors and Voyage's
  `detail` field now surface as the reason instead of falling back to raw
  JSON, and the condition's `code` field carries the provider's code, type,
  or status string when one is sent.

# LLMR 0.8.11

* Fast-follow corrections cover attachment-aware request hashes, embedding
  error propagation, Anthropic thinking budgets, ordered agreement labels,
  audit-log destinations, tool-loop provenance, and experiment reporting.
  The inert structured-output `method` argument is gone, and ten non-core helpers
  are now internal.
* A config with structured output enabled now produces the same request hash
  as its logged request body: `enable_structured_output()`'s local bookkeeping
  fields no longer enter the identity.
* `llm_batch_submit(state_path = )` refuses to persist a job whose config
  carries a literal API key; environment-variable handles round-trip as
  before.
* Removed: the inert `json_output` argument of `call_llm_par()` and the inert
  `.fields` argument of the chat session's `$send_structured()` and
  `$send_tags()`. `llm_methods_text()` is deprecated in favor of `report()`
  and will be removed once the current 'LLMRagent' release no longer calls it.
* New provider `"openrouter"`: chat, streaming, and structured output through
  OpenRouter's OpenAI-compatible aggregator (model ids like
  `"openai/gpt-4o-mini"`; key from `OPENROUTER_API_KEY`). OpenRouter has no
  embeddings or batch API; its optional attribution headers can be set through
  the `req_builder` hook.

# LLMR 0.8.10

A bug-fix release; all changes are backward compatible.

* `llm_hash()` no longer depends on the collation locale, so the same object
  hashes identically on every machine; hashes recorded under the C locale are
  unchanged.
* Constant prompts (no `{column}` reference) now fill every row; previously
  rows 2..n were sent with `NA` content and rejected by providers.
* `llm_mutate()` appends its generated columns again (instead of moving them to
  the front), and `.before`/`.after` now work on the embedding, structured,
  tag, and row-batched paths.
* `llm_usage()` and `llm_failures()` work on `llm_mutate_structured()` and
  `llm_mutate_tags()` results; config-side and log-side request hashes agree
  after provider parameter renames.
* Streaming no longer errors for providers outside the built-in table and now
  applies the `req_builder` hook and the request timeout. Assorted smaller
  fixes; see the commit log.

# LLMR 0.8.9

* Additive helpers for the agent layer: `call_llm_par(.request_hash =)`,
  `llm_add_request_hash()`, `llm_log_active()`, `llm_tool_signature()`, and
  `llm_uuid()`.
* `llm_agreement()` gains ordinal and interval Krippendorff's alpha
  (`metric =`); the nominal default is unchanged.

# LLMR 0.8.8

* Bundled example data `anes_2024_personas`: 100 participant profiles derived
  from the ANES 2024 public release, the shared persona dataset of the LLMR
  family.
* Persona data-frame helpers: `llm_persona_split()`,
  `llm_persona_overview()`, `llm_persona_dictionary()`,
  `llm_persona_demographic_fields()`, `llm_validate_persona_frame()`.

# LLMR 0.8.7

* `transcript_as_messages()` and `ensure_alternating_messages()`: build a
  provider-safe, role-flipped message array from a multi-speaker transcript
  (own turns become `assistant`, others become labeled `user` turns).

# LLMR 0.8.6

* Row-packing controls renamed (`.batch_size` -> `.rows_per_prompt`, and kin);
  the word "batch" is now reserved for the asynchronous provider Batch API.
* `llm_log_read()`: parse a JSONL call log into records plus a per-record
  manifest with record and request hashes.
* `llm_request_hash()` canonicalizes message shape and keys on all generation
  parameters, so a logged call and its config hash identically.
* Added the shared `reset()` generic.

# LLMR 0.8.5

* Provenance helpers: `llm_response_record()` (one-row response record; a
  failed call is a row, never a dropped call) and `llm_request_hash()` (stable
  identity for a call).

# LLMR 0.8.4

* Added the shared S3 generics `diagnostics()` and `report()`, implemented by
  the LLMR method packages.

# LLMR 0.8.3

* Provider Batch APIs at roughly half price: `llm_batch_submit()`,
  `llm_batch_status()`, `llm_batch_fetch()`, `llm_batch_cancel()` (OpenAI,
  Groq, Anthropic, Gemini).
* Call log for reproducible research (`llm_log_enable()`), a draft methods
  paragraph (`llm_methods_text()`), and replication with agreement statistics
  (`llm_replicate()`, `llm_agreement()`).
* Native tool calling (`llm_tool()`, `call_llm_tools()`) and streaming
  (`call_llm_stream()`).
* Token log-probabilities (`llm_logprobs()`), canonical `seed`,
  `model_version` and `thinking` on every response, prompt caching, and cost
  estimates from a user-supplied `price_table`.
* One shared request builder for the nine OpenAI-compatible providers, with
  full multimodal, structured-output, tools, and hooks parity.

# LLMR 0.8.0

* `llm_preview()`: render exactly what a call would send, and flag problems,
  without any API call.
* `llm_usage()` and `llm_failures()`: outcome counts, token totals, and
  per-row failure listings for any result frame.
* Missing token usage is reported as `NA`, not `0`; a bare environment-variable
  name passed as `api_key` is always treated as a reference.
* New "LLMR in 5 minutes" quickstart vignette, runnable on an open-weight
  model.

# LLMR 0.7.2

* Retry and error-classification fixes (provider errors containing braces,
  typed re-raise after exhausted retries).
* `llm_par_resume()` re-runs only the failed rows; JSON array recovery and
  embedding-dimension fixes.

# LLMR 0.7.1

* Row batching for generative calls: pack several rows into one request, with
  fault-tolerant recovery for dropped, reordered, or truncated rows.

# LLMR 0.7.0

* Soft structured output via XML-like tags: `.tags` on `llm_mutate()`, plus
  `llm_mutate_tags()`, `llm_fn_tags()`, and the tag parsers.
* Four new providers (Xiaomi, Alibaba/Qwen, Zhipu, Moonshot) and Gemini on
  Google Cloud Vertex.

# LLMR 0.6.3

* Ollama provider (local generative and embedding models); stable embedding
  column names.

# LLMR 0.6.2

* `llm_mutate()` shorthand (`answer = "{question}"`) and `.structured = TRUE`.

# LLMR 0.6.1

* Fixed a bug affecting Anthropic calls.

# LLMR 0.6.0

* `call_llm()` returns an `llmr_response` object; `as.character(x)` extracts
  the text.
* Secure API-key handling, structured JSON output, and multi-column injection
  in `llm_mutate()`.
