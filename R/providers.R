# Provider endpoints, request formats and supported parameters.

# label       Display name for messages.
# endpoint    Default chat URL, or NULL for an embeddings-only provider.
# embedding   Default embedding URL or Gemini operation, or NULL if unavailable.
# wire        Default request format (chat, anthropic, gemini, or embeddings).
#             The chat format uses OpenAI chat completions.
# auth        bearer uses the Authorization header. none omits authentication
#             here. api-key, x-api-key, and x-goog-api-key name the header.
# keys        Extra key variable names in lookup order. The table prepends
#             <PROVIDER>_API_KEY and <PROVIDER>_KEY to each row.
# drop        Unsupported parameter names. The default is top_k and
#             repetition_penalty. An empty vector allows both.
# structured  Schema mode (json_schema, json_object, tool, responseJsonSchema,
#             or none). json_object leaves schema validation to the caller.
# usage_opt   TRUE requests stream_options.include_usage. FALSE omits it.
# batch       Batch protocol (openai, anthropic, gemini, or none).
#
# OpenAI
# responses       URL for the Responses route when supported.
# responses_drop  Additional parameter names to omit on that route.
#
# Gemini
# endpoint          URL template for the model id and operation, in that order.
# chat, embedding   Operation names (generateContent and batchEmbedContents).
# batch_base        URL prefix for batch jobs.
# vertex            URL template for location, project, location, model id,
#                   and operation, in that order.
# vertex_embedding  Embedding operation on Vertex (embedContent).
# vertex_auth       Authentication style on Vertex (bearer).
# vertex_keys       Full list of key variable names on Vertex (VERTEX_ACCESS_TOKEN).

.llmr_providers <- local({
  common <- c("top_k", "repetition_penalty")
  row <- function(label, endpoint, drop = common, structured = "json_schema",
                  usage_opt = FALSE, batch = "none", embedding = NULL,
                  auth = "bearer", wire = "chat", keys = NULL, ...) {
    list(label = label, endpoint = endpoint, embedding = embedding, wire = wire,
         auth = auth, keys = keys, drop = drop, structured = structured,
         usage_opt = usage_opt, batch = batch, ...)
  }

  google <- "https://generativelanguage.googleapis.com/v1beta/"
  providers <- list(
    openai = row("OpenAI", "https://api.openai.com/v1/chat/completions",
                 usage_opt = TRUE, batch = "openai",
                 embedding = "https://api.openai.com/v1/embeddings",
                 responses = "https://api.openai.com/v1/responses",
                 responses_drop = c("frequency_penalty", "presence_penalty", "seed")),
    groq = row("Groq", "https://api.groq.com/openai/v1/chat/completions",
               usage_opt = TRUE, batch = "openai"),
    together = row("Together", "https://api.together.ai/v1/chat/completions",
                   character(), usage_opt = TRUE,
                   embedding = "https://api.together.ai/v1/embeddings"),
    deepseek = row("DeepSeek", "https://api.deepseek.com/chat/completions",
                   structured = "json_object", usage_opt = TRUE),
    xiaomi = row("Xiaomi MiMo", "https://api.xiaomimimo.com/v1/chat/completions",
                 structured = "json_object", auth = "api-key"),
    alibaba = row("Alibaba (DashScope)", "https://dashscope-intl.aliyuncs.com/compatible-mode/v1/chat/completions",
                  "repetition_penalty", "json_object", usage_opt = TRUE),
    zhipu = row("Zhipu", "https://open.bigmodel.cn/api/paas/v4/chat/completions",
                c("frequency_penalty", "presence_penalty", "repetition_penalty"), "json_object"),
    moonshot = row("Moonshot", "https://api.moonshot.ai/v1/chat/completions",
                   structured = "json_object"),
    xai = row("xai", "https://api.x.ai/v1/chat/completions"),
    openrouter = row("OpenRouter", "https://openrouter.ai/api/v1/chat/completions", character()),
    meta = row("Meta", "https://api.meta.ai/v1/chat/completions",
               usage_opt = TRUE, keys = "MODEL_API_KEY"),
    ollama = row("Ollama", "http://localhost:11434/v1/chat/completions", character(),
                 auth = "none", embedding = "http://localhost:11434/v1/embeddings"),
    llamacpp = row("llama.cpp", "http://127.0.0.1:8080/v1/chat/completions", character(),
                   auth = "none", usage_opt = TRUE,
                   embedding = "http://127.0.0.1:8080/v1/embeddings"),
    anthropic = row("Anthropic", "https://api.anthropic.com/v1/messages",
                    c("frequency_penalty", "presence_penalty", "repetition_penalty",
                      "seed", "logprobs", "top_logprobs"),
                    "tool", wire = "anthropic", auth = "x-api-key", batch = "anthropic"),
    gemini = row("Gemini", paste0(google, "models/%s:%s"),
                 "repetition_penalty", "responseJsonSchema", wire = "gemini",
                 auth = "x-goog-api-key", keys = "GOOGLE_API_KEY", batch = "gemini",
                 chat = "generateContent", embedding = "batchEmbedContents", batch_base = google,
                 vertex = "https://%s-aiplatform.googleapis.com/v1/projects/%s/locations/%s/publishers/google/models/%s:%s",
                 vertex_embedding = "embedContent", vertex_auth = "bearer",
                 vertex_keys = "VERTEX_ACCESS_TOKEN"),
    voyage = row("Voyage", NULL, character(), "none", wire = "embeddings",
                 embedding = "https://api.voyageai.com/v1/embeddings")
  )
  for (id in names(providers)) {
    providers[[id]]$keys <- c(paste0(toupper(id), c("_API_KEY", "_KEY")),
                              providers[[id]]$keys)
  }
  providers
})

.llmr_provider <- function(provider) {
  provider <- provider %||% "openai"
  spec <- .llmr_providers[[provider]]
  if (!is.null(spec)) return(spec)

  # A gateway accepts the OpenAI request shape. Its optional features are unknown.
  spec <- .llmr_providers$openai
  spec$keys <- paste0(toupper(provider), c("_API_KEY", "_KEY"))
  spec$usage_opt <- FALSE
  spec$batch <- "none"
  spec
}
