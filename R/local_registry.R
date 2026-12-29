# Pinned llama.cpp builds and model specifications.

# Server pin metadata comes from GitHub releases. Model file metadata
# comes from the Hugging Face model API with blobs=true.
# max_ctx is the model's context limit. ctx is the starting allocation.

.llmr_local_runtime <- list(
  build   = "b12977",
  release = "v1.1.1",
  commit  = "1579b02545274244eb159d204218d8dfab37baf0",
  license = "MIT",
  license_url = "https://github.com/ggml-org/llama.cpp/blob/master/LICENSE",
  base_url = "https://github.com/ggml-org/llama.cpp/releases/download/b12977/",
  assets = list(
    "macos-arm64" = list(
      file = "llama-b12977-bin-macos-arm64.tar.gz", size = 17066377, gpu = "metal",
      sha256 = "3eca6041c3a4e1a42c56136c34b88c55f5dc52028b8947f3e688548de1d7b1c9"),
    "macos-x64" = list(
      file = "llama-b12977-bin-macos-x64.tar.gz", size = 12780508, gpu = "none",
      sha256 = "3c8fd1a9910907f13bb47481499222bad2ad47d23772347cb1c16663ace83a0f"),
    "ubuntu-arm64" = list(
      file = "llama-b12977-bin-ubuntu-arm64.tar.gz", size = 19314037, gpu = "none",
      sha256 = "529eec8ca95e3efda5bfe0adc5d9b14ea034dfeb43d6916028f75e74aa071b8d"),
    "ubuntu-vulkan-arm64" = list(
      file = "llama-b12977-bin-ubuntu-vulkan-arm64.tar.gz", size = 29302450, gpu = "vulkan",
      sha256 = "de471cf4f19b56cf41e08ea224ab821977a5d04073e493719e1b37fea0148611"),
    "ubuntu-vulkan-x64" = list(
      file = "llama-b12977-bin-ubuntu-vulkan-x64.tar.gz", size = 36505403, gpu = "vulkan",
      sha256 = "0c594d3959fc30b3bec61f7a6a488552bc78d97f3793ebd9e96400a4c168381a"),
    "ubuntu-x64" = list(
      file = "llama-b12977-bin-ubuntu-x64.tar.gz", size = 23770604, gpu = "none",
      sha256 = "59087e9af2e630a53bc41949c297b69a34d8c2b5aa6b60e1aa1fe11804d0a76b"),
    "win-cpu-arm64" = list(
      file = "llama-b12977-bin-win-cpu-arm64.zip", size = 13533655, gpu = "none",
      sha256 = "623c2062368a14660c16d837c6b9c71e36981f21ed0bb80e226ac631552f0782"),
    "win-cpu-x64" = list(
      file = "llama-b12977-bin-win-cpu-x64.zip", size = 25598865, gpu = "none",
      sha256 = "1c61e1b217253870cd32b1f8b066c8d9873776b30a3f26720f33468361dd78f8"),
    "win-vulkan-arm64" = list(
      file = "llama-b12977-bin-win-vulkan-arm64.zip", size = 26096892, gpu = "vulkan",
      sha256 = "11536dfbebeeecb78a628d7d25cc21cc620f685e90d1493b8cbf334078f79563"),
    "win-vulkan-x64" = list(
      file = "llama-b12977-bin-win-vulkan-x64.zip", size = 38599391, gpu = "vulkan",
      sha256 = "7eb25d19b6279242eadcd6bca45a1ffb2660b7de7fe074014ae6e2dc739c511f")
  )
)

.llmr_nomic_prefixes <- c(
  search_query = "search_query: ", search_document = "search_document: ",
  clustering = "clustering: ", classification = "classification: "
)

.llmr_qwen_query <- "Instruct: Given a web search query, retrieve relevant passages that answer the query\nQuery: "

.llmr_embeddinggemma_prefixes <- c(
  similarity         = "task: sentence similarity | query: ",
  search_query       = "task: search result | query: ",
  question_answering = "task: question answering | query: ",
  fact_checking      = "task: fact checking | query: ",
  code_retrieval     = "task: code retrieval | query: ",
  classification     = "task: classification | query: ",
  clustering         = "task: clustering | query: ",
  document           = "title: none | text: "
)

.llmr_local_registry_list <- function() {
  list(
    "qwen3-0.6b" = list(
      kind = "chat", base = FALSE, ctx = 4096L, max_ctx = 32768L,
      repo = "Qwen/Qwen3-0.6B-GGUF", revision = "23749fefcc72300e3a2ad315e1317431b06b590a",
      file = "Qwen3-0.6B-Q8_0.gguf", size = 639446688,
      sha256 = "9465e63a22add5354d9bb4b99e90117043c7124007664907259bd16d043bb031",
      license = "Apache-2.0", license_url = "https://huggingface.co/Qwen/Qwen3-0.6B",
      card_url = "https://huggingface.co/Qwen/Qwen3-0.6B",
      languages = "Over 100 languages and dialects",
      note = "Set thinking = FALSE for a direct answer."
    ),
    "qwen3.5-0.8b" = list(
      kind = "chat", base = FALSE, ctx = 4096L, max_ctx = 262144L,
      repo = "ggml-org/Qwen3.5-0.8B-GGUF", revision = "1c0b5292de5ccd62235595d1557c0d70d46c3d9d",
      file = "Qwen3.5-0.8B-Q8_0.gguf", size = 833590240,
      sha256 = "49738991d8d1441056f9048043a518bf61ff8c83bb51eed9b621358f7797da30",
      license = "Apache-2.0", license_url = "https://huggingface.co/Qwen/Qwen3.5-0.8B",
      card_url = "https://huggingface.co/Qwen/Qwen3.5-0.8B",
      languages = "201 languages and dialects",
      note = "This model can reason before it answers."
    ),
    "qwen3.5-0.8b-q4" = list(
      kind = "chat", base = FALSE, ctx = 4096L, max_ctx = 262144L,
      repo = "ggml-org/Qwen3.5-0.8B-GGUF", revision = "1c0b5292de5ccd62235595d1557c0d70d46c3d9d",
      file = "Qwen3.5-0.8B-Q4_0.gguf", size = 563036064,
      sha256 = "57d1997790d1744fba5b40a7317df71ea5e2acee28c47e78f0cce39c0703f8cf",
      license = "Apache-2.0", license_url = "https://huggingface.co/Qwen/Qwen3.5-0.8B",
      card_url = "https://huggingface.co/Qwen/Qwen3.5-0.8B",
      languages = "201 languages and dialects",
      note = "This four-bit file uses less memory than the eight-bit version."
    ),
    "qwen3.5-0.8b-base" = list(
      kind = "chat", base = TRUE, ctx = 4096L, max_ctx = 262144L,
      repo = "ggml-org/Qwen3.5-0.8B-Base-GGUF", revision = "09e7517d9cebbf98ef0d4aafce2a62ee1eb87aba",
      file = "Qwen3.5-0.8B-Base-Q8_0.gguf", size = 833590016,
      sha256 = "f0ed0da4c5a06a8e3561d6a65acfba753c044b00983a584164a7c31c5ac5cb4c",
      license = "Apache-2.0", license_url = "https://huggingface.co/Qwen/Qwen3.5-0.8B-Base",
      card_url = "https://huggingface.co/Qwen/Qwen3.5-0.8B-Base",
      languages = "201 languages and dialects",
      note = "Use raw text with this base model."
    ),
    "granite-4.0-350m" = list(
      kind = "chat", base = FALSE, ctx = 4096L, max_ctx = 32768L,
      repo = "ibm-granite/granite-4.0-350m-GGUF", revision = "e9eb7109c8415b16669bb0a2207c151babc4d18a",
      file = "granite-4.0-350m-Q8_0.gguf", size = 378138016,
      sha256 = "9595dafb4ed15aa02512c8ea26188744192a6f09530eae0a2747bd3ada96cd36",
      license = "Apache-2.0", license_url = "https://huggingface.co/ibm-granite/granite-4.0-350m",
      card_url = "https://huggingface.co/ibm-granite/granite-4.0-350m",
      languages = "12 languages including Arabic",
      note = "IBM also provides a base model."
    ),
    "granite-4.0-350m-base" = list(
      kind = "chat", base = TRUE, ctx = 4096L, max_ctx = 32768L,
      repo = "ibm-granite/granite-4.0-350m-base-GGUF", revision = "b2628819fb4e3ee4a42988e532483124b3366bd2",
      file = "granite-4.0-350m-base-Q8_0.gguf", size = 378131328,
      sha256 = "6179b72f88991de701d11346c3598c55a33bc8a38e95e6d8af49f27aac563777",
      license = "Apache-2.0", license_url = "https://huggingface.co/ibm-granite/granite-4.0-350m-base",
      card_url = "https://huggingface.co/ibm-granite/granite-4.0-350m-base",
      languages = "12 languages including Arabic",
      note = "Use raw text with this base model."
    ),
    "gemma-3-270m" = list(
      kind = "chat", base = FALSE, ctx = 4096L, max_ctx = 32768L,
      repo = "ggml-org/gemma-3-270m-it-GGUF", revision = "e7647be17ae1108f2f605ed061ca0608b171afff",
      file = "gemma-3-270m-it-Q8_0.gguf", size = 291545600,
      sha256 = "0ef57d2c838458a1952664260dcba38e5bdda37494f3af732f06e4add24068e3",
      license = "Gemma", license_url = "https://ai.google.dev/gemma/terms",
      card_url = "https://huggingface.co/google/gemma-3-270m-it",
      languages = "Over 140 languages",
      note = "The Gemma Terms of Use restrict how you may use and share this model."
    ),
    "smollm2-360m" = list(
      kind = "chat", base = FALSE, ctx = 2048L, max_ctx = 8192L,
      repo = "HuggingFaceTB/SmolLM2-360M-Instruct-GGUF", revision = "593b5a2e04c8f3e4ee880263f93e0bd2901ad47f",
      file = "smollm2-360m-instruct-q8_0.gguf", size = 386404992,
      sha256 = "48ab3034d0dd401fbc721eb1df3217902fee7dab9078992d66431f09b7750201",
      license = "Apache-2.0", license_url = "https://huggingface.co/HuggingFaceTB/SmolLM2-360M-Instruct",
      card_url = "https://huggingface.co/HuggingFaceTB/SmolLM2-360M-Instruct",
      languages = "English",
      note = "This model works primarily in English."
    ),
    "lfm2.5-350m" = list(
      kind = "chat", base = FALSE, ctx = 4096L, max_ctx = 32768L,
      repo = "LiquidAI/LFM2.5-350M-GGUF", revision = "657e078c94084481950a2d555a941481f715536b",
      file = "LFM2.5-350M-Q8_0.gguf", size = 379217632,
      sha256 = "be036a757295e550098b85e13f6af2735d0fa73b41e1156a40c7d8e8e32a5766",
      license = "LFM Open License v1.0", license_url = "https://huggingface.co/LiquidAI/LFM2.5-350M-GGUF/blob/main/LICENSE",
      card_url = "https://huggingface.co/LiquidAI/LFM2.5-350M",
      languages = "English, Arabic, Chinese, French, German, Japanese, Korean, Portuguese and Spanish",
      note = "The LFM Open License limits commercial use based on annual revenue. See section 5."
    ),
    "qwen3-embedding-0.6b" = list(
      kind = "embedding", base = NA, ctx = 4096L, max_ctx = 32768L, parallel = 4L,
      repo = "Qwen/Qwen3-Embedding-0.6B-GGUF", revision = "370f27d7550e0def9b39c1f16d3fbaa13aa67728",
      file = "Qwen3-Embedding-0.6B-Q8_0.gguf", size = 639150592,
      sha256 = "06507c7b42688469c4e7298b0a1e16deff06caf291cf0a5b278c308249c3e439",
      license = "Apache-2.0", license_url = "https://huggingface.co/Qwen/Qwen3-Embedding-0.6B",
      card_url = "https://huggingface.co/Qwen/Qwen3-Embedding-0.6B",
      languages = "Over 100 languages",
      dims = 1024L, mrl = 32:1024,
      prefixes = c(query = .llmr_qwen_query, search_query = .llmr_qwen_query, document = ""),
      default_task = "query",
      note = "Use task = 'query' for search questions and 'document' for documents."
    ),
    "embeddinggemma-2" = list(
      kind = "embedding", base = NA, ctx = 8192L, max_ctx = 8192L, parallel = 4L,
      repo = "ggml-org/embeddinggemma-2-GGUF", revision = "6ea3e3a309d12a4779cfda98b8c19800d2d5da71",
      file = "embeddinggemma-2-Q8_0.gguf", size = 309855456,
      sha256 = "2188ac1deca4b77dffefd603c2776a9d76d9d74ec01841392982ebb840b09135",
      license = "Apache-2.0", license_url = "https://ai.google.dev/gemma/prohibited_use_policy",
      card_url = "https://huggingface.co/google/embeddinggemma-2",
      languages = "Over 100 languages",
      dims = 768L, mrl = c(512L, 256L, 128L), prefixes = .llmr_embeddinggemma_prefixes,
      default_task = "similarity",
      note = "Google's Gemma Prohibited Use Policy restricts use. The default task is similarity."
    ),
    "bge-m3" = list(
      kind = "embedding", base = NA, ctx = 8192L, max_ctx = 8192L, parallel = 4L,
      repo = "ggml-org/bge-m3-Q8_0-GGUF", revision = "9eba04c5d75ba5a1595e45de734d36bef4e5cb98",
      file = "bge-m3-q8_0.gguf", size = 634553760,
      sha256 = "aa473d51f451a22f0fcf39ba3330c14bed38a385712b1113440f69df4047a173",
      license = "MIT", license_url = "https://huggingface.co/BAAI/bge-m3",
      card_url = "https://huggingface.co/BAAI/bge-m3",
      languages = "Over 100 languages",
      dims = 1024L, mrl = integer(), prefixes = character(), default_task = NA_character_,
      note = "This model needs no prefix."
    ),
    "nomic-embed-v2" = list(
      kind = "embedding", base = NA, ctx = 512L, max_ctx = 512L, parallel = 4L,
      repo = "nomic-ai/nomic-embed-text-v2-moe-GGUF", revision = "ffbcf4c99e5d617dda10ec8c0e9f75754b0cbb80",
      file = "nomic-embed-text-v2-moe.Q8_0.gguf", size = 512225120,
      sha256 = "06e7a7e594a26985523c18383aba4aad39fe6e14f08ffc6ab5b554e1ccdc3cff",
      license = "Apache-2.0", license_url = "https://huggingface.co/nomic-ai/nomic-embed-text-v2-moe",
      card_url = "https://huggingface.co/nomic-ai/nomic-embed-text-v2-moe",
      languages = "About 100 languages including Persian and Arabic",
      dims = 768L, mrl = 256:768, prefixes = .llmr_nomic_prefixes, default_task = "search_document",
      note = "Use search_query for questions and search_document for documents."
    ),
    "nomic-embed-v1.5" = list(
      kind = "embedding", base = NA, ctx = 2048L, max_ctx = 8192L, parallel = 4L,
      repo = "nomic-ai/nomic-embed-text-v1.5-GGUF", revision = "0188c9bf409793f810680a5a431e7b899c46104c",
      file = "nomic-embed-text-v1.5.Q8_0.gguf", size = 146146432,
      sha256 = "3e24342164b3d94991ba9692fdc0dd08e3fd7362e0aacc396a9a5c54a544c3b7",
      license = "Apache-2.0", license_url = "https://huggingface.co/nomic-ai/nomic-embed-text-v1.5",
      card_url = "https://huggingface.co/nomic-ai/nomic-embed-text-v1.5",
      languages = "English",
      dims = 768L, mrl = c(512L, 256L, 128L, 64L), center = TRUE,
      prefixes = .llmr_nomic_prefixes, default_task = "search_document",
      note = "The GGUF defaults to 2048 tokens. Longer inputs need context extension."
    ),
    "mxbai-embed-xsmall" = list(
      kind = "embedding", base = NA, ctx = 4096L, max_ctx = 4096L, parallel = 4L,
      repo = "mixedbread-ai/mxbai-embed-xsmall-v1", revision = "e6ac24e5d6efb8782b59de1647b3ececb4ece94e",
      file = "gguf/mxbai-embed-xsmall-v1-q8_0.gguf", size = 30784160,
      sha256 = "21f9f06af9e4e895fcdcbf6c0d57ca1996fe22da54ecb6cc5f7733d785412d44",
      license = "Apache-2.0", license_url = "https://huggingface.co/mixedbread-ai/mxbai-embed-xsmall-v1",
      card_url = "https://huggingface.co/mixedbread-ai/mxbai-embed-xsmall-v1",
      languages = "English",
      dims = 384L, mrl = integer(), prefixes = character(), default_task = NA_character_,
      note = "This model needs no prefix."
    )
  )
}

# These settings let installed third-party files run by name.
# The installation manifest supplies the file metadata.
.llmr_local_legacy <- list(
  "smollm2-135m" = list(
    address = "bartowski/SmolLM2-135M-Instruct-GGUF/SmolLM2-135M-Instruct-Q8_0.gguf",
    kind = "chat", base = FALSE, ctx = 2048L),
  "multilingual-e5-small" = list(
    address = "TwinSunsLLC/multilingual-e5-small-gguf/multilingual-e5-small-q8_0.gguf",
    parallel = 4L, license_url = "https://huggingface.co/intfloat/multilingual-e5-small",
    kind = "embedding", ctx = 512L, dims = 384L, mrl = integer(),
    prefixes = c(query = "query: ", passage = "passage: "), default_task = "query"),
  "granite-embedding-311m" = list(
    address = "mykor/granite-embedding-311m-multilingual-r2-GGUF/granite-embedding-311M-multilingual-r2-Q8_0.gguf",
    parallel = 4L, license_url = "https://huggingface.co/ibm-granite/granite-embedding-311m-multilingual-r2",
    kind = "embedding", ctx = 8192L, dims = 768L, mrl = c(512L, 384L, 256L, 128L),
    prefixes = character(), default_task = NA_character_)
)

# An installed custom model takes precedence over a registry entry with the same name.
.llmr_local_entries <- function(dir, man = .llmr_local_manifest_read(dir)) {
  reg <- .llmr_local_registry_list()
  for (nm in names(man$models)) {
    m <- man$models[[nm]]
    if (isTRUE(m$custom)) reg[[nm]] <- m$spec
    else if (nm %in% names(.llmr_local_legacy) && .llmr_local_model_present(man, nm, dir)) {
      reg[[nm]] <- utils::modifyList(m, .llmr_local_legacy[[nm]])
    }
  }
  reg
}

# Resolve installed addresses from disk so calls work offline.
.llmr_local_lookup <- function(model, dir = llm_local_dir(), addr = .llmr_hf_address(model)) {
  if (!is.character(model) || length(model) != 1L || is.na(model)) return(NULL)
  model <- .llmr_local_name(model, dir, addr = addr)
  if (grepl("/", model, fixed = TRUE)) {
    entry <- .llmr_local_pinned(addr$repo, addr$file)
    if (!is.null(entry)) attr(entry, "address") <- model
    return(entry)
  }
  reg <- .llmr_local_registry_list()
  if (model %in% names(reg) && !dir.exists(file.path(dir, "models", model))) return(reg[[model]])
  if (model %in% names(.llmr_local_legacy)) return(.llmr_local_legacy[[model]])
  .llmr_local_entries(dir)[[model]]
}

.llmr_local_entry <- function(model, dir, man) {
  if (!is.character(model) || length(model) != 1L || is.na(model) || !nzchar(model)) {
    stop("`model` must be one model name; see llm_local_models().", call. = FALSE)
  }
  e <- .llmr_local_entries(dir, man)[[model]]
  if (is.null(e) && model %in% names(.llmr_local_legacy)) {
    record <- man$models[[model]]
    if (!is.null(record)) e <- utils::modifyList(record, .llmr_local_legacy[[model]])
  }
  if (is.null(e)) {
    stop("Unknown local model ", model, ". Choose a name from llm_local_models().", call. = FALSE)
  }
  e$name <- model
  e
}

#' Models available for local installation
#'
#' Lists models available by name and models installed by address or with
#' [llm_local_model()]. Each download has a fixed version and checksum.
#' You can keep using an installed model even if its file comes from a
#' third party. To download that file again, supply its address.
#'
#' @param dir The local model directory; see [llm_local_dir()].
#' @return A tibble with columns `name`, `kind`, `base` (`TRUE` for a
#'   pretrained model without instruction tuning), `size_mb`, `license`,
#'   `languages`, `installed`, `source` (repository and commit), and `note`.
#' @seealso [llm_local_install()], [llm_local_status()]
#' @examples
#' llm_local_models()
#' @export
llm_local_models <- function(dir = llm_local_dir()) {
  man <- .llmr_local_manifest_read(dir)
  reg <- .llmr_local_entries(dir, man)
  installed <- vapply(names(reg), function(nm) .llmr_local_model_present(man, nm, dir), logical(1))
  tibble::tibble(
    name      = names(reg),
    kind      = vapply(reg, function(e) e$kind, ""),
    base      = vapply(reg, function(e) as.logical(e$base %||% NA), NA),
    size_mb   = round(vapply(reg, function(e) as.numeric(e$size), 0) / 1e6),
    license   = vapply(reg, function(e) e$license %||% NA_character_, ""),
    languages = vapply(reg, function(e) e$languages %||% NA_character_, ""),
    installed = unname(installed),
    source    = vapply(reg, function(e) sprintf("%s@%s", e$repo, substr(e$revision, 1, 8)), ""),
    note      = vapply(reg, function(e) {
      if (is.null(e$max_ctx)) return(e$note %||% NA_character_)
      sprintf("%s Context limit: %d tokens.", e$note, e$max_ctx)
    }, "")
  )
}

#' Describe a model from Hugging Face for local installation
#'
#' The function describes a single, publicly available GGUF model file for
#' [llm_local_install()]. It also works with files outside [llm_local_models()].
#' The installer records the exact commit and checks the file against its
#' SHA-256 checksum. It asks Hugging Face for missing file information.
#'
#' @param repo Hugging Face repository, such as `"Qwen/Qwen3-1.7B-GGUF"`.
#' @param file Name of the `.gguf` file within the repository.
#' @param name Name to use in [llm_config()]. By default, LLMR builds a short
#'   name from the file name. A supplied name can have up to 96 characters.
#' @param kind `"chat"` for a generative model or `"embedding"`.
#' @param revision A commit hash, or a branch name such as `"main"`, which is
#'   resolved to its current commit at install time.
#' @param sha256,size The expected sha256 and size in bytes of the file;
#'   read from Hugging Face when `NULL`.
#' @param license License name shown before download; read from the
#'   repository's metadata when `NULL`.
#' @param ctx Context length to start the server with.
#' @param prefixes For embedding models, a named character vector mapping
#'   task names to the prefix the model expects (see the model's card).
#' @param default_task The task used when [llm_config()] names none.
#' @param base `TRUE` for a pretrained model without instruction tuning.
#' @return An `llmr_local_model` specification.
#' @seealso [llm_local_install()]
#' @examples
#' spec <- llm_local_model("Qwen/Qwen3-1.7B-GGUF", "Qwen3-1.7B-Q8_0.gguf")
#' spec$name
#' @export
llm_local_model <- function(repo, file, name = NULL, kind = c("chat", "embedding"),
                            revision = "main", sha256 = NULL, size = NULL,
                            license = NULL, ctx = NULL, prefixes = NULL,
                            default_task = NULL, base = FALSE) {
  kind <- match.arg(kind)
  repo <- .llmr_hf_repo(repo)
  stopifnot(is.character(file), length(file) == 1L, grepl("[.]gguf$", file, ignore.case = TRUE))
  parts <- strsplit(file, "/", fixed = TRUE)[[1]]
  if (startsWith(file, "/") || grepl("\\", file, fixed = TRUE) || any(parts %in% c("", ".", ".."))) {
    stop("`file` must be a path inside the repository, without '.' or '..' components.", call. = FALSE)
  }
  if (!.llmr_gguf_file(file)) {
    stop("Choose a single GGUF model file. Split files and mmproj files cannot run on their own.", call. = FALSE)
  }
  if (is.null(name)) {
    stem <- sub("[.]gguf$", "", basename(file), ignore.case = TRUE)
    stem <- sub("^[^A-Za-z0-9]+", "", gsub("[^A-Za-z0-9._-]+", "-", stem))
    if (!nzchar(stem)) stem <- "model"
    if (nchar(stem) > 64L) {
      stem <- paste0(substr(stem, 1L, 51L), "-", substr(digest::digest(file, serialize = FALSE), 1L, 12L))
    }
    name <- tolower(sub("[.]+$", "", stem))
  }
  if (!is.character(name) || length(name) != 1L || is.na(name) ||
      !grepl("^[A-Za-z0-9][A-Za-z0-9._-]{0,95}$", name)) {
    stop("`name` must start with a letter or digit. Use up to 96 letters, digits, dots, underscores or hyphens.",
         call. = FALSE)
  }
  if (!is.null(sha256) && !grepl("^[0-9a-f]{64}$", sha256)) {
    stop("`sha256` must be 64 lower-case hexadecimal characters.", call. = FALSE)
  }
  if (!is.null(prefixes) && (!is.character(prefixes) || is.null(names(prefixes)))) {
    stop("`prefixes` must be a named character vector, task = prefix.", call. = FALSE)
  }
  structure(list(
    name = name, kind = kind, base = if (kind == "chat") isTRUE(base) else NA,
    ctx = as.integer(ctx %||% if (kind == "embedding") 8192L else 4096L),
    parallel = if (kind == "embedding") 4L else NULL,
    repo = repo, revision = revision, file = file, size = size, sha256 = sha256,
    license = license, license_url = sprintf("https://huggingface.co/%s", repo),
    card_url = sprintf("https://huggingface.co/%s", repo),
    languages = NA_character_,
    prefixes = prefixes %||% character(), default_task = default_task %||% NA_character_,
    dims = NA_integer_, mrl = integer(),
    note = NULL, custom = TRUE
  ), class = "llmr_local_model")
}

#' @export
print.llmr_local_model <- function(x, ...) {
  cat(sprintf("<llmr_local_model %s: %s/%s (%s)>\n", x$name, x$repo, x$file, x$kind))
  invisible(x)
}
