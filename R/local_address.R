# Resolve Hugging Face addresses and select a single GGUF file.

# Use the console only when a person can answer in the calling session.
#' @importFrom parallelly isForkedChild
#' @noRd
.llmr_local_console <- function() {
  if (!interactive() || isTRUE(getOption("knitr.in.progress")) || isForkedChild()) return(FALSE)
  !("shiny" %in% loadedNamespaces() &&
      (shiny::isRunning() || !is.null(shiny::getDefaultReactiveDomain())))
}

.llmr_local_choose <- function(choices, title) {
  i <- utils::menu(choices, title = title, graphics = FALSE)
  if (!i) rlang::abort("Download canceled.", class = "llmr_local_declined")
  i
}

.llmr_hf_repo <- function(repo) {
  if (!is.character(repo) || length(repo) != 1L || is.na(repo) ||
      !grepl("^[A-Za-z0-9_][A-Za-z0-9._-]{0,95}/[A-Za-z0-9_][A-Za-z0-9._-]{0,95}$", repo) ||
      dirname(repo) %in% c("datasets", "spaces", "collections", "users", "models")) {
    stop("Use a Hugging Face model address such as Qwen/Qwen3-1.7B-GGUF.", call. = FALSE)
  }
  repo
}

.llmr_gguf_file <- function(x) {
  grepl("[.]gguf$", x, ignore.case = TRUE) &
    !grepl("mmproj|-[0-9]+-of-[0-9]+[.]gguf$", x, ignore.case = TRUE) &
    !grepl("(^|/)([.]{0,2})(/|$)|[[:cntrl:]\\\\]", x)
}

# Encode the components separately. A slash separates folders, while a
# question mark or a number sign can be part of the file name.
.llmr_hf_path <- function(file) {
  paste(curl::curl_escape(strsplit(file, "/", fixed = TRUE)[[1]]), collapse = "/")
}

.llmr_hf_address <- function(model) {
  path <- sub("^https://huggingface[.]co/", "", model)
  if (path != model) path <- sub("[?#].*$", "", path)
  parts <- strsplit(path, "/", fixed = TRUE)[[1]]
  quant <- NULL
  if (length(parts) == 2L && grepl(":", parts[2], fixed = TRUE)) {
    quant <- sub("^[^:]+:", "", parts[2])
    if (!grepl("^[A-Za-z0-9_]+$", quant)) stop("Use a format such as :Q8_0.", call. = FALSE)
    parts[2] <- sub(":.*$", "", parts[2])
  }
  repo <- .llmr_hf_repo(paste(head(parts, 2L), collapse = "/"))
  parts <- parts[-(1:2)]
  if (length(parts) && parts[1] %in% c("blob", "resolve", "tree")) {
    if (!identical(parts[2], "main")) {
      stop("Use a link to the main branch or set revision in llm_local_model().", call. = FALSE)
    }
    parts <- parts[-(1:2)]
  }
  file <- NULL
  if (length(parts)) {
    if (any(grepl("%(00|2f|5c)", parts, ignore.case = TRUE))) {
      stop("Use a file path inside the repository.", call. = FALSE)
    }
    file <- paste(curl::curl_unescape(parts), collapse = "/")
    if (!.llmr_gguf_file(file)) {
      stop("Choose a single .gguf model file. Split files and mmproj files cannot run on their own.",
           call. = FALSE)
    }
  }
  list(repo = repo, file = file, quant = quant)
}

.llmr_hf_match <- function(files, address) {
  if (!is.null(address$file)) return(files == address$file)
  if (!is.null(address$quant)) {
    return(grepl(paste0("(^|[-._ ])", address$quant, "[.]gguf$"), basename(files), ignore.case = TRUE))
  }
  rep(TRUE, length(files))
}

# Look up an installed file before contacting Hugging Face. Do not conflate
# files from different repositories that happen to share a basename.
.llmr_local_name <- function(model, dir = llm_local_dir(), records = .llmr_local_manifest_read(dir)$models,
                             addr = .llmr_hf_address(model)) {
  if (!grepl("/", model, fixed = TRUE)) return(model)
  # Validate the address even when there are no installed files to compare.
  force(addr)
  hits <- Filter(function(m) identical(m$repo, addr$repo) && .llmr_hf_match(m$file, addr), records)
  if (length(hits) > 1L) {
    stop("More than one installed model matches. Use a name from llm_local_models(): ",
         paste(names(hits), collapse = ", "), ".", call. = FALSE)
  }
  if (length(hits)) names(hits)[1] else model
}

.llmr_hf_get <- function(path) {
  url <- paste0("https://huggingface.co/api/models", path)
  resp <- tryCatch(
    httr2::request(url) |>
      httr2::req_timeout(30) |>
      httr2::req_error(is_error = function(r) FALSE) |>
      httr2::req_perform(),
    error = function(e) stop("Cannot reach Hugging Face. Check your connection.", call. = FALSE))
  status <- httr2::resp_status(resp)
  if (status != 200L) {
    hint <- if (status %in% c(401L, 403L, 404L)) "Check the address and choose a public model."
            else "Try again later."
    rlang::abort(sprintf("Hugging Face returned HTTP %d. %s", status, hint),
                 status_code = status)
  }
  data <- tryCatch(httr2::resp_body_json(resp, check_type = FALSE), error = function(e) NULL)
  if (!is.list(data)) stop("Hugging Face returned unreadable metadata. Try again later.", call. = FALSE)
  data
}

# Only a repository and a file together identify a registry entry.
.llmr_local_pinned <- function(repo, file) {
  if (is.null(file)) return(NULL)
  registry <- .llmr_local_registry_list()
  hit <- names(Filter(function(e) identical(e$repo, repo) && identical(e$file, file), registry))
  if (!length(hit)) return(NULL)
  entry <- registry[[hit[1]]]
  entry$name <- hit[1]
  structure(entry, class = "llmr_local_model")
}

# The model API includes nested files and LFS digests when blobs=true.
.llmr_local_resolve_spec <- function(spec, addr = .llmr_hf_address(spec)) {
  custom <- inherits(spec, "llmr_local_model")
  if (custom && grepl("^[0-9a-f]{40}$", spec$revision) &&
      !is.null(spec$sha256) && !is.null(spec$size) && !is.null(spec$license)) return(spec)

  if (custom) addr <- spec
  repo <- addr$repo
  if (!custom) {
    entry <- .llmr_local_pinned(repo, addr$file)
    if (!is.null(entry)) return(entry)
  }
  rev <- addr$revision %||% "main"
  suffix <- if (rev == "main") "" else paste0("/revision/", utils::URLencode(rev, reserved = TRUE))
  info <- tryCatch(.llmr_hf_get(paste0("/", repo, suffix, "?blobs=true")),
                   error = function(e) {
    rlang::abort(paste0(conditionMessage(e), " No download started.\n", .llmr_install_line(spec)),
                 class = "llmr_local_install_error", status_code = e$status_code)
  })
  if (isTRUE(info[["gated"]]) || is.character(info[["gated"]])) {
    stop(repo, " is gated. Choose a public model with llm_local_install().", call. = FALSE)
  }
  if (!is.list(info[["siblings"]]) || !isTRUE(grepl("^[a-f0-9]{40}$", info[["sha"]])) ||
      !all(vapply(info[["siblings"]], function(f) is.list(f) && is.character(f[["rfilename"]]) &&
                    length(f[["rfilename"]]) == 1L, logical(1)))) {
    stop("Hugging Face did not report a file list and commit for ", repo,
         ". Check the address and try again.", call. = FALSE)
  }
  files <- vapply(info[["siblings"]], function(f) f[["rfilename"]], "")
  available <- files[.llmr_gguf_file(files)]
  if (!length(available)) {
    name <- basename(repo)
    nearby <- tryCatch(.llmr_hf_get(paste0("?search=", name, "&filter=gguf&full=true")),
                       error = function(e) {
                         warning(conditionMessage(e), call. = FALSE)
                         list()
                       })
    ids <- vapply(nearby, function(x) x[["id"]] %||% x[["modelId"]] %||% "", "")
    same <- tolower(sub("([-_.]q[0-9_]+)?[-_.]gguf$", "", basename(ids), ignore.case = TRUE)) == tolower(name)
    from_model <- vapply(nearby, function(x) {
      any(paste0("base_model:", c("", "quantized:"), repo) %in% x[["tags"]])
    }, logical(1))
    found <- ids[(same | from_model) & dirname(ids) %in% c(dirname(repo), "ggml-org")]
    stop(repo, " has no single GGUF model file. GGUF is the file format llama.cpp reads to run a model.",
         if (length(found)) paste0(" Try ", paste(found, collapse = " or "), ".")
         else " Search Hugging Face with the GGUF filter.", call. = FALSE)
  }
  choices <- available[.llmr_hf_match(available, addr)]
  if (!length(choices) || (length(choices) > 1L && !.llmr_local_console())) {
    if (!length(choices)) choices <- available
    stop("Choose a GGUF file in ", repo, ":\n",
         paste0('  llm_local_install("', repo, '/', vapply(choices, .llmr_hf_path, ""),
                '", accept_license = TRUE)', collapse = "\n"),
         call. = FALSE)
  }
  file <- if (length(choices) == 1L) choices else choices[.llmr_local_choose(choices, repo)]
  item <- info[["siblings"]][[match(file, files)]]
  if (!custom) {
    entry <- .llmr_local_pinned(repo, file)
    if (!is.null(entry)) return(entry)
    gguf <- info[["gguf"]]
    tag <- info[["pipeline_tag"]] %||% ""
    arch <- gguf[["architecture"]] %||% ""
    pool <- gguf[["pooling_type"]] %||% NA_integer_
    embed <- tag %in% c("feature-extraction", "sentence-similarity") ||
      pool %in% c(1:3, "mean", "cls", "last") ||
      arch == "gemma-embedding2"
    chat <- tag %in% c("text-generation", "image-text-to-text", "text2text-generation")
    if (chat == embed || pool %in% c(4L, "rank")) {
      if (!.llmr_local_console()) {
        stop(sprintf('Choose "chat" or "embedding" for kind.\nllm_local_install(llm_local_model("%s", %s, kind = "chat"), accept_license = TRUE)',
                     repo, encodeString(file, quote = '"')), call. = FALSE)
      }
      kind <- c("chat", "embedding")[.llmr_local_choose(c("Generation", "Embeddings"), "What does the model do?")]
    } else kind <- if (embed) "embedding" else "chat"
    ctx <- min(gguf[["context_length"]] %||% Inf, if (embed) 8192L else 4096L)
    spec <- llm_local_model(repo, file, kind = kind, ctx = ctx)
  }
  spec$revision <- info[["sha"]]
  spec$sha256 <- spec$sha256 %||% item[["lfs"]][["sha256"]] %||% item[["lfs"]][["oid"]]
  spec$size <- spec$size %||% item[["size"]] %||% item[["lfs"]][["size"]]
  if (!isTRUE(grepl("^[0-9a-f]{64}$", spec$sha256)) || !is.numeric(spec$size) ||
      !isTRUE(is.finite(spec$size) & spec$size > 0)) {
    stop("Hugging Face did not report a valid checksum and size for ", file,
         ". Supply sha256 and size in llm_local_model().", call. = FALSE)
  }
  license <- info[["cardData"]][["license_name"]] %||% info[["cardData"]][["license"]]
  spec$license <- spec$license %||% if (length(license)) paste(unlist(license), collapse = ", ")
    else "not stated in the repository metadata"
  spec
}
