# Install verified model files and record them in the local manifest.

#' Directory holding local models and the llama.cpp server
#'
#' The directory holds local models, the llama.cpp server binary, server
#' logs, and a manifest of what is installed. Its location is the
#' `llmr.local_dir` option, the `LLMR_LOCAL_DIR` environment variable, or
#' the user cache directory reported by [tools::R_user_dir()] for LLMR, in
#' that order. Use [llm_local_uninstall()] to remove files from it.
#'
#' @return The directory path (it may not exist yet).
#' @seealso [llm_local_install()], [llm_local_uninstall()]
#' @examples
#' llm_local_dir()
#' @export
llm_local_dir <- function() {
  d <- getOption("llmr.local_dir")
  if (is.null(d) || !nzchar(d)) d <- Sys.getenv("LLMR_LOCAL_DIR", unset = "")
  if (!nzchar(d)) d <- tools::R_user_dir("LLMR", which = "cache")
  normalizePath(path.expand(d), winslash = "/", mustWork = FALSE)
}

.llmr_local_manifest_path <- function(dir) file.path(dir, "manifest.json")

.llmr_local_manifest_read <- function(dir = llm_local_dir()) {
  p <- .llmr_local_manifest_path(dir)
  if (!file.exists(p)) return(list(runtime = NULL, models = list()))
  m <- tryCatch(jsonlite::fromJSON(p, simplifyVector = FALSE), error = function(e) e)
  if (!is.list(m) || inherits(m, "error") || (!is.null(m$models) && !is.list(m$models))) {
    stop(sprintf("The local model manifest %s cannot be read. Check the file or restore a backup.", p),
         call. = FALSE)
  }
  m$models <- m$models %||% list()
  m
}

.llmr_local_manifest_write <- function(m, dir, retry = NULL) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  p <- .llmr_local_manifest_path(dir)
  tmp <- paste0(p, ".tmp")
  on.exit(unlink(tmp))
  json <- jsonlite::toJSON(m, auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null", digits = NA)
  bytes <- charToRaw(enc2utf8(paste0(json, "\n")))
  # A short write must never replace a readable manifest.
  saved <- tryCatch({
    writeBin(bytes, tmp)
    isTRUE(file.size(tmp) == length(bytes)) && file.rename(tmp, p)
  }, warning = function(w) FALSE, error = function(e) FALSE)
  if (!saved) {
    msg <- paste("Cannot save the installation record.", .llmr_local_space(dir))
    if (!is.null(retry)) msg <- paste0(msg, " No partial file kept.\n", retry)
    rlang::abort(msg, class = "llmr_local_install_error")
  }
  invisible(m)
}

.llmr_local_model_present <- function(man, name, dir) {
  m <- man$models[[name]]
  if (is.null(m)) return(FALSE)
  f <- file.path(dir, m$path)
  file.exists(f) && isTRUE(file.size(f) == as.numeric(m$size))
}

.llmr_local_runtime_present <- function(man, dir) {
  r <- man$runtime
  !is.null(r$server) && file.exists(file.path(dir, r$server))
}

# A translated R session on Apple silicon can still run a native arm64 server.
.llmr_local_platform <- function(device = c("auto", "cpu", "vulkan"),
                                 sys = Sys.info()[["sysname"]],
                                 machine = Sys.info()[["machine"]],
                                 rosetta = NULL) {
  device <- match.arg(device)
  mach <- tolower(machine)
  arm <- grepl("arm64|aarch64", mach)
  if (identical(sys, "Windows")) {
    arm <- arm || identical(toupper(Sys.getenv("PROCESSOR_ARCHITECTURE")), "ARM64")
  }
  if (identical(sys, "Darwin") && !arm) {
    if (is.null(rosetta)) {
      translated <- tryCatch(suppressWarnings(system2("sysctl", c("-n", "sysctl.proc_translated"),
                                                      stdout = TRUE, stderr = FALSE)),
                             error = function(e) "")
      rosetta <- identical(trimws(translated[1] %||% ""), "1")
    }
    arm <- isTRUE(rosetta)
  }
  arch <- if (arm) "arm64" else "x64"
  key <- switch(sys,
    Darwin  = paste0("macos-", arch),
    Linux   = if (device == "cpu") paste0("ubuntu-", arch) else paste0("ubuntu-vulkan-", arch),
    Windows = if (device == "cpu") paste0("win-cpu-", arch) else paste0("win-vulkan-", arch),
    stop(sprintf("Local models are not available on %s; llama.cpp publishes builds for macOS, Linux, and Windows.", sys),
         call. = FALSE)
  )
  if (identical(sys, "Darwin") && device == "vulkan") {
    stop("The Vulkan build is for Linux and Windows; on macOS, `device = \"auto\"` uses Metal on Apple silicon.",
         call. = FALSE)
  }
  list(key = key, sys = sys, arch = arch, asset = .llmr_local_runtime$assets[[key]])
}

# Windows builds need the Microsoft Visual C++ runtime, which their archives do
# not include.
.llmr_local_check_msvc <- function(arch) {
  if (!identical(Sys.info()[["sysname"]], "Windows")) return(invisible(TRUE))
  sysdir <- file.path(Sys.getenv("SystemRoot", "C:/Windows"), "System32")
  need <- c("vcruntime140.dll", "msvcp140.dll")
  if (identical(arch, "x64")) need <- c(need, "vcruntime140_1.dll")
  missing <- need[!file.exists(file.path(sysdir, need))]
  if (length(missing)) {
    url <- if (identical(arch, "arm64")) "https://aka.ms/vs/17/release/vc_redist.arm64.exe"
           else "https://aka.ms/vs/17/release/vc_redist.x64.exe"
    stop(sprintf(paste0("The llama.cpp server needs the Microsoft Visual C++ runtime, which is not ",
                        "installed (missing %s). Install it from %s and run llm_local_install() again."),
                 paste(missing, collapse = ", "), url), call. = FALSE)
  }
  invisible(TRUE)
}

.llmr_sha256 <- function(path) digest::digest(file = path, algo = "sha256")

# Keep the requested address in recovery commands even when the local
# name is different. Deparse the values so quotes in a path are safe.
.llmr_install_line <- function(model, dir = NULL, device = "auto", force = FALSE, verify = FALSE) {
  if (inherits(model, "llmr_local_model")) {
    fields <- intersect(names(formals(llm_local_model)), names(model))
    values <- Filter(function(x) length(x) && !all(is.na(x)), unclass(model)[fields])
    if (identical(values$revision, "main")) values$revision <- NULL
    if (isFALSE(values$base)) values$base <- NULL
    if (identical(values$ctx, if (values$kind == "embedding") 8192L else 4096L)) values$ctx <- NULL
    model <- as.call(c(list(quote(llm_local_model)), values))
  }
  args <- list(model, accept_license = TRUE)
  if (!is.null(dir) && !identical(dir, llm_local_dir())) args$dir <- dir
  if (device != "auto") args$device <- device
  if (force) args$force <- TRUE
  if (verify) args$verify <- TRUE
  paste(deparse(as.call(c(list(quote(llm_local_install)), args)), width.cutoff = 500L), collapse = " ")
}

# On Unix the available column excludes space reserved for the system.
#' @importFrom ps ps_disk_usage
#' @noRd
.llmr_local_space <- function(dir) {
  while (!dir.exists(dir) && dirname(dir) != dir) dir <- dirname(dir)
  available <- tryCatch({
    if (.Platform$OS.type == "windows") {
      ps_disk_usage(dir)$available[1]
    } else {
      row <- tail(system2("df", c("-Pk", shQuote(normalizePath(dir))), stdout = TRUE, stderr = FALSE), 1)
      as.numeric(sub("^.*[[:space:]]([0-9]+)[[:space:]]+[0-9]+%[[:space:]].*$", "\\1", row)) * 1024
    }
  }, warning = function(w) NA_real_, error = function(e) NA_real_)
  space <- if (isTRUE(is.finite(available))) sprintf("%.1f MB free.", available / 1e6)
           else "Free space unknown."
  paste(space, "Check disk space and write permissions.")
}

.llmr_local_download <- function(url, dest, sha256, size = NULL, quiet = FALSE,
                                 timeout = 3600, retry = NULL) {
  part <- paste0(dest, ".part")
  if (is.null(retry)) {
    retry <- if (startsWith(url, "https://huggingface.co/")) {
      .llmr_install_line(sub("/resolve/[^/]+/", "/", sub("^https://huggingface.co/", "", url)))
    } else paste(deparse(match.call()), collapse = " ")
  }
  fail <- function(reason, discard = FALSE, write = FALSE) {
    if (discard) unlink(part)
    kept <- isTRUE(file.size(part) > 0)
    state <- if (kept) "Partial file kept." else "No partial file kept."
    hint <- if (write) .llmr_local_space(dirname(dest)) else NULL
    rlang::abort(paste0(paste(c(reason, state, hint), collapse = " "), "\n", retry),
                 class = "llmr_local_install_error")
  }
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(dirname(dest))) fail("Cannot create the download folder.", write = TRUE)
  complete <- !is.null(size) && isTRUE(file.size(part) >= size)
  if (!complete) {
    res <- tryCatch(curl::multi_download(url, part, resume = TRUE, progress = !quiet, timeout = timeout),
                    error = function(e) list(error = conditionMessage(e)))
    status <- res$status_code[1] %||% NA_integer_
    ok <- status %in% c(200L, 206L) || startsWith(url, "file://")
    if (!isTRUE(res$success[1]) || !ok || !file.exists(part)) {
      why <- res$error[1] %||% ""
      if (isTRUE(grepl("writ|disk|space|permission|open file", why, ignore.case = TRUE))) {
        fail("Cannot write the download.", write = TRUE, discard = !ok)
      }
      if (!ok && isTRUE(status >= 400)) {
        fail(sprintf("Download failed (HTTP %d).", status), discard = TRUE)
      }
      fail("Download interrupted. Check your connection.", discard = !ok)
    }
  }
  if (!is.null(size) && !is.na(size) && !isTRUE(file.size(part) == size)) {
    fail(sprintf("Received %s bytes. %s were expected.", file.size(part), size), discard = TRUE)
  }
  got <- tryCatch(.llmr_sha256(part), error = function(e) fail("Cannot read the download.", write = TRUE))
  if (!identical(got, tolower(sha256))) fail("The file failed its checksum.", discard = TRUE)
  if (!suppressWarnings(file.rename(part, dest))) fail("Cannot save the download.", write = TRUE)
  invisible(dest)
}

.llmr_hf_url <- function(repo, revision, file) {
  sprintf("https://huggingface.co/%s/resolve/%s/%s", repo, revision, .llmr_hf_path(file))
}

.llmr_local_consent <- function(items, accept_license, retry) {
  if (!length(items)) return(invisible(TRUE))
  lines <- vapply(items, function(it) sprintf(
    "  %s: %s MB from %s\n    license: %s (%s)%s",
    it$label, format(round(as.numeric(it$size) / 1e6), big.mark = ",", decimal.mark = "."), it$source,
    it$license, it$license_url,
    if (!is.null(it$note) && nzchar(it$note %||% "")) paste0("\n    ", it$note) else ""), "")
  total <- sum(vapply(items, function(it) as.numeric(it$size), 0)) / 1e6
  msg <- paste0("Files to download:\n", paste(lines, collapse = "\n"),
                sprintf("\nTotal: %s MB, saved under %s.", format(round(total), big.mark = ",", decimal.mark = "."),
                        items[[1]]$dir))
  if (isTRUE(accept_license)) {
    message(msg)
    return(invisible(TRUE))
  }
  if (!.llmr_local_console()) {
    rlang::abort(paste0(msg, "\nTo accept the licenses, run\n", retry), class = "llmr_local_install_error")
  }
  message(msg)
  ans <- utils::askYesNo("Download these files and accept their licenses?", default = FALSE)
  if (!isTRUE(ans)) rlang::abort("Download canceled.", class = "llmr_local_declined")
  invisible(TRUE)
}

.llmr_local_find_server <- function(root) {
  hits <- list.files(root, pattern = "^llama-server(\\.exe)?$", recursive = TRUE, full.names = TRUE)
  if (!length(hits)) stop("The llama.cpp archive holds no llama-server program.", call. = FALSE)
  hits[order(nchar(hits))][1]
}

.llmr_local_unpack <- function(archive, exdir) {
  unlink(exdir, recursive = TRUE)
  dir.create(exdir, recursive = TRUE, showWarnings = FALSE)
  zip <- grepl("[.]zip$", archive)
  entries <- if (zip) utils::unzip(archive, list = TRUE)$Name else utils::untar(archive, list = TRUE, tar = "internal")
  if (any(startsWith(entries, "/") | grepl("(^|/)[.][.](/|$)", entries))) {
    stop("The llama.cpp archive holds paths outside its own folder; it was not unpacked.", call. = FALSE)
  }
  if (zip) {
    utils::unzip(archive, exdir = exdir)
  } else {
    utils::untar(archive, exdir = exdir, tar = "internal")
  }
  server <- .llmr_local_find_server(exdir)
  bins <- list.files(dirname(server), full.names = TRUE)
  Sys.chmod(bins[!dir.exists(bins)], mode = "0755", use_umask = FALSE)
  server
}

# Running --version detects startup failures during installation.
.llmr_local_smoke <- function(server, sys) {
  res <- tryCatch(processx::run(server, "--version", error_on_status = FALSE, timeout = 60),
                  error = function(e) list(status = -1L, stdout = "", stderr = conditionMessage(e)))
  out <- paste(res$stdout, res$stderr)
  if (!identical(as.integer(res$status), 0L) || !grepl("version", out, ignore.case = TRUE)) {
    hint <- switch(sys,
      Linux = paste0(" The official Linux build needs glibc 2.34 or later (Ubuntu 22.04, Debian 12, ",
                     "RHEL 9, or newer) and OpenSSL 3; on older systems, build llama.cpp yourself and ",
                     "pass its llama-server to llm_local_start(server = )."),
      Windows = " Check that the Microsoft Visual C++ runtime is installed and that security software allows the program.",
      "")
    stop(sprintf("The downloaded llama.cpp server does not run on this machine: %s.%s",
                 trimws(substr(out, 1, 400)), hint), call. = FALSE)
  }
  invisible(TRUE)
}

#' Install a local model and the llama.cpp server
#'
#' Run `llm_local_install()` at the R console to choose a model. Generation
#' models write text. Embedding models turn text into vectors you can compare.
#' A base model continues text and may give poor answers in a conversation.
#' For a first chat, try `"gemma-3-270m"` (292 MB). For English embeddings,
#' try `"mxbai-embed-xsmall"` (31 MB). [llm_local_models()] lists all
#' fifteen choices and their sizes. A script that omits `model` installs
#' `"qwen3-0.6b"` (639 MB).
#'
#' The server adds about 13 to 39 MB to the download, depending on the
#' system. [llm_local_dir()] gives the destination, normally R's cache
#' folder for LLMR. Use `llm_local_uninstall("gemma-3-270m")` to remove
#' one model. Use `llm_local_uninstall(all = TRUE)` to remove every model
#' along with the server and logs.
#'
#' LLMR lists each download with its size, source and license. It downloads
#' files only with your agreement. It checks the size and SHA-256 checksum
#' of each file and records the exact version. You can use the model offline.
#' LLMR keeps using an installed server until an installation calls for a
#' different build.
#'
#' A call that needs a missing model or server offers the same downloads
#' at the console. Scripts and workers stop with the command to run first.
#' The same applies in a knitted document or Shiny app. [call_llm_par()]
#' checks in the main R session before sending work to workers.
#'
#' LLMR tries the model on the processor and, when available, the first
#' graphics device that llama.cpp lists. LLMR chooses once at installation.
#' It uses the graphics device unless the processor is at least 20 percent
#' faster, the answers disagree or the graphics device fails. If the trial
#' stops early, the next installation or start retries it. Run
#' [llm_local_status()] to see the choice. Set `device = "cpu"` or
#' `device = "gpu"` in [llm_local_start()] to change it.
#'
#' @section Installing a model that is not on the list:
#' [Hugging Face](https://huggingface.co/models) hosts models. A repository
#' is a page with the model's description and files. LLMR needs a GGUF
#' file because llama.cpp reads the weights and settings in that format.
#'
#' Type the model name into the search box and select the GGUF filter.
#' Look for a repository ending in `-GGUF` on the maker's page. Use a file
#' from the maker when possible. The llama.cpp project also publishes
#' conversions under `ggml-org`. Choose a public file that needs no account.
#'
#' Choose Other at the console and paste one of these addresses without
#' quotes. On the [model page](https://huggingface.co/mixedbread-ai/mxbai-embed-xsmall-v1),
#' the heading gives the account and repository names. Open Files and
#' versions, then open the gguf folder. Copy the file's page address
#' or its download link.
#'
#' \preformatted{
#' mixedbread-ai/mxbai-embed-xsmall-v1
#' https://huggingface.co/mixedbread-ai/mxbai-embed-xsmall-v1
#' https://huggingface.co/mixedbread-ai/mxbai-embed-xsmall-v1/tree/main
#' mixedbread-ai/mxbai-embed-xsmall-v1:Q8_0
#' mixedbread-ai/mxbai-embed-xsmall-v1/gguf/mxbai-embed-xsmall-v1-q8_0.gguf
#' https://huggingface.co/mixedbread-ai/mxbai-embed-xsmall-v1/blob/main/gguf/mxbai-embed-xsmall-v1-q8_0.gguf
#' https://huggingface.co/mixedbread-ai/mxbai-embed-xsmall-v1/resolve/main/gguf/mxbai-embed-xsmall-v1-q8_0.gguf
#' }
#'
#' The suffix `:Q8_0` selects a format. The file path includes any
#' folders inside the repository. LLMR first looks for an installed
#' match. Use the model name if several installed files match. For
#' several matches online, choose a file from the menu. In a script
#' LLMR stops and lists the commands for individual files. Choose a
#' single model file on the main branch. LLMR skips split files and
#' `mmproj` files.
#'
#' The number after Q gives the approximate bits per weight. A `Q4_K_M`
#' file is smaller than a `Q8_0` file of the same model and may lose some
#' accuracy. Allow at least the file size in free memory, plus room for
#' the server and the text it processes. Shorten `ctx` or reduce `parallel`
#' in [llm_local_start()] if memory is tight.
#'
#' Use [llm_local_model()] to set a name or context length, supply task
#' prefixes, or specify `kind` when the repository leaves it unclear.
#'
#' @param model A name from [llm_local_models()], a Hugging Face address,
#'   or a specification from [llm_local_model()]. `NULL` installs only the server.
#' @param accept_license `TRUE` accepts the licenses without a question.
#'   Scripts must set this to download files.
#' @param device `"auto"` installs the Vulkan build on Linux and Windows.
#'   `"vulkan"` selects the same build there. `"cpu"` selects the smaller
#'   processor build. macOS has one build per architecture and supports
#'   Metal on Apple silicon. `"cpu"` tests only the processor.
#' @param dir Directory for the files. See [llm_local_dir()].
#' @param verify If `TRUE`, recompute the sha256 of files already installed.
#' @param force If `TRUE`, download again even when the files are present.
#' @param quiet If `TRUE`, show no download progress.
#' @param timeout Seconds allowed for each download.
#' @return The model name invisibly, or `NULL` for the server alone.
#' @seealso [llm_local_models()], [llm_local_status()], [llm_local_uninstall()],
#'   [llm_next_token()], [llm_continue()], [llm_score()]
#' @examples
#' \dontrun{
#' llm_local_install("gemma-3-270m")
#' cfg <- llm_config("llamacpp", "gemma-3-270m", temperature = 0)
#' call_llm(cfg, "What is the capital of France? One word.")
#'
#' name <- llm_local_install("mixedbread-ai/mxbai-embed-xsmall-v1:Q8_0")
#' get_batched_embeddings(c("A rainy day", "It is raining"),
#'                        llm_config("llamacpp", name))
#' }
#' @export
llm_local_install <- function(model = "qwen3-0.6b", accept_license = FALSE,
                              device = c("auto", "cpu", "vulkan"),
                              dir = llm_local_dir(), verify = FALSE, force = FALSE,
                              quiet = !interactive(), timeout = 3600) {
  device <- match.arg(device)
  plat <- .llmr_local_platform(device)
  .llmr_local_check_msvc(plat$arch)
  dir <- normalizePath(path.expand(dir), winslash = "/", mustWork = FALSE)
  man <- .llmr_local_manifest_read(dir)

  if (missing(model) && .llmr_local_console()) {
    reg <- .llmr_local_registry_list()
    labels <- vapply(names(reg), function(nm) {
      e <- reg[[nm]]
      group <- if (e$kind == "embedding") "Embedding" else if (e$base) "Generation (base)" else "Generation"
      sprintf("%s: %s (%d MB, %s, %s)", group, nm, round(e$size / 1e6), e$languages, e$license)
    }, "")
    i <- .llmr_local_choose(c(labels, "Other: a model from Hugging Face, by its address"),
                            "Choose a local model")
    if (i <= length(reg)) {
      model <- .llmr_local_pinned(reg[[i]]$repo, reg[[i]]$file)
      attr(model, "address") <- names(reg)[i]
    } else model <- readline("Hugging Face model address: ")
  }
  requested <- attr(model, "address", exact = TRUE) %||% model
  retry <- .llmr_install_line(requested, dir, device, force, verify)
  if (is.character(model) && length(model) == 1L && !is.na(model)) {
    if (model %in% names(.llmr_local_legacy)) {
      address <- .llmr_local_legacy[[model]]$address
      rlang::abort(paste0("The file for ", model, " did not come from the model's maker. To install it by address, run\n",
                          .llmr_install_line(address, dir, device, force, verify)), class = "llmr_local_install_error")
    }
    addr <- if (grepl("/", model, fixed = TRUE)) .llmr_hf_address(model)
    model <- .llmr_local_name(model, dir, man$models, addr)
    if (grepl("/", model, fixed = TRUE)) model <- .llmr_local_resolve_spec(model, addr)
  }

  entry <- NULL
  if (inherits(model, "llmr_local_model")) {
    entry <- model
    attr(entry, "address") <- NULL
    model <- entry$name
    existing <- man$models[[model]]
    reserved <- c(names(.llmr_local_registry_list()), names(.llmr_local_legacy))
    same <- identical(existing$repo, entry$repo) && identical(existing$file, entry$file)
    if (!same && (!is.null(existing) || (isTRUE(entry$custom) && model %in% reserved))) {
      taken <- c(reserved, names(man$models))
      free <- tail(make.unique(c(taken, substr(model, 1, 88)), sep = "-"), 1L)
      alternative <- if (isTRUE(entry$custom)) entry else llm_local_model(entry$repo, entry$file, kind = entry$kind)
      alternative$name <- free
      rlang::abort(paste0('"', model, '" names another file. Use a free name.\n',
                          .llmr_install_line(alternative, dir, device)), class = "llmr_local_install_error")
    }
  } else if (!is.null(model)) {
    entry <- .llmr_local_entry(model, dir, man)
  }

  need_runtime <- force || !.llmr_local_runtime_present(man, dir) ||
    !identical(man$runtime$build, .llmr_local_runtime$build) ||
    !identical(man$runtime$asset %||% "", plat$key)
  need_model <- !is.null(model) &&
    (force || !.llmr_local_model_present(man, model, dir))

  if (isTRUE(verify) && !need_runtime) {
    a <- .llmr_local_runtime$assets[[man$runtime$asset]]
    arch_file <- file.path(dir, man$runtime$archive)
    if (!isTRUE(file.exists(arch_file)) || !identical(.llmr_sha256(arch_file), a$sha256)) {
      warning("Cannot verify the installed archive. LLMR needs a fresh copy.", call. = FALSE)
      need_runtime <- TRUE
    }
  }
  if (isTRUE(verify) && !is.null(model) && !need_model) {
    m <- man$models[[model]]
    if (!identical(.llmr_sha256(file.path(dir, m$path)), m$sha256)) {
      warning(sprintf("The installed file for %s failed its checksum; downloading it again.", model),
              call. = FALSE)
      need_model <- TRUE
    }
  }

  items <- list()
  if (need_runtime) {
    items[[length(items) + 1L]] <- list(
      label = sprintf("llama.cpp server %s (%s)", .llmr_local_runtime$release, plat$key),
      size = plat$asset$size, source = "github.com/ggml-org/llama.cpp",
      license = .llmr_local_runtime$license, license_url = .llmr_local_runtime$license_url,
      note = if (!is.null(man$runtime) && !identical(man$runtime$build, .llmr_local_runtime$build))
        sprintf("This replaces build %s (%s) with %s.",
          man$runtime$build, man$runtime$asset, .llmr_local_runtime$build), dir = dir)
  }
  if (need_model) {
    if (inherits(entry, "llmr_local_model")) entry <- unclass(.llmr_local_resolve_spec(entry))
    items[[length(items) + 1L]] <- list(
      label = sprintf("model %s (%s)", model, entry$file),
      size = entry$size, source = sprintf("huggingface.co/%s at %s", entry$repo, substr(entry$revision, 1, 12)),
      license = entry$license, license_url = entry$license_url,
      note = if (isTRUE(grepl("restrict|commercial|prohibited", entry$note, ignore.case = TRUE))) entry$note,
      dir = dir)
  }
  previous <- if (!is.null(model)) man$models[[model]]$trial
  retry_trial <- isTRUE(previous$unfinished) || !is.null(previous$error)
  if (!length(items) && !retry_trial) {
    if (!quiet) message(sprintf("%s is installed in %s.", model %||% "The llama.cpp server", dir))
    return(invisible(model))
  }
  .llmr_local_consent(items, accept_license, retry)
  accepted <- format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")

  if (need_runtime) {
    archive_rel <- file.path("runtime", plat$asset$file)
    archive <- file.path(dir, archive_rel)
    if (force || !file.exists(archive) || !identical(.llmr_sha256(archive), plat$asset$sha256)) {
      unlink(archive)
      .llmr_local_download(paste0(.llmr_local_runtime$base_url, plat$asset$file), archive,
                           plat$asset$sha256, plat$asset$size, quiet = quiet, timeout = timeout, retry = retry)
    }
    exdir_rel <- file.path("runtime", paste0(.llmr_local_runtime$build, "-", plat$key))
    exdir <- file.path(dir, exdir_rel)
    server <- .llmr_local_unpack(archive, exdir)
    server_rel <- file.path(exdir_rel, substring(server, nchar(exdir) + 2L))
    .llmr_local_smoke(server, plat$sys)
    # A running process can still depend on the libraries in its build folder.
    man$runtime <- list(build = .llmr_local_runtime$build, release = .llmr_local_runtime$release,
                        commit = .llmr_local_runtime$commit, asset = plat$key,
                        gpu = plat$asset$gpu, archive = archive_rel,
                        server = server_rel,
                        license = .llmr_local_runtime$license, accepted_at = accepted)
    .llmr_local_manifest_write(man, dir, retry)
  }

  if (need_model) {
    filename <- basename(entry$file)
    if (!grepl("^[A-Za-z0-9][A-Za-z0-9._-]{0,95}$", filename)) filename <- "model.gguf"
    rel <- file.path("models", model, filename)
    dest <- file.path(dir, rel)
    llm_local_stop(model)
    .llmr_local_download(.llmr_hf_url(entry$repo, entry$revision, entry$file), dest,
                         entry$sha256, entry$size, quiet = quiet, timeout = timeout, retry = retry)
    stale <- setdiff(list.files(file.path(dir, "models", model), full.names = TRUE), dest)
    unlink(stale, recursive = TRUE)
    rec <- list(repo = entry$repo, revision = entry$revision, file = entry$file,
                sha256 = entry$sha256, size = entry$size, kind = entry$kind,
                license = entry$license, path = rel, accepted_at = accepted,
                custom = isTRUE(entry$custom))
    if (rec$custom) {
      entry$prefixes <- as.list(entry$prefixes)
      rec$spec <- entry
    }
    man$models[[model]] <- rec
  }
  if (!is.null(model)) .llmr_local_test(model, dir, man, device, retry)
  invisible(model)
}

#' Is a local model ready to use?
#'
#' Checks whether the llama.cpp server and, if named, a model are installed
#' without making a network request. This lets code run local-model steps only
#' where [llm_local_install()] has been run.
#'
#' @param model A model name or Hugging Face address. Use `NULL` to check the
#'   server alone.
#' @param dir The local model directory; see [llm_local_dir()].
#' @return `TRUE` if the requested files are present and no trial is pending
#'   or failed. Otherwise `FALSE`.
#' @examples
#' llm_local_ready("smollm2-360m")
#' @export
llm_local_ready <- function(model = NULL, dir = llm_local_dir()) {
  man <- .llmr_local_manifest_read(dir)
  if (!.llmr_local_runtime_present(man, dir)) return(FALSE)
  if (is.null(model)) return(TRUE)
  name <- .llmr_local_name(model, dir, man$models)
  trial <- man$models[[name]]$trial
  .llmr_local_model_present(man, name, dir) && !isTRUE(trial$unfinished) && is.null(trial$error)
}

#' Remove local models or the llama.cpp server
#'
#' Deletes installed model files, the server program, or everything in the
#' local model directory, stopping any server that uses them first.
#'
#' @param models Names or Hugging Face addresses of the models to remove.
#' @param runtime If `TRUE`, also remove the llama.cpp server program.
#' @param all If `TRUE`, remove every model, the server program, and the logs,
#'   and the directory itself when nothing else is left in it. Only a
#'   directory holding LLMR's manifest is touched.
#' @param dir The local model directory; see [llm_local_dir()].
#' @return The names of the removed models, invisibly.
#' @seealso [llm_local_install()]
#' @examples
#' \dontrun{
#' llm_local_uninstall("qwen3-0.6b")
#' llm_local_uninstall(all = TRUE)
#' }
#' @export
llm_local_uninstall <- function(models = character(), runtime = FALSE, all = FALSE,
                                dir = llm_local_dir()) {
  if (isTRUE(all)) {
    if (!file.exists(.llmr_local_manifest_path(dir))) {
      stop(sprintf("%s holds no LLMR manifest, so it is not a local model directory; nothing was removed.", dir),
           call. = FALSE)
    }
    llm_local_stop()
    unlink(file.path(dir, c("runtime", "models", "logs")), recursive = TRUE)
    unlink(file.path(dir, c("manifest.json", "manifest.json.tmp")))
    if (!length(list.files(dir, all.files = TRUE, no.. = TRUE))) unlink(dir, recursive = TRUE)
    message(sprintf("Removed the local models and the llama.cpp server from %s.", dir))
    return(invisible(character()))
  }
  if (!length(models) && !isTRUE(runtime)) {
    stop("Name the models to remove, set `runtime = TRUE`, or set `all = TRUE`.", call. = FALSE)
  }
  man <- .llmr_local_manifest_read(dir)
  models <- unique(vapply(models, .llmr_local_name, "", records = man$models, USE.NAMES = FALSE))
  unknown <- setdiff(models, names(man$models))
  if (length(unknown)) {
    stop(sprintf("Not installed: %s.", paste(unknown, collapse = ", ")), call. = FALSE)
  }
  for (m in models) {
    llm_local_stop(m)
    unlink(file.path(dir, "models", m), recursive = TRUE)
    man$models[[m]] <- NULL
  }
  if (isTRUE(runtime)) {
    llm_local_stop()
    unlink(file.path(dir, "runtime"), recursive = TRUE)
    man$runtime <- NULL
  }
  .llmr_local_manifest_write(man, dir)
  invisible(models)
}
