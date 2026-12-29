# Start, monitor and stop one llama.cpp process per model.

.llmr_local_state <- new.env(parent = emptyenv())
.llmr_local_state$servers <- list()

# A key for one server, from the operating system's random source where there
# is one; it never touches the user's random-number stream.
.llmr_local_key <- function() {
  raw <- NULL
  if (.Platform$OS.type == "unix" && file.exists("/dev/urandom")) {
    raw <- tryCatch({
      con <- file("/dev/urandom", open = "rb", raw = TRUE)
      on.exit(close(con), add = TRUE)
      readBin(con, "raw", 20L)
    }, error = function(e) NULL)
  }
  if (length(raw) != 20L) {
    # Windows: hash several unpredictable process values; the server listens
    # only on 127.0.0.1, so the key guards against other local users.
    raw <- as.raw(strtoi(substring(digest::digest(
      paste(format(Sys.time(), "%Y%m%d%H%M%OS6"), Sys.getpid(), tempfile(),
            proc.time()[["elapsed"]], Sys.getenv("COMPUTERNAME")),
      algo = "sha1", serialize = FALSE), seq(1, 39, 2), seq(2, 40, 2)), 16L))
  }
  paste(sprintf("%02x", as.integer(raw)), collapse = "")
}

# A free TCP port on the loopback interface, found by trying to listen on it.
.llmr_free_port <- function() {
  ports <- .llmr_preserve_seed(sample(49152:65000, 50L), reseed = TRUE)
  for (p in ports) {
    s <- tryCatch(serverSocket(p), error = function(e) NULL, warning = function(w) NULL)
    if (!is.null(s)) {
      close(s)
      return(as.integer(p))
    }
  }
  stop("No free local port was found for the llama.cpp server.", call. = FALSE)
}

# The server's environment: the session's, without the LLAMA_* variables that
# llama-server reads as settings (so a stray LLAMA_ARG_N_PREDICT cannot change
# results), plus the server's key.
.llmr_local_child_env <- function(key) {
  env <- Sys.getenv()
  env <- env[!grepl("^LLAMA_", names(env))]
  env[["LLAMA_API_KEY"]] <- key
  env
}

.llmr_local_alive <- function(srv) {
  !is.null(srv) && inherits(srv$process, "process") && isTRUE(srv$process$is_alive())
}

#' Start, stop, and inspect local model servers
#'
#' LLMR starts a server for each model on first use and stops it when R
#' exits. Each server listens on `127.0.0.1` and uses a key for this session.
#' Call `llm_local_start()` to choose settings. Repeating the same settings
#' keeps the server running; changing them restarts it.
#'
#' A model's probabilities can vary by device and build. Use the same
#' settings and hardware for results you want to compare.
#'
#' @param model A model name or Hugging Face address. See [llm_local_install()].
#'   Use `NULL` in `llm_local_stop()` to stop all servers in this session.
#' @param ctx Number of tokens to hold in memory. Chat requests share this
#'   space across slots. Each embedding slot gets the full amount. Longer
#'   contexts use more memory. Most chat models start with 4096 tokens.
#'   For chat, `ctx = 0` uses the model's own context length.
#' @param device `"auto"` uses the installation trial for this model and
#'   server build. LLMR chooses once at installation. It prefers the GPU
#'   when the answers agree unless the processor is at least 20 percent
#'   faster. Use `device = "cpu"` or `device = "gpu"` to override the choice.
#'   Without a matching trial, LLMR tries the first graphics device and falls
#'   back to the processor with a warning if startup fails. `"cpu"` and
#'   `"gpu"` require the selected device. Vulkan supports Intel, AMD and
#'   NVIDIA cards with a compatible driver on Windows and Linux. NVIDIA cards
#'   need no separate CUDA installation.
#' @param threads Number of processor threads. The default uses the
#'   `llmr.local_threads` option if set. Otherwise llama.cpp generally uses
#'   one thread per physical core. It prefers performance cores on Apple
#'   silicon and some hybrid processors. Try `threads = 2` to keep a
#'   laptop responsive.
#' @param parallel Number of slots for simultaneous requests. Chat defaults
#'   to one slot and embeddings to four. More slots need more working
#'   memory. Doubling the embedding slots doubles the total context space.
#'   For chat, `parallel = -1` lets the server choose the number of slots.
#' @param timeout Seconds to wait for the server to load the model.
#' @param server Path to another `llama-server` program, such as a CUDA,
#'   ROCm or SYCL build, or one you compiled yourself.
#' @param args Extra command-line arguments for `llama-server`. For a file
#'   without a pooling type, see the model card before choosing how to
#'   combine tokens into one vector, for example `args = c("--pooling", "mean")`.
#' @param dir Directory for local files. See [llm_local_dir()].
#' @return `llm_local_start()` returns the server address invisibly.
#'   `llm_local_stop()` returns the names of stopped servers invisibly.
#'   `llm_local_status()` returns an `llmr_local_status` list. `dir` gives
#'   the folder, `runtime` the installed build and `models` the installed
#'   model names. `devices` lists graphics devices by ID. An empty vector
#'   means none were found. `defaults` gives the automatic choice for
#'   each model. An unfinished or failed trial can leave it unknown.
#'
#'   The `servers` tibble has columns `model`, `url`, `alive`, `device`,
#'   `ctx` (tokens per slot), `pid` (process ID), `device_name`, `threads`,
#'   `slots` and `build`. `NA` means the information is unavailable.
#'   For `runtime` it means the server program is missing.
#' @seealso [llm_local_install()]
#' @examples
#' llm_local_status()
#' if (llm_local_ready("smollm2-360m")) {
#'   llm_local_start("smollm2-360m", threads = 2)
#'   llm_local_stop("smollm2-360m")
#' }
#' @export
llm_local_start <- function(model, ctx = NULL, device = c("auto", "cpu", "gpu"),
                            threads = NULL, parallel = NULL, timeout = 120,
                            server = NULL, args = character(), dir = llm_local_dir()) {
  device <- match.arg(device)
  flags <- sub("=.*", "", gsub("_", "-", args, fixed = TRUE))
  if (any(flags %in% c("-m", "--model", "-mu", "--model-url", "-hf", "-hfr", "--hf-repo",
                       "-hff", "--hf-file", "-dr", "--docker-repo", "--models-dir", "--models-preset")) ||
      any(grepl("^--(embd-gemma|fim-qwen|gpt-oss|vision-gemma)-.*(default|spec)$", flags))) {
    stop("Remove model selection flags from args. Set model in llm_local_start().", call. = FALSE)
  }
  threads <- threads %||% getOption("llmr.local_threads")
  if (!is.null(threads)) threads <- .llmr_check_count(threads, "threads")
  if (!is.null(ctx)) ctx <- .llmr_check_count(ctx, "ctx", min = 0L)
  if (!is.null(parallel) && !isTRUE(parallel == -1)) parallel <- .llmr_check_count(parallel, "parallel")
  if (!is.null(server) && !file.exists(server)) stop("Check the path to llama-server.", call. = FALSE)
  requested <- model
  man <- .llmr_local_manifest_read(dir)
  model <- .llmr_local_name(model, dir, man$models)
  if (!.llmr_local_model_present(man, model, dir) ||
      (is.null(server) && !.llmr_local_runtime_present(man, dir))) {
    model <- .llmr_local_offer(requested, dir, model, man)
    man <- .llmr_local_manifest_read(dir)
  }
  entry <- .llmr_local_entry(model, dir, man)
  bin <- server %||% file.path(dir, man$runtime$server)
  if (!file.exists(bin)) stop(sprintf("No llama-server program at %s.", bin), call. = FALSE)
  ctx <- ctx %||% as.integer(entry$ctx)
  parallel <- as.integer(parallel %||% entry$parallel %||% 1L)
  if (parallel == -1L && entry$kind == "embedding") stop("Choose a positive slot count for embeddings.")
  record <- man$models[[model]]
  if (isTRUE(record$trial$unfinished) && .llmr_local_runtime_present(man, dir)) {
    trial_device <- if (isTRUE(record$trial$cpu_only)) "cpu" else "auto"
    man <- .llmr_local_test(model, dir, man, trial_device)
    record <- man$models[[model]]
  }
  runtime <- if (is.null(server)) man$runtime
  devices <- if (device != "cpu") .llmr_local_devices(bin)
  dev <- if (device == "auto") .llmr_local_default(record, runtime, devices) else device
  if (is.na(dev)) dev <- "cpu" # Device discovery has warned.
  # A caller can select a specific card or limit offloading through args.
  select <- which(args %in% c("-dev", "--device"))
  gpu <- devices[1]
  if (length(select)) {
    ids <- strsplit(args[select[1] + 1L], ",", fixed = TRUE)[[1]]
    if (device == "auto") dev <- if (identical(ids, "none")) "cpu" else "gpu"
    if (dev == "gpu") {
      if (!all(ids %in% names(devices))) stop("Choose a device from llm_local_status().", call. = FALSE)
      gpu <- devices[ids]
    }
    args <- args[-c(select, select + 1L)]
  }
  layers <- which(args %in% c("-ngl", "--gpu-layers", "--n-gpu-layers"))
  if (length(layers) && identical(args[layers[1] + 1L], "0")) {
    if (device == "gpu") stop("A GPU needs a positive number of layers. Remove -ngl 0.", call. = FALSE)
    dev <- "cpu"
  }
  if (dev == "gpu" && (!length(devices) || anyNA(devices))) {
    stop("llama.cpp found no usable GPU. Check the graphics driver and server build or use device = \"cpu\".",
         call. = FALSE)
  }
  if (device == "auto" && !length(devices) && !is.null(runtime) &&
      identical(record$trial$device, "gpu") && identical(record$trial$asset, runtime$asset)) {
    warning("The selected GPU is unavailable. Using the processor.", call. = FALSE)
  }
  settings <- list(ctx = ctx, device = dev, threads = threads, parallel = parallel,
                   server = normalizePath(bin, winslash = "/"), args = args,
                   path = normalizePath(file.path(dir, record$path), winslash = "/"),
                   gpu = if (dev == "gpu") gpu)
  cur <- .llmr_local_state$servers[[model]]
  if (.llmr_local_alive(cur)) {
    if (identical(cur$settings, settings) && identical(cur$sha256, record$sha256)) return(invisible(cur$url))
    llm_local_stop(model)
  }
  srv <- tryCatch(.llmr_local_launch(entry, record, settings, runtime, dir, timeout),
                  error = function(e) {
    if (device != "auto" || dev != "gpu") stop(e)
    warning("The GPU did not start. Using the processor. ", conditionMessage(e), call. = FALSE)
    settings$device <- "cpu"
    settings$gpu <- NULL
    .llmr_local_launch(entry, record, settings, runtime, dir, timeout)
  })
  .llmr_local_state$servers[[model]] <- srv
  invisible(srv$url)
}

.llmr_local_launch <- function(entry, record, settings, runtime, dir, timeout) {
  force(timeout)
  model <- entry$name
  dev <- settings$device
  ctx <- settings$ctx
  threads <- settings$threads
  parallel <- settings$parallel
  embedding <- entry$kind == "embedding"
  port <- .llmr_free_port()
  key <- .llmr_local_key()
  a <- c("-m", settings$path, "--host", "127.0.0.1", "--port", port,
         "--no-ui", "--offline", "-fa", "off", "-np", parallel)
  a <- c(a, if (embedding) c("--embeddings", "-c", ctx * parallel, "-b", ctx, "-ub", ctx)
            else c("-c", ctx))
  if (!is.null(threads)) a <- c(a, "-t", threads)
  a <- c(a, if (dev == "gpu") c("-dev", paste(names(settings$gpu), collapse = ","), "-ngl", "999"),
         settings$args, if (dev == "cpu") c("-dev", "none", "-ngl", "0"))
  log_dir <- file.path(dir, "logs")
  dir.create(log_dir, recursive = TRUE, showWarnings = FALSE)
  old_logs <- list.files(log_dir, full.names = TRUE)
  unlink(old_logs[difftime(Sys.time(), file.mtime(old_logs), units = "days") > 7])
  log_path <- file.path(log_dir, sprintf("%s-%d-%d.log", model, Sys.getpid(), port))
  proc <- processx::process$new(
    settings$server, as.character(a),
    env = .llmr_local_child_env(key),
    stdout = log_path, stderr = "2>&1",
    cleanup = TRUE, cleanup_tree = TRUE, supervise = TRUE
  )
  on.exit(if (proc$is_alive()) proc$kill_tree())
  url <- sprintf("http://127.0.0.1:%d", port)
  deadline <- min(proc.time()[["elapsed"]] + timeout, settings$deadline %||% Inf)
  ready <- FALSE
  while (proc.time()[["elapsed"]] < deadline) {
    if (!proc$is_alive()) break
    st <- tryCatch(
      httr2::request(paste0(url, "/health")) |>
        httr2::req_timeout(.llmr_local_remaining(deadline, 5)) |>
        httr2::req_error(is_error = function(r) FALSE) |>
        httr2::req_perform() |>
        httr2::resp_status(),
      error = function(e) NA_integer_)
    if (isTRUE(st == 200L)) { ready <- TRUE; break }
    Sys.sleep(min(0.2, max(0, deadline - proc.time()[["elapsed"]])))
  }
  if (!ready) {
    alive <- proc$is_alive()
    if (alive) proc$kill_tree()
    .llmr_local_remaining(settings$deadline)
    stop(sprintf("The llama.cpp server for %s %s. See %s.",
                 model, if (alive) sprintf("did not become ready within %s seconds", timeout)
                        else "stopped while loading the model",
                 log_path), call. = FALSE)
  }
  srv <- list(model = model, kind = entry$kind, url = url, port = port, key = key,
              repo = record$repo, file = record$file, deadline = settings$deadline,
              process = proc, settings = settings, device = dev, ctx = ctx,
              device_name = if (dev == "gpu") paste(settings$gpu, collapse = ", ") else "CPU",
              threads = threads %||% NA_integer_, parallel = parallel,
              build = runtime$build %||% NA_character_,
              sha256 = record$sha256, log = log_path,
              started_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"))
  log <- readLines(log_path, warn = FALSE)
  if (dev == "gpu" && any(grepl("offloaded 0/|no usable GPU found", log))) {
    stop("The server loaded no layers on the GPU. Check the driver and available memory.", call. = FALSE)
  }
  thread_line <- grep("n_threads = [0-9]+", log, value = TRUE)
  if (length(thread_line)) srv$threads <- as.integer(sub(".*n_threads = ([0-9]+).*", "\\1", thread_line[1]))
  metadata <- function(path) {
    tryCatch(.llmr_local_request(srv, path, method = "GET"), error = function(e) {
      .llmr_local_remaining(settings$deadline)
      warning("Cannot read server details from ", path, ".", call. = FALSE)
      NULL
    })
  }
  meta <- metadata("/v1/models")
  m1 <- if (length(meta[["data"]])) meta[["data"]][[1]][["meta"]]
  srv$n_vocab <- as.integer(m1[["n_vocab"]] %||% NA_integer_)
  srv$n_embd  <- as.integer(m1[["n_embd"]] %||% NA_integer_)
  srv$ftype   <- m1[["ftype"]] %||% NA_character_
  props <- metadata("/props")
  if (!is.null(props[["model_path"]]) && file.exists(props[["model_path"]]) &&
      normalizePath(props[["model_path"]], winslash = "/") != normalizePath(settings$path, winslash = "/")) {
    stop("The server loaded a different file. Check the model and server arguments.", call. = FALSE)
  }
  if (is.null(runtime)) srv$build <- props[["build_info"]] %||% NA_character_
  srv$parallel <- as.integer(props[["total_slots"]] %||% if (parallel > 0) parallel else NA_integer_)
  srv$ctx <- as.integer(props[["default_generation_settings"]][["n_ctx"]] %||% m1[["n_ctx"]] %||%
                          if (ctx > 0 && (embedding || parallel == 1L)) ctx else NA_integer_)
  if (is.na(srv$threads)) warning("llama.cpp did not report the number of threads.", call. = FALSE)
  on.exit(NULL)
  srv
}

#' @rdname llm_local_start
#' @export
llm_local_stop <- function(model = NULL) {
  names_ <- if (is.null(model)) names(.llmr_local_state$servers) else model
  stopped <- character()
  for (m in names_) {
    m <- .llmr_local_name(m, records = .llmr_local_state$servers)
    srv <- .llmr_local_state$servers[[m]]
    if (.llmr_local_alive(srv)) {
      srv$process$kill_tree()
      stopped <- c(stopped, m)
    }
    .llmr_local_state$servers[[m]] <- NULL
  }
  invisible(stopped)
}

#' @rdname llm_local_start
#' @export
llm_local_status <- function(dir = llm_local_dir()) {
  man <- .llmr_local_manifest_read(dir)
  installed <- .llmr_local_runtime_present(man, dir)
  devices <- if (installed) .llmr_local_devices(file.path(dir, man$runtime$server)) else NA_character_
  models <- Filter(function(nm) .llmr_local_model_present(man, nm, dir), names(man$models))
  servers <- .llmr_local_state$servers
  srv_tbl <- tibble::tibble(
    model   = as.character(names(servers)),
    url     = vapply(servers, function(s) s$url, ""),
    alive   = vapply(servers, .llmr_local_alive, NA),
    device  = vapply(servers, function(s) s$device, ""),
    ctx     = vapply(servers, function(s) as.integer(s$ctx), 0L),
    pid     = vapply(servers, function(s) as.integer(s$process$get_pid()), 0L),
    device_name = vapply(servers, function(s) s$device_name, ""),
    threads = vapply(servers, function(s) s$threads, 0L),
    slots   = vapply(servers, function(s) s$parallel, 0L),
    build   = vapply(servers, function(s) s$build, "")
  )
  out <- list(
    dir = dir,
    runtime = if (installed)
      sprintf("llama.cpp %s (build %s, %s)", man$runtime$release, man$runtime$build, man$runtime$asset)
      else NA_character_,
    models = models,
    servers = srv_tbl,
    devices = devices,
    defaults = vapply(man$models[models], .llmr_local_default, "", runtime = man$runtime, devices = devices)
  )
  structure(out, class = "llmr_local_status")
}

#' @export
print.llmr_local_status <- function(x, ...) {
  cat("Local models in ", x$dir, "\n", sep = "")
  cat("  server program: ", if (is.na(x$runtime)) "not installed" else x$runtime, "\n", sep = "")
  if (!is.null(x$devices)) {
    cat("  graphics devices: ", if (anyNA(x$devices)) "unknown" else if (length(x$devices))
      paste(names(x$devices), x$devices, collapse = ", ") else "none", "\n", sep = "")
  }
  models <- x$models
  if (length(x$defaults)) models <- sprintf("%s (%s)", models, x$defaults[models])
  cat("  installed models: ", if (length(models)) paste(models, collapse = ", ") else "none", "\n", sep = "")
  if (nrow(x$servers)) {
    cat("  running servers:\n")
    for (i in seq_len(nrow(x$servers))) {
      s <- x$servers[i, ]
      cat(sprintf("    %s at %s (%s, %s, ctx %d, %s)%s\n", s$model, s$url,
                  s[["device_name"]] %||% s$device, .llmr_count(s[["threads"]] %||% NA_integer_, "thread"),
                  s$ctx, .llmr_count(s[["slots"]] %||% NA_integer_, "slot"),
                  if (isTRUE(s$alive)) "" else " [stopped]"))
    }
  } else {
    cat("  running servers: none\n")
  }
  invisible(x)
}

# A declined license and a missing file both need a user decision.
.llmr_local_missing <- function(model, dir = llm_local_dir(), server_only = FALSE, declined = FALSE) {
  target <- if (server_only) NULL else .llmr_local_legacy[[model]]$address %||% model
  what <- if (declined) "Download canceled." else if (server_only) "The llama.cpp server is not installed."
          else paste("Local model", model, "is not installed.")
  rlang::abort(paste(what, .llmr_install_line(target, dir), sep = "\n"),
               class = c(if (declined) "llmr_local_declined", "llmr_local_install_error"))
}

.llmr_local_offer <- function(model, dir, name, man, entry = NULL) {
  server_only <- .llmr_local_model_present(man, name, dir)
  if (!.llmr_local_console()) .llmr_local_missing(model, dir, server_only)
  target <- if (server_only) NULL else if (inherits(entry, "llmr_local_model")) entry else model
  tryCatch(llm_local_install(target, dir = dir),
           llmr_local_declined = function(e) .llmr_local_missing(model, dir, server_only, TRUE)) %||% name
}

# Resolve an address the same way for a log lookup and for a live request.
# A running server can outlive its installation. A different installed
# file takes precedence over a process still serving the same local name.
.llmr_local_source <- function(model, dir = llm_local_dir()) {
  man <- .llmr_local_manifest_read(dir)
  name <- .llmr_local_name(model, dir, man$models)
  record <- man$models[[name]]
  srv <- .llmr_local_state$servers[[name]]
  if (!.llmr_local_alive(srv) || isTRUE(record$trial$unfinished) ||
      (!is.null(record) && (!identical(srv$repo, record$repo) ||
                            !identical(srv$file, record$file) ||
                            !identical(srv$sha256, record$sha256)))) srv <- NULL
  list(name = name, record = record, srv = srv, manifest = man)
}

.llmr_local_ensure <- function(model, dir = llm_local_dir(), entry = NULL) {
  source <- .llmr_local_source(model, dir)
  name <- source$name
  record <- source$record
  man <- source$manifest
  if (!is.null(record) && !is.null(entry$repo) &&
      (!identical(entry$repo, record$repo) || !identical(entry$file, record$file))) {
    stop("The installed file differs from the requested model. Choose a file from llm_local_models().",
         call. = FALSE)
  }
  if (!is.null(source$srv)) return(source$srv)
  if (!.llmr_local_model_present(man, name, dir) || !.llmr_local_runtime_present(man, dir)) {
    name <- .llmr_local_offer(model, dir, name, man, entry)
  }
  llm_local_start(name, device = getOption("llmr.local_device", "auto"), dir = dir)
  .llmr_local_state$servers[[name]]
}

# One request to a local server, with its session key. HTTP errors become the
# same typed conditions as provider errors.
.llmr_local_request <- function(srv, path, body = NULL, method = c("POST", "GET"),
                                context = NULL) {
  method <- match.arg(method)
  start <- Sys.time()
  req <- httr2::request(paste0(srv$url, path)) |>
    httr2::req_headers(Authorization = paste("Bearer", srv$key)) |>
    .llmr_set_timeout(if (is.null(srv$deadline)) srv$timeout %||% .llmr_request_timeout()
                      else .llmr_local_remaining(srv$deadline))
  if (method == "POST") req <- httr2::req_body_json(req, body %||% list(), auto_unbox = TRUE, digits = NA)
  resp <- tryCatch(.llmr_send(req, "llamacpp", srv$model), error = identity)
  .llmr_local_remaining(srv$deadline)
  if (inherits(resp, "llmr_api_timeout_error")) stop(resp)
  if (inherits(resp, "error")) {
    .llmr_error(sprintf("The local server for %s could not be reached (%s).", srv$model,
                        conditionMessage(resp)),
                category = "server", provider = "llamacpp", model = srv$model)
  }
  status <- httr2::resp_status(resp)
  if (!is.null(context)) {
    context$status <- status
    context$raw <- httr2::resp_body_raw(resp)
  }
  parsed <- tryCatch(httr2::resp_body_json(resp, check_type = FALSE), error = function(e) NULL)
  if (status >= 400L) {
    fields <- .llmr_error_fields(parsed, httr2::resp_body_string(resp))
    msg <- fields$reason
    code <- fields$code
    if (path == "/v1/embeddings") .llmr_local_pooling_error(srv$model, msg, status)
    .llmr_error(sprintf("The local server for %s returned HTTP %d: %s", srv$model, status, msg),
                category = .llmr_classify_error("llamacpp", status, code, msg),
                status_code = status, provider = "llamacpp", model = srv$model,
                code = code, response_body = parsed)
  }
  if (is.null(parsed)) stop("The local server returned unreadable JSON. Check its log.", call. = FALSE)
  parsed
}
