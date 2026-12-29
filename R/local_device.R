# Discover graphics devices and compare local inference with the processor.

# llama.cpp accepts a device identifier such as Vulkan0. Keep the human
# readable name as well so a change of graphics hardware invalidates a trial.
.llmr_local_devices <- function(bin) {
  tryCatch({
    res <- processx::run(bin, "--list-devices", timeout = 15)
    lines <- trimws(strsplit(res$stdout, "\n", fixed = TRUE)[[1]])
    header <- match("Available devices:", lines)
    if (is.na(header)) stop("Missing device list.")
    lines <- lines[seq_along(lines) > header & nzchar(lines)]
    if (identical(lines, "(none)")) return(character())
    if (!length(lines)) stop("Empty device list.")
    if (any(!grepl("^[^ :]+: .+", lines))) stop("Unreadable device list.")
    labels <- sub("^[^:]+: +", "", lines)
    labels <- sub(" \\([0-9]+ MiB, [0-9]+ MiB free\\)$", "", labels)
    stats::setNames(labels, sub(":.*$", "", lines))
  }, error = function(e) {
    warning("Cannot list graphics devices. Check llama-server --list-devices. ",
            conditionMessage(e), call. = FALSE)
    NA_character_
  })
}

.llmr_local_default <- function(record, runtime, devices) {
  trial <- record$trial
  if (isTRUE(trial$unfinished)) return(NA_character_)
  if (!is.null(trial$error)) {
    warning("The installation trial failed. ", trial$error, call. = FALSE)
    return(NA_character_)
  }
  tested <- !is.null(trial) && !is.null(runtime) && identical(trial$build, runtime$build) &&
    identical(trial$asset, runtime$asset)
  if (tested && isTRUE(trial$cpu_only)) return("cpu")
  if (anyNA(devices)) return(NA_character_)
  if (!length(devices)) return("cpu")
  if (tested && identical(trial$name, unname(devices[1]))) return(trial$device)
  "gpu"
}

# All trial requests share a deadline, including startup and metadata.
.llmr_local_remaining <- function(deadline, limit = Inf) {
  if (is.null(deadline)) return(limit)
  left <- deadline - proc.time()[["elapsed"]]
  if (left < 0.05) {
    rlang::abort("The device trial timed out.", class = "llmr_local_timeout")
  }
  min(left, limit)
}

# Save the pending state first so even a terminated session leaves a
# resumable installation. A missing trial belongs to an untested build.
.llmr_local_test <- function(model, dir, man, device, retry = .llmr_install_line(model, dir, device)) {
  man$models[[model]]$trial <- list(unfinished = TRUE, cpu_only = device == "cpu")
  .llmr_local_manifest_write(man, dir, retry)
  trial <- tryCatch(.llmr_local_trial(model, dir, man$runtime, device), error = identity)
  if (inherits(trial, "llmr_local_timeout")) {
    rlang::abort(paste0("The trial timed out. Retry with\n", retry),
                 class = c("llmr_local_timeout", "llmr_local_install_error"))
  }
  if (inherits(trial, "error")) {
    man$models[[model]]$trial <- list(error = conditionMessage(trial))
    .llmr_local_manifest_write(man, dir, retry)
    if (inherits(trial, "llmr_api_error")) stop(trial)
    rlang::abort(paste0(conditionMessage(trial), " The model file was kept. Retry with\n", retry),
                 class = "llmr_local_install_error")
  }
  man$models[[model]]$trial <- trial
  .llmr_local_manifest_write(man, dir, retry)
}

.llmr_local_trial <- function(model, dir, runtime, device) {
  # Leave time to stop the child process and save the result.
  deadline <- proc.time()[["elapsed"]] + 55
  man <- .llmr_local_manifest_read(dir)
  entry <- .llmr_local_entry(model, dir, man)
  record <- man$models[[model]]
  bin <- file.path(dir, runtime$server)
  devices <- if (device == "cpu") character() else .llmr_local_devices(bin)
  compare <- length(devices) > 0L && !anyNA(devices)
  embedding <- entry$kind == "embedding"
  run <- function(dev) {
    settings <- list(server = bin, path = file.path(dir, record$path), device = dev,
                     gpu = if (dev == "gpu") devices[1], ctx = entry$ctx, deadline = deadline,
                     threads = getOption("llmr.local_threads"), parallel = entry$parallel %||% 1L)
    srv <- .llmr_local_launch(entry, record, settings, runtime, dir,
                              timeout = .llmr_local_remaining(deadline))
    on.exit(if (.llmr_local_alive(srv)) srv$process$kill_tree())
    request <- function(path, body) {
      .llmr_local_remaining(deadline)
      r <- .llmr_local_request(srv, path, body)
      .llmr_local_remaining(deadline)
      if (!.llmr_local_alive(srv)) stop("The server stopped.")
      if (!is.list(r) || "error" %in% names(r)) stop("The server returned an error.")
      r
    }
    measured <- if (embedding) .llmr_trial_embeddings(request, entry, compare)
                else .llmr_trial_generation(request)
    if (!.llmr_trial_positive(measured$speed)) stop("Cannot measure the server speed.")
    measured
  }

  cpu <- run("cpu")
  result <- list(device = "cpu", name = unname(devices[1]), build = runtime$build, cpu_only = device == "cpu",
                 asset = runtime$asset, cpu = cpu$speed, gpu = NA_real_)
  summary <- sprintf("%.1f tokens/s on the processor", cpu$speed)
  if (compare) {
    gpu <- tryCatch(run("gpu"), error = identity)
    .llmr_local_remaining(deadline)
    if (inherits(gpu, "llmr_local_timeout")) stop(gpu)
    if (inherits(gpu, "error")) {
      warning(devices[1], " failed. ", conditionMessage(gpu), call. = FALSE)
    } else {
      # Compare directions for vectors and total variation on the union of
      # token IDs for the two normalized top-20 distributions.
      agrees <- mapply(function(x, y) {
        if (embedding) return(length(x) == length(y) && sum(x * y) >= 0.95)
        ids <- union(names(x), names(y))
        p <- q <- stats::setNames(numeric(length(ids)), ids)
        p[names(x)] <- x
        q[names(y)] <- y
        sum(abs(p - q)) / 2 <= 0.20
      }, cpu$answers, gpu$answers)
      result$gpu <- gpu$speed
      summary <- sprintf("%.1f tokens/s on %s, %s", gpu$speed, devices[1], summary)
      if (!all(agrees)) {
        warning(devices[1], " disagreed with the processor.", call. = FALSE)
      } else if (signif(cpu$speed / gpu$speed, 12L) < 1.2) {
        # Discard rounding error at the inclusive 20 percent boundary.
        result$device <- "gpu"
      }
    }
  }
  .llmr_local_remaining(deadline)
  message(model, ": ", summary, ". LLMR will use ",
          if (result$device == "cpu") "the processor" else result$name, ".")
  result
}

.llmr_trial_positive <- function(n) {
  is.numeric(n) && length(n) == 1L && is.finite(n) && n > 0
}

.llmr_trial_embeddings <- function(request, entry, compare) {
  texts <- c("The town voted to open a library near the school.",
             "A whale can spend months swimming across the ocean.")
  if (length(entry$default_task) && !is.na(entry$default_task)) {
    texts <- paste0(entry$prefixes[[entry$default_task]], texts)
  }
  rates <- numeric(if (compare) 3L else 1L)
  answers <- list()
  for (i in seq_along(rates)) {
    start <- Sys.time()
    res <- request("/v1/embeddings", list(input = as.list(texts), encoding_format = "float"))
    elapsed <- as.numeric(difftime(Sys.time(), start, units = "secs"))
    if (length(res[["data"]]) != length(texts)) stop("Expected one embedding per input.")
    vectors <- lapply(res[["data"]], function(x) {
      v <- unlist(x[["embedding"]], use.names = FALSE)
      if (!is.numeric(v) || !length(v) || any(!is.finite(v)) || !.llmr_trial_positive(sum(v^2)) ||
          (is.numeric(entry$dims) && !is.na(entry$dims) && length(v) != entry$dims)) {
        stop("The server returned an invalid embedding.")
      }
      v / sqrt(sum(v^2))
    })
    if (length(unique(lengths(vectors))) != 1L || identical(vectors[[1]], vectors[[2]])) {
      stop("The server returned inconsistent or identical embeddings for unrelated texts.")
    }
    count <- res[["usage"]][["prompt_tokens"]]
    if (!.llmr_trial_positive(count) || !.llmr_trial_positive(elapsed)) stop("Missing embedding timing.")
    answers <- c(answers, vectors)
    rates[i] <- count / elapsed
  }
  list(answers = answers, speed = stats::median(rates))
}

.llmr_trial_generation <- function(request) {
  texts <- c("The capital of France is", "One, two, three, four,")
  tokens <- ms <- 0
  answers <- vector("list", length(texts))
  for (i in seq_along(texts)) {
    r <- request("/completion", list(prompt = texts[i], n_predict = 8L, n_probs = 20L,
                                     temperature = 0, cache_prompt = FALSE, post_sampling_probs = FALSE))
    text <- r[["content"]]
    if (!is.character(text) || length(text) != 1L || is.na(text) || !nzchar(trimws(text)))
      stop("The model returned no text.")
    timing <- r[["timings"]]
    if (!.llmr_trial_positive(timing[["predicted_n"]]) || !.llmr_trial_positive(timing[["predicted_ms"]])) {
      stop("Missing generation timing.")
    }
    top <- .llmr_top_tibble(r[["completion_probabilities"]][[1]][["top_logprobs"]])
    if (nrow(top) != 20L || anyNA(top$id) || anyDuplicated(top$id) ||
        any(!is.finite(top$prob)) || sum(top$prob) <= 0 || sum(top$prob) > 1.001) {
      stop("The server returned invalid token probabilities.")
    }
    answers[[i]] <- stats::setNames(top$prob / sum(top$prob), top$id)
    tokens <- tokens + timing[["predicted_n"]]
    ms <- ms + timing[["predicted_ms"]]
  }
  list(answers = answers, speed = 1000 * tokens / ms)
}
