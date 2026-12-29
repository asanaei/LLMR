# Embedding requests, parsing and synchronous chunks.

#' @export
#' @keywords internal
call_llm.ollama_embedding <- function(config, messages, verbose = FALSE) {
  .compat_embedding(config, messages, verbose, .llmr_providers$ollama)
}

.compat_embedding <- function(config, messages, verbose, spec) {
  texts <- if (is.character(messages)) messages else if (spec$label == "Ollama") {
    vapply(messages, `[[`, "", "content")
  } else {
    sapply(messages, `[[`, "content")
  }
  texts <- unname(texts)
  body <- if (spec$wire == "embeddings") list(input = texts, model = config$model)
          else list(model = config$model, input = texts)
  body <- c(body, .llmr_prepare(config, embedding = TRUE)$params)
  req <- httr2::request(get_endpoint(config, spec$embedding)) |>
    httr2::req_headers("Content-Type" = "application/json",
                       !!!.llmr_auth_headers(config, spec$auth)) |>
    httr2::req_body_json(body)
  perform_request(req, verbose, config$provider, config$model, config, embedding = TRUE)
}

#' @export
#' @keywords internal
call_llm.openai_embedding <- function(config, messages, verbose = FALSE) {
  .compat_embedding(config, messages, verbose, .llmr_providers$openai)
}

#' @export
call_llm.voyage <- function(config, messages, verbose = FALSE) {
  call_llm.voyage_embedding(config, messages, verbose)
}

#' @export
#' @keywords internal
call_llm.voyage_embedding <- function(config, messages, verbose = FALSE) {
  .compat_embedding(config, messages, verbose, .llmr_providers$voyage)
}

#' @export
#' @keywords internal
call_llm.together_embedding <- function(config, messages, verbose = FALSE) {
  .compat_embedding(config, messages, verbose, .llmr_providers$together)
}

# Vertex accepts one text per request. Gemini accepts groups of up to 100.
.llmr_gemini_groups <- function(config, messages) {
  texts <- if (is.character(messages)) messages else
    vapply(messages, function(m) if (is.list(m) && !is.null(m$content)) m$content else as.character(m), "")
  if (.gemini_is_vertex(config)) as.list(texts) else split(texts, ceiling(seq_along(texts) / 100))
}

#' @export
#' @keywords internal
call_llm.gemini_embedding <- function(config, messages, verbose = FALSE) {
  extras <- .llmr_prepare(config, embedding = TRUE)$params
  vertex <- .gemini_is_vertex(config)
  endpoint <- if (vertex) .gemini_vertex_endpoint(config, .llmr_providers$gemini$vertex_embedding)
              else .gemini_developer_endpoint(config, .llmr_providers$gemini$embedding)
  groups <- .llmr_gemini_groups(config, messages)
  context <- .llmr_context()
  parts <- context$record$parts
  out <- vector("list", length(groups))
  for (i in seq_along(groups)) {
    id <- parts[[i]]
    # A retry of a later group must not repeat a completed request.
    data <- id$complete
    if (is.null(data) && !is.null(id$position))
      data <- .llmr_read_reply(config, id$position, verbose)$data
    if (is.null(data)) {
      if (identical(llm_log_active()$reuse, "only")) .llmr_reuse_miss(config, id)
      requests <- lapply(unname(groups[[i]]), function(txt) {
        purrr::compact(c(list(model = if (!vertex) paste0("models/", config$model),
                              content = list(parts = list(list(text = txt)))), extras))
      })
      if (length(parts)) context$part <- id
      dat <- httr2::request(endpoint) |>
        httr2::req_headers("Content-Type" = "application/json", !!!.gemini_auth_headers(config)) |>
        httr2::req_body_json(if (vertex) requests[[1]] else list(requests = requests)) |>
        perform_request(verbose, config$provider, config$model, config, embedding = TRUE)
      data <- .llmr_embedding_data(dat, vertex = vertex)
    }
    if (length(parts)) context$record$parts[[i]]$complete <- data
    out[i] <- list(data)
  }
  data <- if (vertex) stats::setNames(lapply(out, `[[`, 1L), names(groups))
          else do.call(c, out) %||% list()
  result <- list(data = data)
  if (isTRUE(context$record$position)) result$reused <- TRUE
  result
}

.llmr_embedding_data <- function(value, rec = NULL, vertex = !is.null(rec$request[["content"]])) {
  if (vertex) return(list(list(embedding = value[["embedding"]][["values"]])))
  if (!is.null(value[["embeddings"]]))
    return(lapply(value[["embeddings"]], function(e) list(embedding = e[["values"]])))
  if (identical(rec$provider, "llamacpp")) {
    return(.llmr_local_vectors(value, length(rec$request[["input"]]), !is.null(rec$model_sha256),
                               rec$dimensions, rec$center))
  }
  value[["data"]]
}

#' Convert an embedding reply to a numeric matrix
#'
#' The function keeps reply order when any vector lacks a numeric index or
#' two vectors share an index. When every vector has a distinct index, it
#' sorts the vectors by index. If the indices start at zero, it fills gaps
#' through the highest index with rows of `NA`. If the indices start above
#' zero, it sorts without filling gaps. The function rejects invalid values
#' such as negative or fractional indices when every index is distinct and
#' present.
#'
#' @param embedding_response An embedding reply or the data frame from
#'   [llm_log_read()]. For a table, the function combines the saved vectors
#'   in request order. It uses the number of input texts to fill gaps
#'   and failed requests with missing rows. Select rows for one model and
#'   vector size first.
#'
#' @return A numeric matrix with one vector per row and rows of `NA` for
#'   missing vectors. An empty reply gives a matrix with zero rows and columns.
#' @export
#'
#' @examples
#' \dontrun{
#'   text_input <- c("Political science is a useful subject",
#'                   "We love sociology",
#'                   "German elections are different",
#'                   "A student was always curious.")
#'
#'   # Configure the embedding API provider (example with Voyage API).
#'   # The key is read from the VOYAGE_API_KEY environment variable.
#'   voyage_config <- llm_config(
#'     provider = "voyage",
#'     model = "voyage-3.5-lite"
#'   )
#'
#'   embedding_response <- call_llm(voyage_config, text_input)
#'   embeddings <- parse_embeddings(embedding_response)
#'   dim(embeddings)
#' }
parse_embeddings <- function(embedding_response) {
  x <- embedding_response
  if (!is.data.frame(x) || !"response" %in% names(x)) return(.llmr_embedding_matrix(x[["data"]]))
  # Indices belong to one request. Reserve its input rows even without a body.
  groups <- lapply(.llmr_embedding_rows(x), function(i) {
    data <- x$response[[i]][["data"]]
    n <- length(x[["messages"]][[i]])
    if (!length(data)) return(matrix(NA_real_, max(1L, n), 0L))
    if (n && length(data) > n) stop("More vectors than input texts in request ", i, ".", call. = FALSE)
    .llmr_embedding_matrix(data, if (n) n)
  })
  if (!length(groups)) return(matrix(nrow = 0, ncol = 0))
  missing <- vapply(groups, function(m) all(is.na(m)), TRUE)
  if (any(missing)) warning("Some embedding requests have no saved vectors.", call. = FALSE)
  width <- unique(vapply(groups[!missing], ncol, 0L))
  if (length(width) > 1L) stop("Select embedding replies with the same vector size.", call. = FALSE)
  for (i in which(missing)) groups[[i]] <- matrix(NA_real_, nrow(groups[[i]]), if (length(width)) width else 1L)
  do.call(rbind, groups)
}

# Keep a failed request, once, if no other try of it succeeded.
.llmr_embedding_rows <- function(x) {
  if (!all(c("kind", "record", "success") %in% names(x)))
    return(if ("kind" %in% names(x)) which(x$kind %in% "embedding") else seq_len(nrow(x)))
  embedding <- x$kind %in% "embedding" |
    vapply(x$record, function(r) identical(r[["endpoint"]], "embeddings"), NA)
  failed <- embedding & x$success %in% FALSE
  key <- vapply(seq_along(failed), function(i) {
    r <- x$record[[i]]
    if (is.null(r[["reuse_hash"]])) paste("row", i) else paste(r[["reuse_hash"]], r[["draw"]])
  }, "")
  kept <- embedding & !failed
  failed <- which(failed & !key %in% key[kept])
  sort(c(which(kept), failed[!duplicated(key[failed], fromLast = TRUE)]))
}

.llmr_order_embeddings <- function(data, n = NULL) {
  if (!length(data)) return(data)
  idx <- vapply(data, function(d) {
    i <- if (is.list(d)) d[["index"]]
    if (is.numeric(i) && length(i) == 1L) i else NA_real_
  }, 0)
  if (anyNA(idx) || anyDuplicated(idx)) return(data)
  if (any(!is.finite(idx) | idx != floor(idx) | idx < 0 | idx >= .Machine$integer.max))
    stop("The provider returned an invalid embedding index.", call. = FALSE)

  # Only a complete reply can establish one-based indexing.
  if (is.null(n)) {
    if (min(idx) > 0) return(data[order(idx)])
    n <- max(idx) + 1
  }
  if (length(idx) == n && min(idx) == 1 && max(idx) == n) return(data[order(idx)])
  if (any(idx >= n)) stop("The provider returned an invalid embedding index.", call. = FALSE)
  aligned <- data[match(seq_len(n) - 1L, idx)]
  if (length(data) < n) unname(aligned) else aligned
}

.llmr_embedding_matrix <- function(data, n = NULL) {
  data <- .llmr_order_embeddings(data, n)
  if (!is.null(n) && length(data) && length(data) < n) length(data) <- n
  if (!length(data)) return(matrix(nrow = 0, ncol = 0))

  list_of_vectors <- purrr::map(data, ~ {
    if (is.list(.x) && !is.null(.x[["embedding"]]) && !all(is.na(.x[["embedding"]]))) {
      as.numeric(.x[["embedding"]])
    } else {
      NA_real_
    }
  })

  first <- purrr::detect(list_of_vectors, ~ !all(is.na(.x)))
  # A batch with no usable vector has a single missing column. Another
  # batch can supply the dimension when the matrix is assembled.
  if (is.null(first)) return(matrix(NA_real_, length(list_of_vectors), 1L))
  width <- length(first)
  processed_list_of_vectors <- lapply(list_of_vectors, function(x) {
    if (length(x) == width) x else rep(NA_real_, width)
  })

  processed_list_of_vectors |>
    purrr::list_transpose() |>
    as.data.frame() |>
    as.matrix()

}

#' Generate embeddings in batches
#'
#' [call_llm_robust()] sends one group of texts at a time. The result
#' combines the vectors in input order.
#'
#' @param texts Character vector of texts to embed. Names become row names in
#'   the output matrix.
#' @param embed_config An \code{llm_config} object configured for embeddings.
#' @param batch_size Integer. Number of texts per batch. Default is 50.
#'   Gemini's developer API embeds at most 100 texts per request; larger
#'   batches are split automatically.
#' @param verbose Logical. If TRUE, prints progress messages. Default is FALSE.
#' @param tries,wait_seconds,backoff_factor Retry controls forwarded to
#'   \code{\link{call_llm_robust}} for each batch.
#'
#' @return A numeric matrix with one row per input text and columns named
#'   \code{v1}, \code{v2}, ..., \code{vK}, where K is the embedding dimension.
#'   The function returns `NULL` for empty or non-character input.
#'
#'   The matrix has rows of \code{NA} for missing vectors and for batches that
#'   return no usable vectors or fail with a rate-limit or server error after
#'   retries. A usable vector can come from any batch, before or after a failure.
#'   The function stops if no batch yields a usable vector. It also stops on
#'   any other error that reaches it, such as an authentication, invalid-request
#'   or connection error.
#'
#' @inheritSection llm_fn Batching, chunking, and row packing
#' @seealso
#' \code{\link{llm_config}} to create the embedding configuration.
#' \code{\link{parse_embeddings}} to convert the raw response to a numeric matrix.
#' `batch_size` sets the number of texts per synchronous embedding request.
#' See \code{\link{llm_batch_submit}} for the provider's asynchronous Batch API
#' and \code{\link{llm_mutate}} for combining rows in one generative prompt
#' (`.rows_per_prompt`).
#' @export
#'
#' @examples
#' \dontrun{
#'   # Basic usage
#'   texts <- c("Hello world", "How are you?", "Machine learning is great")
#'   names(texts) <- c("greeting", "question", "statement")
#'
#'   # The key is read from the VOYAGE_API_KEY environment variable.
#'   embed_cfg <- llm_config(
#'     provider = "voyage",
#'     model = "voyage-3.5-lite",
#'     embedding = TRUE
#'   )
#'
#'   embeddings <- get_batched_embeddings(
#'     texts = texts,
#'     embed_config = embed_cfg,
#'     batch_size = 2
#'   )
#'
#'   local <- llm_config("llamacpp", "mxbai-embed-xsmall")
#'   get_batched_embeddings(texts, local)
#' }
get_batched_embeddings <- function(texts,
                                   embed_config,
                                   batch_size = 50,
                                   verbose = FALSE,
                                   tries = 5,
                                   wait_seconds = 2,
                                   backoff_factor = 3) {
  if (!is.character(texts) || length(texts) == 0) {
    if (verbose) message("No texts provided. Returning NULL.")
    return(NULL)
  }
  if (!inherits(embed_config, "llm_config")) {
    stop("embed_config must be a valid llm_config object.")
  }

  if (identical(embed_config$provider, "llamacpp") && is.null(embed_config$model_params$api_url)) {
    embed_config <- .llmr_local_config(embed_config)
    if (!.is_embedding_config(embed_config)) stop("Choose an embedding model from llm_local_models().", call. = FALSE)
  }

  n_docs <- length(texts)
  batches <- split(seq_len(n_docs), ceiling(seq_len(n_docs) / batch_size))
  emb_list <- rep(list(NA), n_docs)
  first_emb_dim <- NULL
  last_error <- NULL

  if (verbose) {
    message("Processing ", .llmr_count(n_docs, "text"), " in ",
            .llmr_count(length(batches), "batch", "batches"), " of up to ", .llmr_count(batch_size, "text"), " each")
  }

  for (b in seq_along(batches)) {
    idx <- batches[[b]]
    batch_texts <- texts[idx]

    if (verbose) {
      message("Processing batch ", b, "/", length(batches), " (texts ", min(idx), "-", max(idx), ")")
    }

    resp <- tryCatch(
      call_llm_robust(embed_config, batch_texts, verbose = FALSE,
                      tries = tries, wait_seconds = wait_seconds,
                      backoff_factor = backoff_factor),
      error = function(e) {
        if (!inherits(e, c("llmr_api_rate_limit_error", "llmr_api_server_error"))) {
          stop(e)
        }
        last_error <<- e
        NULL
      }
    )

    if (is.null(resp)) {
      if (verbose) message("Batch ", b, " exhausted retries; retaining NA rows.")
      next
    }

    emb_chunk <- .llmr_embedding_matrix(resp[["data"]], length(idx))
    if (is.null(emb_chunk) || nrow(emb_chunk) == 0L || ncol(emb_chunk) == 0L ||
        all(is.na(emb_chunk))) {
      last_error <- simpleError(sprintf("Embedding batch %d returned no usable vectors.", b))
      next
    }

    if (is.null(first_emb_dim)) first_emb_dim <- ncol(emb_chunk)
    for (i in seq_along(idx)) {
      emb_list[[idx[i]]] <- if (i <= nrow(emb_chunk)) emb_chunk[i, ] else NA
    }
  }

  if (is.null(first_emb_dim)) {
    if (!is.null(last_error)) stop(last_error)
    stop("No embedding batch returned a usable vector.", call. = FALSE)
  }

  emb_list <- lapply(emb_list, function(emb) {
    if (length(emb) == 1 && is.na(emb)) {
      return(rep(NA_real_, first_emb_dim))
    }
    return(emb)
  })

  final_embeddings <- do.call(rbind, emb_list)

  if (!is.null(names(texts))) {
    rownames(final_embeddings) <- names(texts)
  }

  colnames(final_embeddings) <- paste0("v", seq_len(ncol(final_embeddings)))

  if (verbose) {
    n_successful <- sum(stats::complete.cases(final_embeddings))
    message("Received embeddings for ", n_successful,
            "/", .llmr_count(n_docs, "text"), " (", .llmr_count(ncol(final_embeddings), "dimension"), ")")
  }

  return(final_embeddings)
}
