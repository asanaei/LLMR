# Repeat model calls and score agreement with other replies or a reference.

#' Run the same request several times per row
#'
#' `llm_replicate()` renders the messages once for the input frame and runs
#' all replicates together. A fixed seed or zero temperature may produce nearly
#' identical replicates. Use [llm_agreement()] to compare the results.
#'
#' @param .data A data frame or tibble.
#' @param output Unquoted base name for the replicate columns.
#' @param prompt A glue template using columns of `.data`. Omit this when
#'   supplying `.messages`.
#' @param .config An [llm_config()] for a generative model.
#' @param .times Number of replicates per row, at least two.
#' @param .system_prompt Optional system message.
#' @param ... Arguments passed to [call_llm_par()].
#' @param .messages Message templates named by role, as in [llm_mutate()].
#' @param .structured Set to `TRUE` to request JSON. This takes precedence over
#'   tags.
#' @param .schema Optional JSON schema for structured replies.
#' @param .fields Fields to extract. Names give the output names. By default
#'   LLMR extracts the top-level schema fields or all requested tags.
#'   Use `FALSE` to keep each reply as text.
#' @param .tags Names of XML-like tags to request and read.
#' @param .labels Allowed free-text answers. See [llm_mutate()] for the
#'   matching rule and output types. Use this without tags or JSON.
#' @return The input frame with columns `<output>_1` through
#'   `<output>_<.times>` and the `llmr_run` attribute for [report()].
#'   Failed calls give `NA`. With `.labels`, unmatched replies also give
#'   `NA` and `<output>_raw_1` through `<output>_raw_<.times>` hold the text.
#'   When extracting fields, each field supplies its own column prefix.
#'   A reply that fails local schema validation gives `NA` for each field.
#'   An empty frame comes back unchanged.
#' @examples
#' df <- data.frame(reply = c("<tone>calm</tone>", "<tone>angry</tone>"))
#' call_llm.echo <- function(config, messages, verbose = FALSE) messages[["user"]]
#' reps <- llm_replicate(df, answer, "{reply}", llm_config("echo", "demo"),
#'                       .tags = "tone", .times = 2, max_workers = 1)
#' reps[c("tone_1", "tone_2")]
#'
#' \dontrun{
#' cfg <- llm_config("groq", "openai/gpt-oss-20b")
#' df <- data.frame(text = c("Lower fares.", "Run more buses."))
#' schema <- list(type = "object", properties = list(
#'   topic = list(type = "string", enum = list("fare", "timing"))),
#'   required = list("topic"), additionalProperties = FALSE)
#' reps <- llm_replicate(df, answer, "Classify this comment. {text}", cfg,
#'                       .structured = TRUE, .schema = schema)
#' llm_agreement(reps, prefix = "topic")
#' }
#' @seealso [llm_agreement()], [llm_mutate()], [call_llm_par()]
#' @export
llm_replicate <- function(.data, output, prompt, .config,
                          .times = 3L, .system_prompt = NULL, ...,
                          .messages = NULL, .structured = FALSE, .schema = NULL,
                          .fields = NULL, .tags = NULL, .labels = NULL) {
  stopifnot(is.data.frame(.data), inherits(.config, "llm_config"))
  .times <- as.integer(.times)
  stopifnot(length(.times) == 1L, !is.na(.times), .times >= 2L)
  out_name <- rlang::as_name(rlang::ensym(output))
  if (!nrow(.data)) return(.data)
  if (missing(prompt) && !is.null(.messages)) prompt <- NULL
  if (!is.null(.labels) && (isTRUE(.structured) || !is.null(.tags))) {
    stop("Use `.labels` for free text only. For a JSON field, set an enum in `.schema`.",
         call. = FALSE)
  }

  .config <- .llmr_local_config(.config)
  if (.is_embedding_config(.config)) {
    stop("llm_replicate() is for generative configs.", call. = FALSE)
  }
  .llm_run_rows(.data, out_name, prompt, .messages, .config, .system_prompt,
                list(...), .structured, .schema, .fields, .tags, .labels, times = .times)
}

#' Agreement across replicated LLM annotations
#'
#' Compare repeated codes for the same units. The summary gives mean
#' pairwise agreement and Krippendorff's alpha among the selected columns.
#' A separate comparison scores each column against human labels.
#'
#' @param .data A data frame holding the replicate columns.
#' @param cols Character vector naming the replicate columns. Alternatively
#'   supply `prefix`.
#' @param prefix Base name: columns matching `<prefix>_1`, `<prefix>_2`, ...
#'   are used.
#' @param normalize If `TRUE` (default), values are compared after trimming
#'   whitespace and lowercasing, so "Positive" and " positive" agree. Set to
#'   `FALSE` for exact string comparison.
#' @param metric Distance for Krippendorff's alpha. Use `"nominal"` for
#'   categories, `"ordinal"` for ranks or `"interval"` for numeric distances.
#' @param levels Category order for ordinal or interval data. By default
#'   LLMR uses shared ordered-factor levels or numeric values. Explicit
#'   categories have equal spacing for interval data. With `reference`,
#'   this argument also defines the allowed labels for any metric.
#' @param reference Name of a separate column of human labels. This allows
#'   a single model column. LLMR excludes missing reference values and
#'   compares codes using label-match-v1 from [llm_mutate()]. It stops
#'   and lists unknown reference values. Supply `levels` if the allowed
#'   set extends beyond the factor levels, recorded labels or observed
#'   model codes.
#' @return An object of class `llmr_agreement`: a list with
#'   \describe{
#'     \item{`by_row`}{a tibble with one row per unit: `majority` (modal
#'       label, `NA` on ties), `share` (modal share of non-missing
#'       replicates), `n_distinct`, `unanimous`, `tie`, `n_missing`.}
#'     \item{`summary`}{a one-row tibble: `n_units`, `n_replicates`,
#'       `mean_pairwise_agreement`, `krippendorff_alpha`, `n_unanimous`,
#'       `n_ties`.}
#'   }
#'   With `reference`, the result also includes the following tables.
#'   \describe{
#'     \item{`reference`}{One row per column and, for at least three
#'       columns, one for the majority of the matched labels. Unmatched
#'       replies do not vote. Ties are unresolved. `column` identifies
#'       the comparison. `n_missing_reference` counts excluded rows.
#'       `n_compared` counts all other rows, split into `n_resolved` and
#'       `n_unresolved`. `accuracy` divides `n_correct` by `n_compared`.
#'       Its exact 95 percent binomial interval runs from `conf_low` to
#'       `conf_high`. `accuracy_resolved` divides by `n_resolved`, with
#'       limits `conf_low_resolved` and `conf_high_resolved`.
#'       `krippendorff_alpha` uses resolved pairs.}
#'     \item{`by_label`}{Each `column` and `label` has a `true_positive`
#'       count. `precision` divides it by `n_predicted` and `recall` by
#'       `n_reference`, including unresolved replies. `f1` requires both
#'       rates to be defined.}
#'     \item{`confusion`}{One table per comparison. Rows give reference
#'       labels and columns give predictions, including `NA` for unresolved
#'       replies. Undefined measures are `NA`.}
#'   }
#' @examples
#' d <- data.frame(a = c("yes", "no", NA), human = c("Yes", "Yes", "No"))
#' scores <- llm_agreement(d, cols = "a", reference = "human")
#' scores$reference
#' scores$confusion$a
#' @references Krippendorff, K. (2019). Content Analysis: An Introduction to
#'   Its Methodology (4th ed.), chapter 12.
#' @seealso [llm_replicate()]
#' @export
llm_agreement <- function(.data, cols = NULL, prefix = NULL, normalize = TRUE,
                          metric = c("nominal", "ordinal", "interval"),
                          levels = NULL, reference = NULL) {
  stopifnot(is.data.frame(.data))
  metric <- match.arg(metric)
  if (is.null(cols)) {
    if (is.null(prefix)) stop("Supply `cols` or `prefix`.", call. = FALSE)
    cols <- grep(paste0("^", prefix, "_[0-9]+$"), names(.data), value = TRUE)
  }
  if (!length(cols) || (length(cols) < 2L && is.null(reference))) {
    stop("Need at least two replicate columns; found: ",
         paste(cols, collapse = ", "), call. = FALSE)
  }
  miss <- setdiff(cols, names(.data))
  if (length(miss)) stop("Columns not found: ", paste(miss, collapse = ", "), call. = FALSE)

  selected <- .data[, cols, drop = FALSE]
  ordered_cols <- selected[vapply(selected, is.ordered, logical(1))]
  level_order <- if (metric == "nominal") NULL else levels
  if (metric != "nominal" && is.null(level_order) && length(ordered_cols)) {
    candidates <- lapply(ordered_cols, base::levels)
    if (!all(vapply(candidates, identical, logical(1), candidates[[1]]))) {
      stop("Ordered replicate columns must use the same level order.", call. = FALSE)
    }
    level_order <- candidates[[1]]
  }

  m <- as.matrix(selected)
  storage.mode(m) <- "character"
  if (isTRUE(normalize)) {
    m[] <- tolower(trimws(m))
    m[m == ""] <- NA_character_
    if (!is.null(level_order)) level_order <- tolower(trimws(as.character(level_order)))
  } else if (!is.null(level_order)) {
    level_order <- as.character(level_order)
  }

  if (!is.null(level_order)) {
    if (!length(level_order) || anyNA(level_order) || any(!nzchar(level_order)) ||
        anyDuplicated(level_order)) {
      stop("`levels` must be a non-empty vector of unique, non-missing labels.",
           call. = FALSE)
    }
    unknown <- setdiff(stats::na.omit(unique(as.vector(m))), level_order)
    if (length(unknown)) {
      stop("Observed labels absent from `levels`: ", paste(unknown, collapse = ", "),
           call. = FALSE)
    }
  } else if (metric != "nominal") {
    observed <- stats::na.omit(unique(as.vector(m)))
    if (length(observed) && anyNA(suppressWarnings(as.numeric(observed)))) {
      stop("`metric = \"", metric, "\"` requires numeric labels, explicit `levels`, ",
           "or ordered-factor replicate columns.", call. = FALSE)
    }
  }

  n_units <- nrow(m)
  k <- ncol(m)

  votes <- lapply(seq_len(n_units), function(i) .llm_votes(m[i, ]))
  by_row <- dplyr::bind_rows(votes)
  pair_agree <- by_row[["pairwise"]]
  if (n_units) by_row$pairwise <- NULL
  if (!n_units && !is.null(reference)) {
    by_row <- tibble::tibble(majority = character(), share = numeric(),
                             n_distinct = integer(), unanimous = logical(),
                             tie = logical(), n_missing = integer())
  }

  alpha <- .krippendorff_alpha(m, metric, level_order)
  mean_pairwise <- if (any(!is.na(pair_agree))) mean(pair_agree, na.rm = TRUE) else NA_real_

  summary <- tibble::tibble(
    n_units = n_units,
    n_replicates = k,
    mean_pairwise_agreement = mean_pairwise,
    krippendorff_alpha = alpha,
    n_unanimous = sum(by_row[["unanimous"]] %in% TRUE),
    n_ties = sum(by_row[["tie"]] %in% TRUE)
  )

  result <- list(by_row = by_row, summary = summary, metric = metric)
  if (!is.null(reference)) {
    scores <- .llm_reference_scores(.data, selected, cols, m, reference, levels, metric, level_order)
    result <- c(result, scores)
  }
  structure(result, class = "llmr_agreement")
}

# Missing codes do not vote. Two or more votes are needed for agreement.
.llm_votes <- function(x) {
  tab <- table(x)
  n <- sum(tab)
  top <- if (n) max(tab)
  tie <- if (n) sum(tab == top) > 1L else NA
  list(majority = if (n && !tie) names(tab)[which.max(tab)] else NA_character_,
       share = if (n) top / n else NA_real_,
       n_distinct = length(tab),
       unanimous = if (n) length(tab) == 1L && n >= 2L else NA,
       tie = tie, n_missing = length(x) - n,
       pairwise = if (n >= 2L) sum(tab * (tab - 1)) / (n * (n - 1)) else NA_real_)
}

.llm_reference_scores <- function(.data, selected, cols, m, reference, levels, metric, level_order) {
  if (!is.character(reference) || length(reference) != 1L ||
      !reference %in% names(.data) || reference %in% cols) {
    stop("Name one reference column separate from the model columns.", call. = FALSE)
  }

  # Keep unused categories. Numeric outputs carry their scale in the run.
  runs <- attr(.data, "llmr_run", exact = TRUE)
  labels <- levels
  if (is.null(labels)) {
    declared <- lapply(cols, function(nm) {
      if (is.factor(.data[[nm]])) return(base::levels(.data[[nm]]))
      run <- runs[[nm]] %||% runs[[sub("_[0-9]+$", "", nm)]]
      run$labels
    })
    labels <- unique(unlist(declared, use.names = FALSE))
    if (!length(labels)) {
      observed <- unique(as.vector(m))
      observed <- observed[!is.na(observed)]
      labels <- if (all(vapply(selected, is.numeric, NA))) {
        unique(unlist(selected, use.names = FALSE))
      } else observed[!duplicated(.llm_label_key(observed))]
      labels <- labels[!is.na(labels)]
    }
  }
  if (!length(labels)) {
    stop("Supply `levels` to specify the label set when all model codes are missing.",
         call. = FALSE)
  }
  keys <- .llm_label_keys(labels)
  code <- function(x) as.character(.llm_match_labels(x, labels, keys))
  human <- .data[[reference]]
  keep <- !is.na(human)
  truth <- code(human[keep])
  if (anyNA(truth)) {
    unknown <- unique(as.character(human[keep])[is.na(truth)])
    stop("Reference values outside the label set: ", paste(unknown, collapse = ", "),
         ". Supply all allowed labels in `levels`.", call. = FALSE)
  }

  # The reference never votes. A tie has no prediction.
  predictions <- lapply(selected, function(x) code(x[keep]))
  if (ncol(selected) >= 3L) {
    name <- tail(make.unique(c(names(predictions), "majority")), 1L)
    predictions[[name]] <- vapply(seq_along(truth), function(i) {
      .llm_votes(vapply(predictions, `[[`, "", i))$majority
    }, "")
  }
  categories <- as.character(labels)
  n <- length(truth)
  interval <- function(correct, total) {
    if (!total) return(c(NA_real_, NA_real_))
    as.numeric(stats::binom.test(correct, total)$conf.int)
  }
  accuracy <- per_label <- confusion <- list()
  for (nm in names(predictions)) {
    pred <- predictions[[nm]]
    resolved <- !is.na(pred)
    nr <- sum(resolved)
    correct <- sum(pred[resolved] == truth[resolved])
    ci <- interval(correct, n)
    ci_resolved <- interval(correct, nr)
    pair <- cbind(pred, truth)[resolved, , drop = FALSE]
    # With only one observed category the reference comparison is uninformative.
    a <- if (length(unique(as.vector(pair))) < 2L) NA_real_
         else .krippendorff_alpha(pair, metric, if (!is.null(level_order)) categories)
    accuracy[[nm]] <- tibble::tibble(
      column = nm, n_compared = n, n_missing_reference = sum(!keep),
      n_unresolved = n - nr, n_resolved = nr, n_correct = correct,
      accuracy = if (n) correct / n else NA_real_,
      conf_low = ci[1], conf_high = ci[2],
      accuracy_resolved = if (nr) correct / nr else NA_real_,
      conf_low_resolved = ci_resolved[1], conf_high_resolved = ci_resolved[2],
      krippendorff_alpha = a
    )

    tab <- table(reference = factor(truth, levels = categories),
                 prediction = addNA(factor(pred, levels = categories)))
    confusion[[nm]] <- tab
    counts <- tab[, seq_along(categories), drop = FALSE]
    tp <- unname(diag(counts))
    predicted <- unname(colSums(counts))
    actual <- unname(rowSums(tab))
    per_label[[nm]] <- tibble::tibble(
      column = nm, label = categories, true_positive = tp,
      n_predicted = predicted, n_reference = actual,
      precision = ifelse(predicted > 0, tp / predicted, NA_real_),
      recall = ifelse(actual > 0, tp / actual, NA_real_),
      f1 = ifelse(predicted > 0 & actual > 0, 2 * tp / (predicted + actual), NA_real_)
    )
  }
  list(reference = dplyr::bind_rows(accuracy), by_label = dplyr::bind_rows(per_label),
       confusion = confusion)
}

#' @export
print.llmr_agreement <- function(x, ...) {
  s <- x$summary
  cat("-- LLMR replicate agreement --\n")
  cat(sprintf("Units: %d | Replicates: %d\n", s$n_units, s$n_replicates))
  cat(sprintf("Mean pairwise agreement: %.3f\n", s$mean_pairwise_agreement))
  cat(sprintf("Krippendorff's alpha (%s): %.3f\n",
              x$metric %||% "nominal", s$krippendorff_alpha))
  cat(sprintf("Unanimous units: %d | Tied units: %d\n", s$n_unanimous, s$n_ties))
  cat("Per-unit detail in $by_row\n")
  if (!is.null(x$reference)) print(x$reference)
  invisible(x)
}

# Only units with a pair of codes contribute to Krippendorff's alpha.
.krippendorff_alpha <- function(m, metric, levels = NULL) {
  keep <- rowSums(!is.na(m)) >= 2L
  m <- m[keep, , drop = FALSE]
  if (!nrow(m)) return(NA_real_)

  uniq <- unique(stats::na.omit(as.vector(m)))
  if (length(uniq) < 2L) return(1)

  # Order matters for ordinal/interval. Numeric labels use their values;
  # explicit categorical levels use equally spaced ranks.
  if (metric == "nominal") {
    vals <- sort(uniq)
  } else if (!is.null(levels)) {
    vals <- levels[levels %in% uniq]
    num_vals <- seq_along(vals)
  } else {
    num_vals <- suppressWarnings(as.numeric(uniq))
    vals <- uniq[order(num_vals)]
    num_vals <- sort(num_vals)
  }

  n_uk <- vapply(vals, function(v) rowSums(m == v, na.rm = TRUE), numeric(nrow(m)))
  if (is.null(dim(n_uk))) n_uk <- matrix(n_uk, nrow = 1L)
  n_u <- rowSums(n_uk)
  n_total <- sum(n_u)
  n_k <- colSums(n_uk)
  if (metric == "nominal") {
    # Count unlike pairs directly, avoiding a square matrix of categories.
    Do <- sum(vapply(seq_len(nrow(n_uk)), function(u) {
      sum(n_uk[u, ] * (n_u[u] - n_uk[u, ])) / (n_u[u] - 1)
    }, numeric(1))) / n_total
    De <- sum(n_k * (n_total - n_k)) / (n_total * (n_total - 1))
    if (De == 0) return(1)
    return(1 - Do / De)
  }

  # Ordinal distances count all codes between the two category midpoints.
  points <- if (metric == "ordinal") cumsum(n_k) - n_k / 2 else num_vals
  delta2 <- outer(points, points, "-")^2
  V <- length(vals)
  # observed coincidence within units: o[c,k] = sum_u (pairs of c,k in u)/(n_u-1)
  o <- matrix(0, V, V)
  for (u in seq_len(nrow(n_uk))) {
    cu <- n_uk[u, ]
    pair <- outer(cu, cu)                   # n_uc * n_uk
    diag(pair) <- cu * (cu - 1)             # ordered same-category pairs
    o <- o + pair / (n_u[u] - 1)
  }

  Do <- sum(o * delta2) / n_total
  De <- sum(outer(n_k, n_k) * delta2) / (n_total * (n_total - 1))
  if (De == 0) return(1)
  1 - Do / De
}
