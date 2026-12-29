# Resolve and mask API key references.

#' Declare an API key sourced from an environment variable
#'
#' Refer to an API key by the name of its environment variable. This keeps the
#' key out of your R code and saved objects. Store the key in your shell profile
#' or in `~/.Renviron`.
#'
#' To use the standard variable for a provider, leave the key out of
#' [llm_config()]. It looks up `<PROVIDER>_API_KEY`, then `<PROVIDER>_KEY`.
#' Use `llm_api_key_env()` only when your variable has a non-standard name.
#'
#' @param var Name of the environment variable (e.g., "OPENAI_API_KEY"). If the
#'   key may be stored under more than one name, supply a character vector such
#'   as `c("GROQ_API_KEY", "GROQ_KEY")`. LLMR uses the first nonempty value.
#' @param required The default `TRUE` raises an authentication error at call
#'   time if all variables and the default lack a value. Use `FALSE` to allow
#'   an empty key for a server that accepts one.
#' @param default Optional value to use when all listed variables are unset
#'   or empty. Use an environment variable to keep the key out of saved objects.
#' @return An `llmr_secret` for `api_key` in [llm_config()]. Its `ref` field
#'   holds the variable names in lookup order.
#' @seealso [llm_config()]
#' @examples
#' cfg <- llm_config(
#'   "openai", "gpt-6-luna",
#'   api_key = llm_api_key_env("MY_OPENAI_KEY")
#' )
#' @export
llm_api_key_env <- function(var, required = TRUE, default = NULL) {
  structure(
    list(
      kind     = "env",
      ref      = as.character(var),
      required = isTRUE(required),
      default  = if (is.null(default)) NULL else as.character(default)[1]
    ),
    class = c("llmr_secret", "llmr_secret_env")
  )
}

.default_api_key_env <- function(provider, vertex = FALSE) {
  spec <- .llmr_provider(tolower(provider))
  if (isTRUE(vertex) && !is.null(spec$vertex_keys)) spec$vertex_keys else spec$keys
}

# Appended to every "Missing API key" error.
.llmr_key_setup_hint <- "To set up a key, see https://asanaei.github.io/LLMR/articles/setup.html."

.resolve_api_key <- function(secret, provider = NULL, model = NULL) {
  # Saved configurations can contain a literal or a variable name.
  if (is.character(secret) && length(secret) == 1L) {
    var <- sub("^env:", "", secret)
    looks_like_env <- grepl("^env:", secret) || grepl("^[A-Z][A-Z0-9_]*$", var)
    if (looks_like_env) {
      val <- Sys.getenv(var, unset = "")
      if (nzchar(val)) return(val)
      .llmr_error(
        message = sprintf(
          "Missing API key. Set environment variable '%s' for provider '%s'%s. %s",
          var, provider %||% "?", if (!is.null(model)) paste0(" (model '", model, "')") else "",
          .llmr_key_setup_hint
        ),
        category = "auth"
      )
    }
    if (is.na(secret) || !nzchar(secret)) {
      .llmr_error(
        message = sprintf(
          "Empty API key for provider '%s'. Set '%s' in your environment, or pass api_key = llm_api_key_env(\"VARNAME\").",
          provider %||% "?",
          paste(.default_api_key_env(provider %||% "PROVIDER"), collapse = "' or '")
        ),
        category = "auth"
      )
    }
    return(secret)
  }

  if (inherits(secret, "llmr_secret_literal")) {
    val <- secret$value
    if (!is.character(val) || length(val) != 1L || is.na(val) || !nzchar(val)) {
      .llmr_error(
        message = sprintf(
          "Empty or invalid literal API key for provider '%s'. Set '%s' in your environment, or pass api_key = llm_api_key_env(\"VARNAME\").",
          provider %||% "?",
          paste(.default_api_key_env(provider %||% "PROVIDER"), collapse = "' or '")
        ),
        category = "auth"
      )
    }
    return(val)
  }

  if (inherits(secret, "llmr_secret_env")) {
    for (v in secret$ref) {
      val <- Sys.getenv(v, unset = "")
      if (nzchar(val)) return(val)
    }
    if (!is.null(secret$default) && nzchar(secret$default)) return(secret$default)
    # An optional reference may resolve to an empty string.
    if (isFALSE(secret$required)) return("")
    .llmr_error(
      message = sprintf(
        "Missing API key. Set environment variable '%s' for provider '%s'%s. %s",
        paste(secret$ref, collapse = " or "), provider %||% "?", if (!is.null(model)) paste0(" (model '", model, "')") else "",
        .llmr_key_setup_hint
      ),
      category = "auth"
    )
  }

  if (is.null(secret) && !is.null(provider)) {
    var <- .default_api_key_env(provider)
    for (v in var) {
      val <- Sys.getenv(v, unset = "")
      if (nzchar(val)) return(val)
    }
    .llmr_error(
      message = sprintf(
        "Missing API key. Set environment variable '%s' for provider '%s'%s. %s",
        paste(var, collapse=" or "), provider %||% "?", if (!is.null(model)) paste0(" (model '", model, "')") else "",
        .llmr_key_setup_hint
      ),
      category = "auth"
    )
  }

  .llmr_error("No API key configured.", category = "auth")
}

.mask_api_key <- function(secret) {
  if (inherits(secret, "llmr_secret_literal")) return("<llmr_secret: literal>")
  if (inherits(secret, "llmr_secret_env")) return(paste0("<llmr_secret: env:", paste(secret$ref, collapse="|"), ">"))
  if (is.character(secret) && length(secret) == 1L) {
    if (grepl("^env:", secret)) return(paste0("<llmr_secret: ", secret, ">"))
    return("<llmr_secret: string>")
  }
  "<llmr_secret>"
}

.mask_config_for_print <- function(config) {
  cfg <- config
  cfg$api_key <- .mask_api_key(cfg$api_key)
  cfg
}
