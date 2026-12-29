# Compare the local registry with public model and server metadata.
pkgload::load_all(".", quiet = TRUE, helpers = FALSE)
registry <- .llmr_local_registry_list()
repos <- unique(vapply(registry, function(e) e$repo, ""))
problems <- character()
for (repo in repos) {
  entries <- Filter(function(e) e$repo == repo, registry)
  tryCatch({
    info <- .llmr_hf_get(paste0("/", repo, "?blobs=true"))
    if (!isTRUE(grepl("^[a-f0-9]{40}$", info$sha)) || !is.list(info$siblings)) {
      stop("Missing file list or revision. Check the repository in a browser.")
    }
    if (!identical(info$gated, FALSE)) stop("Check public access before offering this file.")
    for (nm in names(entries)) {
      e <- entries[[nm]]
      item <- Filter(function(f) identical(f$rfilename, e$file), info$siblings)
      if (!length(item)) {
        problems <- c(problems, paste(nm, "file gone", e$file))
      } else {
        f <- item[[1]]
        if (info$sha != e$revision || !isTRUE(f$size == e$size) ||
            !identical(f$lfs$sha256, e$sha256)) {
          problems <- c(problems, paste(nm, "out of date", info$sha, f$size, f$lfs$sha256))
        }
      }
      # The Gemma conversion omits the license. Read it from the maker.
      card <- info$cardData
      if (is.null(card$license)) {
        maker <- sub("^https://huggingface.co/", "", e$card_url)
        card <- .llmr_hf_get(paste0("/", maker))$cardData
      }
      if (is.null(card$license)) stop("License unavailable. Read the maker's terms.")
      license <- paste(unlist(card$license), collapse = ", ")
      if (license == "other") license <- card$license_name
      expected <- if (e$license == "LFM Open License v1.0") "lfm1.0" else tolower(e$license)
      if (!identical(license, expected)) {
        problems <- c(problems, paste(nm, "license changed from", e$license, "to", license))
      }
    }
  }, error = function(e) {
    reason <- if (identical(e$status_code, 404L)) "repository gone (HTTP 404)"
              else if (isTRUE(e$status_code %in% c(401L, 403L))) "repository missing or private"
              else paste("check failed", conditionMessage(e))
    problems <<- c(problems, paste(repo, reason))
  })
}
if (length(problems)) {
  writeLines(problems)
  stop("Check the entries listed above before release.", call. = FALSE)
}
cat(length(registry), "files and licenses match across", length(repos), "repositories.\n")
