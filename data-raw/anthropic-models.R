# Pass the saved JSON pages of GET /v1/models in page order.
files <- commandArgs(trailingOnly = TRUE)
if (!length(files)) stop("Supply one or more Models API response files.")
for (file in files) {
  page <- jsonlite::read_json(file, simplifyVector = FALSE)
  if (!length(page$data)) stop("Missing model data in ", file)
  supported <- function(fields) {
    fields$supported <- NULL
    if (!length(fields)) return(NA_character_)
    flags <- vapply(fields, function(x) x$supported, logical(1))
    if (anyNA(flags)) stop("Missing capability flag in ", file)
    paste(names(fields)[flags], collapse = ", ")
  }
  for (model in page$data) {
    cap <- model$capabilities
    print(data.frame(model = model$id, thinking = supported(cap$thinking$types),
                     effort = supported(cap$effort), max_tokens = model$max_tokens),
          row.names = FALSE)
  }
}
if (isTRUE(page$has_more)) stop("Supply the remaining Models API pages.")
