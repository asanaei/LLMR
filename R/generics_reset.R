# Reset stateful objects supplied by method packages.

#' Reset a stateful object to its initial position
#'
#' Packages can define methods that restore an object's state.
#' The default method raises an error.
#'
#' @param x An object with resettable state.
#' @param ... Passed to methods.
#' @return `x`, invisibly, with its state restored.
#' @examples
#' # A method restores the object's state, here a replay queue's position:
#' reset.toy_queue <- function(x, ...) {
#'   x$position <- 1L
#'   invisible(x)
#' }
#' q <- structure(list(items = c("a", "b", "c"), position = 3L), class = "toy_queue")
#' reset(q)$position
#' @export
reset <- function(x, ...) {
  UseMethod("reset")
}

#' @export
reset.default <- function(x, ...) {
  cls <- class(x)
  if (!length(cls)) cls <- typeof(x)
  .llmr_error(
    message = sprintf(
      "No reset() method for objects of class <%s>; this generic is implemented by the LLMR method packages.",
      paste(cls, collapse = ", ")
    ),
    category = "param"
  )
}
