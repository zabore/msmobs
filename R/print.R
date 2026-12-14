#' Print a marginal structural model
#'
#' @param x An object of class `msmobs`.
#' @param ... Additional arguments.
#'
#' @returns Invisibly returns `x`.
#' @export
print.msmobs <- function(x, ...) {
  cat("Marginal Structural Model\n\n")

  cat("Call:\n")
  print(x$call)

  invisible(x)
}
