#' Extract coefficients from a hiper_glm object
#'
#' @param object A \code{hiper_glm} object.
#' @param ... Additional arguments (currently ignored).
#'
#' @return A numeric vector of the fitted coefficients.
#' @export
coef.hiper_glm <- function(object, ...) {
  return(object$coefficients)
}

#' Extract variance-covariance matrix from a hiper_glm object
#'
#' @param object A \code{hiper_glm} object.
#' @param ... Additional arguments (currently ignored).
#'
#' @return A matrix representing the variance-covariance of the coefficients.
#' @export
vcov.hiper_glm <- function(object, ...) {
  # Currently returns NULL as vcov is not yet implemented for the linear case
  return(object$vcov)
}

#' Print a summary of a hiper_glm object
#'
#' @param x A \code{hiper_glm} object.
#' @param ... Additional arguments passed to the default print method.
#'
#' @return The original object (invisibly).
#' @export
print.hiper_glm <- function(x, ...) {
  cat("Call:\n")
  print(x$call)
  cat("\nCoefficients:\n")
  # Use the generic coef() to follow S3 best practices
  print(coef(x), ...)

  invisible(x)
}
