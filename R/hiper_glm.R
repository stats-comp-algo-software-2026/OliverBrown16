#' High-Performance Generalized Linear Models
#'
#' @param design A numeric matrix of design features.
#' @param outcome A numeric vector of the response variable.
#' @param method A character string specifying the optimization method.
#' @export
hiper_glm <- function(design, outcome, method = "psuedoinverse") {

  if (method == "pseudoinverse") {

    xtx <- t(design) %*% design
    xty <- t(design) %*% outcome
    coef_estimates <- as.vector(solve(xtx, xty))

  } else if (method == "BFGS") {

    opt <- stats::optim(
      par = rep(0, ncol(design)),
      fn = loglik_linear,
      gr = grad_linear,
      design = design,
      outcome = outcome,
      method = "BFGS",
      control = list(fnscale = -1)
    )
    coef_estimates <- opt$par

  } else {
    stop("Method not supported")
  }

  model_fit <- list(
    coefficients = coef_estimates,
    design = design,
    outcome = outcome
    )

  class(model_fit) <- "hiper_glm"
  return(model_fit)
}

#' @export
coef.hiper_glm <- function(object, ...) {
  return(object$coefficients)
}

#' @export
vcov.hiper_glm <- function(object, ...) {
  warning("vcov method for hiper_glm is not yet implemented.")
  return(NULL)
}

#' @export
print.hiper_glm <- function(x, ...) {
  cat("hiper_glm skeleton object (placeholder)\n")
}
