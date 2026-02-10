#' Fit a high-performance generalized linear model
#'
#' @description A generic function to fit various types of GLMs using different
#' optimization methods.
#'
#' @param design A numeric matrix of design features.
#' @param outcome A numeric vector of the response variable.
#' @param model A character string specifying the model type (e.g., "linear").
#' @param method A character string specifying the optimization method
#' ("pseudoinverse" or "BFGS").
#'
#' @return An object of class \code{hiper_glm} containing:
#' \item{coefficients}{A named vector of fitted coefficients.}
#' \item{call}{The matched call.}
#' \item{method}{The method used for fitting.}
#' \item{model}{The type of model fitted.}
#'
#' @export
hiper_glm <- function(design, outcome, model = "linear", method = "pseudoinverse") {

  if (model != "linear") {
    stop("Only model = 'linear' is currently supported.")
  }

  if (method == "pseudoinverse") {
    coef_estimates <- fit_pseudoinverse(design, outcome)
  } else if (method == "BFGS") {
    coef_estimates <- fit_bfgs(design, outcome)
  } else {
    stop("Method '", method, "' is not supported. Did you mean 'pseudoinverse'?")
  }

  model_fit <- list(
    coefficients = coef_estimates,
    call = match.call(),
    method = method,
    model = model
  )

  class(model_fit) <- "hiper_glm"
  return(model_fit)
}
