#' High-Performance Generalized Linear Models
#'
#' @param design A numeric matrix of design features.
#' @param outcome A numeric vector of the response variable.
#' @param model A character string specifying the type of model to fit.
#' 
#' @export
#' @export
hiper_glm <- function(design, outcome, model = "linear", option = list()) {
  
  mle_solver <- option$mle_solver
  if (is.null(mle_solver)) {
    mle_solver <- ifelse(model == "linear", "pseudoinverse", "newton")
  }
  
  if (model == "linear") {
    if (mle_solver == "pseudoinverse") {
      xtx <- t(design) %*% design
      xty <- t(design) %*% outcome
      coef_estimates <- as.vector(solve(xtx, xty))
    } else if (mle_solver == "BFGS") {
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
    }
  } else if (model == "logit") {
    if (mle_solver == "BFGS") {
      opt <- stats::optim(
        par = rep(0, ncol(design)),
        fn = loglik_logit,
        gr = grad_logit,
        design = design,
        outcome = outcome,
        method = "BFGS",
        control = list(fnscale = -1)
      )
      coef_estimates <- opt$par
    } else if (mle_solver == "newton") {
      coef_estimates <- fit_newton_logit(design, outcome, option)
    }
  } else {
    stop("Model not supported")
  }
  
  model_fit <- list(
    coefficients = coef_estimates,
    design = design,
    outcome = outcome,
    model = model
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
