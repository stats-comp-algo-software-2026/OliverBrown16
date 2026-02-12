#' High-Performance Generalized Linear Models
#'
#' @param design A numeric matrix of design features.
#' @param outcome A numeric vector of the response variable.
#' @param model A character string specifying the type of model to fit ("linear" or "logit").
#' @param option A list of additional options for the solver (e.g., mle_solver, max_iter).
#'
#' @return A \code{hiper_glm} object.
#' @export
hiper_glm <- function(design, outcome, model = "linear", option = list()) {

  # 1. Determine the solver
  mle_solver <- option$mle_solver
  if (is.null(mle_solver)) {
    mle_solver <- ifelse(model == "linear", "pseudoinverse", "newton")
  }

  # 2. Route to the appropriate fitting helper
  if (model == "linear") {
    if (mle_solver == "pseudoinverse") {
      coef_estimates <- fit_pseudoinverse(design, outcome)
    } else if (mle_solver == "BFGS") {
      coef_estimates <- fit_bfgs_linear(design, outcome)
    } else {
      stop("Solver '", mle_solver, "' not supported for linear model.")
    }
  } else if (model == "logit") {
    if (mle_solver == "BFGS") {
      coef_estimates <- fit_bfgs_logit(design, outcome)
    } else if (mle_solver == "newton") {
      coef_estimates <- fit_newton_logit(design, outcome, option)
    } else {
      stop("Solver '", mle_solver, "' not supported for logit model.")
    }
  } else {
    stop("Model '", model, "' not supported.")
  }

  h_matrix <- if (model == "linear") {
    -t(design) %*% design
  } else {
    calc_hess_logit(coef_estimates, design)
  }

  v_matrix <- -solve(h_matrix)

  model_fit <- list(
    coefficients = coef_estimates,
    vcov = v_matrix,
    design = design,
    outcome = outcome,
    model = model,
    mle_solver = mle_solver
  )

  class(model_fit) <- "hiper_glm"
  return(model_fit)
}
