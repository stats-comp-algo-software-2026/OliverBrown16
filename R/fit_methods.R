#' Internal function to fit linear model via pseudoinverse
#' @noRd
fit_pseudoinverse <- function(design, outcome) {
  xtx <- t(design) %*% design
  xty <- t(design) %*% outcome
  coef_estimates <- as.vector(solve(xtx, xty))
  return(coef_estimates)
}

#' Internal function to fit linear model via BFGS
#' @noRd
fit_bfgs_linear <- function(design, outcome) {
  opt <- stats::optim(
    par = rep(0, ncol(design)),
    fn = loglik_linear,
    gr = grad_linear,
    design = design,
    outcome = outcome,
    method = "BFGS",
    control = list(fnscale = -1)
  )
  return(opt$par)
}

#' Internal function to fit logistic model via BFGS
#' @noRd
fit_bfgs_logit <- function(design, outcome) {
  opt <- stats::optim(
    par = rep(0, ncol(design)),
    fn = loglik_logit,
    gr = grad_logit,
    design = design,
    outcome = outcome,
    method = "BFGS",
    control = list(fnscale = -1)
  )
  return(opt$par)
}

#' Internal function to fit logistic model via Newton's method
#' @noRd
fit_newton_logit <- function(design, outcome, option) {
  max_iter <- option$max_iter %||% 100
  abs_tol <- option$abs_tol %||% 1e-8
  rel_tol <- option$rel_tol %||% 1e-8

  beta <- rep(0, ncol(design))
  converged <- FALSE

  for (i in 1:max_iter) {
    grad <- grad_logit(beta, design, outcome)
    hess <- calc_hess_logit(beta, design)

    beta_new <- beta - solve(hess, grad)

    ll_old <- loglik_logit(beta, design, outcome)
    ll_new <- loglik_logit(beta_new, design, outcome)

    abs_change <- abs(ll_new - ll_old)
    rel_change <- abs_change / (abs(ll_old) + 1e-10)

    beta <- beta_new

    if (abs_change < abs_tol && rel_change < rel_tol) {
      converged <- TRUE
      break
    }
  }

  if (!converged) {
    warning("Newton's method reached max iterations without converging.")
  }

  final_grad <- grad_logit(beta, design, outcome)
  if (any(abs(final_grad) > 1e-3)) {
    warning("Gradient is still relatively large (max abs grad: ", max(abs(final_grad)), ").")
  }

  return(beta)
}
