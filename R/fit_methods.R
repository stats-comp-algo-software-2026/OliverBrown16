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
fit_bfgs <- function(design, outcome) {
  init_beta <- rep(0, ncol(design))

  opt <- stats::optim(
    par = init_beta,
    fn = loglik_linear,
    gr = grad_linear,
    design = design,
    outcome = outcome,
    method = "BFGS",
    control = list(fnscale = -1)
  )

  if (opt$convergence != 0) {
    warning("BFGS algorithm failed to converge (code: ", opt$convergence, ").")
  }

  return(as.vector(opt$par))
}
