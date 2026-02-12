
#' @title Log-Likelihood Function
loglik_linear <- function(beta, design, outcome, noise_var = 1) {
  residuals <- outcome - design %*% beta
  return(-sum(residuals^2) / (2 * noise_var))
}

#' @title Gradient Function
grad_linear <- function(beta, design, outcome, noise_var = 1) {
  residuals <- outcome - design %*% beta
  return(as.vector(t(design) %*% residuals) / noise_var)
}

#' @title Log-likelihood for Logistic Model
loglik_logit <- function(beta, design, outcome) {
  eta <- as.vector(design %*% beta)
  return(sum(outcome * eta - (pmax(eta, 0) + log(1 + exp(-abs(eta))))))
}

#' @title Gradient for Logistic Model
grad_logit <- function(beta, design, outcome) {
  eta <- as.vector(design %*% beta)
  prob <- 1 / (1 + exp(-eta))
  return(as.vector(t(design) %*% (outcome - prob)))
}

#' @title Hessian for Logistic Model
#' @noRd
calc_hess_logit <- function(beta, design) {
  design <- as.matrix(design)
  eta <- as.vector(design %*% beta)

  prob <- 1 / (1 + exp(-eta))

  w <- prob * (1 - prob) + 1e-10

  return(-t(design) %*% (as.vector(w) * design))
}
