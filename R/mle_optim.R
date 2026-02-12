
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
  # log(1 + exp(eta)) is approx eta for large eta
  log_1_plus_exp <- pmax(eta, 0) + log(1 + exp(-abs(eta)))
  return(sum(outcome * eta - log_1_plus_exp))
}

#' @title Gradient for Logistic Model
grad_logit <- function(beta, design, outcome) {
  eta <- as.vector(design %*% beta)
  prob <- 1 / (1 + exp(-eta))
  return(as.vector(t(design) %*% (outcome - prob)))
}

#' @title Hessian for Logistic Model
calc_hess_logit <- function(beta, design) {
  eta <- as.vector(design %*% beta)
  prob <- 1 / (1 + exp(-eta))
  weights <- prob * (1 - prob)
  return(-t(design) %*% (weights * design))
}