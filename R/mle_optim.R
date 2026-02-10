
#' Linear log-likelihood
#' @param beta numeric vector of coefficients
#' @param design numeric matrix of design features
#' @param outcome numeric vector of response
#' @param noise_var numeric scalar for variance
loglik_linear <- function(beta, design, outcome, noise_var = 1) {
  residuals <- outcome - design %*% beta
  return(-sum(residuals^2) / (2 * noise_var))
}

#' Linear gradient
#' @param beta numeric vector of coefficients
#' @param design numeric matrix of design features
#' @param outcome numeric vector of response
#' @param noise_var numeric scalar for variance
grad_linear <- function(beta, design, outcome, noise_var = 1) {
  residuals <- outcome - design %*% beta
  return(as.vector(t(design) %*% residuals) / noise_var)
}
