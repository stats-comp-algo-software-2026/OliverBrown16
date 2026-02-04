
# Log-Likelihood Function
loglik_linear <- function(beta, design, outcome, noise_var = 1) {
  residuals <- outcome - design %*% beta
  return(-sum(residuals^2) / (2 * noise_var))
}

# Gradient Function
grad_linear <- function(beta, design, outcome, noise_var = 1) {
  residuals <- outcome - design %*% beta
  return(as.vector(t(design) %*% residuals) / noise_var)
}
