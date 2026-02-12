
if (!requireNamespace("numDeriv", quietly = TRUE)) {
  stop("Package 'numDeriv' needed for this test.", call. = FALSE)
}

test_that("analytical logit gradient matches numerical gradient", {
  
  n_obs <- 100
  n_pred <- 5
  data <- simulate_data(n_obs, n_pred, model = "logit", seed = 123)
  design <- data$design
  outcome <- data$outcome
  beta <- rnorm(ncol(design))
  
  analytical_grad <- grad_logit(beta, design, outcome)

  numerical_grad <- numDeriv::grad(
    func = loglik_logit, 
    x = beta, 
    design = design, 
    outcome = outcome
  )
  
  expect_true(are_all_close(analytical_grad, numerical_grad, abs_tol = 1e-6))
})