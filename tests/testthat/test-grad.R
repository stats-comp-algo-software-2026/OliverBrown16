test_that("Analytical gradient matches numerical approximation", {
  sim_data <- simulate_data(n_obs = 10, n_pred = 2, seed = 1)
  beta_test <- c(0.1, 0.5)

  # Analytical
  grad_calc <- grad_linear(beta_test, sim_data$design, sim_data$outcome)

  # Numerical
  eps <- 1e-6
  grad_num <- numeric(length(beta_test))
  for (i in seq_along(beta_test)) {
    beta_plus <- beta_test
    beta_plus[i] <- beta_plus[i] + eps
    grad_num[i] <- (loglik_linear(beta_plus, sim_data$design, sim_data$outcome) -
                      loglik_linear(beta_test, sim_data$design, sim_data$outcome)) / eps
  }

  expect_true(are_all_close(grad_calc, grad_num, abs_tol = 1e-4))
})
