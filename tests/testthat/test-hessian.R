test_that("analytical logit hessian matches numerical approximation", {
  n_obs <- 50; n_pred <- 3
  data <- simulate_data(n_obs, n_pred, model = "logit", seed = 42)
  beta <- rnorm(ncol(data$design))

  analytical_hess <- calc_hess_logit(beta, data$design)

  numerical_hess <- numDeriv::hessian(
    func = loglik_logit,
    x = beta,
    design = data$design,
    outcome = data$outcome
  )

  expect_true(are_all_close(analytical_hess, numerical_hess, abs_tol = 1e-5))
})
