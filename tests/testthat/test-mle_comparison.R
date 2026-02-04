test_that("MLE via pseudoinverse and BFGS are consistent", {
  # Simulate data using helper.
  sim_data <- simulate_data(n_obs = 100, n_pred = 5, model = "linear", seed = 111)
  X <- sim_data$design
  y <- sim_data$outcome

  # Find MLE with both methods.
  fit_pseudo <- hiper_glm(X, y, method = "pseudoinverse")
  fit_bfgs   <- hiper_glm(X, y, method = "BFGS")

  # Compare using coef() generic and are_all_close helper.
  expect_true(
    are_all_close(coef(fit_pseudo), coef(fit_bfgs))
  )
})
