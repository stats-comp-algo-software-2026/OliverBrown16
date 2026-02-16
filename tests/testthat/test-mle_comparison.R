test_that("MLE via pseudoinverse and BFGS are consistent", {
  sim_data <- simulate_data(n_obs = 100, n_pred = 5, model = "linear", seed = 111)
  design <- sim_data$design
  outcome <- sim_data$outcome

  fit_pseudo <- hiper_glm(design, outcome, model = "linear", option = list(mle_solver = "pseudoinverse"))
  fit_bfgs   <- hiper_glm(design, outcome, model = "linear", option = list(mle_solver = "BFGS"))

  expect_true(
    are_all_close(coef(fit_pseudo), coef(fit_bfgs))
  )
})
