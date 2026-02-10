test_that("MLE via pseudoinverse and BFGS are consistent", {
  sim_data <- simulate_data(n_obs = 100, n_pred = 5)
  design <- sim_data$design
  outcome <- sim_data$outcome

  res_pseudo <- hiper_glm(design, outcome, method = "pseudoinverse")
  res_bfgs <- hiper_glm(design, outcome, method = "BFGS")

  expect_true(are_all_close(coef(res_pseudo), coef(res_bfgs)))
})
