test_that("are_all_close validates numeric proximity: TRUE case", {
  expect_true(are_all_close(c(1, 2), c(1.0000001, 2.0000001)))
})

test_that("are_all_close validates numeric proximity: FALSE rel_tol", {
  expect_false(are_all_close(100, 110, rel_tol = 0.01))
})

test_that("are_all_close validates numeric proximity: FALSE abs_tol", {
  expect_false(are_all_close(0.1, 0.2, abs_tol = 0.01))
})

