test_that("are_all_close correctly validates numeric proximity", {

  # Case 1: TRUE. Both values are well within the default 1e-6 tolerance.
  v <- 1.0
  w <- 1.0000001
  expect_true(are_all_close(v, w))

})

test_that("are_all_close correctly identifies non-proximity with relative tolerance", {

  # Case 2: FALSE. Relative error is above rel_tol.
  expect_false(are_all_close(1.0, 1.1, rel_tol = 1e-6))

})

test_that("are_all_close correctly identifies non-proximity with absolute tolerance", {

# Case 3: FALSE. Absolute error is above abs_tol.
expect_false(are_all_close(1.0, 1.1, abs_tol = 1e-6))

})


