
test_that("are_all_close validates basic scalar proximity", {
  expect_true(are_all_close(1.0, 1.0000001))
})

test_that("are_all_close rejects scalars exceeding relative tolerance", {
  expect_false(are_all_close(1.0, 1.1, rel_tol = 1e-6))
})

test_that("are_all_close rejects scalars exceeding absolute tolerance", {
  expect_false(are_all_close(1.0, 1.1, abs_tol = 1e-6))
})
