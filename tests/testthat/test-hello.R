test_that("add_numbers calculates sums and validates inputs", {
  # Standard numeric addition
  expect_equal(add_numbers(2, 3), 5)
  expect_equal(add_numbers(c(1, 2), c(3, 4)), c(4, 6))

  # Error handling for non-numeric inputs
  expect_error(add_numbers("2", 3), "Both inputs must be numeric.")
})
