test_that("zero_filling removes zeros", {
  x <- matrix(c(1, 0, 2, 3), nrow = 2)
  z <- zero_filling(x)
  expect_false(any(z == 0))
  expect_equal(rowSums(z), c(1, 1))
})
