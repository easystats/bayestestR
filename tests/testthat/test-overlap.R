test_that("overlap", {
  set.seed(333)
  x <- distribution_normal(1000, 2, 0.5)
  y <- distribution_normal(1000, 0, 1)

  expect_equal(as.numeric(overlap(x, y)), 0.185, tolerance = 0.01)
  out <- capture.output(print(overlap(x, y)))
  expect_identical(out, c("# Overlap", "", "18.5%"))
})

test_that("overlap is zero outside the range of each density estimate", {
  # densities were extrapolated as constants, so the overlap could exceed 1
  expect_identical(as.numeric(overlap(41:60, 1:20)), 0)
  expect_lt(as.numeric(overlap(21:40, 1:20)), 0.1)
})
