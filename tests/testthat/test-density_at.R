test_that("density_at", {
  expect_equal(density_at(distribution_normal(1000), 0), 0.389, tolerance = 0.1)
  expect_equal(density_at(distribution_normal(1000), c(0, 1))[1], 0.389, tolerance = 0.1)
})

test_that("the kernel density is accurate for draws with heavy tails", {
  set.seed(123)
  x <- rcauchy(4000)
  expect_equal(density_at(x, 0), dcauchy(0), tolerance = 0.1)
  expect_equal(density_at(x, c(-1, 1)), dcauchy(c(-1, 1)), tolerance = 0.1)
  expect_lt(max(estimate_density(x)$y), 1.1 * dcauchy(0))
  # the mode of Cauchy(2, 1) is 2, and the ratio is dcauchy(2) / dcauchy(0)
  expect_equal(unname(as.numeric(map_estimate(x + 2))), 2, tolerance = 0.2)
  expect_equal(as.numeric(p_map(x + 2)), 0.2, tolerance = 0.15)

  y <- rlnorm(4000, sdlog = 2)
  expect_equal(density_at(y, 1), dlnorm(1, sdlog = 2), tolerance = 0.2)

  # no density outside the range of the draws
  expect_identical(density_at(x, max(x) + 1), NA_real_)
})

test_that("the kernel density equals stats::density() for draws with light tails", {
  x <- distribution_normal(1000)
  d <- stats::density(x, bw = "SJ", n = 1024, from = min(x), to = max(x))
  expect_identical(estimate_density(x)$y, d$y)
  expect_identical(density_at(x, 0.5), stats::approx(d$x, d$y, xout = 0.5)$y)
})
