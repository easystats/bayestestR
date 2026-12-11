test_that("p_wald, numeric", {
  x <- distribution_normal(1000, mean = 1, sd = 0.5)
  out <- p_wald(x)
  wald <- mean(x)^2 / (var(x) * (length(x) - 1) / length(x))
  expect_named(out, c("Parameter", "Statistic", "df", "p"))
  expect_equal(out$Statistic, 1 + wald, tolerance = 1e-6)
  expect_equal(out$df, 1)
  expect_equal(out$p, pchisq(wald, 1, lower.tail = FALSE), tolerance = 1e-6)
  # null at the posterior mean
  out <- p_wald(x, null = mean(x))
  expect_equal(out$p, 1)
  expect_gt(p_wald(x, null = 0.9)$p, p_wald(x)$p)
})

test_that("p_wald equals the posterior expectation of the quadratic form", {
  set.seed(1)
  draws <- data.frame(a = rnorm(500, 1), b = rnorm(500, 0.5))
  draws$b <- draws$b + 0.5 * draws$a
  null <- c(0.2, -0.1)
  out <- p_wald(draws, null = null, joint = TRUE)
  n <- nrow(draws)
  v <- cov(draws) * (n - 1) / n
  centered <- sweep(as.matrix(draws), 2, null)
  expectation <- mean(rowSums((centered %*% solve(v)) * centered))
  expect_equal(out$Statistic, expectation, tolerance = 1e-8)
  expect_identical(out$df, 2L)
  expect_identical(out$Parameter, "Joint")
  # separate tests
  sep <- p_wald(draws, null = null)
  expect_identical(sep$Parameter, c("a", "b"))
  expect_identical(nrow(sep), 2L)
  expect_error(p_wald(draws, null = 1:3), regexp = "length 1")
})

test_that("p_wald, singular covariance", {
  draws <- data.frame(a = rnorm(100))
  draws$b <- 2 * draws$a
  expect_error(p_wald(draws, joint = TRUE), regexp = "singular")
})

test_that("p_wald, stanreg", {
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_installed("rstanarm")
  m <- insight::download_model("stanreg_lm_1")
  skip_if(is.null(m))
  out <- p_wald(m)
  expect_identical(out$Parameter, colnames(insight::get_parameters(m)))
  expect_true(all(out$p >= 0 & out$p <= 1))
})
