test_that("estimate_density", {
  skip_if_not_or_load_if_installed("logspline")
  skip_if_not_or_load_if_installed("KernSmooth")
  skip_if_not_or_load_if_installed("mclust")

  set.seed(333)
  x <- distribution_normal(500, 1)

  # Methods
  density_kernel <- estimate_density(x, method = "kernel")
  density_logspline <- estimate_density(x, method = "logspline")
  density_KernSmooth <- estimate_density(x, method = "KernSmooth")
  density_mixture <- estimate_density(x, method = "mixture")

  expect_equal(mean(density_kernel$y - density_logspline$y), 0, tolerance = 0.1)
  expect_equal(mean(density_kernel$y - density_KernSmooth$y), 0, tolerance = 0.1)
  expect_equal(mean(density_kernel$y - density_mixture$y), 0, tolerance = 0.1)

  x <- iris
  x$Fac <- rep_len(c("A", "B"), 150)

  rez <- estimate_density(x, select = "Sepal.Length")
  expect_identical(dim(rez), c(1024L, 3L))

  rez <- estimate_density(x, select = c("Sepal.Length", "Petal.Length"))
  expect_identical(dim(rez), c(2048L, 3L))

  rez <- estimate_density(x, select = "Sepal.Length", by = "Species")
  expect_identical(dim(rez), as.integer(c(1024 * 3, 4)))

  rez <- estimate_density(x, select = c("Sepal.Length", "Petal.Length"), by = "Species")
  expect_identical(dim(rez), as.integer(c(2048 * 3, 4)))

  rez <- estimate_density(x, select = "Sepal.Length", by = c("Species", "Fac"), method = "KernSmooth")
  expect_identical(dim(rez), as.integer(c(1024 * 3 * 2, 5)))
})

test_that("estimate_density uses two-sided normal quantile for CI", {
  x <- distribution_normal(1000)
  h <- stats::density(x, bw = "SJ")$bw
  rk <- 1 / (2 * sqrt(pi))

  d95 <- estimate_density(x, ci = 0.95)
  sd_kde <- sqrt(d95$y * rk / (length(x) * h))
  expect_equal(d95$CI_low, d95$y - stats::qnorm(0.975) * sd_kde, tolerance = 1e-12)
  expect_equal(d95$CI_high, d95$y + stats::qnorm(0.975) * sd_kde, tolerance = 1e-12)

  d50 <- estimate_density(x, ci = 0.50)
  expect_true(all(d50$CI_high > d50$CI_low))

  d25 <- estimate_density(x, ci = 0.25)
  expect_true(all(d25$CI_high > d25$CI_low))
})

test_that("estimate_density supports bootstrapped CI", {
  set.seed(123)
  x <- rnorm(300)
  out <- estimate_density(x, ci = 0.9, ci_method = "bootstrap", ci_iterations = 100)
  expect_true(all(c("CI_low", "CI_high") %in% names(out)))
  expect_true(all(out$CI_low >= 0))
  expect_true(all(out$CI_low <= out$CI_high))
  inside <- mean(out$y >= out$CI_low & out$y <= out$CI_high)
  expect_gt(inside, 0.8)
  # default is unchanged
  default <- estimate_density(x, ci = 0.9)
  expect_lt(min(default$CI_low), 0)
  expect_identical(
    default,
    estimate_density(x, ci = 0.9, ci_method = "analytic")
  )
  expect_error(
    estimate_density(x, ci = 0.9, ci_method = "foo"),
    regexp = "should be one of"
  )
  # no CI columns without `ci`
  expect_false("CI_low" %in% names(estimate_density(x, ci_method = "bootstrap")))
  # number of iterations
  for (iterations in list(1, NA, c(10, 20), "a", Inf)) {
    expect_error(
      estimate_density(x, ci = 0.9, ci_method = "bootstrap", ci_iterations = iterations),
      regexp = "ci_iterations"
    )
  }
  out <- estimate_density(x, ci = 0.9, ci_method = "bootstrap", ci_iterations = 2)
  expect_true(all(out$CI_low <= out$CI_high))
})

test_that("estimate_density returns CI for groups, data frames and draws", {
  set.seed(123)
  x <- rnorm(300)
  g <- rep(1:2, 150)
  ci_columns <- c("CI_low", "CI_high")
  args <- list(ci = 0.9, ci_method = "bootstrap", ci_iterations = 20)
  density_ci <- function(...) {
    withr::with_seed(1, do.call(estimate_density, c(list(...), args)))
  }

  # groups, the samples of the second group follow those of the first group
  rez <- density_ci(x, by = g)
  expect_shape(rez, nrow = 2048L)
  reference <- withr::with_seed(
    1,
    lapply(1:2, function(i) do.call(estimate_density, c(list(x[g == i]), args)))
  )
  for (i in 1:2) {
    expect_equal(
      rez[rez$Group == i, ci_columns],
      reference[[i]][ci_columns],
      ignore_attr = TRUE
    )
  }
  expect_true(all(rez$CI_low >= 0))
  expect_error(
    estimate_density(x, by = g, ci_method = "foo"),
    regexp = "should be one of"
  )

  # data frames
  d <- data.frame(a = x, g = g)
  reference <- density_ci(x)
  expect_equal(density_ci(d["a"])[ci_columns], reference[ci_columns], ignore_attr = TRUE)
  expect_equal(density_ci(d, by = "g")[ci_columns], rez[ci_columns], ignore_attr = TRUE)
  expect_equal(
    estimate_density(d["a"], ci = 0.9)[ci_columns],
    estimate_density(x, ci = 0.9)[ci_columns],
    ignore_attr = TRUE
  )
  expect_named(estimate_density(d["a"]), c("Parameter", "x", "y"))

  skip_if_not_installed("posterior")
  draws <- posterior::as_draws_df(d["a"])
  expect_equal(density_ci(draws)[ci_columns], reference[ci_columns], ignore_attr = TRUE)
})
