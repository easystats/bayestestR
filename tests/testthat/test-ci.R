test_that("ci-output", {
  skip_on_os(c("mac", "linux"))
  skip_if_not_or_load_if_installed("quadprog")
  set.seed(123)
  x <- rnorm(1000, 3, 2)
  expect_error(ci(x, method = "FDI"), regex = "`method` should be 'ETI'")
  out <- capture.output(print(ci(x, method = "SPI")))
  expect_identical(out, "95% SPI: [-1.16, 6.76]")
  out <- capture.output(print(ci(x, method = "BCI")))
  expect_identical(out, "95% BCa: [-0.79, 7.19]")
  out <- capture.output(print(ci(x)))
  expect_identical(out, "95% ETI: [-0.88, 7.08]")
})


test_that("ci-distributions", {
  expect_equal(
    ci(distribution_normal(1000), ci = 0.90)$CI_low[1],
    -1.6361,
    tolerance = 0.02
  )
  expect_equal(
    nrow(ci(distribution_normal(1000), ci = c(0.80, 0.90, 0.95))),
    3,
    tolerance = 0.01
  )
  expect_equal(ci(distribution_normal(1000), ci = 1)$CI_low[1], -3.29, tolerance = 0.02)
  expect_length(
    capture.output(print(ci(distribution_normal(1000), ci = c(0.80, 0.90)))),
    5
  )

  expect_equal(ci(c(2, 3, NA))$CI_low, 2.02, tolerance = 1e-2)
  expect_warning(ci(c(2, 3)), regexp = "returning NAs")
  expect_warning(ci(distribution_normal(1000), ci = 950), regexp = "returning NAs")

  x <- data.frame(replicate(4, rnorm(100)))
  x <- ci(x, ci = c(0.68, 0.89, 0.95))
  a <- datawizard::reshape_ci(x)
  expect_identical(c(nrow(x), ncol(x)), c(12L, 4L))
  expect_true(all(datawizard::reshape_ci(a) == x))
})


test_that("ci-models", {
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_or_load_if_installed("rstanarm")
  skip_if_not_or_load_if_installed("brms")

  m <- insight::download_model("stanreg_merMod_5")
  p <- insight::get_parameters(m, effects = "all")

  expect_equal(
    ci(m, ci = c(0.5, 0.8), effects = "all")$CI_low,
    ci(p, ci = c(0.5, 0.8))$CI_low,
    tolerance = 1e-3
  )
})


test_that("rope", {
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_or_load_if_installed("rstanarm")
  skip_if_not_or_load_if_installed("brms")

  m <- insight::download_model("brms_zi_3")
  p <- insight::get_parameters(m, effects = "all", component = "all")

  expect_equal(
    ci(m, ci = c(0.5, 0.8), effects = "all", component = "all")$CI_low,
    ci(p, ci = c(0.5, 0.8))$CI_low,
    tolerance = 1e-3
  )
})

test_that("ci, method curve", {
  skip_if_not_installed("ggdist")
  skip_if_not_installed("posterior")
  skip_if_not_installed("dplyr")
  skip_if_not_installed("tidyselect")
  set.seed(1)
  pos <- seq(0, 1, length.out = 20)
  draws <- t(vapply(
    seq_len(500),
    function(i) rnorm(1) * pos + rnorm(1) + rnorm(20, sd = 0.1),
    numeric(20)
  ))
  colnames(draws) <- paste0("x", seq_len(20))
  draws <- as.data.frame(draws)

  curve <- ci(draws, ci = c(0.5, 0.9), method = "curve")
  pointwise <- ci(draws, ci = c(0.5, 0.9), method = "eti")
  expect_identical(dim(curve), dim(pointwise))
  expect_identical(curve$Parameter, pointwise$Parameter)
  expect_true(all(curve$CI_low <= curve$CI_high))
  # the joint band is wider than the pointwise intervals on average
  expect_gt(
    mean(curve$CI_high - curve$CI_low),
    mean(pointwise$CI_high - pointwise$CI_low)
  )
  # the band covers the requested share of whole curves
  low <- curve$CI_low[curve$CI == 0.9]
  high <- curve$CI_high[curve$CI == 0.9]
  inside <- apply(draws, 1, function(i) all(i >= low & i <= high))
  expect_gt(mean(inside), 0.8)
  expect_error(ci(draws[1], method = "curve"), regexp = "at least two")
  expect_output(print(curve), regexp = "Curve Interval (joint band)", fixed = TRUE)
  expect_output(print(pointwise), regexp = "Equal-Tailed Interval", fixed = TRUE)
})

test_that("ci, method curve for multivariate stanmvreg models", {
  skip_on_cran()
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("ggdist")
  skip_if_not_installed("posterior")
  skip_if_not_installed("dplyr")
  skip_if_not_installed("tidyselect")
  m <- insight::download_model("stanmvreg_1")
  skip_if(is.null(m))

  # same limits as for a data frame of the draws
  for (effects in c("fixed", "all")) {
    out <- ci(m, ci = c(0.5, 0.9), method = "curve", effects = effects)
    draws <- as.data.frame(insight::get_parameters(m, effects = effects))
    reference <- ci(draws, ci = c(0.5, 0.9), method = "curve")
    expect_false(anyNA(out$CI_low))
    expect_equal(out$CI_low, reference$CI_low, tolerance = 1e-8)
    expect_equal(out$CI_high, reference$CI_high, tolerance = 1e-8)
  }
  out <- ci(m, method = "curve")
  expect_identical(out$Response, c("y1", "y1", "y2", "y2", "y2"))
  expect_identical(
    out$Parameter,
    c("(Intercept)", "year", "(Intercept)", "sexf", "year")
  )
})

test_that("ci, method curve drops incomplete draws", {
  skip_if_not_installed("ggdist")
  skip_if_not_installed("posterior")
  skip_if_not_installed("dplyr")
  skip_if_not_installed("tidyselect")
  set.seed(1)
  draws <- data.frame(a = rnorm(101), b = rnorm(101), c = rnorm(101))
  draws$a[1] <- NA
  draws$c[2] <- NaN

  # reference: ggdist on the complete draws
  complete <- as.matrix(draws[-(1:2), ])
  long <- data.frame(
    .draw = rep(seq_len(99), 3),
    .pos = rep(1:3, each = 99),
    .value = as.vector(complete)
  )
  ref <- as.data.frame(ggdist::curve_interval(long, .value, .along = .pos, .width = 0.9))
  ref <- ref[order(ref$.pos), ]

  out <- ci(draws, ci = 0.9, method = "curve")
  expect_equal(out$CI_low, ref$.lower, tolerance = 1e-8)
  expect_equal(out$CI_high, ref$.upper, tolerance = 1e-8)

  draws$b <- NA_real_
  expect_error(ci(draws, method = "curve"), regexp = "without missing")
})
