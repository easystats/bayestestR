# density -------------------------------
test_that("hdi.density", {
  set.seed(123)
  d <- stats::density(stats::rnorm(1e4))
  out <- hdi(d, ci = c(0.8, 0.95))
  expect_s3_class(out, "bayestestR_hdi")
  expect_identical(out$CI, c(0.8, 0.95))
  expect_equal(out$CI_low, c(-1.28, -1.96), tolerance = 0.1)
  expect_equal(out$CI_high, c(1.28, 1.96), tolerance = 0.1)
  expect_warning(hdi(d, ci = 2), regexp = "value between")
  # bimodal density: shortest single interval, not the range of the split HDI
  x <- seq(-8, 8, length.out = 8001)
  d <- structure(
    list(x = x, y = 0.5 * stats::dnorm(x, -3) + 0.5 * stats::dnorm(x, 3)),
    class = "density"
  )
  out <- hdi(d)
  expect_equal(c(out$CI_low, out$CI_high), c(-4.645, 4.645), tolerance = 1e-2)
  # equally short intervals around both modes: pick one, do not average them
  expect_message(hdi(d, ci = 0.2), "rightmost")
  out <- hdi(d, ci = 0.2, verbose = FALSE)
  expect_equal(c(out$CI_low, out$CI_high), c(2.476, 3.524), tolerance = 1e-3)
  in_ci <- d$x >= out$CI_low & d$x <= out$CI_high
  expect_gte(sum(d$y[in_ci]) / sum(d$y), 0.2)
  # density plateau: shortest interval, not every point at the cutoff height
  d <- structure(
    list(x = seq(0, 1, length.out = 101), y = rep(1, 101)),
    class = "density"
  )
  out <- hdi(d, ci = 0.5)
  expect_equal(c(out$CI_low, out$CI_high), c(0.25, 0.75), tolerance = 1e-10)
})


# numeric -------------------------------
test_that("hdi", {
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_or_load_if_installed("rstanarm")
  skip_if_not_or_load_if_installed("brms")
  skip_if_not_or_load_if_installed("BayesFactor")

  expect_equal(hdi(distribution_normal(1000), ci = 0.90)$CI_low[1], -1.64, tolerance = 0.02)
  expect_equal(nrow(hdi(distribution_normal(1000), ci = c(0.80, 0.90, 0.95))), 3, tolerance = 0.01)
  expect_equal(hdi(distribution_normal(1000), ci = 1)$CI_low[1], -3.29, tolerance = 0.02)
  expect_identical(nchar(capture.output(print(hdi(distribution_normal(1000))))), 22L)
  expect_length(capture.output(print(hdi(distribution_normal(1000), ci = c(0.80, 0.90)))), 5)

  expect_message(hdi(c(2, 3, NA)), regexp = "contain enough")
  expect_warning(hdi(c(2, 3)), regexp = "returning NAs")
  expect_message(hdi(distribution_normal(1000), ci = 0.0000001), regexp = "contain enough")
  expect_warning(hdi(distribution_normal(1000), ci = 950), regexp = "returning NAs")
  expect_message(hdi(c(0, 0, 0)), regexp = "contain enough")
})


# stanreg ---------------------------
test_that("ci", {
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_or_load_if_installed("rstanarm")
  skip_if_not_or_load_if_installed("brms")
  skip_if_not_or_load_if_installed("BayesFactor")

  m <- insight::download_model("stanreg_merMod_5")
  p <- insight::get_parameters(m, effects = "all")

  expect_equal(
    hdi(m, ci = c(0.5, 0.8), effects = "all")$CI_low,
    hdi(p, ci = c(0.5, 0.8))$CI_low,
    tolerance = 1e-3
  )
})

# brms ---------------------------
test_that("rope", {
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_or_load_if_installed("rstanarm")
  skip_if_not_or_load_if_installed("brms")
  skip_if_not_or_load_if_installed("BayesFactor")

  m <- insight::download_model("brms_zi_3")
  p <- insight::get_parameters(m, effects = "all", component = "all")

  expect_equal(
    hdi(m, ci = c(0.5, 0.8), effects = "all", component = "all")$CI_low,
    hdi(p, ci = c(0.5, 0.8))$CI_low,
    tolerance = 1e-3
  )
})

# BayesFactor ---------------------------
test_that("ci - BayesFactor", {
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_or_load_if_installed("rstanarm")
  skip_if_not_or_load_if_installed("brms")
  skip_if_not_or_load_if_installed("BayesFactor")

  mod_bf <- proportionBF(y = 15, N = 25, p = 0.5)
  p_bf <- insight::get_parameters(mod_bf)

  expect_equal(
    hdi(mod_bf, ci = c(0.5, 0.8), effects = "all", component = "all")$CI_low,
    hdi(p_bf, ci = c(0.5, 0.8))$CI_low,
    tolerance = 0.1
  )
})

test_that("hdi(continuous = FALSE) returns disjoint intervals for bimodal draws", {
  set.seed(1)
  x <- c(rnorm(5000, -4, 0.5), rnorm(5000, 4, 0.5))
  one <- hdi(x, ci = 0.9)
  expect_shape(one, nrow = 1L)
  out <- hdi(x, ci = 0.9, continuous = FALSE)
  expect_shape(out, nrow = 2L)
  expect_identical(out$CI, c(0.9, 0.9))
  expect_lt(out$CI_high[1], 0)
  expect_gt(out$CI_low[2], 0)
  expect_gt(out$CI_low[2] - out$CI_high[1], 4)
  for (mass in c(0.5, 0.9)) {
    regions <- hdi(x, ci = mass, continuous = FALSE)
    inside <- (x >= regions$CI_low[1] & x <= regions$CI_high[1]) |
      (x >= regions$CI_low[2] & x <= regions$CI_high[2])
    expect_lt(abs(mean(inside) - mass), 0.001)
  }
})

test_that("disjoint HDIs retain tied draws at the density threshold", {
  equal <- hdi(rep(2, 3), ci = 0.5, continuous = FALSE)
  expect_identical(equal$CI_low, 2)
  expect_identical(equal$CI_high, 2)

  x <- rep(c(-4, 4), each = 3)
  regions <- hdi(x, ci = 0.9, continuous = FALSE)
  expect_identical(regions$CI_low[1], -4)
  expect_identical(regions$CI_high[2], 4)
  expect_shape(regions, nrow = 2L)
})

test_that("hdi(continuous = FALSE) equals the continuous interval for unimodal draws", {
  set.seed(2)
  x <- rnorm(1e4)
  out <- hdi(x, ci = c(0.5, 0.95), continuous = FALSE)
  expect_shape(out, nrow = 2L)
  expect_equal(out$CI_low, hdi(x, ci = c(0.5, 0.95))$CI_low, tolerance = 0.1)
  expect_equal(out$CI_high, hdi(x, ci = c(0.5, 0.95))$CI_high, tolerance = 0.1)
})

test_that("hdi(continuous = FALSE) works for data frames", {
  set.seed(3)
  d <- data.frame(a = c(rnorm(5000, -4, 0.5), rnorm(5000, 4, 0.5)), b = rnorm(10000))
  out <- hdi(d, ci = 0.9, continuous = FALSE)
  expect_identical(out$Parameter, c("a", "a", "b"))
  expect_s3_class(out, "bayestestR_hdi")
  expect_shape(hdi(d, ci = 0.9), nrow = 2L)
})

test_that("hdr() works for draws, rvar and coda objects", {
  skip_if_not_installed("posterior")
  skip_if_not_installed("coda")
  set.seed(4)
  d <- data.frame(a = c(rnorm(500, -4, 0.5), rnorm(500, 4, 0.5)), b = rnorm(1000))
  m <- as.matrix(d)
  expected <- hdr(d, ci = c(0.5, 0.8))
  expect_shape(expected, nrow = 6L)

  objects <- list(
    posterior::as_draws_df(d),
    posterior::rvar(m),
    coda::as.mcmc(m),
    coda::mcmc.list(coda::as.mcmc(m[1:500, ]), coda::as.mcmc(m[501:1000, ]))
  )
  for (i in objects) {
    out <- hdr(i, ci = c(0.5, 0.8))
    expect_equal(out$CI, expected$CI)
    expect_equal(out$CI_low, expected$CI_low)
    expect_equal(out$CI_high, expected$CI_high)
  }

  grid <- data.frame(id = c("a", "b"))
  grid$r <- posterior::rvar(m)
  out <- hdr(grid, rvar_col = "r", ci = 0.8)
  expect_identical(out$id, c("a", "a", "b"))
  expect_equal(out$CI_low, expected$CI_low[expected$CI == 0.8])
  expect_equal(ci(grid, rvar_col = "r", ci = 0.8, method = "HDR")$CI_low, out$CI_low)
})

test_that("hdr() works for models", {
  skip_on_cran()
  skip_if_not_installed("emmeans")
  skip_if_not_or_load_if_installed("rstanarm")
  set.seed(5)
  model <- suppressWarnings(stan_glm(
    mpg ~ factor(cyl),
    data = mtcars,
    refresh = 0,
    chains = 1,
    iter = 600
  ))
  draws <- insight::get_parameters(model)
  expected <- hdr(draws, ci = 0.8)
  out <- hdr(model, ci = 0.8)
  expect_identical(out$Parameter, expected$Parameter)
  expect_equal(out$CI_low, expected$CI_low)
  expect_equal(ci(model, ci = 0.8, method = "HDR")$CI_low, expected$CI_low)

  # one row per interval, also for estimated marginal means
  emm <- emmeans::emmeans(model, ~cyl)
  means <- as.data.frame(draws[[1]] + cbind(0, draws[[2]], draws[[3]]))
  expected <- hdr(means, ci = 0.8)
  out <- hdr(emm, ci = 0.8)
  expect_identical(as.character(out$cyl), c(V1 = "4", V2 = "6", V3 = "8")[expected$Parameter], ignore_attr = TRUE)
  expect_equal(out$CI_low, expected$CI_low, tolerance = 1e-5)
})

test_that("hdr() works for simulated coefficients", {
  skip_if_not_installed("arm")
  set.seed(6)
  x <- arm::sim(lm(mpg ~ wt, data = mtcars), 1000)
  x@coef[1:500, 2] <- x@coef[1:500, 2] + 20
  out <- hdr(x, ci = 0.8)
  expect_identical(out$Parameter, c("(Intercept)", "wt", "wt"))
  expect_lt(out$CI_high[2], 0)
  expect_gt(out$CI_low[3], 0)
})

test_that("hdr() works for density objects", {
  set.seed(7)
  d <- stats::density(c(rnorm(5000, -4, 0.5), rnorm(5000, 4, 0.5)))
  out <- hdr(d, ci = 0.9)
  expect_shape(out, nrow = 2L)
  inside <- (d$x >= out$CI_low[1] & d$x <= out$CI_high[1]) |
    (d$x >= out$CI_low[2] & d$x <= out$CI_high[2])
  expect_equal(sum(d$y[inside]) / sum(d$y), 0.9, tolerance = 0.01)
  expect_shape(hdi(d, ci = 0.9), nrow = 1L)
  # one mode
  d <- stats::density(rnorm(1000))
  expect_equal(hdr(d)$CI_low, hdi(d)$CI_low, tolerance = 0.02)
  expect_equal(range(d$x), as.numeric(hdr(d, ci = 1)[2:3]))
})

test_that("hdr() works for draws with heavy tails", {
  set.seed(8)
  out <- hdr(rcauchy(1e5), ci = c(0.5, 0.8))
  expect_shape(out, nrow = 2L)
  expect_equal(out$CI_low, stats::qcauchy(c(0.25, 0.1)), tolerance = 0.05)
  expect_equal(out$CI_high, stats::qcauchy(c(0.75, 0.9)), tolerance = 0.05)
})

test_that("print() shows all intervals of several levels", {
  set.seed(1)
  x <- c(rnorm(3000), rnorm(2000, 6, 0.7))
  d <- data.frame(a = x, b = rnorm(5000))
  out <- expect_silent(format(hdr(d, ci = c(0.5, 0.95))))
  expect_identical(out$Parameter, c("a", "a", "b"))
  expect_match(out[["50% CI"]][2], "^\\[ *5\\.")
  expect_match(out[["95% CI"]][2], "^\\[ *4\\.")
  # one interval at the level of 50 %, two intervals at the level of 95 %
  x <- c(rnorm(4500, 0, 0.5), rnorm(500, 6, 0.5))
  out <- format(hdr(x, ci = c(0.5, 0.95)))
  expect_identical(nrow(out), 2L)
  expect_identical(trimws(out[["50% CI"]][2]), "")
  expect_match(out[["95% CI"]][2], "^\\[ *[45]\\.")
})
