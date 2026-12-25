test_that("si.numeric", {
  skip_if_not_installed("logspline")

  set.seed(333)
  prior <- distribution_normal(1000, mean = 0, sd = 1)
  posterior <- distribution_normal(1000, mean = 0.5, sd = 0.3)

  expect_warning(
    {
      res <- si(posterior, prior)
    },
    regexp = "40"
  )
  expect_equal(res$CI_low, 0.043, tolerance = 0.02)
  expect_equal(res$CI_high, 1.053103, tolerance = 0.02)
  expect_s3_class(res, "bayestestR_si")

  res <- si(posterior, prior, BF = 3, verbose = FALSE)
  expect_equal(res$CI_low, 0.35, tolerance = 0.02)
  expect_equal(res$CI_high, 0.759, tolerance = 0.02)

  res <- si(posterior, prior, BF = 100, verbose = FALSE)
  expect_true(all(is.na(res$CI_low)))
  expect_true(all(is.na(res$CI_high)))

  res <- si(posterior, prior, BF = c(1 / 3, 1, 3), verbose = FALSE)
  expect_equal(res$CI, c(1 / 3, 1, 3), tolerance = 0.02)
  expect_equal(res$CI_low, c(-0.1277, 0.0426, 0.3549), tolerance = 0.02)
  expect_equal(res$CI_high, c(1.213, 1.053, 0.759), tolerance = 0.02)
})

test_that("support intervals use known prior densities with the selected estimator", {
  posterior <- qnorm(ppoints(4000), mean = 0.5, sd = 0.25)
  normal_log_ratio <- function(x) dnorm(x, 0.5, 0.25, log = TRUE) - dnorm(x, log = TRUE)
  roots <- vapply(list(c(-1, 0.5), c(0.5, 2)), function(range) {
    uniroot(normal_log_ratio, range)$root
  }, numeric(1))

  result <- si(posterior, dnorm, density_method = "kernel", precision = 2048, verbose = FALSE)
  expect_equal(c(result$CI_low, result$CI_high), roots, tolerance = 0.03)
  for (prior in list("norm", function(x) dnorm(x))) {
    equivalent <- si(posterior, prior, density_method = "kernel", precision = 2048, verbose = FALSE)
    expect_equal(equivalent, result, tolerance = 1e-10)
  }

  plot_data <- attr(result, "plot_data")
  prior_plot <- plot_data[plot_data$Distribution == "prior", ]
  expect_equal(prior_plot$y, dnorm(prior_plot$x), tolerance = 1e-12)
  expect_error(si(posterior, 0.2, density_method = "kernel"), "exact numeric density or probability")
  expect_error(si(posterior, "norm", density_method = "invalid"), "should be one of")
})

test_that("known support-interval priors match the posterior columns", {
  draws <- qnorm(ppoints(3000), mean = 0.65, sd = 0.25)
  posterior <- data.frame(a = draws, b = draws)
  bounded <- function(x) dunif(x, 0, 1)
  result <- si(posterior, list(b = bounded, a = "norm"), density_method = "kernel", verbose = FALSE)
  expect_identical(result$Parameter, c("a", "b"))
  for (i in 1:2) {
    prior <- list("norm", bounded)[[i]]
    single <- si(draws, prior, density_method = "kernel", verbose = FALSE)
    expect_equal(result$CI_low[i], single$CI_low, tolerance = 1e-10)
    expect_equal(result$CI_high[i], single$CI_high, tolerance = 1e-10)
  }
  expect_gte(result$CI_low[2], 0)
  expect_lte(result$CI_high[2], 1)
  expect_error(si(posterior, list(a = "norm", c = bounded), density_method = "kernel"), "match the columns")
  expect_error(si(posterior, list(a = "norm", b = 0.2), density_method = "kernel"), "exact numeric")
  expect_error(
    si(posterior, list(a = c(0, 1), b = "norm"), density_method = "kernel"),
    "data frame of prior draws"
  )
  expect_error(si(posterior, c(0, 1), density_method = "kernel"), "data frame of prior draws")
})

test_that("support intervals accept distributions for individual columns", {
  skip_if_not_installed("distributional")
  draws <- qnorm(ppoints(2000), mean = 0.5, sd = 0.3)
  posterior <- data.frame(a = draws, b = draws - 0.25)
  priors <- distributional::dist_normal(c(0.5, 0), c(2, 1))
  names(priors) <- c("b", "a")
  from_distributions <- si(posterior, priors, density_method = "kernel", verbose = FALSE)
  from_functions <- si(
    posterior,
    list(a = "norm", b = function(x) dnorm(x, mean = 0.5, sd = 2)),
    density_method = "kernel",
    verbose = FALSE
  )
  expect_equal(from_distributions, from_functions, tolerance = 1e-10)

  scalar <- si(draws, priors[[2L]], density_method = "kernel", verbose = FALSE)
  reference <- si(draws, "norm", density_method = "kernel", verbose = FALSE)
  expect_equal(scalar, reference, tolerance = 1e-10)
})

test_that("an ordinary column does not shadow a prior family for rvar methods", {
  skip_if_not_installed("posterior")
  draws <- qnorm(ppoints(2000), mean = 0.5, sd = 0.3)
  frame <- data.frame(norm = 1)
  frame$posterior <- posterior::rvar(matrix(draws, ncol = 1L))

  actual <- si(frame, "norm", rvar_col = "posterior", density_method = "kernel", verbose = FALSE)
  expected <- si(draws, "norm", density_method = "kernel", verbose = FALSE)
  expect_equal(actual$CI_low, expected$CI_low, tolerance = 1e-10)
  expect_equal(actual$CI_high, expected$CI_high, tolerance = 1e-10)

  actual <- bayesfactor_parameters(
    frame, "norm", rvar_col = "posterior", density_method = "kernel", verbose = FALSE
  )
  expected <- bayesfactor_parameters(draws, "norm", density_method = "kernel", verbose = FALSE)
  expect_equal(actual$log_BF, expected$log_BF, tolerance = 1e-10)
})

test_that("si.rstanarm", {
  skip_on_cran()
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("logspline")

  data(sleep)
  contrasts(sleep$group) <- contr.equalprior_pairs # See vignette
  stan_model <- suppressWarnings(rstanarm::stan_glmer(
    extra ~ group + (1 | ID),
    data = sleep,
    refresh = 0
  ))

  set.seed(333)
  stan_model_p <- update(stan_model, prior_PD = TRUE)
  res1 <- si(stan_model, stan_model_p, verbose = FALSE)

  set.seed(333)
  res2 <- si(stan_model, verbose = FALSE)

  expect_s3_class(res1, "bayestestR_si")
  expect_equal(res1, res2, ignore_attr = TRUE)

  skip_if_not_installed("emmeans")
  set.seed(123)
  group_diff <- suppressWarnings(pairs(emmeans::emmeans(stan_model, ~group)))
  res3 <- si(group_diff, prior = stan_model, verbose = FALSE)

  expect_equal(res3$CI_low, -2.746, tolerance = 0.3)
  expect_equal(res3$CI_high, -0.4, tolerance = 0.3)
})
