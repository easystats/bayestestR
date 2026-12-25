test_that("bayesfactor_parameters data frame", {
  skip_if_not_or_load_if_installed("logspline", "2.1.21")

  Xprior <- data.frame(
    x = distribution_normal(1e4),
    y = distribution_normal(1e4)
  )
  Xposterior <- data.frame(
    x = distribution_normal(1e4, mean = 0.5),
    y = distribution_normal(1e4, mean = -0.5)
  )

  # point
  bfsd <- bayesfactor_parameters(
    Xposterior,
    prior = Xprior,
    null = 0,
    direction = 0,
    verbose = FALSE
  )
  expect_equal(bfsd$log_BF, c(0.12, 0.12), tolerance = 0.1)

  bfsd <- bayesfactor_parameters(
    Xposterior,
    prior = Xprior,
    null = 0,
    direction = 1,
    verbose = FALSE
  )
  expect_equal(bfsd$log_BF, c(0.44, -0.35), tolerance = 0.1)

  bfsd <- bayesfactor_parameters(
    Xposterior,
    prior = Xprior,
    null = 0,
    direction = -1,
    verbose = FALSE
  )
  expect_equal(bfsd$log_BF, c(-0.35, 0.44), tolerance = 0.1)

  bfsd <- bayesfactor_parameters(
    Xposterior,
    prior = Xprior,
    null = 0.5,
    direction = 0,
    verbose = FALSE
  )
  expect_equal(bfsd$log_BF, c(-0.12, 0.37), tolerance = 0.1)

  expect_warning(bayesfactor_parameters(Xposterior, Xprior), regexp = "Bayes factors")

  w <- capture_warnings(bfsd <- bayesfactor_parameters(Xposterior))
  expect_match(w, "Prior", all = FALSE)
  expect_match(w, "40", all = FALSE)
  expect_equal(bfsd$log_BF, c(0, 0), tolerance = 0.1)

  # interval
  expect_warning(
    bfsd <- bayesfactor_parameters(
      Xposterior,
      prior = Xprior,
      null = c(-0.1, 0.1),
      direction = 0
    ),
    regexp = NA
  )
  expect_equal(bfsd$log_BF, c(0.13, 0.13), tolerance = 0.1)

  bfsd <- bayesfactor_parameters(
    Xposterior,
    prior = Xprior,
    null = c(-0.1, 0.1),
    direction = 1
  )
  expect_equal(bfsd$log_BF, c(0.47, -0.39), tolerance = 0.1)

  bfsd <- bayesfactor_parameters(
    Xposterior,
    prior = Xprior,
    null = c(-0.1, 0.1),
    direction = -1
  )
  expect_equal(bfsd$log_BF, c(-0.39, 0.47), tolerance = 0.1)

  # interval with inf
  bfsd <- bayesfactor_parameters(Xposterior, prior = Xprior, null = c(-0.1, Inf))
  expect_equal(bfsd$log_BF, c(-0.81, 0.80), tolerance = 0.1)

  bfsd <- bayesfactor_parameters(Xposterior, prior = Xprior, null = c(-Inf, 0.1))
  expect_equal(bfsd$log_BF, c(0.80, -0.81), tolerance = 0.1)
})


test_that("bayesfactor_parameters RSTANARM", {
  skip_on_cran()
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_or_load_if_installed("logspline", "2.1.21")
  skip_if_not_or_load_if_installed("rstanarm")

  fit <- suppressMessages(stan_glm(
    mpg ~ .,
    data = mtcars,
    prior = normal(location = 0, scale = 5, autoscale = FALSE),
    prior_intercept = normal(location = 10, scale = 10, autoscale = FALSE),
    prior_aux = rstanarm::exponential(rate = 0.5, autoscale = FALSE),
    refresh = 0
  ))

  ## From prior samples
  set.seed(333)
  fit_p <- unupdate(fit, verbose = FALSE)
  expect_warning(
    {
      BF2 <- bayesfactor_parameters(fit, fit_p)
    },
    regexp = "Bayes factors"
  )

  set.seed(333)
  BF1 <- bayesfactor_parameters(fit, verbose = FALSE)
  BF3 <- bayesfactor_parameters(
    insight::get_parameters(fit),
    insight::get_parameters(fit_p),
    verbose = FALSE
  )

  expect_equal(BF1, BF2)
  expect_equal(BF1[["Parameter"]], BF3[["Parameter"]])
  expect_equal(BF1[["log_BF"]], BF3[["log_BF"]])

  ## Warning for flat prior
  model_flat <- suppressMessages(
    stan_glm(extra ~ group, data = sleep, prior = NULL, refresh = 0)
  )
  expect_error(bayesfactor_parameters(model_flat, verbose = FALSE), "flat")

  ## Warning for flat prior with multiple chains
  skip_on_ci()
  fit10 <- update(fit, chains = 10, iter = 5100, warmup = 100)
  suppressMessages(
    expect_warning(bayesfactor_parameters(fit10), regexp = NA)
  )

  ## Known priors
  dnorm_0_10 <<- function(x, log = FALSE) dnorm(x, mean = 0, sd = 5, log = log)
  pnorm_0_10 <<- function(x) pnorm(x, mean = 0, sd = 5)
  dnorm_10_10 <<- function(x, log = FALSE) dnorm(x, mean = 10, sd = 10, log = log)
  pnorm_10_10 <<- function(x) pnorm(x, mean = 10, sd = 10)

  BF4 <- bayesfactor_parameters(
    insight::get_parameters(fit),
    setNames(
      as.list(c("norm_10_10", rep("norm_0_10", 10))),
      insight::find_parameters(fit, flatten = TRUE)
    ),
    verbose = FALSE
  )
  # TODO: why is the intercept different? Skip for now...
  expect_equal(BF4[["log_BF"]][-1], BF3[["log_BF"]][-1], tolerance = 0.05)
})


# bayesfactor_parameters BRMS ---------------------------------------------

test_that("bayesfactor_parameters BRMS", {
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_or_load_if_installed("logspline", "2.1.21")
  skip_if_not_or_load_if_installed("brms")
  skip_if_not_or_load_if_installed("cmdstanr")
  skip_if_not(dir.exists(cmdstanr::cmdstan_default_install_path()))

  brms_mixed_6 <- insight::download_model("brms_mixed_6")

  set.seed(222)
  brms_mixed_6_p <- unupdate(brms_mixed_6)
  bfsd1 <- suppressWarnings(bayesfactor_parameters(
    brms_mixed_6,
    brms_mixed_6_p,
    effects = "fixed"
  ))

  set.seed(222)
  bfsd2 <- suppressWarnings(bayesfactor_parameters(brms_mixed_6, effects = "fixed"))

  expect_equal(bfsd1$log_BF, bfsd2$log_BF, tolerance = 0.11)

  brms_mixed_1 <- insight::download_model("brms_mixed_1")
  expect_error(bayesfactor_parameters(brms_mixed_1))
})

# known priors and density methods (#767) ---------------------------------

test_that("bayesfactor_parameters, known prior", {
  skip_if_not_or_load_if_installed("logspline", "2.1.21")
  set.seed(1)
  posterior <- rnorm(4e4, 0.5, 0.3)
  prior_samples <- rnorm(4e4, 0, 1)
  prior_known1 <- "norm"
  prior_known2 <- dnorm

  for (args in list(
    list(),
    list(direction = 1),
    list(direction = -1),
    list(null = c(-0.1, 0.1))
  )) {
    bf_samples <- do.call(
      bayesfactor_parameters,
      c(list(posterior, prior_samples, verbose = FALSE), args)
    )
    bf_integrate <- do.call(
      bayesfactor_parameters,
      c(list(posterior, prior_known1, verbose = FALSE), args)
    )
    bf_fun <- do.call(
      bayesfactor_parameters,
      c(list(posterior, prior_known2, verbose = FALSE), args)
    )
    expect_equal(as.numeric(bf_integrate), as.numeric(bf_samples), tolerance = 0.02)
    expect_equal(as.numeric(bf_fun), as.numeric(bf_samples), tolerance = 0.02)
  }

  # plot data contain the known prior density
  out <- bayesfactor_parameters(posterior, stats::dnorm, verbose = FALSE)
  d_null <- attr(out, "plot_data")$d_points
  expect_equal(
    d_null$y[d_null$Distribution == "prior"],
    stats::dnorm(0),
    tolerance = 1e-3
  )

  # data frames: unnamed or named lists of known priors
  df <- data.frame(a = posterior, b = posterior + 1)
  prior_b <- function(x, ...) stats::dnorm(x, 0, 2, ...)
  out1 <- bayesfactor_parameters(df, list(stats::dnorm, prior_b), verbose = FALSE)
  out2 <- bayesfactor_parameters(df, list(b = prior_b, a = stats::dnorm), verbose = FALSE)
  expect_equal(out1$log_BF, out2$log_BF, tolerance = 1e-8)
  expect_equal(
    out1$log_BF[1],
    as.numeric(log(bayesfactor_parameters(posterior, stats::dnorm, verbose = FALSE))),
    tolerance = 1e-8
  )

  expect_error(
    bayesfactor_parameters(df, list("a", 2), verbose = FALSE),
    regex = "not found"
  )
  expect_error(
    bayesfactor_parameters(df, list(stats::dnorm), verbose = FALSE),
    regex = "one element per parameter"
  )
})


test_that("bayesfactor_parameters uses distributional density and cumulative probability", {
  skip_if_not_installed("distributional")
  draws <- qnorm(ppoints(2000), mean = 0.5, sd = 0.3)
  prior <- stats::setNames(distributional::dist_normal(0, 2), "parameter")
  density <- function(x) dnorm(x, sd = 2)
  for (null in list(0, c(-Inf, 0))) {
    res <- bayesfactor_parameters(
      draws,
      prior,
      null = null,
      density_method = "kernel",
      verbose = FALSE
    )
    reference <- bayesfactor_parameters(
      draws,
      density,
      null = null,
      density_method = "kernel",
      verbose = FALSE
    )
    expect_equal(res$log_BF, reference$log_BF, tolerance = 1e-10)
    plot_data <- attr(res, "plot_data")$plot_data
    prior_rows <- plot_data[plot_data$Distribution == "prior", ]
    expect_equal(prior_rows$y, dnorm(prior_rows$x, sd = 2), tolerance = 1e-12)
  }
})

test_that("bayesfactor_parameters uses logspline by default", {
  skip_if_not_installed("logspline")
  draws <- qnorm(ppoints(2000), mean = 0.5, sd = 0.3)
  fit <- logspline::logspline(draws)
  actual <- bayesfactor_parameters(draws, dnorm, verbose = FALSE)
  expected <- dnorm(0, log = TRUE) - logspline::dlogspline(0, fit, log = TRUE)
  expect_equal(actual$log_BF, expected, tolerance = 1e-10)
})

test_that("bayesfactor_parameters, kernel density method", {
  set.seed(1)
  posterior <- rnorm(4e4, 0.5, 0.3)
  prior_samples <- rnorm(4e4, 0, 1)
  expected <- stats::dnorm(0, 0, 1) / stats::dnorm(0, 0.5, 0.3)

  out <- bayesfactor_parameters(
    posterior,
    prior_samples,
    density_method = "kernel",
    verbose = FALSE
  )
  expect_equal(as.numeric(out), expected, tolerance = 0.05)

  out <- bayesfactor_parameters(
    posterior,
    stats::dnorm,
    density_method = "kernel",
    direction = 1,
    verbose = FALSE
  )
  expect_true(is.finite(as.numeric(out)))
  expect_error(
    bayesfactor_parameters(
      posterior,
      prior_samples,
      density_method = "foo",
      verbose = FALSE
    )
  )
})

test_that("bayesfactor_parameters, kernel density method, draws with heavy tails", {
  set.seed(1)
  posterior <- rnorm(2e4, 0.5, 0.3)
  prior_draws <- rcauchy(2e4)

  out <- bayesfactor_parameters(
    posterior,
    prior_draws,
    density_method = "kernel",
    verbose = FALSE
  )
  expected <- stats::dcauchy(0) / stats::dnorm(0, 0.5, 0.3)
  expect_equal(as.numeric(out), expected, tolerance = 0.05)

  # interval null, uses the cumulative probabilities
  null <- c(-0.2, 0.2)
  out <- bayesfactor_parameters(
    posterior,
    prior_draws,
    null = null,
    density_method = "kernel",
    verbose = FALSE
  )
  p_prior <- diff(stats::pcauchy(null))
  p_posterior <- diff(stats::pnorm(null, 0.5, 0.3))
  expected <- (p_prior / (1 - p_prior)) / (p_posterior / (1 - p_posterior))
  expect_equal(as.numeric(out), expected, tolerance = 0.05)
})

test_that("named known priors must identify all posterior columns", {
  u <- ppoints(2000)
  posterior <- data.frame(a = qnorm(u, 0.5, 0.3), b = qnorm(u, 1.1, 0.55))
  alternative <- function(x) dnorm(x, sd = 2)
  for (prior in list(
    list(b = alternative, a_typo = dnorm),
    setNames(list(alternative, dnorm), c("a", "a")),
    list(b = alternative, dnorm)
  )) {
    expect_error(
      bayesfactor_parameters(
        posterior,
        prior,
        density_method = "kernel",
        verbose = FALSE
      ),
      "Names of known priors must match"
    )
  }
})

test_that("a density-only prior needs a reliable cumulative integral", {
  set.seed(111111)
  posterior <- qnorm(ppoints(2000), 100.5, 0.3)

  bf1 <- bayesfactor_parameters(
    posterior,
    dnorm,
    direction = -1,
    null = 100,
    density_method = "kernel",
    verbose = FALSE
  )

  exact <- bayesfactor_parameters(
    posterior,
    "norm",
    direction = -1,
    null = 100,
    density_method = "kernel",
    verbose = FALSE
  )

  expect_identical(as.numeric(bf1), Inf)
  expect_identical(as.numeric(bf1, log = TRUE), Inf)
  expect_identical(as.numeric(exact), 0)
  expect_equal(as.numeric(exact, log = TRUE), -5000.824, tolerance = 1e-3)

  posterior <- qnorm(ppoints(2000), 0.5, 0.3)
  for (null in list(c(-Inf, 0.1), c(0.1, Inf))) {
    integrated <- bayesfactor_parameters(
      posterior,
      dnorm,
      null = null,
      density_method = "kernel",
      verbose = FALSE
    )
    exact <- bayesfactor_parameters(
      posterior,
      "norm",
      null = null,
      density_method = "kernel",
      verbose = FALSE
    )
    expect_equal(as.numeric(integrated), as.numeric(exact), tolerance = 1e-6)
  }
})

test_that("fitted Stan models match known priors to posterior draw columns", {
  skip_on_cran()
  skip_if_not_installed("rstanarm")

  frame <- as.data.frame(scale(mtcars[, c("wt", "hp")]))
  frame$response <- as.numeric(scale(residuals(lm(mpg ~ wt + hp, data = mtcars))))
  fit <- rstanarm::stan_glm(
    response ~ 0 + wt + hp,
    data = frame,
    prior = rstanarm::normal(location = c(0, 0), scale = c(1, 2), autoscale = FALSE),
    chains = 2,
    cores = 1,
    iter = 1000,
    refresh = 0,
    seed = 16523
  )

  priors <- list(hp = function(x, log = FALSE) dnorm(x, sd = 2, log = log), wt = "norm")
  parameters <- "^(wt|hp)$"
  for (model in list(fit, fit$stanfit)) {
    draws <- insight::get_parameters(model, parameters = parameters)
    expect_setequal(names(draws), names(priors))
    expected <- bayesfactor_parameters(draws, priors, density_method = "kernel", verbose = FALSE)
    expect_true(all(is.finite(expected$log_BF)))
    for (prior in list(priors, unname(priors[names(draws)]))) {
      actual <- bayesfactor_parameters(
        model,
        prior,
        parameters = parameters,
        density_method = "kernel",
        verbose = FALSE
      )
      expect_identical(actual$Parameter, expected$Parameter)
      expect_identical(actual$log_BF, expected$log_BF)
      expect_identical(attr(actual, "plot_data"), attr(expected, "plot_data"))
    }
  }

  draws <- insight::get_parameters(fit, parameters = parameters)
  expected_si <- si(draws, priors, density_method = "kernel", verbose = FALSE)
  actual_si <- si(fit, priors, parameters = parameters, density_method = "kernel", verbose = FALSE)
  expect_identical(actual_si$CI_low, expected_si$CI_low)
  expect_identical(actual_si$CI_high, expected_si$CI_high)
  expect_identical(attr(actual_si, "plot_data"), attr(expected_si, "plot_data"))
})

test_that("fitted brms models reuse stored priors only for marginal comparisons", {
  skip_on_cran()
  skip_on_ci()
  skip_if_not_installed("brms")
  skip_if_not_or_load_if_installed("logspline", "2.1.21")

  set.seed(2904)
  dat <- data.frame(x = rnorm(30), z = rnorm(30))
  dat$y <- rnorm(30, 0.3 * dat$x + 0.2 * dat$z)
  fit_model <- function(sample_prior) {
    suppressWarnings(suppressMessages(brms::brm(
      y ~ x + z,
      data = dat,
      prior = brms::set_prior("normal(0, 2)", class = "b"),
      sample_prior = sample_prior,
      backend = "stanli",
      refresh = 0,
      seed = 37907
    )))
  }
  fit <- fit_model("yes")
  prior_fit <- fit_model("only")

  posterior_draws <- insight::get_parameters(fit, parameters = c("b_x", "b_z"))
  stored_draws <- brms::prior_draws(fit, variable = colnames(posterior_draws))
  expected <- bayesfactor_parameters(
    posterior_draws,
    prior = stored_draws,
    verbose = FALSE
  )
  expect_warning(
    {
      automatic <- bayesfactor_parameters(fit, verbose = TRUE)
    },
    regexp = "matched"
  )
  expect_identical(automatic[["log_BF"]], expected[["log_BF"]])

  explicit <- bayesfactor_parameters(
    fit,
    prior = prior_fit,
    verbose = FALSE
  )
  prior_draws <- insight::get_parameters(prior_fit, parameters = c("b_x", "b_z"))
  explicit_expected <- bayesfactor_parameters(
    posterior_draws,
    prior_draws,
    verbose = FALSE
  )
  expect_identical(explicit$log_BF[-1], explicit_expected$log_BF)

  # Use the already-fitted prior-only model when the restricted path refits.
  with_mocked_bindings(
    {
      refit_requested <- FALSE
      restricted <- bayesfactor_restricted(fit, "b_x > b_z", verbose = FALSE)
      expect_true(refit_requested)
      expected_restricted <- bayesfactor_restricted(
        posterior_draws,
        "b_x > b_z",
        prior = prior_draws
      )
      expect_identical(restricted$log_BF, expected_restricted$log_BF)
      expect_identical(
        attr(restricted, "bool_results")$prior,
        attr(expected_restricted, "bool_results")$prior
      )
      expect_gt(restricted$p_prior, 0)
      expect_lt(restricted$p_prior, 1)
    },
    unupdate = function(model, ...) {
      expect_identical(model, fit)
      refit_requested <<- TRUE
      prior_fit
    },
    .package = "bayestestR"
  )
})

test_that("fitted brms models without stored prior draws use a prior-only model", {
  skip_on_cran()
  skip_if_not_installed("brms")
  skip_if_not_or_load_if_installed("logspline", "2.1.21")

  set.seed(2904)
  posterior_draws <- data.frame(b_Intercept = rnorm(1000, 1), b_x = rnorm(1000, 0.5))
  prior_draws <- data.frame(b_Intercept = rnorm(1000), b_x = rnorm(1000))
  fit <- structure(list(), class = "brmsfit")
  prior_fit <- structure(list(prior_only = TRUE), class = "brmsfit")

  # `brms::prior_draws()` returns a data frame without columns for such models
  local_mocked_bindings(prior_draws = function(...) data.frame(NULL), .package = "brms")
  local_mocked_bindings(
    get_parameters = function(x, ...) {
      if (isTRUE(x$prior_only)) prior_draws else posterior_draws
    },
    .package = "insight"
  )
  local_mocked_bindings(
    unupdate = function(model, ...) {
      expect_identical(model, fit)
      prior_fit
    }
  )

  samps <- .clean_priors_and_posteriors.brmsfit(fit, NULL, verbose = FALSE)
  expect_identical(samps, list(posterior = posterior_draws, prior = prior_draws))
})

test_that("known marginal priors are rejected for derived estimates", {
  derived_classes <- c("emmGrid", "emm_list", "slopes", "predictions", "comparisons")
  for (derived_class in derived_classes) {
    posterior <- structure(list(), class = derived_class)
    expect_error(
      bayesfactor_parameters(posterior, prior = stats::dnorm),
      "Known marginal priors require fitted models or posterior draws."
    )
    expect_error(
      si(posterior, prior = list("norm")),
      "Known marginal priors require fitted models or posterior draws."
    )
  }
})
