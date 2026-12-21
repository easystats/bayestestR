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
  bfsd <- bayesfactor_parameters(Xposterior, prior = Xprior, null = 0, direction = 0, verbose = FALSE)
  expect_equal(bfsd$log_BF, c(0.12, 0.12), tolerance = 0.1)

  bfsd <- bayesfactor_parameters(Xposterior, prior = Xprior, null = 0, direction = 1, verbose = FALSE)
  expect_equal(bfsd$log_BF, c(0.44, -0.35), tolerance = 0.1)

  bfsd <- bayesfactor_parameters(Xposterior, prior = Xprior, null = 0, direction = -1, verbose = FALSE)
  expect_equal(bfsd$log_BF, c(-0.35, 0.44), tolerance = 0.1)

  bfsd <- bayesfactor_parameters(Xposterior, prior = Xprior, null = 0.5, direction = 0, verbose = FALSE)
  expect_equal(bfsd$log_BF, c(-0.12, 0.37), tolerance = 0.1)

  expect_warning(bayesfactor_parameters(Xposterior, Xprior), regexp = "Bayes factors")

  w <- capture_warnings(bfsd <- bayesfactor_parameters(Xposterior))
  expect_match(w, "Prior", all = FALSE)
  expect_match(w, "40", all = FALSE)
  expect_equal(bfsd$log_BF, c(0, 0), tolerance = 0.1)

  # interval
  expect_warning(
    bfsd <- bayesfactor_parameters(Xposterior, prior = Xprior, null = c(-0.1, 0.1), direction = 0),
    regexp = NA
  )
  expect_equal(bfsd$log_BF, c(0.13, 0.13), tolerance = 0.1)

  bfsd <- bayesfactor_parameters(Xposterior, prior = Xprior, null = c(-0.1, 0.1), direction = 1)
  expect_equal(bfsd$log_BF, c(0.47, -0.39), tolerance = 0.1)

  bfsd <- bayesfactor_parameters(Xposterior, prior = Xprior, null = c(-0.1, 0.1), direction = -1)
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

  fit <- suppressMessages(stan_glm(mpg ~ ., data = mtcars, refresh = 0))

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
  BF3 <- bayesfactor_parameters(insight::get_parameters(fit), insight::get_parameters(fit_p), verbose = FALSE)

  expect_equal(BF1, BF2)
  expect_equal(BF1[["Parameter"]], BF3[["Parameter"]])
  expect_equal(BF1[["log_BF"]], BF3[["log_BF"]])

  model_flat <- suppressMessages(
    stan_glm(extra ~ group, data = sleep, prior = NULL, refresh = 0)
  )
  suppressMessages(
    expect_error(bayesfactor_parameters(model_flat))
  )

  skip_on_ci()
  fit10 <- update(fit, chains = 10, iter = 5100, warmup = 100)
  suppressMessages(
    expect_warning(bayesfactor_parameters(fit10), regexp = NA)
  )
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
  bfsd1 <- suppressWarnings(bayesfactor_parameters(brms_mixed_6, brms_mixed_6_p, effects = "fixed"))

  set.seed(222)
  bfsd2 <- suppressWarnings(bayesfactor_parameters(brms_mixed_6, effects = "fixed"))

  expect_equal(bfsd1$log_BF, bfsd2$log_BF, tolerance = 0.11)


  brms_mixed_1 <- insight::download_model("brms_mixed_1")
  expect_error(bayesfactor_parameters(brms_mixed_1))
})

test_that("fitted brms models reuse stored priors only for marginal comparisons", {
  skip_on_cran()
  skip_on_ci()
  skip_if_not_installed("brms")
  skip_if_not_installed("rstan")
  skip_if_not_or_load_if_installed("logspline", "2.1.21")

  set.seed(2904)
  dat <- data.frame(x = rnorm(30), z = rnorm(30))
  dat$y <- rnorm(30, 0.3 * dat$x + 0.2 * dat$z)
  fit_model <- function(sample_prior) {
    suppressWarnings(suppressMessages(brms::brm(
      y ~ 0 + x + z,
      data = dat,
      prior = brms::set_prior("normal(0, 1)", class = "b"),
      sample_prior = sample_prior,
      backend = "rstan",
      chains = 2,
      cores = 1,
      iter = 600,
      warmup = 200,
      refresh = 0,
      seed = 37907
    )))
  }
  fit <- fit_model("yes")
  prior_fit <- fit_model("only")

  pars <- c("b_x", "b_z")
  posterior_draws <- insight::get_parameters(fit, parameters = pars)
  stored_draws <- brms::prior_draws(fit, variable = pars)
  expected <- bayesfactor_parameters(posterior_draws, prior = stored_draws, verbose = FALSE)
  automatic <- bayesfactor_parameters(fit, parameters = pars, verbose = FALSE)
  expect_identical(automatic$log_BF, expected$log_BF)

  prior_draws <- insight::get_parameters(prior_fit, parameters = pars)
  explicit <- bayesfactor_parameters(fit, prior = prior_fit, parameters = pars, verbose = FALSE)
  explicit_expected <- bayesfactor_parameters(posterior_draws, prior = prior_draws, verbose = FALSE)
  expect_identical(explicit$log_BF, explicit_expected$log_BF)

  # Use the already-fitted prior-only model when the restricted path refits.
  refit_requested <- FALSE
  local_mocked_bindings(unupdate = function(model, ...) {
    expect_identical(model, fit)
    refit_requested <<- TRUE
    prior_fit
  })
  restricted <- bayesfactor_restricted(fit, "b_x > b_z", verbose = FALSE)
  expect_true(refit_requested)
  expected_restricted <- bayesfactor_restricted(posterior_draws, "b_x > b_z", prior = prior_draws)
  expect_identical(restricted$log_BF, expected_restricted$log_BF)
  expect_identical(attr(restricted, "bool_results")$prior, attr(expected_restricted, "bool_results")$prior)
  expect_gt(restricted$p_prior, 0)
  expect_lt(restricted$p_prior, 1)
})


test_that("fitted brms models refit for prefix collisions and centered intercepts", {
  skip_on_cran()
  skip_on_ci()
  skip_if_not_installed("brms")
  skip_if_not_installed("rstan")
  skip_if_not_or_load_if_installed("logspline", "2.1.21")

  set.seed(2904)
  dat <- data.frame(x = rnorm(30), xx = rnorm(30))
  dat$y <- rnorm(30, 0.3 * dat$x + 0.2 * dat$xx)
  fit <- suppressWarnings(suppressMessages(brms::brm(
    y ~ x + xx,
    data = dat,
    prior = brms::set_prior("normal(0, 1)", class = "b", coef = "x"),
    sample_prior = "yes",
    backend = "rstan",
    chains = 2,
    cores = 1,
    iter = 600,
    warmup = 200,
    refresh = 0,
    seed = 37907
  )))

  expect_named(.brms_prior_draws(fit, "b_x"), "b_x")
  expect_null(.brms_prior_draws(fit, "b_xx"))
  expect_null(.brms_prior_draws(fit, "b_Intercept"))

  local_mocked_bindings(unupdate = function(model, ...) {
    expect_identical(model, fit)
    stop("prior-only refit requested", call. = FALSE)
  })
  expect_error(
    bayesfactor_parameters(fit, parameters = "b_xx", verbose = FALSE),
    "prior-only refit requested"
  )
})
