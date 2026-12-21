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

test_that("stored brms prior draws are used for marginal comparisons by default", {
  posterior <- data.frame(b_x = c(1, 2), b_z = c(3, 4))
  stored <- data.frame(b_x = c(-1, 1), b_z = c(-2, 2))
  refit <- data.frame(b_x = c(-2, 2), b_z = c(-3, 3))
  explicit <- structure(list(draws = stored * 2), class = "brmsfit")
  model <- structure(list(draws = posterior), class = "brmsfit")
  reuse <- TRUE
  resample_calls <- 0L
  local_mocked_bindings(
    get_parameters = function(x, ...) x$draws,
    clean_parameters = function(...) NULL,
    .package = "insight"
  )
  local_mocked_bindings(
    .brms_prior_draws = function(model, parameters) {
      if (reuse) stored[parameters] else NULL
    },
    unupdate = function(model, ...) {
      resample_calls <<- resample_calls + 1L
      if (identical(model, explicit)) explicit else list(draws = refit)
    },
    bayesfactor_parameters.data.frame = function(posterior, prior, ...) {
      list(posterior = posterior, prior = prior)
    },
    bayesfactor_restricted.data.frame = function(posterior, prior, hypothesis) {
      list(posterior = posterior, prior = prior)
    }
  )

  result <- bayesfactor_parameters(model)
  expect_identical(result$posterior, posterior)
  expect_identical(result$prior, stored)
  expect_identical(resample_calls, 0L)

  expect_identical(
    bayesfactor_restricted(model, "b_x > b_z"),
    list(posterior = posterior, prior = refit)
  )
  expect_identical(bayesfactor_parameters(model, prior = explicit)$prior, explicit$draws)
  reuse <- FALSE
  expect_identical(bayesfactor_parameters(model)$prior, refit)
  expect_identical(resample_calls, 3L)
})

test_that("stored brms priors need unambiguous coefficient matches", {
  variables <- c(
    "b_x", "b_xy", "b_x_y", "b_z", "sigma", "sd_site__Intercept",
    "prior_b", "prior_b_x", "prior_sigma", "prior_sd_site"
  )
  expect_true(.brms_prior_can_reuse(c("b_x", "b_z", "sigma", "sd_site__Intercept"), variables))
  expect_false(.brms_prior_can_reuse("b_xy", variables))
  expect_false(.brms_prior_can_reuse("b_x_y", variables))
  expect_false(.brms_prior_can_reuse("bogus", variables))
  expect_false(.brms_prior_can_reuse("b_z", setdiff(variables, "prior_b")))
  expect_false(.brms_prior_can_reuse("sd_g_a__Intercept", c("sd_g_a__Intercept", "prior_sd", "prior_sd_g")))
})

test_that("unusable stored brms prior draws are refitted", {
  skip_if_not_installed("brms")
  skip_if_not_installed("posterior")
  skip_if_not_or_load_if_installed("logspline", "2.1.21")

  draws <- qnorm(ppoints(100))
  posterior <- data.frame(b_x = draws + 0.4)
  refit <- data.frame(b_x = draws)
  model <- structure(list(posterior = posterior), class = "brmsfit")

  local_mocked_bindings(
    get_parameters = function(x, ...) x$posterior,
    clean_parameters = function(...) NULL,
    .package = "insight"
  )
  local_mocked_bindings(variables = function(...) c("b_x", "prior_b_x"), .package = "posterior")
  local_mocked_bindings(
    prior_draws = function(x, ...) {
      if (is.null(x$stored)) {
        stop("Cannot extract stored draws from this fit", call. = FALSE)
      }
      x$stored
    },
    .package = "brms"
  )
  local_mocked_bindings(
    update = function(object, sample_prior, ...) {
      stopifnot(identical(sample_prior, "only"))
      list(posterior = refit)
    },
    .package = "stats"
  )

  expected <- bayesfactor_parameters(posterior, refit, verbose = FALSE)$log_BF
  for (unavailable in list(data.frame(b_x = rep(NA_real_, 100)), data.frame(b_x = rep(1, 100)), NULL)) {
    model$stored <- unavailable
    expect_identical(bayesfactor_parameters(model, verbose = FALSE)$log_BF, expected)
  }
})
