skip_on_cran()
skip_if_not_installed("INLA")
skip_if_not_installed("logspline")
skip_if(is.null(utils::getS3method(
  "get_parameters",
  "inla",
  optional = TRUE,
  envir = asNamespace("insight")
)))

withr::local_options(list(INLA.silent = TRUE))

m_joint <- INLA::inla(
  extra ~ group,
  data = sleep,
  control.fixed = list(mean = 0, prec = 1 / 9),
  control.compute = list(config = TRUE)
)
m_default <- INLA::inla(extra ~ group, data = sleep)
nm <- c("(Intercept)", "group2")

test_that("inla, interval and point estimates use the parameter names", {
  set.seed(123)
  out <- hdi(m_joint)
  expect_identical(out$Parameter, nm)
  expect_identical(eti(m_joint)$Parameter, nm)
  expect_identical(ci(m_joint)$Parameter, nm)
  expect_identical(bci(m_joint)$Parameter, nm)
  expect_identical(point_estimate(m_joint)$Parameter, nm)
  expect_identical(map_estimate(m_joint)$Parameter, nm)

  # intervals match the marginals of INLA
  ref <- m_joint$summary.fixed
  out <- eti(m_joint, ci = 0.95)
  expect_lt(max(abs(out$CI_low - ref[["0.025quant"]])), 0.15)
  expect_lt(max(abs(out$CI_high - ref[["0.975quant"]])), 0.15)
  out <- point_estimate(m_joint, centrality = "mean")
  expect_lt(max(abs(out$Mean - ref$mean)), 0.15)
})


test_that("inla, indices of existence and significance", {
  set.seed(123)
  expect_identical(p_direction(m_joint)$Parameter, nm)
  expect_identical(p_map(m_joint)$Parameter, nm)
  expect_identical(p_significance(m_joint)$Parameter, nm)
  expect_identical(rope(m_joint)$Parameter, nm)
  expect_identical(p_rope(m_joint)$Parameter, nm)
  expect_identical(equivalence_test(m_joint)$Parameter, nm)
  expect_identical(estimate_density(m_joint)$Parameter[1], nm[1])

  # pd of group2 matches the posterior probability from the marginal
  pd_ref <- 1 - INLA::inla.pmarginal(0, m_joint$marginals.fixed[["group2"]])
  expect_equal(p_direction(m_joint)$pd[2], pd_ref, tolerance = 0.02)

  # the default ROPE and threshold depend on the model
  range <- rope_range(m_joint)
  expect_identical(rope(m_joint)$ROPE_low, rep(range[1], 2))
  expect_identical(equivalence_test(m_joint)$ROPE_low, rep(range[1], 2))
  expect_identical(attr(p_significance(m_joint), "threshold"), range[2])
})


test_that("inla, marginal draws", {
  set.seed(123)
  out <- suppressMessages(hdi(m_default))
  expect_identical(out$Parameter, nm)
})


test_that("inla, describe_posterior", {
  set.seed(123)
  out <- describe_posterior(m_joint, test = c("pd", "rope"), verbose = FALSE)
  expect_identical(out$Parameter, nm)
  expect_true(all(c("Median", "CI_low", "CI_high", "pd", "ROPE_Percentage") %in% colnames(out)))
  expect_identical(out$Prior_Distribution, c("uniform", "normal"))
  expect_identical(out$Prior_Scale, c(NA, 3))

  out <- describe_posterior(m_joint, centrality = "mean", test = NULL, priors = FALSE)
  expect_identical(colnames(out), c("Parameter", "Mean", "CI", "CI_low", "CI_high"))

  expect_identical(
    describe_prior(m_joint)$Prior_Distribution,
    c("uniform", "normal")
  )
})


test_that("inla, bayesfactor_parameters drops flat priors", {
  set.seed(123)
  expect_message(bayesfactor_parameters(m_joint, iterations = 4000), regex = "flat")
  out <- suppressMessages(bayesfactor_parameters(m_joint, iterations = 4000))
  expect_identical(out$Parameter, "group2")
  expect_error(
    bayesfactor_parameters(m_default, verbose = FALSE),
    NA
  )

  all_flat <- INLA::inla(
    extra ~ group,
    data = sleep,
    control.fixed = list(prec = 0, prec.intercept = 0)
  )
  expect_error(bayesfactor_parameters(all_flat), regex = "flat")

  # describe_posterior includes the Bayes factor for parameters with a proper prior
  out <- describe_posterior(m_joint, test = "bf", verbose = FALSE)
  expect_identical(out$Parameter, nm)
  expect_true(is.na(out$log_BF[1]))
  expect_false(is.na(out$log_BF[2]))
})


test_that("inla, Savage-Dickey Bayes factor matches the exact density ratio", {
  set.seed(123)
  bf <- as.numeric(suppressMessages(bayesfactor_parameters(m_joint, iterations = 40000)))
  # prior density at 0 divided by posterior density at 0
  exact <- dnorm(0, 0, 3) / INLA::inla.dmarginal(0, m_joint$marginals.fixed[["group2"]])
  expect_length(bf, 1)
  expect_equal(bf, exact, tolerance = 0.1)
})


test_that("inla, support intervals and restricted Bayes factors", {
  set.seed(123)
  out <- suppressMessages(si(m_joint, iterations = 4000))
  expect_identical(out$Parameter, "group2")
  expect_lt(out$CI_low, out$CI_high)
  expect_identical(
    suppressMessages(ci(m_joint, method = "si", iterations = 4000))$Parameter,
    "group2"
  )
  out <- describe_posterior(m_joint, ci_method = "si", test = NULL, verbose = FALSE)
  expect_identical(out$Parameter, nm)
  expect_true(is.na(out$CI_low[1]))

  out <- suppressMessages(
    bayesfactor_restricted(m_joint, hypothesis = "group2 > 0", iterations = 40000)
  )
  # prior probability is 0.5; posterior probability from the marginal of INLA
  post <- 1 - INLA::inla.pmarginal(0, m_joint$marginals.fixed[["group2"]])
  expect_equal(out$p_prior, 0.5, tolerance = 0.01)
  expect_equal(exp(out$log_BF), post / 0.5, tolerance = 0.02)
})

