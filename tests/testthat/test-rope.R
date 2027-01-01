test_that("rope, vector", {
  expect_equal(
    as.numeric(rope(distribution_normal(1000, 0, 1), verbose = FALSE)),
    0.084,
    tolerance = 0.01
  )
  expect_identical(
    equivalence_test(distribution_normal(1000, 0, 1))$ROPE_Equivalence,
    "Undecided"
  )
  expect_length(
    capture.output(print(equivalence_test(distribution_normal(1000)))),
    9
  )
  expect_length(
    capture.output(print(equivalence_test(
      distribution_normal(1000),
      ci = c(0.8, 0.9)
    ))),
    14
  )

  expect_equal(
    as.numeric(rope(distribution_normal(1000, 2, 0.01), verbose = FALSE)),
    0,
    tolerance = 0.01
  )
  expect_identical(
    equivalence_test(distribution_normal(1000, 2, 0.01))$ROPE_Equivalence,
    "Rejected"
  )

  expect_equal(
    as.numeric(rope(distribution_normal(1000, 0, 0.001), verbose = FALSE)),
    1,
    tolerance = 0.01
  )
  expect_identical(
    equivalence_test(distribution_normal(1000, 0, 0.001))$ROPE_Equivalence,
    "Accepted"
  )

  expect_identical(
    equivalence_test(
      distribution_normal(1000, 0, 0.001),
      ci = 1
    )$ROPE_Equivalence,
    "Accepted"
  )

  expect_equal(
    rope(
      rnorm(1000, mean = 0, sd = 3),
      ci = c(0.1, 0.5, 0.9),
      verbose = FALSE
    )$CI,
    c(0.1, 0.5, 0.9)
  )

  x <- equivalence_test(distribution_normal(1000, 1, 1), ci = c(0.50, 0.99))
  expect_equal(x$ROPE_Percentage[2], 0.0484, tolerance = 0.01)
  expect_identical(x$ROPE_Equivalence[2], "Undecided")

  expect_error(rope(distribution_normal(1000, 0, 1), range = c(0.0, 0.1, 0.2)), regexp = "numeric values")

  set.seed(333)
  expect_s3_class(
    rope(distribution_normal(1000, 0, 1), verbose = FALSE),
    "rope"
  )
  expect_error(rope(distribution_normal(1000, 0, 1), range = c("A", 0.1)), regexp = "numeric values")
  expect_equal(
    as.numeric(rope(distribution_normal(1000, 0, 1), range = c(-0.1, 0.1))),
    0.084,
    tolerance = 0.01
  )

  set.seed(1234)
  x <- rnorm(4000, sd = 5)
  out <- rope(x, complement = TRUE)
  expect_named(
    out,
    c(
      "CI",
      "ROPE_low",
      "ROPE_high",
      "ROPE_Percentage",
      "Superiority_Percentage",
      "Inferiority_Percentage"
    )
  )
  expect_identical(
    capture.output(print(out)),
    c(
      "# Proportion of samples inside the ROPE [-0.10, 0.10]:",
      "",
      "Inside ROPE | Above ROPE | Below ROPE",
      "-------------------------------------",
      "1.53 %      |    49.68 % |    48.79 %",
      ""
    )
  )
})


test_that("rope, bayes", {
  x <- distribution_normal(1000, 1, 1)
  out <- suppressWarnings(capture.output(describe_posterior(
    x,
    test = "p_rope",
    complement = TRUE
  )))
  expect_identical(
    out[3],
    "Parameter | Median |        95% CI |          ROPE | p (ROPE) | p (Superiority) | p (Inferiority)"
  )

  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_or_load_if_installed("rstanarm")
  skip_if_not_or_load_if_installed("brms")

  m <- insight::download_model("stanreg_merMod_5")
  p <- insight::get_parameters(m, effects = "all")
  expect_equal(
    # fix range to -.1/.1, to compare to data frame method
    rope(
      m,
      range = c(-0.1, 0.1),
      effects = "all",
      verbose = FALSE
    )$ROPE_Percentage,
    rope(p, verbose = FALSE)$ROPE_Percentage,
    tolerance = 1e-3
  )

  # list range
  expect_equal(
    rope(
      m,
      range = list(c(-1, 0.1), "default", "default", c(-1, 1), c(-1.5, -1))
    )$ROPE_Percentage,
    c(0.15823, 1, 0, 0.3903, 0.38186),
    tolerance = 1e-3
  )

  # named elements, chooses "default" for unnamed
  expect_equal(
    rope(
      m,
      range = list(c(-1, 0.1), "default", "default", c(-1, 1), c(-1.5, -1))
    )$ROPE_Percentage,
    rope(
      m,
      range = list(
        "(Intercept)" = c(-1, 0.1),
        period4 = c(-1.5, -1),
        period3 = c(-1, 1)
      )
    )$ROPE_Percentage,
    tolerance = 1e-3
  )

  expect_error(
    rope(m, range = list(c(-0.1, 0.1), c(2, 2))),
    regex = "Length of"
  )
  expect_error(
    rope(m, range = list(c(-0.1, 0.1), c(2, 2), "default", "a", c(1, 3))),
    regex = "should be 'default'"
  )
  expect_error(
    rope(
      m,
      range = list(
        "(Intercept)" = c(-1, 0.1),
        pointout = c(-1.5, -1),
        period3 = c(-1, 1)
      )
    ),
    regex = "Not all elements"
  )
})


test_that("rope, get_parameters", {
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_or_load_if_installed("rstanarm")
  skip_if_not_or_load_if_installed("brms")

  m <- insight::download_model("brms_zi_3")
  p <- insight::get_parameters(m, effects = "all", component = "all")
  expect_equal(
    rope(m, effects = "all", component = "all", verbose = FALSE)$ROPE_Percentage,
    rope(p, verbose = FALSE)$ROPE_Percentage,
    tolerance = 1e-3
  )
})


test_that("rope BayesFactor", {
  skip_on_cran()
  skip_on_os(c("linux", "mac"))
  skip_if_not_or_load_if_installed("BayesFactor")

  mods <- regressionBF(mpg ~ am + cyl, mtcars, progress = FALSE)
  rx <- suppressMessages(rope(mods, verbose = FALSE))
  expect_equal(rx$ROPE_high, -rx$ROPE_low, tolerance = 0.01)
  expect_equal(rx$ROPE_high[1], 0.6026948, tolerance = 0.01)
})


test_that("rope (brms)", {
  skip_on_cran()
  skip_if_not_or_load_if_installed("brms")
  skip_on_os(c("windows", "mac"))

  set.seed(123)
  model <- skip_if_fit_failed(brm(
    mpg ~ wt + gear,
    data = mtcars,
    iter = 2000
  ))
  rope <- rope(model, verbose = FALSE)

  expect_equal(rope$ROPE_high, -rope$ROPE_low, tolerance = 0.01)
  expect_equal(rope$ROPE_high[1], 0.6026948)
  # the shares for `gear` depend on the MCMC draws, which differ across
  # platforms and compilers even with a fixed seed, so compare them to the
  # flat-prior values (0.48, 0.15) with an absolute margin of 4 SD or more
  expect_identical(rope$ROPE_Percentage[1:2], c(0, 0))
  expect_lt(abs(rope$ROPE_Percentage[3] - 0.48), 0.04)

  out <- describe_posterior(model, complement = TRUE)
  expect_identical(out$Superiority_Percentage[1:2], c(1, 0))
  expect_lt(abs(out$Superiority_Percentage[3] - 0.15), 0.04)
  expect_named(
    out,
    c(
      "Parameter",
      "Median",
      "CI",
      "CI_low",
      "CI_high",
      "pd",
      "ROPE_CI",
      "ROPE_low",
      "ROPE_high",
      "ROPE_Percentage",
      "Superiority_Percentage",
      "Inferiority_Percentage",
      "Rhat",
      "ESS_tail"
    )
  )
})


test_that("rope (brms, multivariate)", {
  skip_on_cran()
  skip_if_not_or_load_if_installed("brms")
  skip_on_os(c("windows", "mac"))

  model <- skip_if_fit_failed(brm(
    bf(mvbind(mpg, disp) ~ wt + gear) + set_rescor(TRUE),
    data = mtcars,
    iter = 500,
    refresh = 0
  ))
  rope <- rope(model, verbose = FALSE)

  expect_equal(rope$ROPE_high, -rope$ROPE_low, tolerance = 0.01)
  expect_equal(rope$ROPE_high[1], 0.6026948, tolerance = 0.01)
  expect_equal(rope$ROPE_high[4], 12.3938694, tolerance = 0.01)
  expect_equal(
    rope$ROPE_Percentage,
    c(0, 0, 0.493457, 0.072897, 0, 0.508411),
    tolerance = 0.1
  )
})

test_that("rope (brms, multivariate, weights and response as predictor)", {
  skip_on_cran()
  skip_if_not_or_load_if_installed("brms")

  d <- mtcars
  d$w <- rep(1:2, 16)
  model <- skip_if_fit_failed(brm(
    bf(mpg | resp_weights(w) ~ wt + qsec) +
      bf(qsec | resp_weights(w) ~ wt) +
      set_rescor(FALSE),
    data = d,
    iter = 300,
    chains = 1,
    refresh = 0
  ))

  # the weights are not a response, and `b_mpg_qsec` only belongs to `mpg`
  out <- rope(model, verbose = FALSE)
  expect_identical(
    out$Parameter,
    c("b_mpg_Intercept", "b_mpg_wt", "b_mpg_qsec", "b_qsec_Intercept", "b_qsec_wt")
  )
  expect_equal(
    out$ROPE_high,
    0.1 * c(sd(d$mpg), sd(d$mpg), sd(d$mpg), sd(d$qsec), sd(d$qsec)),
    tolerance = 1e-3
  )

  out <- rope(model, range = list(mpg = c(-1, 1), qsec = c(-2, 2)), verbose = FALSE)
  expect_identical(out$ROPE_high, c(1, 1, 1, 2, 2))
})

test_that("rope (brms, multivariate, underscores and transformed response)", {
  skip_on_cran()
  skip_if_not_or_load_if_installed("brms")

  d <- mtcars
  d$y_1 <- d$mpg
  d$y_2 <- d$qsec
  d$x_1 <- d$wt
  model <- skip_if_fit_failed(brm(
    bf(mvbind(y_1, sqrt(y_2)) ~ x_1) + set_rescor(FALSE),
    data = d,
    iter = 300,
    chains = 1,
    refresh = 0
  ))

  # brms removes underscores and brackets from the response names
  out <- rope(model, verbose = FALSE)
  expect_identical(
    out$Parameter,
    c("b_y1_Intercept", "b_y1_x_1", "b_sqrty2_Intercept", "b_sqrty2_x_1")
  )
  expect_equal(
    out$ROPE_high,
    0.1 * c(sd(d$y_1), sd(d$y_1), sd(sqrt(d$y_2)), sd(sqrt(d$y_2))),
    tolerance = 1e-3
  )

  out <- rope(model, range = list(y_1 = c(-1, 1), y_2 = c(-2, 2)), verbose = FALSE)
  expect_identical(out$ROPE_high, c(1, 1, 2, 2))

  out <- rope(model, range = list(y1 = c(-1, 1), sqrty2 = c(-2, 2)), verbose = FALSE)
  expect_identical(out$ROPE_high, c(1, 1, 2, 2))
})

test_that("p_rope", {
  set.seed(1234)
  x <- rnorm(4000, sd = 5)
  out <- p_rope(x, complement = TRUE)
  expect_named(
    out,
    c(
      "CI",
      "ROPE_low",
      "ROPE_high",
      "ROPE_Percentage",
      "Superiority_Percentage",
      "Inferiority_Percentage"
    )
  )
  expect_equal(out$Superiority_Percentage, 0.497, tolerance = 1e-3)
  expect_equal(out$Inferiority_Percentage, 0.4885, tolerance = 1e-3)

  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_or_load_if_installed("rstanarm")
  m <- insight::download_model("stanreg_merMod_5")
  expect_equal(
    p_rope(
      as.data.frame(m)[2:4],
      range = list(c(0, 40), "default", c(-1, 0.8))
    )$ROPE_Percentage,
    c(0.598, 0.002, 0.396),
    tolerance = 1e-3
  )

  expect_error(
    p_rope(as.data.frame(m)[2:4], range = list(c(0, 40), c(-1, 0.8))),
    regex = "Length of"
  )
  expect_error(
    p_rope(as.data.frame(m)[2:4], range = list(c(0, 40), "a", c(-1, 0.8))),
    regex = "should be 'default'"
  )
})
