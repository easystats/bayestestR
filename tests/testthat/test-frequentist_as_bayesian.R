skip_on_cran()
skip_if_not_installed("rstanarm")
skip_if_not_installed("lme4")

test_that("convert_frequentist_as_bayesian, lm to rstanarm", {
  m <- lm(Sepal.Length ~ Species, data = iris)
  b <- convert_frequentist_as_bayesian(m, chains = 1, iter = 200, refresh = 0, seed = 1)
  expect_s3_class(b, "stanreg")
  expect_identical(insight::find_formula(b)$conditional, insight::find_formula(m)$conditional)
  expect_equal(unname(coef(b)), unname(coef(m)), tolerance = 0.2)
})

test_that("convert_frequentist_as_bayesian, glm and lmer to rstanarm", {
  m <- glm(vs ~ mpg, data = mtcars, family = binomial())
  b <- convert_frequentist_as_bayesian(m, chains = 1, iter = 200, refresh = 0, seed = 1)
  expect_identical(insight::get_family(b)$family, "binomial")

  m <- lme4::lmer(Sepal.Length ~ Petal.Length + (1 | Species), data = iris)
  b <- convert_frequentist_as_bayesian(m, chains = 1, iter = 200, refresh = 0, seed = 1)
  expect_s3_class(b, "stanreg")
  expect_true(insight::is_mixed_model(b))
  expect_identical(insight::find_random(b, flatten = TRUE), "Species")
})

test_that("convert_frequentist_as_bayesian passes the formula to brms", {
  skip_if_not_installed("brms")
  m <- lme4::lmer(Sepal.Length ~ Petal.Length + (1 | Species), data = iris)
  testthat::local_mocked_bindings(
    brm = function(formula, data, family, ...) list(formula = formula, family = family, dots = list(...)),
    .package = "brms"
  )
  out <- convert_frequentist_as_bayesian(m, backend = "brms", chains = 2)
  expect_identical(deparse(out$formula), "Sepal.Length ~ Petal.Length + (1 | Species)")
  expect_identical(out$family$family, "gaussian")
  expect_identical(out$dots$chains, 2)
  expect_error(convert_frequentist_as_bayesian(m, backend = "foo"))
})
