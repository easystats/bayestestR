skip_on_cran()
skip_if_not_installed("curl")
skip_if_offline()
skip_if_not_installed("httr2")

test_that("rstanarm to freq", {
  skip_if_not_or_load_if_installed("rstanarm")

  set.seed(333)
  m <- insight::download_model("stanreg_glm_1")
  m1 <- glm(vs ~ wt, data = mtcars, family = "binomial")
  m2 <- convert_bayesian_as_frequentist(m)

  expect_equal(coef(m1), coef(m2), tolerance = 1e-3)
})


test_that("rstanarm to freq", {
  skip_if_not_or_load_if_installed("rstanarm")
  skip_if_not_or_load_if_installed("lme4")
  skip_if_not_or_load_if_installed("glmmTMB")

  set.seed(333)
  m <- insight::download_model("stanreg_lmerMod_1")
  m1 <- lme4::lmer(wt ~ cyl + (1 | gear), data = mtcars)
  m2 <- convert_bayesian_as_frequentist(m)

  expect_equal(lme4::fixef(m1), lme4::fixef(m2), tolerance = 1e-3)
})


test_that("rstanarm to freq, REML reaches lmer() and gamm4()", {
  skip_if_not_or_load_if_installed("rstanarm")
  skip_if_not_or_load_if_installed("lme4")
  skip_if_not_or_load_if_installed("gamm4")
  skip_if_not_or_load_if_installed("glmmTMB")

  m <- insight::download_model("stanreg_lmerMod_1")
  skip_if(is.null(m))
  expect_true(lme4::isREML(convert_bayesian_as_frequentist(m)))
  expect_false(lme4::isREML(convert_bayesian_as_frequentist(m, REML = FALSE)))

  m <- insight::download_model("stanreg_gamm4_1")
  skip_if(is.null(m))
  expect_true(lme4::isREML(convert_bayesian_as_frequentist(m)$mer))
  expect_false(lme4::isREML(convert_bayesian_as_frequentist(m, REML = FALSE)$mer))
})


test_that("brms beta to freq", {
  skip_if_not_or_load_if_installed("brms")
  skip_if_not_or_load_if_installed("glmmTMB")
  skip_if_not_or_load_if_installed("lme4")
  skip_if_not_or_load_if_installed("betareg")

  set.seed(333)
  m <- suppressWarnings(insight::download_model("brms_beta_1"))
  data(FoodExpenditure, package = "betareg")
  m1 <- glmmTMB::glmmTMB(
    I(food / income) ~ income + (1 | persons),
    data = FoodExpenditure,
    family = glmmTMB::beta_family()
  )
  m2 <- convert_bayesian_as_frequentist(m)

  expect_equal(lme4::fixef(m1)$cond[2], lme4::fixef(m2)$cond[2], tolerance = 1e-2)
})


test_that("ordbetareg to freq", {
  skip_if_not_or_load_if_installed("brms")
  skip_if_not_or_load_if_installed("ordbetareg")
  skip_if_not_or_load_if_installed("glmmTMB")
  skip_if_not_or_load_if_installed("lme4")
  skip_if_not_or_load_if_installed("datawizard")

  set.seed(333)
  data(sleepstudy, package = "lme4")
  m <- suppressWarnings(insight::download_model("ordbetareg_1"))
  sleepstudy$y <- datawizard::normalize(sleepstudy$Reaction)
  m1 <- glmmTMB::glmmTMB(
    y ~ Days + (Days | Subject),
    data = sleepstudy,
    family = glmmTMB::ordbeta()
  )
  m2 <- convert_bayesian_as_frequentist(m)

  expect_equal(lme4::fixef(m1), lme4::fixef(m2), tolerance = 1e-1)
})


test_that("brms 0 + Intercept to freq", {
  skip_if_not_or_load_if_installed("brms")
  skip_if_not_or_load_if_installed("glmmTMB")

  set.seed(333)
  data(mtcars)
  m <- skip_if_fit_failed(brm(qsec ~ 0 + Intercept + mpg, data = mtcars, refresh = 0))
  m1 <- lm(qsec ~ mpg, data = mtcars)
  m2 <- convert_bayesian_as_frequentist(m)

  expect_equal(coef(m1), coef(m2), tolerance = 1e-2)
})


test_that("brms Interaction terms to freq", {
  skip_if_not_or_load_if_installed("brms")
  skip_if_not_or_load_if_installed("glmmTMB")

  set.seed(333)
  m <- skip_if_fit_failed(brm(qsec ~ mpg * as.factor(am), data = mtcars, refresh = 0))
  m1 <- lm(qsec ~ mpg * as.factor(am), data = mtcars)
  m2 <- convert_bayesian_as_frequentist(m)

  expect_equal(coef(m1), coef(m2), tolerance = 1e-2)
})


test_that("brms negbinomial to freq", {
  skip_if_not_or_load_if_installed("brms")
  skip_if_not_or_load_if_installed("glmmTMB")
  skip_if_not_or_load_if_installed("MASS")

  set.seed(333)
  data(quine, package = "MASS")
  m <- skip_if_fit_failed(brm(
    Days ~ Sex + Eth,
    data = quine,
    family = negbinomial(),
    refresh = 0
  ))
  m1 <- MASS::glm.nb(Days ~ Sex + Eth, data = quine)
  m2 <- convert_bayesian_as_frequentist(m)

  expect_equal(coef(m1), glmmTMB::fixef(m2)$cond, tolerance = 1e-3)
})


test_that("brms negbinomial to freq, shape formula", {
  skip_if_not_or_load_if_installed("brms")
  skip_if_not_or_load_if_installed("glmmTMB")
  skip_if_not_or_load_if_installed("MASS")

  set.seed(333)
  data(quine, package = "MASS")
  m <- skip_if_fit_failed(brm(
    bf(Days ~ Sex + Eth, shape ~ Age),
    data = quine,
    family = negbinomial(),
    refresh = 0
  ))
  m1 <- glmmTMB::glmmTMB(
    Days ~ Sex + Eth,
    dispformula = ~Age,
    family = glmmTMB::nbinom2(),
    data = quine
  )
  m2 <- convert_bayesian_as_frequentist(m)

  expect_equal(glmmTMB::fixef(m1)$cond, glmmTMB::fixef(m2)$cond, tolerance = 1e-3)
  expect_equal(glmmTMB::fixef(m1)$disp, glmmTMB::fixef(m2)$disp, tolerance = 1e-3)
})


test_that("brms beta to freq, phi formula", {
  skip_if_not_or_load_if_installed("brms")
  skip_if_not_or_load_if_installed("glmmTMB")
  skip_if_not_or_load_if_installed("betareg")

  set.seed(333)
  data(FoodExpenditure, package = "betareg")
  FoodExpenditure$y <- FoodExpenditure$food / FoodExpenditure$income
  m <- skip_if_fit_failed(brm(
    bf(y ~ income, phi ~ persons),
    data = FoodExpenditure,
    family = Beta(),
    refresh = 0
  ))
  m1 <- glmmTMB::glmmTMB(
    y ~ income,
    dispformula = ~persons,
    family = glmmTMB::beta_family(),
    data = FoodExpenditure
  )
  m2 <- convert_bayesian_as_frequentist(m)

  expect_equal(glmmTMB::fixef(m1)$cond, glmmTMB::fixef(m2)$cond, tolerance = 1e-3)
  expect_equal(glmmTMB::fixef(m1)$disp, glmmTMB::fixef(m2)$disp, tolerance = 1e-3)
})


test_that("brms glmmTMB refits use REML only with random effects or smooths", {
  skip_if_not_or_load_if_installed("brms")
  skip_if_not_or_load_if_installed("glmmTMB")
  skip_if_not_or_load_if_installed("mgcv")

  d <- transform(mtcars, y = mpg / 100, g = factor(cyl))
  m <- skip_if_fit_failed(brm(y ~ wt, data = d, family = Beta(), empty = TRUE))
  expect_false(convert_bayesian_as_frequentist(m)$modelInfo$REML)

  m <- skip_if_fit_failed(brm(y ~ wt + (1 | g), data = d, family = Beta(), empty = TRUE))
  expect_true(convert_bayesian_as_frequentist(m)$modelInfo$REML)
  expect_false(convert_bayesian_as_frequentist(m, REML = FALSE)$modelInfo$REML)

  m <- skip_if_fit_failed(brm(y ~ s(wt, k = 4), data = d, family = Beta(), empty = TRUE))
  expect_true(convert_bayesian_as_frequentist(m)$modelInfo$REML)
})


test_that("brms multivariate to freq, one response", {
  skip_if_not_or_load_if_installed("brms")
  skip_if_not_or_load_if_installed("glmmTMB")

  m <- insight::download_model("brms_mv_1")
  skip_if(is.null(m))
  d <- insight::get_data(m)
  m1 <- lm(gear ~ wt + hp, data = d)
  m2 <- convert_bayesian_as_frequentist(m, response = "gear")
  expect_equal(coef(m1), coef(m2), tolerance = 1e-8)

  msg <- "(?s)`response`\\s+must\\s+name\\s+one\\s+response.*cyl,\\s+gear,\\s+carb"
  expect_error(convert_bayesian_as_frequentist(m), msg, perl = TRUE)
  expect_error(convert_bayesian_as_frequentist(m, response = "mpg"), msg, perl = TRUE)
  expect_error(
    convert_bayesian_as_frequentist(m, response = c("cyl", "gear")),
    msg,
    perl = TRUE
  )

  # brms removes the dot from response names, "Sepal.Length" is "SepalLength"
  m <- insight::download_model("brms_mv_4")
  skip_if(is.null(m))
  d <- insight::get_data(m)
  m1 <- lm(Sepal.Length ~ Petal.Length + Sepal.Width + Species, data = d)
  m2 <- convert_bayesian_as_frequentist(m, response = "SepalLength")
  expect_equal(coef(m1), coef(m2), tolerance = 1e-8)
})


test_that("brms univariate to freq, response is ignored", {
  skip_if_not_or_load_if_installed("brms")
  skip_if_not_or_load_if_installed("glmmTMB")

  m <- insight::download_model("brms_1")
  skip_if(is.null(m))

  m1 <- convert_bayesian_as_frequentist(m)
  m2 <- convert_bayesian_as_frequentist(m, response = "x")
  expect_equal(coef(m1), coef(m2), tolerance = 1e-8)
})


test_that("brms multivariate to freq, user data drops the rows brms dropped", {
  skip_if_not_or_load_if_installed("brms")
  skip_if_not_or_load_if_installed("glmmTMB")

  # NA in the other response, in its predictor, and in an unused column
  d <- mtcars
  d$qsec[1:4] <- NA
  d$hp[5:6] <- NA
  d$drat[7] <- NA

  set.seed(333)
  m <- skip_if_fit_failed(brm(
    bf(mpg ~ wt) + bf(qsec ~ 0 + Intercept + hp) + set_rescor(FALSE),
    data = d,
    chains = 1,
    iter = 500,
    refresh = 0
  ))

  m1 <- lm(mpg ~ wt, data = m$data)
  m2 <- convert_bayesian_as_frequentist(m, response = "mpg", data = d)
  expect_identical(nobs(m2), nrow(m$data))
  expect_equal(coef(m1), coef(m2), tolerance = 1e-8)
})


test_that("brms multivariate to freq, user data keeps rows with mi() terms", {
  skip_if_not_or_load_if_installed("brms")
  skip_if_not_or_load_if_installed("glmmTMB")

  d <- mtcars
  d$qsec[1:4] <- NA

  set.seed(333)
  m <- skip_if_fit_failed(brm(
    bf(mpg ~ wt) + bf(qsec | mi() ~ hp) + set_rescor(FALSE),
    data = d,
    chains = 1,
    iter = 500,
    refresh = 0
  ))

  m2 <- convert_bayesian_as_frequentist(m, response = "mpg", data = d)
  expect_identical(nobs(m2), nrow(d))
})


test_that("brms to freq, a failed refit gives one error with its cause", {
  skip_if_not_or_load_if_installed("brms")
  skip_if_not_or_load_if_installed("glmmTMB")

  m <- insight::download_model("brms_1")
  skip_if(is.null(m))

  msg <- "(?s)Model\\s+could\\s+not\\s+be\\s+automatically\\s+converted.*refit\\s+broke"

  # the refit can throw an error or return one
  local_mocked_bindings(
    .convert_bayesian_as_frequentist = function(...) stop("refit broke", call. = FALSE)
  )
  expect_error(convert_bayesian_as_frequentist(m), msg, perl = TRUE)
  local_mocked_bindings(
    .convert_bayesian_as_frequentist = function(...) simpleError("refit broke")
  )
  expect_error(convert_bayesian_as_frequentist(m), msg, perl = TRUE)
})
