skip_on_cran()
skip_if_not_or_load_if_installed("brms")

# Mediation model with fixed posterior draws, no Stan compilation needed.
# Indirect effect = a * b, direct effect = c, total effect = a * b + c.
mock_mediation <- function(a, b, c) {
  model <- brms::brm(
    bf(am ~ hp, family = bernoulli()) + bf(mpg ~ am + hp) + set_rescor(FALSE),
    data = mtcars,
    empty = TRUE
  )
  params <- data.frame(b_am_hp = a, b_mpg_am = b, b_mpg_hp = c)
  model$fit <- as.matrix(params)
  names(dimnames(model$fit)) <- c("draws", "parameters")
  local_mocked_bindings(get_parameters = function(...) params, .package = "insight", .env = parent.frame())
  mediation(model)
}

note <- "outside 0% to 100%"

test_that("mediation, no note when the proportion mediated is within 0% to 100%", {
  out <- mock_mediation(a = c(0.4, 0.5, 0.6), b = c(0.9, 1, 1.1), c = c(0.4, 0.5, 0.6))
  expect_gt(out$Estimate[5], 0)
  expect_lt(out$Estimate[5], 1)
  expect_no_match(capture.output(print(out), type = "message"), note)
  expect_no_match(capture.output(print(out)), note)
})

test_that("mediation, note when the proportion mediated is above 100%", {
  out <- mock_mediation(a = c(0.4, 0.5, 0.6), b = c(0.9, 1, 1.1), c = c(-0.3, -0.25, -0.2))
  expect_gt(out$Estimate[5], 1)
  expect_match(
    paste(capture.output(print(out), type = "message"), capture.output(print(out)), collapse = " "),
    note
  )
})

test_that("mediation, note when the proportion mediated is below 0%", {
  out <- mock_mediation(a = c(0.4, 0.5, 0.6), b = c(0.9, 1, 1.1), c = c(-1.2, -1.1, -1))
  expect_lt(out$Estimate[5], 0)
  expect_match(
    paste(capture.output(print(out), type = "message"), capture.output(print(out)), collapse = " "),
    note
  )
})

test_that("mediation, note when only the interval exceeds 0% to 100%", {
  out <- mock_mediation(a = c(-1, 0.5, 2), b = c(1, 1, 1), c = c(1.5, 0.5, -0.5))
  expect_gt(out$Estimate[5], 0)
  expect_lt(out$Estimate[5], 1)
  expect_true(out$CI_low[5] < 0 || out$CI_high[5] > 1)
  expect_match(
    paste(capture.output(print(out), type = "message"), capture.output(print(out)), collapse = " "),
    note
  )
})
