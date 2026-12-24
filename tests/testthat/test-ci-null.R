test_that("ci = NULL skips intervals or errors informatively (easystats/easystats#328)", {
  set.seed(123)
  x <- rnorm(200)
  d <- data.frame(a = x, b = rnorm(200))

  # interval is optional
  expect_no_error(describe_posterior(x, ci = NULL))
  expect_no_error(describe_posterior(d, ci = NULL))
  expect_false(any(c("CI_low", "CI_high") %in% names(describe_posterior(d, ci = NULL))))

  # interval is the result
  for (fun in c("hdi", "eti", "ci", "bci", "rope", "equivalence_test")) {
    f <- get(fun, asNamespace("bayestestR"))
    expect_error(f(x, ci = NULL), "`ci = NULL`", fixed = TRUE)
    expect_error(f(d, ci = NULL), fun, fixed = TRUE)
  }
  expect_error(sexit(x, ci = NULL), "`ci = NULL`", fixed = TRUE)

  # numeric ci still works
  expect_s3_class(hdi(x, ci = 0.9), "bayestestR_hdi")
})
