test_that("matrices of draws are handled like data frames", {
  set.seed(123)
  m <- cbind(a = rnorm(500), b = rnorm(500, 2, 3))
  d <- as.data.frame(m)

  expect_equal(as.data.frame(hdi(m)), as.data.frame(hdi(d)), ignore_attr = TRUE)
  expect_equal(as.data.frame(eti(m)), as.data.frame(eti(d)), ignore_attr = TRUE)
  expect_equal(as.data.frame(bci(m)), as.data.frame(bci(d)), ignore_attr = TRUE)
  expect_equal(as.data.frame(ci(m)), as.data.frame(ci(d)), ignore_attr = TRUE)
  expect_equal(
    as.data.frame(rope(m, range = c(-0.5, 0.5))),
    as.data.frame(rope(d, range = c(-0.5, 0.5))),
    ignore_attr = TRUE
  )
  expect_equal(
    as.data.frame(equivalence_test(m, range = c(-0.5, 0.5))),
    as.data.frame(equivalence_test(d, range = c(-0.5, 0.5))),
    ignore_attr = TRUE
  )
  expect_equal(
    as.data.frame(estimate_density(m)),
    as.data.frame(estimate_density(d)),
    ignore_attr = TRUE
  )
  expect_equal(as.data.frame(p_direction(m)), as.data.frame(p_direction(d)), ignore_attr = TRUE)
  expect_equal(as.data.frame(p_map(m)), as.data.frame(p_map(d)), ignore_attr = TRUE)
  expect_equal(as.data.frame(map_estimate(m)), as.data.frame(map_estimate(d)), ignore_attr = TRUE)
  expect_equal(
    as.data.frame(p_significance(m, threshold = 0.1)),
    as.data.frame(p_significance(d, threshold = 0.1)),
    ignore_attr = TRUE
  )

  out <- as.data.frame(eti(m))
  expect_identical(out$Parameter, c("a", "b"))
  expect_equal(out$CI_low, unname(apply(m, 2, quantile, probs = 0.025)), tolerance = 1e-6)

  dp <- describe_posterior(m, test = "p_direction", rope_range = c(-0.1, 0.1))
  expect_identical(dp$Parameter, c("a", "b"))
  expect_equal(
    as.data.frame(dp),
    as.data.frame(describe_posterior(d, test = "p_direction", rope_range = c(-0.1, 0.1))),
    ignore_attr = TRUE
  )
})
