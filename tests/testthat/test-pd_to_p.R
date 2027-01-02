test_that("pd_to_p", {
  pds <- c(0.7, 0.95, 0.99, 0.5)
  expect_equal(pd_to_p(pds), c(0.6, 0.1, 0.02, 1))
  expect_equal(pd_to_p(pds, direction = 1), c(0.3, 0.05, 0.01, 0.5))

  expect_warning(p <- pd_to_p(0.3), "0.5")
  expect_equal(p, 1)
})

test_that("pd_to_p, data frame", {
  d <- data.frame(Parameter = c("a", "b"), pd = c(0.95, 0.99))
  expect_equal(pd_to_p(d)$p, c(0.1, 0.02))
  expect_equal(pd_to_p(d, direction = "one-sided")$p, c(0.05, 0.01))

  expect_warning(pd_to_p(data.frame(pd = 0.3)), "0.5")
  expect_silent(pd_to_p(data.frame(pd = 0.3), verbose = FALSE))
})
