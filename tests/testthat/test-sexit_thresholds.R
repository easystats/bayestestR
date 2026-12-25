test_that("sexit_thresholds, multivariate models", {
  skip_on_cran()
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_or_load_if_installed("brms")

  m <- insight::download_model("brms_mv_1")
  skip_if(is.null(m))

  out <- sexit_thresholds(m)
  response <- insight::get_response(m, source = "mf")
  expect_named(out, c("cyl", "gear", "carb"))
  # linear models scale the thresholds by the SD of each response
  expect_equal(out$cyl, c(0.05, 0.3) * sd(response$cyl), tolerance = 1e-10)
  expect_equal(out$carb, c(0.05, 0.3) * sd(response$carb), tolerance = 1e-10)
})
