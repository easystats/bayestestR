test_that("sexit_thresholds, response with additional columns", {
  skip_on_cran()
  skip_if_not_installed("curl")
  skip_if_not_installed("httr2")
  skip_if_not_or_load_if_installed("brms")
  skip_if_offline()
  # https://github.com/easystats/report/issues/187
  m <- insight::download_model("brms_meta_1")
  skip_if(is.null(m))
  outcome <- insight::get_response(m, source = "mf")[[1]]
  expect_equal(
    expect_silent(sexit_thresholds(m)),
    c(0.05, 0.3) * sd(outcome),
    tolerance = 1e-4
  )
  out <- expect_silent(sexit(m))
  expect_s3_class(out, "sexit")
})
