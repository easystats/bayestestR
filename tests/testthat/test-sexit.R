test_that("sexit, response with several columns", {
  skip_on_cran()
  skip_if_not_installed("curl")
  skip_if_not_installed("httr2")
  skip_if_not_or_load_if_installed("brms")
  skip_if_offline()
  # https://github.com/easystats/report/issues/187
  m <- insight::download_model("brms_meta_1")
  skip_if(is.null(m))
  # the response has two columns (effect size and standard error), so
  # sexit_thresholds() returns its default values
  expect_warning(sexit(m), "default values")
  out <- suppressWarnings(sexit(m))
  expect_s3_class(out, "sexit")
  expect_equal(attributes(out)$sexit_significance, 0.05, tolerance = 1e-10)
  expect_equal(attributes(out)$sexit_large, 0.3, tolerance = 1e-10)
  out <- suppressWarnings(sexit(m, significant = 0.1, large = 0.5))
  expect_equal(attributes(out)$sexit_large, 0.5, tolerance = 1e-10)
})
