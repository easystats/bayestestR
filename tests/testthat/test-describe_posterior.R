test_that("describe_posterior-1", {
  skip_if(getRversion() < "4.2")
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_installed("logspline")
  skip_if_not_or_load_if_installed("rstanarm")
  skip_if_not_or_load_if_installed("brms")
  skip_if_not_or_load_if_installed("BayesFactor")
  skip_on_os("linux")

  set.seed(333)

  # numeric -------------------------------------------------

  x <- distribution_normal(4000)

  expect_silent(describe_posterior(
    x,
    centrality = "all",
    dispersion = TRUE,
    test = "all",
    ci = 0.89,
    verbose = FALSE
  ))

  # debugonce(bayestestR:::.describe_posterior)
  rez <- as.data.frame(suppressWarnings(describe_posterior(
    x,
    centrality = "all",
    dispersion = TRUE,
    test = "all",
    ci = 0.89
  )))

  expect_identical(dim(rez), c(1L, 19L))
  expect_identical(
    colnames(rez),
    c(
      "Parameter",
      "Median",
      "MAD",
      "Mean",
      "SD",
      "MAP",
      "CI",
      "CI_low",
      "CI_high",
      "p_MAP",
      "pd",
      "p_ROPE",
      "ps",
      "ROPE_CI",
      "ROPE_low",
      "ROPE_high",
      "ROPE_Percentage",
      "ROPE_Equivalence",
      "log_BF"
    )
  )

  expect_warning(
    expect_warning(
      expect_warning(
        describe_posterior(
          x,
          centrality = "all",
          dispersion = TRUE,
          test = "all",
          ci = c(0.8, 0.9)
        ),
        regex = "ROPE range"
      ),
      regex = "Prior not specified"
    ),
    regex = "not be precise"
  )
  rez <- suppressWarnings(describe_posterior(
    x,
    centrality = "all",
    dispersion = TRUE,
    test = "all",
    ci = c(0.8, 0.9)
  ))
  expect_identical(dim(rez), c(2L, 19L))

  rez <- describe_posterior(
    x,
    centrality = NULL,
    dispersion = TRUE,
    test = NULL,
    ci_method = "quantile",
    verbose = FALSE
  )
  expect_identical(dim(rez), c(1L, 4L))

  # dataframes -------------------------------------------------

  x <- data.frame(replicate(4, rnorm(100)))
  expect_warning(expect_warning(
    describe_posterior(
      x,
      centrality = "all",
      dispersion = TRUE,
      test = "all"
    )
  ))

  rez <- suppressWarnings(describe_posterior(
    x,
    centrality = "all",
    dispersion = TRUE,
    test = "all"
  ))
  expect_identical(dim(rez), c(4L, 19L))
  expect_warning(expect_warning(
    describe_posterior(
      x,
      centrality = "all",
      dispersion = TRUE,
      test = "all",
      ci = c(0.8, 0.9)
    )
  ))

  rez <- suppressWarnings(describe_posterior(
    x,
    centrality = "all",
    dispersion = TRUE,
    test = "all",
    ci = c(0.8, 0.9)
  ))
  expect_identical(dim(rez), c(8L, 19L))

  rez <- describe_posterior(
    x,
    centrality = NULL,
    dispersion = TRUE,
    test = NULL,
    ci_method = "quantile"
  )
  expect_identical(dim(rez), c(4L, 4L))
})


test_that("describe_posterior-2", {
  skip_on_os(c("mac", "linux"))
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_installed("logspline")
  skip_if_not_or_load_if_installed("rstanarm")
  skip_if_not_or_load_if_installed("brms")
  skip_if_not_or_load_if_installed("BayesFactor")

  set.seed(333)
  # Rstanarm
  x <- rstanarm::stan_glm(mpg ~ wt, data = mtcars, refresh = 0, iter = 500)
  expect_warning(
    {
      rez <- describe_posterior(x, centrality = "all", dispersion = TRUE, test = "all")
    },
    regex = "not be precise"
  )
  expect_identical(dim(rez), c(2L, 21L))
  expect_identical(
    colnames(rez),
    c(
      "Parameter",
      "Median",
      "MAD",
      "Mean",
      "SD",
      "MAP",
      "CI",
      "CI_low",
      "CI_high",
      "p_MAP",
      "pd",
      "p_ROPE",
      "ps",
      "ROPE_CI",
      "ROPE_low",
      "ROPE_high",
      "ROPE_Percentage",
      "ROPE_Equivalence",
      "log_BF",
      "Rhat",
      "ESS_tail"
    )
  )
  expect_warning(
    {
      rez <- describe_posterior(
        x,
        centrality = "all",
        dispersion = TRUE,
        test = "all",
        ci = c(0.8, 0.9)
      )
    },
    regex = "not be precise"
  )
  expect_identical(dim(rez), c(4L, 21L))

  # allow multiple ropes
  rez <- describe_posterior(x, rope_range = list(c(-1, 1), "default"))
  expect_identical(rez$ROPE_low, c(-1, -0.1), tolerance = 1e-3)
  expect_identical(rez$ROPE_high, c(1, 0.1), tolerance = 1e-3)

  expect_error(
    describe_posterior(x, rope_range = list(1, "default")),
    regex = "should be 'default'"
  )
  expect_error(
    describe_posterior(x, rope_range = list(c(1, 1), c(2, 2), c(2, 3))),
    regex = "Length of"
  )

  rez <- describe_posterior(
    x,
    centrality = NULL,
    dispersion = TRUE,
    test = NULL,
    ci_method = "quantile",
    diagnostic = NULL,
    priors = FALSE
  )
  expect_identical(dim(rez), c(2L, 4L))

  # brms -------------------------------------------------

  skip_on_os("windows")
  x <- skip_if_fit_failed(brm(
    mpg ~ wt + (1 | cyl) + (1 + wt | gear),
    data = mtcars,
    refresh = 0
  ))
  rez <- describe_posterior(x, centrality = "all", dispersion = TRUE, ci = c(0.8, 0.9))

  expect_identical(dim(rez), c(4L, 16L))
  expect_identical(
    colnames(rez),
    c(
      "Parameter",
      "Median",
      "MAD",
      "Mean",
      "SD",
      "MAP",
      "CI",
      "CI_low",
      "CI_high",
      "pd",
      "ROPE_CI",
      "ROPE_low",
      "ROPE_high",
      "ROPE_Percentage",
      "Rhat",
      "ESS_tail"
    )
  )

  rez <- describe_posterior(
    x,
    centrality = NULL,
    dispersion = TRUE,
    test = NULL,
    ci_method = "quantile",
    diagnostic = NULL
  )

  expect_identical(dim(rez), c(2L, 4L))

  model <- skip_if_fit_failed(brm(
    mpg ~ drat,
    data = mtcars,
    chains = 2,
    algorithm = "meanfield",
    refresh = 0
  ))

  expect_identical(nrow(describe_posterior(model)), 2L)

  # rstanarm -------------------------------------------------

  model <- rstanarm::stan_glm(
    mpg ~ drat,
    data = mtcars,
    algorithm = "meanfield",
    refresh = 0
  )

  expect_identical(nrow(describe_posterior(model)), 2L)

  model <- suppressWarnings(rstanarm::stan_glm(
    mpg ~ drat,
    data = mtcars,
    algorithm = "optimizing",
    refresh = 0
  ))

  expect_identical(nrow(describe_posterior(model)), 2L)

  model <- rstanarm::stan_glm(
    mpg ~ drat,
    data = mtcars,
    algorithm = "fullrank",
    refresh = 0
  )

  expect_identical(nrow(describe_posterior(model)), 2L)

  ## FIXME: always fails on CI
  # model <- skip_if_fit_failed(brm(mpg ~ drat, data = mtcars, chains = 2, algorithm = "fullrank", refresh = 0))
  # expect_equal(nrow(describe_posterior(model)), 2L)

  # BayesFactor
  x <- BayesFactor::ttestBF(x = rnorm(100, 1, 1))
  rez <- describe_posterior(x, centrality = "all", dispersion = TRUE, test = "all")
  expect_identical(dim(rez), c(1L, 23L))
  rez <- describe_posterior(
    x,
    centrality = "all",
    dispersion = TRUE,
    test = "all",
    ci = c(0.8, 0.9)
  )
  expect_identical(dim(rez), c(2L, 23L))
  rez <- describe_posterior(
    x,
    centrality = NULL,
    dispersion = TRUE,
    test = NULL,
    ci_method = "quantile"
  )
  expect_identical(dim(rez), c(1L, 7L))
})


test_that("describe_posterior-3", {
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_or_load_if_installed("rstanarm")
  skip_if_not_or_load_if_installed("brms")
  skip_if_not_or_load_if_installed("BayesFactor")

  m <- insight::download_model("stanreg_merMod_5")
  p <- insight::get_parameters(m, effects = "all")

  expect_equal(
    describe_posterior(m, effects = "all", verbose = FALSE)$Median,
    describe_posterior(p, verbose = FALSE)$Median,
    tolerance = 1e-3
  )
})

test_that("describe_posterior-4", {
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_or_load_if_installed("rstanarm")
  skip_if_not_or_load_if_installed("brms")
  skip_if_not_or_load_if_installed("BayesFactor")

  m <- insight::download_model("brms_zi_3")
  p <- insight::get_parameters(m, effects = "all", component = "all")

  expect_equal(
    suppressWarnings(
      describe_posterior(m, effects = "all", component = "all", verbose = FALSE)$Median
    ),
    suppressWarnings(describe_posterior(p, verbose = FALSE)$Median),
    tolerance = 1e-3
  )
})


test_that("describe_posterior w/ BF+SI", {
  skip_on_cran()
  skip_if_not_installed("curl")
  skip_if_not_installed("logspline")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_or_load_if_installed("rstanarm")
  skip_if_not_or_load_if_installed("brms")
  skip_if_not_or_load_if_installed("BayesFactor")

  x <- insight::download_model("stanreg_lm_1")
  set.seed(555)
  expect_warning(expect_warning({
    rez <- describe_posterior(x, ci_method = "SI", test = "bf")
  }))

  # test si
  set.seed(555)
  suppressMessages(
    expect_warning(
      {
        rez_si <- si(x)
      },
      regex = "not be precise"
    )
  )
  expect_equal(rez$CI_low, rez_si$CI_low, tolerance = 0.1)
  expect_equal(rez$CI_high, rez_si$CI_high, tolerance = 0.1)

  # test BF
  set.seed(555)
  rez_bf <- suppressWarnings(bayesfactor_parameters(x, verbose = FALSE))
  expect_equal(rez$log_BF, log(as.numeric(rez_bf)), tolerance = 0.1)
})

# BayesFactor -------------------------------------------------

test_that("describe_posterior: BayesFactor", {
  skip_if_not(getRversion() >= "4.0", "Don't run with R < 4.0")
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_or_load_if_installed("rstanarm")
  skip_if_not_or_load_if_installed("brms")
  skip_if_not_or_load_if_installed("BayesFactor")

  set.seed(123)
  expect_equal(
    as.data.frame(describe_posterior(correlationBF(
      mtcars$wt,
      mtcars$mpg,
      rscale = 0.5
    ))),
    structure(
      list(
        Parameter = "rho",
        Median = -0.833281858269296,
        CI = 0.95,
        CI_low = -0.919418102114416,
        CI_high = -0.715602277241063,
        pd = 1,
        ROPE_CI = 0.95,
        ROPE_low = -0.05,
        ROPE_high = 0.05,
        ROPE_Percentage = 0,
        log_BF = 17.328704623688,
        BF = 33555274.5519413,
        Prior_Distribution = "beta",
        Prior_Location = 2,
        Prior_Scale = 2
      ),
      row.names = 1L,
      class = "data.frame",
      ci_method = "hdi"
    ),
    tolerance = 0.1,
    ignore_attr = TRUE
  )

  set.seed(123)
  expect_equal(
    describe_posterior(ttestBF(mtcars$wt, mu = 3), ci = 0.95, ci_method = "hdi"),
    structure(
      list(
        Parameter = "Difference",
        Median = 0.192275922178887,
        CI = 0.95,
        CI_low = -0.172955539648102,
        CI_high = 0.526426796879103,
        pd = 0.85875,
        ROPE_CI = 0.95,
        ROPE_low = -0.0978457442989697,
        ROPE_high = 0.0978457442989697,
        ROPE_Percentage = 0.257300710339384,
        log_BF = -0.94971351422473,
        BF = 0.386851835128661,
        Prior_Distribution = "cauchy",
        Prior_Location = 0,
        Prior_Scale = 0.707106781186548
      ),
      row.names = 1L,
      class = c("describe_posterior", "see_describe_posterior", "data.frame"),
      ci_method = "hdi",
      object_name = "ttestBF(mtcars$wt, mu = 3)"
    ),
    tolerance = 0.1,
    ignore_attr = TRUE
  )

  set.seed(123)
  expect_warning(expect_equal(
    describe_posterior(
      contingencyTableBF(
        x = table(mtcars$am, mtcars$cyl),
        sampleType = "poisson"
      ),
      ci = 0.95,
      ci_method = "hdi"
    ),
    structure(
      list(
        Parameter = c(
          "cell[1,1]",
          "cell[2,1]",
          "cell[1,2]",
          "cell[2,2]",
          "cell[1,3]",
          "cell[2,3]",
          "Ratio"
        ),
        Median = c(
          3.04620767622137,
          7.33170140780154,
          3.96252503900368,
          3.06206636495483,
          10.7088156207511,
          2.26008072419983,
          NA
        ),
        CI = c(
          0.95,
          0.95,
          0.95,
          0.95,
          0.95,
          0.95,
          NA
        ),
        CI_low = c(
          0.537476720942068,
          3.33553818106395,
          1.05013765177975,
          0.746538992318074,
          5.49894434136364,
          0.275642629940081,
          NA
        ),
        CI_high = c(
          6.62852027141624,
          12.6753970192515,
          7.74693313388489,
          6.87239730676778,
          16.9198964674968,
          5.4533083861175,
          NA
        ),
        pd = c(1, 1, 1, 1, 1, 1, NA),
        ROPE_CI = c(
          0.95,
          0.95,
          0.95,
          0.95,
          0.95,
          0.95,
          NA
        ),
        ROPE_low = c(
          -0.1,
          -0.1,
          -0.1,
          -0.1,
          -0.1,
          -0.1,
          NA
        ),
        ROPE_high = c(
          0.1,
          0.1,
          0.1,
          0.1,
          0.1,
          0.1,
          NA
        ),
        ROPE_Percentage = c(0, 0, 0, 0, 0, 0, NA),
        log_BF = c(
          3.84187678153378,
          3.84187678153378,
          3.84187678153378,
          3.84187678153378,
          3.84187678153378,
          3.84187678153378,
          NA
        ),
        BF = c(
          46.6128745808996,
          46.6128745808996,
          46.6128745808996,
          46.6128745808996,
          46.6128745808996,
          46.6128745808996,
          NA
        ),
        Prior_Distribution = c(NA, NA, NA, NA, NA, NA, "poisson"),
        Prior_Location = c(NA, NA, NA, NA, NA, NA, 0),
        Prior_Scale = c(
          NA,
          NA,
          NA,
          NA,
          NA,
          NA,
          1
        )
      ),
      row.names = c(
        1L,
        4L,
        2L,
        5L,
        3L,
        6L,
        7L
      ),
      class = c("describe_posterior", "see_describe_posterior")
    ),
    tolerance = 0.1,
    ignore_attr = TRUE
  ), regexp = "good default")

  set.seed(123)
  expect_warning(expect_equal(
    describe_posterior(
      contingencyTableBF(
        x = table(mtcars$am, mtcars$cyl),
        sampleType = "indepMulti",
        fixedMargin = "cols",
        priorConcentration = 1.6
      ),
      ci = 0.95
    ),
    structure(
      list(
        Parameter = c(
          "cell[1,1]",
          "cell[2,1]",
          "cell[1,2]",
          "cell[2,2]",
          "cell[1,3]",
          "cell[2,3]",
          "Ratio"
        ),
        Median = c(
          3.33359102240953,
          7.27094924961528,
          4.13335763121549,
          3.36172537199681,
          10.3872621523407,
          2.56061336771352,
          NA
        ),
        CI = c(
          0.95,
          0.95,
          0.95,
          0.95,
          0.95,
          0.95,
          NA
        ),
        CI_low = c(
          0.912122089726423,
          3.51744611674693,
          1.39218072401004,
          0.923175932880601,
          6.18021898129278,
          0.465587711080369,
          NA
        ),
        CI_high = c(
          6.61128887457661,
          11.4058892728414,
          7.61378018576518,
          6.65522159416386,
          15.1209075845299,
          5.35853420162441,
          NA
        ),
        pd = c(1, 1, 1, 1, 1, 1, NA),
        ROPE_CI = c(
          0.95,
          0.95,
          0.95,
          0.95,
          0.95,
          0.95,
          NA
        ),
        ROPE_low = c(
          -0.1,
          -0.1,
          -0.1,
          -0.1,
          -0.1,
          -0.1,
          NA
        ),
        ROPE_high = c(
          0.1,
          0.1,
          0.1,
          0.1,
          0.1,
          0.1,
          NA
        ),
        ROPE_Percentage = c(0, 0, 0, 0, 0, 0, NA),
        log_BF = c(
          2.49338780738881,
          2.49338780738881,
          2.49338780738881,
          2.49338780738881,
          2.49338780738881,
          2.49338780738881,
          NA
        ),
        BF = c(
          12.1022066941064,
          12.1022066941064,
          12.1022066941064,
          12.1022066941064,
          12.1022066941064,
          12.1022066941064,
          NA
        ),
        Prior_Distribution = c(NA, NA, NA, NA, NA, NA, "independent multinomial"),
        Prior_Location = c(NA, NA, NA, NA, NA, NA, 0),
        Prior_Scale = c(
          NA,
          NA,
          NA,
          NA,
          NA,
          NA,
          1.6
        )
      ),
      row.names = c(
        1L,
        4L,
        2L,
        5L,
        3L,
        6L,
        7L
      ),
      class = c(
        "describe_posterior",
        "see_describe_posterior",
        "data.frame"
      ),
      ci_method = "hdi",
      object_name = "contingencyTableBF(x = table(mtcars$am, mtcars$cyl), sampleType = \"indepMulti\", fixedMargin = \"cols\", priorConcentration = 1.6)"
    ),
    tolerance = 0.1,
    ignore_attr = TRUE
  ), regexp = "good default")

  skip_on_os("linux")

  set.seed(123)
  expect_equal(
    describe_posterior(
      anovaBF(extra ~ group, data = sleep, progress = FALSE),
      ci_method = "hdi",
      ci = 0.95
    ),
    structure(
      list(
        Parameter = c(
          "mu",
          "group-1",
          "group-2",
          "sig2",
          "g_group"
        ),
        Median = c(
          1.53667371296145,
          -0.571674439385088,
          0.571674439385088,
          3.69268743002151,
          0.349038661644431
        ),
        CI = c(
          0.95,
          0.95,
          0.95,
          0.95,
          0.95
        ),
        CI_low = c(
          0.691696017646264,
          -1.31604531656452,
          -0.229408603643392,
          1.75779899540302,
          0.0192738130412634
        ),
        CI_high = c(
          2.43317955922589,
          0.229408603643392,
          1.31604531656452,
          6.88471056133351,
          5.30402785651874
        ),
        pd = c(0.99975, 0.927, 0.927, 1, 1),
        ROPE_CI = c(
          0.95,
          0.95,
          0.95,
          0.95,
          0.95
        ),
        ROPE_low = c(
          -0.201791972090071,
          -0.201791972090071,
          -0.201791972090071,
          -0.201791972090071,
          -0.201791972090071
        ),
        ROPE_high = c(
          0.201791972090071,
          0.201791972090071,
          0.201791972090071,
          0.201791972090071,
          0.201791972090071
        ),
        ROPE_Percentage = c(
          0,
          0.162325703762168,
          0.162325703762168,
          0,
          0.346487766377269
        ),
        log_BF = c(
          0.235803198474248,
          0.235803198474248,
          0.235803198474248,
          0.235803198474248,
          0.235803198474248
        ),
        BF = c(
          1.26592514964916,
          1.26592514964916,
          1.26592514964916,
          1.26592514964916,
          1.26592514964916
        ),
        Prior_Distribution = c(NA, "cauchy", "cauchy", NA, NA),
        Prior_Location = c(NA, 0, 0, NA, NA),
        Prior_Scale = c(
          NA,
          0.5,
          0.5,
          NA,
          NA
        )
      ),
      row.names = c(4L, 2L, 3L, 5L, 1L),
      class = c(
        "describe_posterior",
        "see_describe_posterior",
        "data.frame"
      ),
      ci_method = "hdi",
      object_name = "anovaBF(extra ~ group, data = sleep, progress = FALSE)"
    ),
    tolerance = 0.1,
    ignore_attr = TRUE
  )
})


test_that("describe_posterior: response column for marginaleffects", {
  skip_if_not(getRversion() >= "4.0", "Don't run with R < 4.0")
  skip_if_not_installed("marginaleffects", minimum_version = "0.29.0")
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_installed("brms")

  m <- insight::download_model("brms_categorical_1_num")
  skip_if(is.null(m))
  out2 <- suppressWarnings(marginaleffects::avg_predictions(m, variables = "mpg"))
  post <- describe_posterior(out2)
  expect_named(
    post,
    c(
      "mpg",
      "group",
      "Median",
      "CI",
      "CI_low",
      "CI_high",
      "pd",
      "ROPE_CI",
      "ROPE_low",
      "ROPE_high",
      "ROPE_Percentage"
    )
  )
  expect_identical(
    post$group,
    c("3", "3", "3", "3", "3", "4", "4", "4", "4", "4", "5", "5", "5", "5", "5")
  )
})


test_that("describe_posterior - correct CI column order for emmeans and pd-test", {
  skip_on_cran()
  skip_if(getRversion() < "4.2")
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_or_load_if_installed("rstanarm")
  skip_if_not_or_load_if_installed("brms")
  skip_if_not_or_load_if_installed("emmeans")
  skip_on_os("linux")

  set.seed(333)

  fit <- insight::download_model("brms_5")
  skip_if(is.null(fit))

  emm <- emmeans::emmeans(fit, ~cyl)

  out <- describe_posterior(emm, ci = c(0.5, 0.8, 0.95), test = "p_map")
  expect_equal(out$CI, c(0.5, 0.8, 0.95, 0.5, 0.8, 0.95, 0.5, 0.8, 0.95))

  out <- describe_posterior(emm, ci = c(0.5, 0.8, 0.95), test = "pd")
  expect_equal(out$CI, c(0.5, 0.8, 0.95, 0.5, 0.8, 0.95, 0.5, 0.8, 0.95))
})


test_that("describe_posterior, contingency table without cells (#486)", {
  skip_on_cran()
  skip_if_not_or_load_if_installed("BayesFactor")

  data(raceDolls, package = "BayesFactor")
  m <- BayesFactor::contingencyTableBF(raceDolls, sampleType = "indepMulti", fixedMargin = "cols")
  set.seed(123)

  # default output keeps the cells
  out <- describe_posterior(m, verbose = FALSE)
  expect_identical(sum(startsWith(out$Parameter, "cell[")), 4L)

  out <- describe_posterior(m, include_cells = FALSE, verbose = FALSE)
  expect_identical(out$Parameter, "Ratio")
  expect_true("BF" %in% names(out))
  expect_true(any(grepl("Prior", names(out), fixed = TRUE)))
  expect_equal(out$BF, 1.81, tolerance = 0.01)
})


test_that("print shows several responses in one table", {
  skip_if_not_installed("logspline")

  set.seed(123)
  x <- data.frame(
    b_mu4_Intercept = rnorm(500, -11),
    b_mu5_Intercept = rnorm(500, -9),
    b_mu4_mpg = rnorm(500, 0.6),
    b_mu5_mpg = rnorm(500, 0.4)
  )
  cp <- data.frame(
    Parameter = colnames(x),
    Effects = "fixed",
    Component = "conditional",
    Response = c("4", "5", "4", "5"),
    Cleaned_Parameter = c("(Intercept)", "(Intercept)", "mpg", "mpg"),
    stringsAsFactors = FALSE
  )
  class(cp) <- c("clean_parameters", "data.frame")

  out <- describe_posterior(x, test = "pd", verbose = FALSE)
  attr(out, "clean_parameters") <- cp
  printed <- capture.output(print(out))
  expect_identical(
    sum(grepl("Summary of Posterior Distribution", printed, fixed = TRUE)),
    1L
  )
  expect_false(any(grepl("Fixed effects", printed, fixed = TRUE)))
  expect_false(any(grepl("(4)", printed, fixed = TRUE)))
  expect_true(any(grepl("| Response |", printed, fixed = TRUE)))
  expect_identical(sum(grepl("^(\\(Intercept\\)|mpg) ", printed)), 4L)

  # the same for Bayes factors
  prior <- as.data.frame(lapply(x, function(i) rnorm(500, 0, 5)))
  out <- bayesfactor_parameters(x, prior, verbose = FALSE)
  attr(out, "clean_parameters") <- cp
  printed <- capture.output(print(out))
  expect_identical(sum(grepl("Bayes Factor", printed, fixed = TRUE)), 1L)
  expect_false(any(grepl("Fixed effects", printed, fixed = TRUE)))
  expect_true(any(grepl("| Response |", printed, fixed = TRUE)))
  expect_identical(sum(grepl("^(\\(Intercept\\)|mpg) ", printed)), 4L)
})
