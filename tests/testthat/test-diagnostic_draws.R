test_that("diagnostic_draws returns per-iteration CmdStanMCMC diagnostics", {
  skip_if_not_installed("cmdstanr", minimum_version = "0.9.0")
  skip_if_not_installed("posterior")
  if (.Platform$OS.type == "windows") {
    skip_if(!nzchar(Sys.which("grep.exe")), "CmdStan CSV reading requires grep on Windows")
  }

  draws <- posterior::draws_array(lp__ = -seq_len(6), theta = seq_len(6) / 10, .nchains = 2)
  sampler_diagnostics <- posterior::draws_array(
    accept_stat__ = seq_len(6) / 10,
    stepsize__ = seq_len(6) / 100,
    treedepth__ = c(2, 2, 3, 2, 3, 3),
    n_leapfrog__ = c(3, 3, 7, 3, 7, 7),
    divergent__ = c(0, 1, 0, 1, 0, 0),
    energy__ = 16:21,
    .nchains = 2
  )
  files <- cmdstanr::draws_to_csv(draws, sampler_diagnostics)
  on.exit(unlink(files))
  for (i in seq_along(files)) {
    writeLines(
      c(
        "# model = fixture_model", "# method = sample", "# algorithm = hmc",
        "# num_warmup = 0", "# save_warmup = 0", "# thin = 1",
        paste("# id =", i), readLines(files[[i]])
      ),
      files[[i]]
    )
  }
  fit <- cmdstanr::as_cmdstan_fit(files, check_diagnostics = FALSE)

  expect_equal(
    diagnostic_draws(fit),
    data.frame(
      Chain = rep(1:2, each = 3),
      Iteration = rep(1:3, 2),
      Acceptance_Rate = seq_len(6) / 10,
      Tree_Depth = c(2, 2, 3, 2, 3, 3),
      Step_Size = seq_len(6) / 100,
      Divergent = c(0, 1, 0, 1, 0, 0),
      n_Leapfrog = c(3, 3, 7, 3, 7, 7),
      Energy = 16:21,
      LogPosterior = -seq_len(6)
    ),
    tolerance = 1e-12
  )
})
