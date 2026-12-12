skip_if_not_or_load_if_installed <- function(package, minimum_version = NULL) {
  testthat::skip_if_not_installed(package, minimum_version = minimum_version)
  suppressMessages(suppressWarnings(suppressPackageStartupMessages(
    require(package, warn.conflicts = FALSE, character.only = TRUE, quietly = TRUE)
  )))
}

skip_if_fit_failed <- function(expr) {
  n_sinks <- sink.number()
  suppressWarnings(
    tryCatch(
      expr,
      error = function(e) {
        # rstan leaves its output sink open when the Stan model fails to
        # compile, which breaks every later sink() call in the session
        while (sink.number() > n_sinks) {
          try(sink(), silent = TRUE)
        }
        testthat::skip(sprintf(
          "Fitting model failed: %s",
          conditionMessage(e)
        ))
      }
    )
  )
}
