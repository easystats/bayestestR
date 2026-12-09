#' Diagnostic values for each iteration
#'
#' Returns one row per post-warmup draw with the chain, iteration, log-posterior,
#' acceptance rate, tree depth, step size, divergence flag, leapfrog count, and energy.
#' @param posterior A `brmsfit` object or a `CmdStanMCMC` object from Hamiltonian Monte Carlo sampling.
#' @param ... Additional arguments reserved for methods.
#'
#' @examples
#' \donttest{
#' set.seed(333)
#'
#' if (require("brms", quietly = TRUE)) {
#'   model <- suppressWarnings(brm(mpg ~ wt * cyl * vs,
#'     data = mtcars,
#'     iter = 100, control = list(adapt_delta = 0.80),
#'     refresh = 0
#'   ))
#'   diagnostic_draws(model)
#' }
#' }
#'
#' @export
diagnostic_draws <- function(posterior, ...) {
  UseMethod("diagnostic_draws")
}


#' @export
diagnostic_draws.brmsfit <- function(posterior, ...) {
  insight::check_if_installed("brms")

  nuts_parameters <- brms::nuts_params(posterior)
  nuts_parameters$idvar <- paste0(
    nuts_parameters$Chain,
    "_",
    nuts_parameters$Iteration
  )
  out <- stats::reshape(
    nuts_parameters,
    v.names = "Value",
    idvar = "idvar",
    timevar = "Parameter",
    direction = "wide"
  )
  out$idvar <- NULL
  out <- merge(
    out,
    brms::log_posterior(posterior),
    by = c("Chain", "Iteration"),
    sort = FALSE
  )

  # Rename
  names(out)[names(out) == "Value.accept_stat__"] <- "Acceptance_Rate"
  names(out)[names(out) == "Value.treedepth__"] <- "Tree_Depth"
  names(out)[names(out) == "Value.stepsize__"] <- "Step_Size"
  names(out)[names(out) == "Value.divergent__"] <- "Divergent"
  names(out)[names(out) == "Value.n_leapfrog__"] <- "n_Leapfrog"
  names(out)[names(out) == "Value.energy__"] <- "Energy"
  names(out)[names(out) == "Value"] <- "LogPosterior"

  out
}


#' @export
diagnostic_draws.CmdStanMCMC <- function(posterior, ...) {
  diagnostics <- posterior$sampler_diagnostics(format = "draws_df")
  log_posterior <- posterior$draws(variables = "lp__", format = "draws_df")

  data.frame(
    Chain = diagnostics$.chain,
    Iteration = diagnostics$.iteration,
    Acceptance_Rate = diagnostics$accept_stat__,
    Tree_Depth = diagnostics$treedepth__,
    Step_Size = diagnostics$stepsize__,
    Divergent = diagnostics$divergent__,
    n_Leapfrog = diagnostics$n_leapfrog__,
    Energy = diagnostics$energy__,
    LogPosterior = log_posterior$lp__[match(diagnostics$.draw, log_posterior$.draw)]
  )
}
