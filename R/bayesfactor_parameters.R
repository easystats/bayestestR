#' Bayes Factors (BF) for a Single Parameter
#'
#' This method computes Bayes factors against the null (either a point or an
#' interval), based on prior and posterior samples of a single parameter. This
#' Bayes factor indicates the degree by which the mass of the posterior
#' distribution has shifted away from or closer to the null value(s)
#' (relative to the prior distribution), thus indicating if the null value has
#' become less or more likely given the observed data.
#' \cr \cr
#' When the null is an interval, the Bayes factor is computed by comparing the
#' prior and posterior odds of the parameter falling within or outside the null
#' interval (Morey & Rouder, 2011; Liao et al., 2020); When the null is a point,
#' a Savage-Dickey density ratio is computed, which is also an approximation of
#' a Bayes factor comparing the marginal likelihoods of the model against a
#' model in which the tested parameter has been restricted to the point null
#' (Wagenmakers et al., 2010; Heck, 2019).
#' \cr \cr
#' `bayesfactor_pointnull()` and `bayesfactor_rope()` are wrappers around
#' `bayesfactor_parameters()` with different defaults for the null to be tested
#' against (a point and a range, respectively; see details). The `bf_*`
#' functions are aliases of the main functions.
#' \cr \cr
#' \strong{For more info, see [the Bayes factors vignette](https://easystats.github.io/bayestestR/articles/bayes_factors.html).}
#'
#' @param posterior A numerical vector, `stanreg` / `brmsfit` object,
#'   `emmGrid` or a data frame - representing a posterior distribution(s)
#'   from (see 'Details').
#' @param prior An object representing a prior distribution (see 'Obtaining Prior Densities' in
#'   [bayesfactor_parameters()]).
#' @param direction Test type (see 'Details'). One of `0`,
#'   `"two-sided"` (default, two tailed), `-1`, `"left"` (left
#'   tailed) or `1`, `"right"` (right tailed).
#' @param null Value of the null, either a scalar (for point-null) or a range
#'   (for a interval-null).
#' @param density_method Method used to estimate the densities of posterior
#'   (and prior) samples. One of `"logspline"` (default, uses the
#'   \pkg{logspline} package) or `"kernel"` (uses a Gaussian kernel with the
#'   bandwidth of [stats::bw.nrd0()]). Only used by the methods for numeric
#'   vectors and data frames, and passed on from the other methods via `...`.
#' @param ... Arguments passed to and from other methods. (Can be used to pass
#'   arguments to internal [logspline::logspline()].)
#' @inheritParams hdi
#'
#' @return A data frame containing the (log) Bayes factor representing evidence
#'   *against* the null  (Use `as.numeric()` to extract the non-log Bayes
#'   factors; see examples).
#'
#' @note There is also a
#'   [`plot()`-method](https://easystats.github.io/see/articles/bayestestR.html)
#'   implemented in the
#'   \href{https://easystats.github.io/see/}{\pkg{see}-package}.
#'
#' @details
#' This method is used to compute Bayes factors based on prior and posterior
#' distributions.
#' \cr \cr
#' The default `"logspline"` method requires the `logspline` package. Use
#' `density_method = "kernel"` to estimate densities with a Gaussian kernel.
#' [logspline::logspline()] can fail or return wrong densities for about one
#' million draws or more, and for draws from distributions with heavy tails, such
#' as Cauchy priors. For such priors, use a known prior density or
#' `density_method = "kernel"`.
#'
#'
#' ## One-sided & Dividing Tests (setting an order restriction):
#' One sided tests (controlled by `direction`) are conducted by restricting
#' the prior and posterior of the non-null values (the "alternative") to one
#' side of the null only (\cite{Morey & Wagenmakers, 2014}). For example, if we
#' have a prior hypothesis that the parameter should be positive, the
#' alternative will be restricted to the region to the right of the null (point
#' or interval). For example, for a Bayes factor comparing the "null" of `0-0.1`
#' to the alternative `>0.1`, we would set
#' `bayesfactor_parameters(null = c(0, 0.1), direction = ">")`.
#' \cr\cr
#' It is also possible to compute a Bayes factor for **dividing**
#' hypotheses - that is, for a null and alternative that are complementary,
#' opposing one-sided hypotheses (\cite{Morey & Wagenmakers, 2014}). For
#' example, for a Bayes factor comparing the "null" of `<0` to the alternative
#' `>0`, we would set `bayesfactor_parameters(null = c(-Inf, 0))`.
#'
#'
#' ## Additional methods
#' The resulting output is supported by the following methods:
#'
#' - `as.numeric()`: Extract the (possibly log-)Bayes factor values.
#'
#' See [bayesfactor_methods].
#'
#' @inheritSection bayesfactor_methods Prior and posterior considerations
#'
#' @section Obtaining Prior Densities:
#'
#' The computation of Bayes factors requires the prior density at the null value / interval.
#' This can be obtained in two ways:
#' - Via a known prior density.
#' - Estimated from _prior_ MCMC samples.
#'
#' ## Known prior densities
#'
#' **Using a known prior density is preferred, as it is more accurate and stable
#' than estimating the prior density from samples**. This is especially important
#' for point nulls, where the prior density at a single point is required.
#' See Oberauer, Musfeld, & Aust (2026) for a full discussion.
#'
#' For posterior draws and supported fitted models, supply one prior per
#' posterior column. For fitted models, use the columns returned by
#' [insight::get_parameters()] for the selected parameters. Priors must be on
#' the scale of those draws. An unnamed list follows column order, and a named
#' list must match the column names. Each element can be one of:
#'
#' - **Family name** such as `"norm"` to use `dnorm()` and `pnorm()` with their
#'   default parameters.
#' - **A distribution** from the **distributional** package, such as
#'   `distributional::dist_normal(0, 2)`. Its density and cumulative distribution
#'   function are evaluated directly.
#' - **Density function** such as `dnorm` or `function(x) dnorm(x, sd = 2)`.
#'   The function must accept a vector of values. A `log` argument, whether
#'   explicit or forwarded through `...`, is used to obtain the log density.
#'   For interval nulls or directional hypotheses, the function will be
#'   integrated numerically (which might not be exact - see limitations in
#'   [stats::integrate()]).
#'
#' `bayesfactor_parameters()` can also accept a list of the null density /
#' probability under the prior distribution.
#' _Only use this option if you are 100% sure you know how to compute these!_
#'
#' For results from **emmeans** or **marginaleffects**, use prior estimates as
#' described in *Obtaining prior samples*.

#' @section Obtaining prior samples:
#'
#' - **A data frame** - representing the prior-estimates, matching `posterior`
#'   in column order or names.
#'   - If `posterior` is a numeric vector, `prior` should also be a _numeric vector_,
#'     representing the prior-estimates.
#'   - If `rvar_col` is specified for the posterior, `prior` should be _the name_
#'     of an `rvar` column_ that represents the prior-estimates.
#' - **Supported Bayesian model (`stanreg`, `brmsfit`, etc.)**
#'   - `prior` should be _an equivalent model_ with MCMC samples from the priors **only**. See [unupdate()].
#'   - If `prior` is set to `NULL`, [unupdate()] is called internally (not supported for `brmsfit_multiple` model).
#'     - For a `brmsfit` model fit with `sample_prior = "yes"`,
#'       stored prior draws are used when they can be matched to requested parameters.
#'       Note that Bayes factors are _not_ estimated for parameters with improper
#'       priors and the overall intercept (see [brms::brm()]) - which they shouldn't
#'       be estimated for anyway. (Not supported for [bayesfactor_restricted()].)
#' - **Output from a `{marginaleffects}` function** - `prior` should also be
#'   _an equivalent output_ from a `{marginaleffects}` function based on a
#'   prior-model (See [unupdate()]).
#' - **Output from an `{emmeans}` function**
#'   - `prior` should also be _an equivalent output_ from an `{emmeans}` function based on a prior-model (See [unupdate()]).
#'   - `prior` can also be _the original (posterior) model_, in which case the function
#'      will try to "unupdate" the estimates (not supported if the estimates have undergone
#'      any transformations -- `"log"`, `"response"`, etc. -- or any `regrid`ing).
#'
#' @inheritSection bayesfactor_methods Interpreting Bayes Factors
#'
#' @inheritSection hdi Model components
#'
#' @examplesIf require("logspline")
#' library(bayestestR)
#' posterior <- distribution_normal(1000, mean = .5, sd = .3)
#' (BF_pars <- bayesfactor_parameters(posterior, prior = "norm"))
#'
#' as.numeric(BF_pars)
#'
#' # If the prior density isn't known, we can supply prior samples instead:
#' prior <- distribution_normal(1000, mean = 0, sd = 1)
#' bayesfactor_parameters(posterior, prior = prior, verbose = FALSE)
#'
#' @examplesIf require("rstanarm") && require("emmeans") && require("logspline")
#' \donttest{
#' # rstanarm models
#' # ---------------
#' library(rstanarm)
#' contrasts(sleep$group) <- contr.equalprior_pairs # see vingette
#' stan_model <- stan_lmer(
#'   extra ~ group + (1 | ID),
#'   data = sleep,
#'   prior = normal(0, 2, autoscale = FALSE),
#'   refresh = 0
#' )
#' # Since the prior is known exactly, we can also specify:
#' prior_d <- function(x, ...) dnorm(x, 0, 2, ...)
#' bayesfactor_parameters(stan_model, prior = prior_d, parameters = "group")
#'
#' # Or we can samples from the prior (more computationally intensive)
#' # which gives less accurate and less stable results:
#' bayesfactor_parameters(stan_model, verbose = FALSE)
#'
#' # Test against a ROPE (Region of Practical Equivalence):
#' bayesfactor_parameters(stan_model,
#'   prior = prior_d,
#'   parameters = "group",
#'   null = rope_range(stan_model)
#' )
#'
#'
#' # emmGrid objects
#' # ---------------
#' library(emmeans)
#' # (Do not support known priors)
#' group_diff <- pairs(emmeans(stan_model, ~group))
#' group_diff_prior <- pairs(emmeans(unupdate(stan_model), ~group))
#' bayesfactor_parameters(group_diff, prior = group_diff_prior, verbose = FALSE)
#' }
#' @examplesIf require("brms") && require("logspline")
#' # brms models
#' # -----------
#' \dontrun{
#' library(brms)
#' contrasts(sleep$group) <- contr.equalprior_pairs # see vingette
#' my_custom_priors <-
#'   set_prior("student_t(3, 0, 1)", class = "b") +
#'   set_prior("student_t(3, 0, 1)", class = "sd", group = "ID")
#'
#' brms_model <- suppressWarnings(brm(
#'   extra ~ group + (1 | ID),
#'   data = sleep,
#'   prior = my_custom_priors,
#'   sample_prior = "yes", # sample *also* from the prior
#'   refresh = 0
#' ))
#'
#' # The model sampled from the prior, which is available
#' # for the computation of the Bayes factor:
#' bayesfactor_parameters(brms_model, verbose = FALSE)
#' }
#'
#' @references
#'
#' - Wagenmakers, E. J., Lodewyckx, T., Kuriyal, H., and Grasman, R. (2010).
#' Bayesian hypothesis testing for psychologists: A tutorial on the
#' Savage-Dickey method. Cognitive psychology, 60(3), 158-189.
#'
#' - Heck, D. W. (2019). A caveat on the Savage–Dickey density ratio: The
#' case of computing Bayes factors for regression parameters. British Journal of
#' Mathematical and Statistical Psychology, 72(2), 316-333.
#'
#' - Morey, R. D., & Wagenmakers, E. J. (2014). Simple relation between
#' Bayesian order-restricted and point-null hypothesis tests. Statistics &
#' Probability Letters, 92, 121-124.
#'
#' - Morey, R. D., & Rouder, J. N. (2011). Bayes factor approaches for
#' testing interval null hypotheses. Psychological methods, 16(4), 406.
#'
#' - Liao, J. G., Midya, V., & Berg, A. (2020). Connecting and contrasting
#' the Bayes factor and a modified ROPE procedure for testing interval null
#' hypotheses. The American Statistician, 1-19.
#'
#' - Wetzels, R., Matzke, D., Lee, M. D., Rouder, J. N., Iverson, G. J., and
#' Wagenmakers, E.-J. (2011). Statistical Evidence in Experimental Psychology:
#' An Empirical Comparison Using 855 t Tests. Perspectives on Psychological
#' Science, 6(3), 291–298. \doi{10.1177/1745691611406923}
#'
#' - Oberauer, K., Musfeld, P., & Aust, F. (2026). Reliability, bias, and
#' computational cost of estimating the Bayes factor using bridge sampling and
#' the Savage–Dickey density ratio. Behavior Research Methods, 58(8), 205.
#' \doi{10.3758/s13428-026-03087-w}
#'
#' @author Mattan S. Ben-Shachar
#'
#' @family Bayes factors
#'
#' @export
bayesfactor_parameters <- function(
  posterior,
  prior = NULL,
  direction = "two-sided",
  null = 0,
  ...,
  verbose = TRUE
) {
  UseMethod("bayesfactor_parameters")
}

#' @rdname bayesfactor_parameters
#' @export
bayesfactor_pointnull <- function(
  posterior,
  prior = NULL,
  direction = "two-sided",
  null = 0,
  ...,
  verbose = TRUE
) {
  if (length(null) > 1L && verbose) {
    insight::format_alert("`null` is a range - computing a ROPE based Bayes factor.")
  }

  bayesfactor_parameters(
    posterior = posterior,
    prior = prior,
    direction = direction,
    null = null,
    verbose = verbose,
    ...
  )
}

#' @rdname bayesfactor_parameters
#' @export
bayesfactor_rope <- function(
  posterior,
  prior = NULL,
  direction = "two-sided",
  null = rope_range(posterior, verbose = FALSE),
  ...,
  verbose = TRUE
) {
  if (length(null) < 2 && verbose) {
    insight::format_alert(
      "'null' is a point - computing a Savage-Dickey (point null) Bayes factor."
    )
  }

  bayesfactor_parameters(
    posterior = posterior,
    prior = prior,
    direction = direction,
    null = null,
    verbose = verbose,
    ...
  )
}

#' @rdname bayesfactor_parameters
#' @export
bf_parameters <- function(...) {
  cl <- match.call()
  cl[[1]] <- quote(bayestestR::bayesfactor_parameters)
  eval.parent(cl)
}

#' @rdname bayesfactor_parameters
#' @export
bf_pointnull <- function(...) {
  cl <- match.call()
  cl[[1]] <- quote(bayestestR::bayesfactor_pointnull)
  eval.parent(cl)
}

#' @rdname bayesfactor_parameters
#' @export
bf_rope <- function(...) {
  cl <- match.call()
  cl[[1]] <- quote(bayestestR::bayesfactor_rope)
  eval.parent(cl)
}

# Methods for Raw Inputs ------------------------------------------------------------

#' @rdname bayesfactor_parameters
#' @inheritParams p_direction
#' @export
bayesfactor_parameters.data.frame <- function(
  posterior,
  prior = NULL,
  direction = "two-sided",
  null = 0,
  rvar_col = NULL,
  density_method = "logspline",
  ...,
  verbose = TRUE
) {
  # Is posterior an rvar column?
  x_rvar <- .possibly_extract_rvar_col(posterior, rvar_col)
  if (length(x_rvar) > 0L) {
    cl <- match.call()
    cl[[1]] <- bayestestR::bayesfactor_parameters
    cl$posterior <- x_rvar
    cl$rvar_col <- NULL
    if (
      is.character(prior) && length(prior) == 1L && inherits(posterior[[prior]], "rvar")
    ) {
      cl$prior <- posterior[[prior]]
    }
    out <- eval.parent(cl)

    obj_name <- insight::safe_deparse_symbol(substitute(posterior))
    attr(out, "object_name") <- sprintf('%s[["%s"]]', obj_name, rvar_col)

    return(.append_datagrid(out, posterior))
  }

  density_method <- .check_density_method(density_method)

  if (!is.numeric(null) || !length(null) %in% c(1, 2)) {
    insight::format_error(
      "The `null` argument must be either a scalar (for point-null) or a range (for interval-null)."
    )
  }
  null <- sort(null)

  # find direction
  direction <- .get_direction(direction)

  # Check priors
  if (is.null(prior)) {
    prior <- posterior
    if (verbose) {
      insight::format_warning(
        "Prior not specified! Please specify priors (with column order matching 'posterior') to get meaningful results."
      )
    }
  }

  prior <- .normalize_known_priors(prior, colnames(posterior))
  if (
    !.is_known_prior(prior) &&
      verbose &&
      length(null) == 1L &&
      (nrow(posterior) < 4e4 || nrow(prior) < 4e4)
  ) {
    insight::format_warning(
      "Bayes factors might not be precise.",
      "For precise Bayes factors, sampling at least 40,000 posterior samples is recommended."
    )
  }

  sdlogbf <- numeric(ncol(posterior))
  for (par in seq_along(posterior)) {
    sdlogbf[par] <- .logbayesfactor_parameters(
      posterior[[par]],
      prior[[par]],
      direction = direction,
      null = null,
      density_method = density_method,
      ...
    )
  }

  bf_val <- data.frame(
    Parameter = colnames(posterior),
    log_BF = sdlogbf,
    stringsAsFactors = FALSE
  )

  class(bf_val) <- unique(c(
    "bayestestRBF",
    "bayesfactor_parameters",
    "see_bayesfactor_parameters",
    class(bf_val)
  ))

  attr(bf_val, "hypothesis") <- null # don't change the name of this attribute - it is used only internally for "see" and printing
  attr(bf_val, "direction") <- direction
  attr(bf_val, "plot_data") <- .make_BF_plot_data(
    posterior,
    prior,
    direction,
    null,
    density_method = density_method,
    ...
  )

  bf_val
}

#' @rdname bayesfactor_parameters
#' @export
bayesfactor_parameters.numeric <- function(
  posterior,
  prior = NULL,
  direction = "two-sided",
  null = 0,
  density_method = "logspline",
  ...,
  verbose = TRUE
) {
  # nm <- insight::safe_deparse(substitute(posterior))

  if (is.null(prior)) {
    prior <- posterior
    if (verbose) {
      insight::format_warning(
        "Prior not specified! Please specify a prior (in the form 'prior = distribution_normal(1000, 0, 1)') to get meaningful results."
      )
    }
  }
  if (is.numeric(prior) && length(prior) != 1L) {
    prior <- data.frame(X = prior)
  } else if (inherits(prior, "distribution") && length(prior) == 1L) {
    prior <- unname(prior)
  } else if (!.is_prior_density(prior) && !.is_exact_prior_value(prior)) {
    insight::format_error(
      "Prior must be a vector of prior samples, or a known prior density (see ?bayesfactor_parameters)."
    )
  }
  posterior <- data.frame(X = posterior)
  # colnames(posterior) <- colnames(prior) <- nm

  # Get BFs
  sdbf <- bayesfactor_parameters.data.frame(
    posterior = posterior,
    prior = prior,
    direction = direction,
    null = null,
    density_method = density_method,
    verbose = verbose,
    ...
  )
  sdbf$Parameter <- NULL
  sdbf
}


#' @export
bayesfactor_parameters.draws <- function(
  posterior,
  prior = NULL,
  direction = "two-sided",
  null = 0,
  ...,
  verbose = TRUE
) {
  if (inherits(prior, c("draws", "rvar"))) {
    prior <- .posterior_draws_to_df(prior)
  }
  bayesfactor_parameters(
    .posterior_draws_to_df(posterior),
    prior = prior,
    direction = direction,
    null = null,
    verbose = verbose,
    ...
  )
}

#' @export
bayesfactor_parameters.rvar <- bayesfactor_parameters.draws

#' @keywords internal
.logbayesfactor_parameters <- function(
  posterior,
  prior,
  direction = 0,
  null = 0,
  density_method = "logspline",
  ...
) {
  if (is.numeric(prior) && isTRUE(all.equal(posterior, prior))) {
    return(0)
  }

  if (length(null) == 1) {
    relative_loglikelihood <- function(samples) {
      if (is.numeric(samples) && length(samples) == 1) {
        return(log(samples))
      }

      # Other wise we need log(d) and p functions
      f_samples <- .density_model(samples, method = density_method, ...)

      # normalize?

      d_samples <- f_samples$log_d(null)

      if (direction < 0) {
        norm_samples <- f_samples$p(null)
      } else if (direction > 0) {
        norm_samples <- 1 - f_samples$p(null)
      } else {
        norm_samples <- 1
      }

      d_samples - log(norm_samples)
    }
  } else if (length(null) == 2) {
    relative_loglikelihood <- function(samples) {
      if (is.numeric(samples) && length(samples) == 1) {
        return(log(samples))
      }

      f_samples <- .density_model(samples, method = density_method, ...)
      p_max <- f_samples$p(max(null))
      p_min <- f_samples$p(min(null))
      p_samples <- p_max - p_min

      if (direction < 0) {
        norm_samples <- p_min
      } else if (direction > 0) {
        norm_samples <- 1 - p_max
      } else {
        norm_samples <- 1 - p_samples
      }

      log(p_samples) - log(norm_samples)
    }
  }

  relative_loglikelihood(prior) - relative_loglikelihood(posterior)
}

# Methods for supported Bayesian models ------------------------------------------------------------

#' @rdname bayesfactor_parameters
#' @export
bayesfactor_parameters.stanreg <- function(
  posterior,
  prior = NULL,
  direction = "two-sided",
  null = 0,
  effects = "fixed",
  component = "conditional",
  parameters = NULL,
  ...,
  verbose = TRUE
) {
  cleaned_parameters <- .get_cleaned_parameters(posterior, ...)

  samps <- .clean_priors_and_posteriors(
    posterior,
    prior,
    effects = effects,
    component = component,
    parameters = parameters,
    verbose = verbose,
    allow_known_prior = TRUE
  )

  # Get BFs
  temp <- bayesfactor_parameters.data.frame(
    posterior = samps$posterior,
    prior = samps$prior,
    direction = direction,
    null = null,
    verbose = verbose,
    ...
  )

  bf_val <- .prepare_output(temp, cleaned_parameters, inherits(posterior, "stanmvreg"))

  class(bf_val) <- class(temp)
  attr(bf_val, "clean_parameters") <- cleaned_parameters
  # don't change the name of this attribute - it is used only internally for "see" and printing
  attr(bf_val, "hypothesis") <- attr(temp, "hypothesis")
  attr(bf_val, "direction") <- attr(temp, "direction")
  attr(bf_val, "plot_data") <- attr(temp, "plot_data")

  bf_val
}


#' @export
bayesfactor_parameters.brmsfit <- bayesfactor_parameters.stanreg

#' @export
bayesfactor_parameters.CmdStanFit <- bayesfactor_parameters.stanreg

#' @export
bayesfactor_parameters.stanfit <- bayesfactor_parameters.stanreg


#' @export
bayesfactor_parameters.blavaan <- function(
  posterior,
  prior = NULL,
  direction = "two-sided",
  null = 0,
  ...,
  verbose = TRUE
) {
  cleaned_parameters <- insight::clean_parameters(posterior)

  samps <- .clean_priors_and_posteriors(
    posterior,
    prior,
    verbose = verbose,
    allow_known_prior = TRUE
  )

  # Get BFs
  temp <- bayesfactor_parameters.data.frame(
    posterior = samps$posterior,
    prior = samps$prior,
    direction = direction,
    null = null,
    verbose = verbose,
    ...
  )

  bf_val <- .prepare_output(temp, cleaned_parameters)

  class(bf_val) <- class(temp)
  attr(bf_val, "clean_parameters") <- cleaned_parameters
  # don't change the name of this attribute - it is used only internally for "see" and printing
  attr(bf_val, "hypothesis") <- attr(temp, "hypothesis")
  attr(bf_val, "direction") <- attr(temp, "direction")
  attr(bf_val, "plot_data") <- attr(temp, "plot_data")

  bf_val
}


#' @rdname bayesfactor_parameters
#' @param iterations Number of posterior draws for models of class `inla`. The
#'   same number of draws is simulated from the priors.
#' @export
bayesfactor_parameters.inla <- function(
  posterior,
  prior = NULL,
  direction = "two-sided",
  null = 0,
  iterations = 40000,
  ...,
  verbose = TRUE
) {
  samps <- .clean_priors_and_posteriors(
    posterior,
    prior,
    iterations = iterations,
    verbose = verbose,
    allow_known_prior = TRUE
  )

  bayesfactor_parameters.data.frame(
    posterior = samps$posterior,
    prior = samps$prior,
    direction = direction,
    null = null,
    verbose = verbose,
    ...
  )
}


#' @export
bayesfactor_parameters.emmGrid <- function(
  posterior,
  prior = NULL,
  direction = "two-sided",
  null = 0,
  ...,
  verbose = TRUE
) {
  .check_derived_prior(prior)
  samps <- .clean_priors_and_posteriors(
    posterior,
    prior,
    verbose = verbose
  )

  # Get BFs
  out <- bayesfactor_parameters.data.frame(
    posterior = samps$posterior,
    prior = samps$prior,
    direction = direction,
    null = null,
    verbose = verbose,
    ...
  )
  .append_datagrid(out, posterior)
}

#' @export
bayesfactor_parameters.emm_list <- bayesfactor_parameters.emmGrid

#' @export
bayesfactor_parameters.slopes <- bayesfactor_parameters.emmGrid

#' @export
bayesfactor_parameters.predictions <- bayesfactor_parameters.emmGrid

#' @export
bayesfactor_parameters.comparisons <- bayesfactor_parameters.emmGrid


# Bad Methods -------------------------------------------------------------

#' @export
bayesfactor_parameters.bayesfactor_models <- function(...) {
  insight::format_error(
    "Oh no, 'bayesfactor_parameters()' does not know how to deal with multiple models :(",
    "You might want to use 'bayesfactor_inclusion()' here to test specific terms across models."
  )
}

#' @export
bayesfactor_parameters.sim <- function(...) {
  insight::format_error(
    "Bayes factors are based on the shift from a prior to a posterior.",
    "Since simulated draws are not based on any priors, computing Bayes factors does not make sense :(",
    "You might want to try `rope`, `ci`, `pd` or `pmap` for posterior-based inference."
  )
}

#' @export
bayesfactor_parameters.sim.merMod <- bayesfactor_parameters.sim
