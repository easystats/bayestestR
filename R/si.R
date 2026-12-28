#' Compute Support Intervals
#'
#' A support interval contains only the values of the parameter that predict the observed data better
#' than average, by some degree *k*; these are values of the parameter that are associated with an
#' updating factor greater or equal than *k*. From the perspective of the Savage-Dickey Bayes factor, testing
#' against a point null hypothesis for any value within the support interval will yield a Bayes factor smaller
#' than *1/k*.
#' \cr\cr
#' \strong{For more info, see [the Bayes factors vignette](https://easystats.github.io/bayestestR/articles/bayes_factors.html).}
#'
#' @param BF The amount of support required to be included in the support interval.
#' @inheritParams bayesfactor_parameters
#' @inheritParams hdi
#' @inherit hdi seealso
#' @family ci
#'
#' @details This method is used to compute support intervals based on prior and posterior distributions.
#' You can supply known prior densities for supported fitted models using the
#' draw column names or order described in [bayesfactor_parameters()].
#' Support intervals require the full prior density for each parameter.
#' For results from **emmeans** or **marginaleffects**, use prior estimates as
#' described in *Obtaining prior samples*.
#'
#' @section Choosing a value of `BF`:
#' The choice of `BF` (the level of support) depends on what we want our interval
#' to represent:
#'
#' - A `BF` = 1 contains values whose credibility is not decreased by observing the data.
#' - A `BF` > 1 contains values who received more impressive support from the data.
#' - A `BF` < 1 contains values whose credibility has *not* been impressively
#'   decreased by observing the data. Testing against values outside this interval
#'   will produce a Bayes factor larger than 1/`BF` in support of the alternative.
#'   E.g., if an SI (BF = 1/3) excludes 0, the Bayes factor against the point-null
#'   will be larger than 3.
#'
#' @inheritSection bayesfactor_methods Prior and posterior considerations
#'
#' @inheritSection bayesfactor_parameters Obtaining prior samples
#'
#' @note There is also a [`plot()`-method](https://easystats.github.io/see/articles/bayestestR.html) implemented in the \href{https://easystats.github.io/see/}{\pkg{see}-package}.
#'
#' @return
#' A data frame containing the lower and upper bounds of the SI.
#'
#' Note that if the level of requested support is higher than observed in the data, the
#' interval will be `[NA,NA]`.
#'
#' @examplesIf require("logspline")
#' library(bayestestR)
#' posterior <- distribution_normal(1000, mean = .5, sd = .3)
#' si(posterior, prior = "norm", verbose = FALSE)
#'
#' # If the prior density isn't known, we can supply prior samples instead:
#' prior <- distribution_normal(1000, mean = 0, sd = 1)
#' si(posterior, prior = prior, verbose = FALSE)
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
#' si(stan_model, prior = prior_d, parameters = "group", verbose = FALSE)
#'
#' # Or we can samples from the prior (more computationally intensive)
#' # which gives less accurate and less stable results:
#' si(stan_model, verbose = FALSE)
#'
#'
#' # emmGrid objects
#' # ---------------
#' library(emmeans)
#' # (Do not support known priors)
#' group_diff <- pairs(emmeans(stan_model, ~group))
#' group_diff_prior <- pairs(emmeans(unupdate(stan_model), ~group))
#' si(group_diff, prior = group_diff_prior, verbose = FALSE)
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
#' si(brms_model, verbose = FALSE)
#' }
#' @references
#' Wagenmakers, E., Gronau, Q. F., Dablander, F., & Etz, A. (2018, November 22).
#' The Support Interval. \doi{10.31234/osf.io/zwnxb}
#'
#' @export
si <- function(posterior, ...) {
  .check_ci_not_null("si", ...)
  UseMethod("si")
}

#' @rdname si
#' @export
si.numeric <- function(
  posterior,
  prior = NULL,
  BF = 1,
  density_method = "logspline",
  verbose = TRUE,
  ...
) {
  if (is.null(prior)) {
    prior <- posterior
    if (verbose) {
      insight::format_warning(
        "Prior not specified!",
        "Support intervals ('si') can only be computed for Bayesian models with proper priors.",
        "Please specify priors (with column order matching 'posterior')."
      )
    }
  }
  if (is.numeric(prior) && length(prior) != 1L) {
    prior <- data.frame(X = prior)
  } else if (inherits(prior, "distribution") && length(prior) == 1L) {
    prior <- unname(prior)
  }
  posterior <- data.frame(X = posterior)

  # Get SIs
  out <- si.data.frame(
    posterior = posterior,
    prior = prior,
    BF = BF,
    verbose = verbose,
    density_method = density_method,
    ...
  )
  out$Parameter <- NULL
  out
}


#' @rdname si
#' @export
si.stanreg <- function(
  posterior,
  prior = NULL,
  BF = 1,
  verbose = TRUE,
  effects = "fixed",
  component = "location",
  parameters = NULL,
  ...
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

  # Get SIs
  temp <- si.data.frame(
    posterior = samps$posterior,
    prior = samps$prior,
    BF = BF,
    verbose = verbose,
    ...
  )

  out <- .prepare_output(temp, cleaned_parameters, inherits(posterior, "stanmvreg"))

  attr(out, "ci_method") <- "SI"
  attr(out, "object_name") <- insight::safe_deparse_symbol(substitute(posterior))
  class(out) <- class(temp)
  attr(out, "plot_data") <- attr(temp, "plot_data")

  out
}

#' @export
si.brmsfit <- si.stanreg

#' @export
si.blavaan <- si.stanreg


#' @export
si.inla <- function(
  posterior,
  prior = NULL,
  BF = 1,
  iterations = 40000,
  verbose = TRUE,
  ...
) {
  samps <- .clean_priors_and_posteriors(
    posterior,
    prior,
    iterations = iterations,
    verbose = verbose
  )
  out <- si.data.frame(
    posterior = samps$posterior,
    prior = samps$prior,
    BF = BF,
    verbose = verbose,
    ...
  )
  attr(out, "ci_method") <- "SI"
  attr(out, "object_name") <- insight::safe_deparse_symbol(substitute(posterior))
  out
}


#' @export
si.emmGrid <- function(posterior, prior = NULL, BF = 1, verbose = TRUE, ...) {
  .check_derived_prior(prior)
  samps <- .clean_priors_and_posteriors(posterior, prior, verbose = verbose)

  # Get SIs
  out <- si.data.frame(
    posterior = samps$posterior,
    prior = samps$prior,
    BF = BF,
    verbose = verbose,
    ...
  )

  out <- .append_datagrid(out, posterior, long = length(BF) > 1L)
  attr(out, "ci_method") <- "SI"
  attr(out, "object_name") <- insight::safe_deparse_symbol(substitute(posterior))
  out
}

#' @export
si.emm_list <- si.emmGrid

#' @export
si.slopes <- si.emmGrid

#' @export
si.comparisons <- si.emmGrid

#' @export
si.predictions <- si.emmGrid


#' @export
si.stanfit <- function(
  posterior,
  prior = NULL,
  BF = 1,
  verbose = TRUE,
  effects = "fixed",
  ...
) {
  out <- si(
    insight::get_parameters(posterior, effects = effects, verbose = verbose),
    prior = prior,
    BF = BF,
    verbose = verbose,
    ...
  )
  attr(out, "object_name") <- insight::safe_deparse_symbol(substitute(posterior))
  out
}


#' @rdname si
#' @export
si.get_predicted <- function(
  posterior,
  prior = NULL,
  BF = 1,
  use_iterations = FALSE,
  verbose = TRUE,
  ...
) {
  if (isTRUE(use_iterations)) {
    if ("iterations" %in% names(attributes(posterior))) {
      out <- si(
        as.data.frame(t(attributes(posterior)$iterations)),
        prior = prior,
        BF = BF,
        verbose = verbose,
        ...
      )
    } else {
      insight::format_error("No iterations present in the output.")
    }
    attr(out, "object_name") <- insight::safe_deparse_symbol(substitute(posterior))
  } else {
    out <- si(
      insight::get_parameters(posterior),
      prior = prior,
      BF = BF,
      verbose = verbose,
      ...
    )
  }
  out
}


#' @rdname si
#' @inheritParams p_direction
#' @export
si.data.frame <- function(
  posterior,
  prior = NULL,
  BF = 1,
  rvar_col = NULL,
  density_method = "logspline",
  verbose = TRUE,
  ...
) {
  x_rvar <- .possibly_extract_rvar_col(posterior, rvar_col)
  if (length(x_rvar) > 0L) {
    cl <- match.call()
    cl[[1]] <- bayestestR::si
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

    return(.append_datagrid(out, posterior, long = length(BF) > 1L))
  }

  if (is.null(prior)) {
    prior <- posterior
    insight::format_warning(
      "Prior not specified!",
      "Support intervals ('si') can only be computed for Bayesian models with proper priors.",
      "Please specify priors (with column order matching 'posterior')."
    )
  }

  prior <- .normalize_known_priors(prior, colnames(posterior), allow_exact = FALSE)
  density_method <- .check_density_method(density_method)
  if (
    verbose && (nrow(posterior) < 4e4 || (!.is_known_prior(prior) && nrow(prior) < 4e4))
  ) {
    insight::format_warning(
      "Support intervals might not be precise.",
      "For precise support intervals, sampling at least 40,000 posterior samples is recommended."
    )
  }

  out <- lapply(BF, function(BFi) {
    .si.data.frame(
      posterior,
      prior,
      BFi,
      verbose = verbose,
      density_method = density_method,
      ...
    )
  })
  out <- do.call(rbind, out)

  attr(out, "ci_method") <- "SI"
  attr(out, "ci") <- BF
  attr(out, "plot_data") <- .make_BF_plot_data(
    posterior,
    prior,
    0,
    0,
    density_method = density_method,
    ...
  )$plot_data
  class(out) <- unique(c(
    "bayestestR_si",
    "see_si",
    "bayestestR_ci",
    "see_ci",
    class(out)
  ))

  out
}


#' @export
si.draws <- function(posterior, prior = NULL, BF = 1, verbose = TRUE, ...) {
  if (inherits(prior, c("draws", "rvar"))) {
    prior <- .posterior_draws_to_df(prior)
  }
  si(
    .posterior_draws_to_df(posterior),
    prior = prior,
    BF = BF,
    verbose = verbose,
    ...
  )
}

#' @export
si.rvar <- si.draws


# Helper ------------------------------------------------------------------

.si.data.frame <- function(posterior, prior, BF, verbose = TRUE, ...) {
  sis <- matrix(NA, nrow = ncol(posterior), ncol = 2)
  for (par in seq_along(posterior)) {
    sis[par, ] <- .si(posterior[[par]], prior[[par]], BF = BF, verbose = verbose, ...)
  }

  data.frame(
    Parameter = colnames(posterior),
    CI = BF,
    CI_low = sis[, 1],
    CI_high = sis[, 2],
    stringsAsFactors = FALSE
  )
}


#' @keywords internal
.si <- function(
  posterior,
  prior,
  BF = 1,
  extend_scale = 0.05,
  precision = 2^8,
  density_method = "logspline",
  verbose = TRUE,
  ...
) {
  if (is.numeric(prior) && isTRUE(all.equal(prior, posterior))) {
    return(c(NA, NA))
  }

  x <- if (is.numeric(prior)) c(prior, posterior) else posterior
  x_range <- range(x)
  x_rangex <- stats::median(x) + 7 * stats::mad(x) * c(-1, 1)
  x_range <- c(
    max(c(x_range[1], x_rangex[1])),
    min(c(x_range[2], x_rangex[2]))
  )

  extension_scale <- diff(x_range) * extend_scale
  x_range <- x_range + c(-1, 1) * extension_scale

  x_axis <- seq(x_range[1], x_range[2], length.out = precision)

  f_prior <- .density_model(prior, method = density_method, ...)
  f_posterior <- .density_model(posterior, method = density_method, ...)
  d_prior <- f_prior$log_d(x_axis)
  d_posterior <- f_posterior$log_d(x_axis)

  relative_d <- d_posterior - d_prior

  crit <- is.finite(d_prior) & relative_d >= log(BF)

  cp <- rle(stats::na.omit(crit))
  if (length(cp$lengths) > 3 && verbose) {
    insight::format_warning("More than 1 SI detected. Plot the result to investigate.")
  }

  x_supported <- stats::na.omit(x_axis[crit])
  if (length(x_supported) < 2) {
    return(c(NA, NA))
  }

  range(x_supported)
}
