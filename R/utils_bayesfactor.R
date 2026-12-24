# clean priors and posteriors ---------------------------------------------

#' @keywords internal
.clean_priors_and_posteriors <- function(posterior, prior, ...) {
  UseMethod(".clean_priors_and_posteriors")
}

#' @keywords internal
.clean_priors_and_posteriors.stanreg <- function(
  posterior,
  prior,
  verbose = TRUE,
  ...,
  joint_prior = FALSE,
  allow_known_prior = FALSE
) {
  if (allow_known_prior && !joint_prior && .is_known_prior_input(prior)) {
    return(list(posterior = insight::get_parameters(posterior, ...), prior = prior))
  }

  # Get Priors
  if (is.null(prior)) {
    prior <- posterior
  }

  prior <- try(unupdate(prior, verbose = verbose), silent = TRUE)
  if (methods::is(prior, "try-error")) {
    if (grepl("flat priors", prior, fixed = TRUE)) {
      prior <- paste0(
        prior,
        "Could not therefore compute Bayes factors, as these inform about ",
        "the relative likelihood of two 'hypotheses', and flat priors provide no ",
        "likelihood.\n",
        "See '?bayesfactor_parameters' for more information.\n"
      )
    }
    insight::format_error(prior)
  }

  prior <- insight::get_parameters(prior, ...)
  posterior <- insight::get_parameters(posterior, ...)

  list(
    posterior = posterior,
    prior = prior
  )
}

#' @keywords internal
.clean_priors_and_posteriors.brmsfit <- function(
  posterior,
  prior,
  verbose = TRUE,
  ...,
  joint_prior = FALSE,
  allow_known_prior = FALSE
) {
  if (is.null(prior) && !joint_prior) {
    if (!"prior_draws" %in% getNamespaceExports("brms")) {
      return(NULL)
    }
    model <- posterior
    posterior <- insight::get_parameters(model, ...)
    pars <- colnames(posterior)
    pars <- pars[!grepl("^b_.*Intercept($|\\[)", pars)]

    prior <- tryCatch(
      brms::prior_draws(model, variable = pars),
      error = function(e) NULL
    )

    # `prior_draws()` returns no columns if the model stores no matching draws
    if (!is.null(prior) && ncol(prior) > 0L) {
      if (ncol(prior) != ncol(posterior)) {
        i <- intersect(colnames(posterior), colnames(prior))
        i_missing <- setdiff(colnames(posterior), colnames(prior))
        prior <- prior[, i, drop = FALSE]
        posterior <- posterior[, i, drop = FALSE]
        if (length(i_missing) == 1) {
          msg <- sprintf("(%s)", i_missing)
        } else {
          msg <- sprintf("(e.g., %s)", i_missing[1])
        }

        if (verbose) {
          insight::format_warning(
            sprintf("Not all posterior draws were matched by prior draws %s. ", msg),
            "Please provide a prior model or prior draws explicitly."
          )
        }
      }

      return(list(posterior = posterior, prior = prior))
    }

    # sample from the prior-only model instead
    posterior <- model
    prior <- NULL
  }

  .clean_priors_and_posteriors.stanreg(
    posterior,
    prior,
    verbose = verbose,
    ...,
    joint_prior = joint_prior,
    allow_known_prior = allow_known_prior
  )
}


#' @keywords internal
.clean_priors_and_posteriors.inla <- function(
  posterior,
  prior,
  iterations = 40000,
  verbose = TRUE,
  ...
) {
  posterior_draws <- insight::get_parameters(
    posterior,
    iterations = iterations,
    verbose = FALSE
  )

  # prior draws can be provided by the user
  if (!is.null(prior) && !inherits(prior, "inla")) {
    return(list(posterior = posterior_draws, prior = prior))
  }

  # priors of the model, or of a second `inla` model
  prior_model <- prior
  if (is.null(prior_model)) {
    prior_model <- posterior
  }
  priors <- insight::get_priors(prior_model, verbose = FALSE)
  # flat priors are improper and give no prior density
  flat <- is.na(priors$Scale) | priors$Distribution == "uniform"
  if (all(flat)) {
    insight::format_error(
      "All parameters have flat (improper) priors.",
      paste(
        "Bayes factors inform about the relative likelihood of two 'hypotheses',",
        "and flat priors provide no likelihood.",
        "Set proper priors with `control.fixed` in `INLA::inla()`."
      )
    )
  }
  if (any(flat) && verbose) {
    insight::format_alert(
      paste0(
        "Dropped parameters with flat (improper) priors: ",
        toString(priors$Parameter[flat]),
        ". Bayes factors are not defined for them."
      ),
      "Set proper priors with `control.fixed` in `INLA::inla()` to include them."
    )
  }
  priors <- priors[!flat, , drop = FALSE]

  prior_draws <- .simulate_prior(priors, n = nrow(posterior_draws), verbose = verbose)
  posterior_draws <- posterior_draws[, priors$Parameter, drop = FALSE]

  list(posterior = posterior_draws, prior = prior_draws[priors$Parameter])
}


#' @keywords internal
.clean_priors_and_posteriors.blavaan <- function(posterior, prior, verbose = TRUE, ..., allow_known_prior = FALSE) {
  if (allow_known_prior && .is_known_prior_input(prior)) {
    return(list(posterior = insight::get_parameters(posterior), prior = prior))
  }

  # Get Priors
  if (is.null(prior)) {
    prior <- posterior
  }

  prior <- unupdate(prior, verbose = verbose)

  prior <- insight::get_parameters(prior)
  posterior <- insight::get_parameters(posterior)

  list(
    posterior = posterior,
    prior = prior
  )
}


#' @keywords internal
.clean_priors_and_posteriors.emmGrid <- function(posterior, prior, verbose = TRUE, ...) {
  insight::check_if_installed("emmeans")

  if (is.null(prior)) {
    prior <- posterior
    if (verbose) {
      insight::format_warning(
        "Prior not specified! Please provide the original model to get meaningful results."
      )
    }
  }

  if (!inherits(prior, "emmGrid")) {
    # then is it a model
    on.exit(
      insight::format_error(paste0(
        "Unable to reconstruct prior estimates.\n",
        "Perhaps the emmGrid object has been transformed or regrid()-ed?\n",
        "See function details.\n\n",
        "Instead, you can reestimate the emmGrid with a prior model, Try:\n",
        "\tprior_model <- unupdate(mode)\n",
        "\tprior_emmgrid <- emmeans(prior_model, ...) # pass this as the 'prior' argument."
      ))
    )

    if (inherits(prior, "brmsfit")) {
      insight::format_error("Cannot rebuild prior emmGrid from a brmsfit model.")
    }

    prior <- try(unupdate(prior, verbose = verbose), silent = TRUE)
    if (inherits(prior, "try-error")) {
      on.exit() # undo general error message
      if (grepl("flat priors", prior, fixed = TRUE)) {
        prior <- paste0(
          prior,
          "Could not therefore compute Bayes factors, as these inform about ",
          "the relative likelihood of two 'hypotheses', and flat priors provide no ",
          "likelihood.\n",
          "See '?bayesfactor_parameters' for more information.\n"
        )
      }
      insight::format_error(prior)
    }

    prior <- suppressWarnings(emmeans::ref_grid(prior))
    prior <- prior@post.beta

    if (!isTRUE(all.equal(colnames(prior), colnames(posterior@post.beta)))) {
      insight::format_error("post.beta and prior.beta are non-conformable arguments.")
    }
    prior <- stats::update(posterior, post.beta = prior)
    on.exit() # undo general error message
  }

  prior <- insight::get_parameters(prior)
  posterior <- insight::get_parameters(posterior)

  list(
    posterior = posterior,
    prior = prior
  )
}

.clean_priors_and_posteriors.emm_list <- function(posterior, prior, verbose = TRUE, ...) {
  if (is.null(prior)) {
    prior <- posterior
    if (verbose) {
      insight::format_warning(
        "Prior not specified! Please provide the original model to get meaningful results."
      )
    }
  }

  if (!inherits(prior, "emm_list")) {
    # prior is a model

    if (inherits(prior, "brmsfit")) {
      insight::format_error("Cannot rebuild prior emm_list from a brmsfit model.")
    }

    prior <- try(unupdate(prior, verbose = verbose), silent = TRUE)
    if (inherits(prior, "try-error")) {
      if (grepl("flat priors", prior, fixed = TRUE)) {
        prior <- paste0(
          prior,
          "Could not therefore compute Bayes factors, as these inform about ",
          "the relative likelihood of two 'hypotheses', and flat priors provide no ",
          "likelihood.\n",
          "See '?bayesfactor_parameters' for more information.\n"
        )
      }
      insight::format_error(prior)
    }
  }
  # prior is now a model, or emm_list

  # is it a model?
  pass_em <- inherits(prior, "emm_list")

  res <- lapply(seq_along(posterior), function(i) {
    .clean_priors_and_posteriors.emmGrid(
      posterior[[i]],
      prior = if (pass_em) prior[[i]] else prior,
      verbose = verbose
    )
  })

  posterior <- do.call("cbind", lapply(res, "[[", "posterior"))
  prior <- do.call("cbind", lapply(res, "[[", "prior"))

  list(
    posterior = posterior,
    prior = prior
  )
}

.clean_priors_and_posteriors.slopes <- function(posterior, prior, verbose = TRUE, ...) {
  if (is.null(prior)) {
    prior <- posterior
    if (verbose) {
      insight::format_warning(
        "Prior not specified! Please provide the original model to get meaningful results."
      )
    }
  }

  posterior <- .get_marginaleffects_draws(posterior)
  prior <- .get_marginaleffects_draws(prior)

  list(
    posterior = posterior,
    prior = prior
  )
}

.clean_priors_and_posteriors.predictions <- .clean_priors_and_posteriors.slopes

.clean_priors_and_posteriors.comparisons <- .clean_priors_and_posteriors.slopes

.clean_priors_and_posteriors.stanfit <- function(posterior, prior, verbose = TRUE, ..., allow_known_prior = FALSE) {
  if (allow_known_prior && .is_known_prior_input(prior)) {
    return(list(posterior = insight::get_parameters(posterior, ...), prior = prior))
  }

  posterior <- insight::get_parameters(posterior)

  # Get Priors
  if (!is.null(prior)) {
    prior <- insight::get_parameters(prior)
  }

  list(
    posterior = posterior,
    prior = prior
  )
}

.clean_priors_and_posteriors.CmdStanFit <- .clean_priors_and_posteriors.stanfit


# BMA ---------------------------------------------------------------------

#' @keywords internal
.get_model_table <- function(BFGrid, priorOdds = NULL, add_effects_table = TRUE, ...) {
  denominator <- attr(BFGrid, "denominator")
  BFGrid <- rbind(BFGrid[denominator, ], BFGrid[-denominator, ])
  attr(BFGrid, "denominator") <- 1

  # This looks like it does nothing, but this is needed to prevent Inf in large BFs.
  # Small BFs are better than large BFs
  BFGrid <- stats::update(BFGrid, reference = "top")

  # Prior and post odds
  Modelnames <- BFGrid$Model
  if (is.null(priorOdds)) {
    priorOdds <- rep(1, length(Modelnames) - 1)
  }
  priorOdds <- c(1, priorOdds)

  prior_logodds <- log(priorOdds)
  posterior_logodds <- prior_logodds + BFGrid$log_BF

  # norm
  prior_logodds <- prior_logodds - log(sum(exp(prior_logodds)))
  posterior_logodds <- posterior_logodds - log(sum(exp(posterior_logodds)))

  df.model <- data.frame(
    Modelnames,
    priorProbs = exp(prior_logodds),
    postProbs = exp(posterior_logodds),
    stringsAsFactors = FALSE
  )

  # add effects table
  if (add_effects_table) {
    for (m in seq_len(nrow(df.model))) {
      tmp_terms <- .make_terms(df.model$Modelnames[m])
      if (length(tmp_terms) > 0) {
        missing_terms <- !tmp_terms %in% colnames(df.model)
        if (any(missing_terms)) {
          df.model[, tmp_terms[missing_terms]] <- NA
        }
        df.model[m, tmp_terms] <- TRUE
      }
    }
  }

  df.model[is.na(df.model)] <- FALSE

  df.model
}

#' @keywords internal
.make_terms <- function(formula) {
  sort_interactions <- function(x) {
    if (grepl(":", x, fixed = TRUE)) {
      effs <- unlist(strsplit(x, ":", fixed = TRUE))
      x <- paste0(sort(effs), collapse = ":")
    }
    x
  }
  formula.f <- stats::as.formula(paste0("~", formula))
  all.terms <- attr(stats::terms(formula.f), "term.labels")

  # Fixed
  fix_trms <- all.terms[!grepl("|", all.terms, fixed = TRUE)] # no random
  if (length(fix_trms) > 0) {
    fix_trms <- sapply(fix_trms, sort_interactions)
  }

  # Random
  random_parts <- paste0(grep("|", all.terms, fixed = TRUE, value = TRUE)) # only random
  if (length(random_parts) == 0) {
    return(fix_trms)
  }
  random_units <- sub("^.+\\|\\s+", "", random_parts)
  tmp_random <- lapply(
    sub("\\|.+$", "", random_parts),
    function(x) stats::as.formula(paste0("~", x))
  )

  rand_trms <- vector("list", length(random_parts))

  for (i in seq_along(random_parts)) {
    tmp_trms <- attr(stats::terms.formula(tmp_random[[i]]), "term.labels")
    tmp_trms <- sapply(tmp_trms, sort_interactions)

    if (
      !any(
        unlist(strsplit(as.character(tmp_random[[i]])[[2]], " + ", fixed = TRUE)) == "0"
      )
    ) {
      tmp_trms <- c("1", tmp_trms)
    }

    rand_trms[[i]] <- paste0(tmp_trms, ":", random_units[[i]])
  }

  c(fix_trms, unlist(rand_trms))
}

# make_BF_plot_data -------------------------------------------------------

#' @keywords internal
.make_BF_plot_data <- function(
  posterior,
  prior,
  direction,
  null,
  extend_scale = 0.05,
  precision = 2^8,
  density_method = "logspline",
  ...
) {
  known_prior <- .is_known_prior(prior)
  if (known_prior && any(vapply(prior, .is_exact_prior_value, logical(1)))) {
    # A density or probability at one point cannot be plotted as a curve.
    return(NULL)
  }

  estimate_samples_density <- function(samples) {
    nm <- insight::safe_deparse_symbol(substitute(samples))
    samples <- utils::stack(samples)
    samples <- split(samples, samples$ind)

    ranges <- list()
    samples <- lapply(samples, function(data) {
      # 1. estimate density
      x <- data$values
      model <- .density_model(x, method = density_method, ...)
      ranges[[as.character(data$ind[1])]] <<- .plot_range(x, null)
      .density_points(model, ranges[[as.character(data$ind[1])]], data$ind[1])
    })
    attr(samples, "ranges") <- ranges
    .organize_density_points(samples, nm)
  }

  .plot_range <- function(x, null) {
    x_range <- range(x)
    x_rangex <- stats::median(x) + 7 * stats::mad(x) * c(-1, 1)
    x_range <- c(
      max(c(x_range[1], x_rangex[1])),
      min(c(x_range[2], x_rangex[2]))
    )
    range(c(x_range, null)[!is.infinite(c(x_range, null))])
  }

  .density_points <- function(model, x_range, ind) {
    extension_scale <- diff(x_range) * extend_scale
    x_range <- x_range + c(-1, 1) * extension_scale

    x_axis <- seq(x_range[1], x_range[2], length.out = precision)
    y <- exp(model$log_d(x_axis))
    d_points <- data.frame(x = x_axis, y = y)

    # 2. estimate points
    d_null <- stats::approx(d_points$x, d_points$y, xout = null)
    d_null$y[is.na(d_null$y)] <- 0

    # 3. direction?
    if (direction > 0) {
      d_points <- d_points[d_points$x >= min(null), , drop = FALSE]
      if (is.infinite(min(null))) {
        norm_factor <- 1
      } else {
        norm_factor <- 1 - model$p(min(null))
      }
      d_points$y <- d_points$y / norm_factor
      d_null$y <- d_null$y / norm_factor
    } else if (direction < 0) {
      d_points <- d_points[d_points$x <= max(null), , drop = FALSE]
      if (is.infinite(max(null))) {
        norm_factor <- 1
      } else {
        norm_factor <- model$p(max(null))
      }
      d_points$y <- d_points$y / norm_factor
      d_null$y <- d_null$y / norm_factor
    }

    d_points$ind <- d_null$ind <- ind
    list(d_points, d_null)
  }

  .organize_density_points <- function(samples, nm) {
    ranges <- attr(samples, "ranges")
    # 4a. organize
    point0 <- lapply(samples, function(.) as.data.frame(.[[2]]))
    point0 <- do.call("rbind", point0)

    samplesX <- lapply(samples, function(.) .[[1]])
    samplesX <- do.call("rbind", samplesX)

    samplesX$Distribution <- point0$Distribution <- nm
    rownames(samplesX) <- rownames(point0) <- NULL

    out <- list(samplesX, point0)
    attr(out, "ranges") <- ranges
    out
  }

  # known priors are drawn over the range of the posterior
  estimate_known_density <- function(known, ranges) {
    samples <- Map(
      function(k, nm, rng) {
        .density_points(.density_model(k), rng, factor(nm, levels = nm))
      },
      known[names(ranges)],
      names(ranges),
      ranges
    )
    names(samples) <- names(ranges)
    .organize_density_points(samples, "prior")
  }

  # 4b. orgenize
  posterior <- estimate_samples_density(posterior)
  if (known_prior) {
    prior <- estimate_known_density(prior, attr(posterior, "ranges"))
  } else {
    prior <- estimate_samples_density(prior)
  }

  list(
    plot_data = rbind(posterior[[1]], prior[[1]]),
    d_points = rbind(posterior[[2]], prior[[2]])
  )
}

# density models ----------------------------------------------------------

# A "density model" is a list with the log density `log_d(x)` and the
# cumulative distribution function `p(q)` of one parameter. It is built from
# samples (logspline or kernel estimate) or from a known distribution.

.is_prior_density <- function(x) {
  is.function(x) || ((is.character(x) || inherits(x, "distribution")) && length(x) == 1L)
}

.is_exact_prior_value <- function(x) {
  is.numeric(x) && length(x) == 1L
}

.is_known_prior <- function(x) {
  is.list(x) &&
    !is.data.frame(x) &&
    all(vapply(
      x,
      function(value) .is_prior_density(value) || .is_exact_prior_value(value),
      logical(1)
    ))
}

.is_known_prior_input <- function(x) {
  inherits(x, "distribution") || .is_prior_density(x) || .is_exact_prior_value(x) || .is_known_prior(x)
}

.check_derived_prior <- function(prior) {
  if (.is_known_prior_input(prior)) {
    insight::format_error(
      "Known marginal priors require fitted models or posterior draws.",
      "See ?bayesfactor_parameters for prior inputs for emmeans and marginaleffects results."
    )
  }
}

.normalize_known_priors <- function(prior, parameters, allow_exact = TRUE) {
  if (is.matrix(prior)) {
    prior <- as.data.frame(prior)
  }
  if (is.data.frame(prior)) {
    return(prior)
  }
  if (inherits(prior, "distribution")) {
    prior <- stats::setNames(
      lapply(seq_along(prior), function(i) prior[[i]]),
      names(prior)
    )
  } else if (.is_prior_density(prior) || .is_exact_prior_value(prior)) {
    prior <- list(prior)
  }

  if (!.is_known_prior(prior)) {
    insight::format_error("Supply a data frame of prior draws or supported known priors.")
  }
  if (length(prior) != length(parameters)) {
    insight::format_error(
      "The list of known priors must have one element per parameter of `posterior`."
    )
  }
  if (!allow_exact && any(vapply(prior, .is_exact_prior_value, logical(1)))) {
    insight::format_error(
      "Support intervals require prior draws or a known density for each parameter.",
      "An exact numeric density or probability is insufficient."
    )
  }

  prior_names <- names(prior)
  if (!is.null(prior_names)) {
    if (anyDuplicated(prior_names) || !setequal(prior_names, parameters)) {
      insight::format_error(
        "Names of known priors must match the columns of `posterior` exactly."
      )
    }
    prior <- prior[parameters]
  }
  names(prior) <- parameters
  prior
}

.density_model <- function(x, method = "logspline", ...) {
  if (inherits(x, "distribution")) {
    insight::check_if_installed("distributional")
    return(list(
      log_d = function(q) stats::density(x, q, log = TRUE)[[1L]],
      p = function(q) distributional::cdf(x, q)[[1L]]
    ))
  }

  # Given function name
  if (is.character(x)) {
    d_fun <- match.fun(paste0("d", x))
    p_fun <- match.fun(paste0("p", x))

    return(list(
      log_d = function(q) d_fun(q, log = TRUE),
      p = p_fun
    ))
  }

  # Given function
  if (is.function(x)) {
    accepts_log <- any(c("log", "...") %in% names(formals(x)))
    d_fun <- if (accepts_log) function(q) x(q, log = FALSE) else x
    p_fun <- function(q) {
      if (is.infinite(q)) {
        return(as.numeric(q > 0))
      }

      stats::integrate(d_fun, lower = -Inf, upper = q)[["value"]]
    }

    return(list(
      log_d = if (accepts_log) function(q) x(q, log = TRUE) else function(q) log(x(q)),
      p = p_fun
    ))
  }

  # Else we need to estimate the density from samples...

  # ... using logspline density estimation
  if (method == "logspline") {
    f_x <- .dens_logspline(x, ...)

    return(list(
      log_d = function(q) logspline::dlogspline(q, f_x, log = TRUE),
      p = function(q) {
        if (is.infinite(q)) as.numeric(q > 0) else logspline::plogspline(q, f_x)
      }
    ))
  }

  # ... or using kernel density estimation. The Gaussian kernels are summed at the
  # requested values, because the grid of `stats::density()` is too coarse for
  # draws with heavy tails, such as draws from Cauchy priors.
  bw <- stats::bw.nrd0(x)
  mean_kernel <- function(q, kernel) {
    vapply(q, function(i) mean(kernel(i, mean = x, sd = bw)), numeric(1))
  }
  list(
    log_d = function(q) log(mean_kernel(q, stats::dnorm)),
    p = function(q) mean_kernel(q, stats::pnorm)
  )
}

#' @keywords internal
.dens_logspline <- function(x, ...) {
  insight::check_if_installed("logspline")

  in_args <- list(...)
  # arg_names <- names(formals(logspline::logspline, envir = parent.frame()))
  arg_names <- names(formals(logspline::logspline))
  in_args <- in_args[names(in_args) %in% arg_names]
  in_args <- c(list(x = x), in_args)
  suppressWarnings(do.call(logspline::logspline, in_args))
}

#' @keywords internal
.check_density_method <- function(method = c("logspline", "kernel")) {
  method <- match.arg(method)
  if (method == "logspline") {
    insight::check_if_installed(
      "logspline",
      minimum_version = "2.1.21",
      reason = "for density estimation; Install it or use `density_method = 'kernel'` instead"
    )
  }
  method
}
