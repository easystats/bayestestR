#' @title Find Default Equivalence (ROPE) Region Bounds
#'
#' @description This function attempts at automatically finding suitable "default"
#'   values for the Region Of Practical Equivalence (ROPE).
#'
#' @details _Kruschke (2018)_ suggests that the region of practical equivalence
#' could be set, by default, to a range from `-0.1` to `0.1` of a standardized
#' parameter (negligible effect size according to _Cohen, 1988_).
#'
#' - For **linear models (lm)**, this can be generalised to
#'   \ifelse{html}{\out{-0.1 * SD<sub>y</sub>, 0.1 * SD<sub>y</sub>}}{\eqn{[-0.1*SD_{y}, 0.1*SD_{y}]}}.
#'   This is the marginal standard deviation of the response. With
#'   `method = "conditional"`, the residual standard deviation `sigma(model)` is
#'   used instead, which is the conditional standard deviation that the logistic
#'   default (below) corresponds to.
#'
#' - For **logistic models**, the parameters expressed in log odds ratio can be
#'   converted to standardized difference through the formula
#'   \ifelse{html}{\out{&pi;/&radic;(3)}}{\eqn{\pi/\sqrt{3}}}, resulting in a
#'   range of `-0.18` to `0.18`.
#'
#' - For other models with **binary outcome**, it is strongly recommended to
#'   manually specify the rope argument. Currently, the same default is applied
#'   that for logistic models.
#'
#' - For models from **count data**, the residual variance is used. This is a
#'   rather experimental threshold and is probably often similar to `-0.1, 0.1`,
#'   but should be used with care!
#'
#' - For **t-tests**, the standard deviation of the response is used, similarly
#'   to linear models (see above).
#'
#' - For **correlations**, `-0.05, 0.05` is used, i.e., half the value of a
#'   negligible correlation as suggested by Cohen's (1988) rules of thumb.
#'
#' - For all other models, `-0.1, 0.1` is used to determine the ROPE limits,
#'   but it is strongly advised to specify it manually.
#'
#' @param x A `stanreg`, `brmsfit` or `BFBayesFactor` object, or a frequentist
#' regression model.
#' @param method Only used for models with an identity link, such as linear
#'   models. `"default"` and `"marginal"` use the standard deviation of the
#'   response, `0.1 * SD(y)`. `"conditional"` uses the residual standard
#'   deviation, `0.1 * sigma(model)`. For all other models, `method` has no
#'   effect. See
#'   [this discussion](https://github.com/easystats/bayestestR/issues/364).
#' @param verbose Toggle warnings.
#' @inheritParams rope
#'
#' @examplesIf require("rstanarm") && require("brms") && require("BayesFactor")
#' \donttest{
#' model <- suppressWarnings(rstanarm::stan_glm(
#'   mpg ~ wt + gear,
#'   data = mtcars,
#'   chains = 2,
#'   iter = 200,
#'   refresh = 0
#' ))
#' rope_range(model)
#' rope_range(model, method = "conditional")
#'
#' model <- suppressWarnings(
#'   rstanarm::stan_glm(vs ~ mpg, data = mtcars, family = "binomial", refresh = 0)
#' )
#' rope_range(model)
#'
#' model <- brms::brm(mpg ~ wt + cyl, data = mtcars)
#' rope_range(model)
#'
#' model <- BayesFactor::ttestBF(mtcars[mtcars$vs == 1, "mpg"], mtcars[mtcars$vs == 0, "mpg"])
#' rope_range(model)
#'
#' model <- lmBF(mpg ~ vs, data = mtcars)
#' rope_range(model)
#' }
#'
#' @references Kruschke, J. K. (2018). Rejecting or accepting parameter values
#'   in Bayesian estimation. Advances in Methods and Practices in Psychological
#'   Science, 1(2), 270-280. \doi{10.1177/2515245918771304}.
#'
#' @export
rope_range <- function(x, ...) {
  UseMethod("rope_range")
}


#' @rdname rope_range
#' @export
rope_range.default <- function(x, method = "default", verbose = TRUE, ...) {
  method <- match.arg(method, c("default", "marginal", "conditional"))

  # sanity check - if no model found, return default
  if (is.null(x)) {
    return(c(-0.1, 0.1))
  }

  response <- .response_on_model_scale(x, insight::get_response(x, source = "mf"))
  response_transform <- insight::find_transformation(x)
  information <- insight::model_info(x, verbose = FALSE)

  if (insight::is_multivariate(x)) {
    sigmas <- list(NULL)
    if (method == "conditional") {
      sigmas <- lapply(names(information), function(i) .sigma_of_response(x, i))
    }
    ret <- Map(
      function(i, j, s) .rope_range(x, i, j, response_transform, verbose, method, sigma = s),
      information,
      response,
      sigmas
    )
  } else {
    ret <- .rope_range(x, information, response, response_transform, verbose, method)
  }
  ret
}


#' @export
rope_range.parameters_model <- function(x, method = "default", verbose = TRUE, ...) {
  model <- .retrieve_model(x)
  rope_range.default(x = model, method = method, verbose = verbose, ...)
}


#' @export
rope_range.data.frame <- function(x, verbose = TRUE, ...) {
  # to avoid errors with "get_response()" in the default method
  c(-0.1, 0.1)
}


# Exceptions --------------------------------------------------------------

#' @export
rope_range.mlm <- function(x, method = "default", verbose = TRUE, ...) {
  response <- insight::get_response(x, source = "mf")
  information <- insight::model_info(x, verbose = FALSE)

  # residual SDs of each response
  sigmas <- vapply(summary(x), function(i) i$sigma, numeric(1))
  lapply(seq_along(response), function(i) {
    .rope_range(
      x,
      information,
      response[[i]],
      response_transform = NULL,
      verbose,
      method,
      sigma = sigmas[i]
    )
  })
}


# helper ------------------

# residual SD of one response of a multivariate rstanarm model, or posterior
# mean of it for a multivariate brms model. brms drops "." and "_" from response
# names in variable names.
.sigma_of_response <- function(x, response) {
  if (inherits(x, "stanmvreg")) {
    return(stats::sigma(x)[[response]])
  }
  if (!inherits(x, "brmsfit")) {
    return(NULL)
  }
  draws <- .safe(as.data.frame(x, variable = paste0("sigma_", gsub("[._]", "", response))))
  if (is.null(draws) || !ncol(draws)) {
    return(NULL)
  }
  mean(draws[[1]])
}

# get the response on the scale it enters the model, i.e. with functions in the
# formula applied (like `scale(y)` or `sqrt(y)`), so that the SD of the response
# matches the scale of the parameters, see
# https://github.com/easystats/bayestestR/issues/710
.response_on_model_scale <- function(x, response) {
  model_terms <- .safe(insight::find_terms(x, verbose = FALSE))
  if (is.null(model_terms)) {
    return(response)
  }
  model_frame <- .safe(stats::model.frame(x))

  if (insight::is_multivariate(x)) {
    if (!all(vapply(model_terms, is.list, logical(1)))) {
      return(response)
    }
    # one response per model formula, so that the responses match the model
    # information, also when there are brms addition terms like `resp_weights()`
    lapply(model_terms, function(i) {
      out <- .response_term_values(x, i$response[1], model_frame)
      # else, e.g. for ordinal responses, use the response as it is
      if (is.null(out) && is.data.frame(response)) {
        out <- response[[insight::clean_names(i$response[1])]]
      }
      out
    })
  } else {
    out <- .response_term_values(x, model_terms$response[1], model_frame)
    if (is.null(out)) response else out
  }
}


.response_term_values <- function(x, response_term, model_frame) {
  if (!is.null(model_frame) && response_term %in% colnames(model_frame)) {
    # the model frame has a column for the response as used in the model
    out <- model_frame[[response_term]]
  } else {
    # else, apply the functions from the formula to the original data
    model_data <- .safe(insight::get_data(x, source = "environment", verbose = FALSE))
    if (is.null(model_data)) {
      return(NULL)
    }
    # look up functions in the formula's environment, so that user-defined
    # functions like `f(y)` are found
    model_formula <- .safe(insight::find_formula(x, verbose = FALSE))
    if (insight::is_multivariate(x)) {
      model_formula <- model_formula[[1]]
    }
    formula_env <- .safe(environment(model_formula$conditional))
    if (!is.environment(formula_env)) {
      formula_env <- baseenv()
    }
    out <- .safe(eval(str2lang(response_term), envir = model_data, enclos = formula_env))
  }
  # only use single numeric responses, e.g. not `cbind()` for binomial models
  if (is.numeric(out) && NCOL(out) == 1) {
    as.vector(out)
  } else {
    NULL
  }
}


.rope_range <- function(
  x,
  information = NULL,
  response = NULL,
  response_transform = NULL,
  verbose = TRUE,
  method = "default",
  sigma = NULL
) {
  negligible_value <- tryCatch(
    if (
      !is.null(response_transform) && all(grepl("log", response_transform, fixed = TRUE))
    ) {
      # for log-transform, we assume that a 1% change represents the ROPE adequately
      # see https://github.com/easystats/bayestestR/issues/487
      0.01
    } else if (information$is_linear && information$link_function == "log") {
      # for log-transform, we assume that a 1% change represents the ROPE adequately
      # see https://github.com/easystats/bayestestR/issues/487
      0.01
    } else if (information$family == "lognormal") {
      # for log-transform, we assume that a 1% change represents the ROPE adequately
      # see https://github.com/easystats/bayestestR/issues/487
      0.01
    } else if (!is.null(response) && information$link_function == "identity") {
      # Linear Models
      if (method == "conditional") {
        # conditional SD, https://github.com/easystats/bayestestR/issues/364
        sig <- sigma
        if (is.null(sig)) {
          sig <- insight::get_sigma(x, no_recursion = TRUE)
        }
        if (is.null(sig) || length(sig) == 0 || is.na(sig)) stop(call. = FALSE)
        0.1 * sig
      } else {
        0.1 * stats::sd(response, na.rm = TRUE)
      }
    } else if (information$is_logit) {
      # Logistic Models (any)
      # Sigma==pi / sqrt(3)
      0.1 * pi / sqrt(3)
    } else if (information$is_probit) {
      # Probit models
      # Sigma==1
      0.1 * 1
    } else if (information$is_exponential) {
      # Gamma models
      sig <- insight::get_sigma(x, no_recursion = TRUE)
      if (is.null(sig) || length(sig) == 0 || is.na(sig)) {
        stop(call. = FALSE)
      }
      switch(
        information$link_function,
        inverse = ,
        identity = stats::family(x)$variance(sig),
        log = 0.1 * log1p(1 / sig^-2)
      )
    } else if (information$is_correlation) {
      # Correlations
      # https://github.com/easystats/bayestestR/issues/121
      0.05
    } else if (information$is_count) {
      # Not sure about this
      sig <- insight::get_sigma(x, no_recursion = TRUE)
      if (is.null(sig) || length(sig) == 0 || is.na(sig)) {
        stop(call. = FALSE)
      }
      0.1 * sig
    } else {
      # Default
      stop(call. = FALSE)
    },
    error = function(e) {
      if (isTRUE(verbose)) {
        insight::format_warning(
          "Could not estimate a good default ROPE range. Using 'c(-0.1, 0.1)'."
        )
      }
      0.1
    }
  )

  c(-1, 1) * negligible_value
}
