#' Posterior-based Wald-type Statistic
#'
#' Computes the posterior-based Wald-type statistic (PWS) of Liu et al. (2022)
#' to test a point null value of one or several parameters.
#'
#' @param x Vector of posterior draws, a data frame of posterior draws (one
#' column per parameter), or a Bayesian model (`stanreg` or `brmsfit`).
#' @param null The null value(s) to test. A single value is recycled for all
#' parameters. Otherwise, one value per parameter.
#' @param joint Logical. If `FALSE` (default), each parameter is tested
#' separately. If `TRUE`, one joint test of all parameters is returned.
#' @param effects,component,parameters Passed to [insight::get_parameters()] for
#' Bayesian models.
#' @param ... Currently not used.
#'
#' @details
#' For `p` parameters with posterior mean \eqn{\bar{\theta}} and posterior
#' covariance matrix \eqn{V}, the statistic is the posterior expectation of the
#' quadratic form \eqn{(\theta - \theta_0)' V^{-1} (\theta - \theta_0)}. It
#' equals \eqn{p + (\bar{\theta} - \theta_0)' V^{-1} (\bar{\theta} - \theta_0)},
#' and it is computed from the posterior draws. Under the null hypothesis,
#' \eqn{PWS - p} follows asymptotically a \eqn{\chi^2} distribution with `p`
#' degrees of freedom. The p-value is the upper tail probability of this
#' distribution at \eqn{PWS - p}. The test is a frequentist-style test based on
#' the posterior. It does not depend on the prior width in the way Bayes factors
#' do, and it is defined for improper priors. The asymptotic result requires a
#' large sample, and the posterior should be close to normal.
#'
#' @return A data frame with the columns `Parameter`, `Statistic` (PWS), `df`
#' and `p`.
#'
#' @references Liu, X., Li, Y., Yu, J., & Zeng, T. (2022). Posterior-based
#' Wald-type statistics for hypothesis testing. Journal of Econometrics,
#' 230(1), 83-113. \doi{10.1016/j.jeconom.2021.07.008}
#'
#' @examples
#' set.seed(123)
#' x <- rnorm(1000, mean = 1, sd = 0.5)
#' p_wald(x)
#' p_wald(x, null = 1)
#'
#' df <- data.frame(a = rnorm(1000, 1), b = rnorm(1000, 0))
#' p_wald(df)
#' p_wald(df, joint = TRUE)
#' @export
p_wald <- function(x, ...) {
  UseMethod("p_wald")
}


#' @rdname p_wald
#' @export
p_wald.numeric <- function(x, null = 0, ...) {
  p_wald.data.frame(data.frame(Posterior = x), null = null, ...)
}


#' @rdname p_wald
#' @export
p_wald.data.frame <- function(x, null = 0, joint = FALSE, ...) {
  x <- x[vapply(x, is.numeric, logical(1))]
  if (ncol(x) == 0) {
    insight::format_error("`x` must contain at least one numeric column.")
  }
  if (!length(null) %in% c(1, ncol(x))) {
    insight::format_error("`null` must have length 1 or one value per parameter.")
  }
  null <- rep_len(null, ncol(x))

  if (joint) {
    out <- .p_wald_stat(x, null)
    out <- data.frame(Parameter = "Joint", out, stringsAsFactors = FALSE)
  } else {
    out <- do.call(rbind, lapply(seq_len(ncol(x)), function(i) {
      .p_wald_stat(x[, i, drop = FALSE], null[i])
    }))
    out <- data.frame(Parameter = colnames(x), out, stringsAsFactors = FALSE)
  }
  row.names(out) <- NULL
  out
}


#' @rdname p_wald
#' @export
p_wald.stanreg <- function(x,
                           null = 0,
                           joint = FALSE,
                           effects = "fixed",
                           component = "location",
                           parameters = NULL,
                           ...) {
  p_wald.data.frame(
    insight::get_parameters(
      x,
      effects = effects,
      component = component,
      parameters = parameters
    ),
    null = null,
    joint = joint
  )
}


#' @rdname p_wald
#' @export
p_wald.brmsfit <- function(x,
                           null = 0,
                           joint = FALSE,
                           effects = "fixed",
                           component = "conditional",
                           parameters = NULL,
                           ...) {
  p_wald.data.frame(
    insight::get_parameters(
      x,
      effects = effects,
      component = component,
      parameters = parameters
    ),
    null = null,
    joint = joint
  )
}


# helper ------------------

.p_wald_stat <- function(draws, null) {
  draws <- as.matrix(draws)
  draws <- draws[stats::complete.cases(draws), , drop = FALSE]
  k <- ncol(draws)
  if (nrow(draws) <= k) {
    insight::format_error("Not enough posterior draws to estimate the posterior covariance matrix.")
  }
  diff_mean <- colMeans(draws) - null
  # singular covariance matrices (e.g. perfectly
  # correlated parameters) cannot be tested jointly
  # posterior covariance (divisor n, as in the definition of the statistic)
  v <- stats::cov(draws) * (nrow(draws) - 1) / nrow(draws)
  wald <- tryCatch(
    drop(crossprod(diff_mean, solve(v, diff_mean))),
    error = function(e) {
      insight::format_error("The posterior covariance matrix is singular. Test the parameters separately.")
    }
  )
  data.frame(
    Statistic = k + wald,
    df = k,
    p = stats::pchisq(wald, df = k, lower.tail = FALSE)
  )
}
