#' Convert (refit) a frequentist model to Bayesian
#'
#' Refit a frequentist model as a Bayesian model. The function takes the
#' formula, the data, and the family of the model and fits a Bayesian
#' counterpart with *rstanarm* or *brms*. It complements
#' [`convert_bayesian_as_frequentist()`].
#'
#' @details
#' The fixed and the random effects of the formula are refit as in the
#' frequentist model. Priors are the defaults of the backend. Use `...` to set
#' them, for example `prior = rstanarm::normal(0, 1)` for *rstanarm* or
#' `prior = brms::prior(normal(0, 1), class = "b")` for *brms*. Other
#' arguments, such as `chains` or `iter`, go to the fitting function as well.
#'
#' The conversion uses `insight::find_formula()`, `insight::get_data()`, and
#' `insight::get_family()`. It supports the model classes that these functions
#' support, as long as the backend can fit the formula and family. Model
#' components such as zero-inflation or dispersion formulas are not converted.
#'
#' @param model A frequentist model, for example from [stats::lm()],
#'   [stats::glm()], or `lme4::lmer()`.
#' @param data Data used by the model. If `NULL`, will try to extract it from
#'   the model.
#' @param backend The package that fits the Bayesian model. `"rstanarm"`
#'   (default) uses `rstanarm::stan_glm()` or, if the model has random
#'   effects, `rstanarm::stan_glmer()`. `"brms"` uses `brms::brm()`.
#' @param ... Further arguments passed to the fitting function of the backend,
#'   such as `prior`, `chains`, `iter`, or `seed`.
#'
#' @return A Bayesian model of class `stanreg` or `brmsfit`.
#'
#' @examplesIf require("rstanarm")
#' \donttest{
#' model <- lm(Sepal.Length ~ Species, data = iris)
#' convert_frequentist_as_bayesian(model, chains = 2, refresh = 0)
#' }
#'
#' @export
convert_frequentist_as_bayesian <- function(
  model,
  data = NULL,
  backend = "rstanarm",
  ...
) {
  backend <- insight::validate_argument(backend, c("rstanarm", "brms"))
  insight::check_if_installed(backend)

  if (is.null(data)) {
    data <- insight::get_data(model)
  }
  model_formula <- .frequentist_full_formula(model)
  model_family <- insight::get_family(model)
  has_random <- insight::is_mixed_model(model)

  fun <- if (backend == "brms") {
    "brm"
  } else if (has_random) {
    "stan_glmer"
  } else {
    "stan_glm"
  }
  fit_fun <- getExportedValue(backend, fun)
  do.call(
    fit_fun,
    c(list(formula = model_formula, data = data, family = model_family), list(...))
  )
}


#' @rdname convert_frequentist_as_bayesian
#' @export
frequentist_as_bayesian <- convert_frequentist_as_bayesian


# formula with the random effects in `(term | group)` syntax
.frequentist_full_formula <- function(model) {
  f <- insight::find_formula(model, verbose = FALSE)
  if (is.null(f$conditional)) {
    insight::format_error("Could not extract the model formula.")
  }
  random <- f$random
  if (is.null(random)) {
    return(f$conditional)
  }
  if (!is.list(random)) {
    random <- list(random)
  }
  random_terms <- vapply(
    random,
    function(r) paste0("(", insight::safe_deparse(r[[2]]), ")"),
    character(1)
  )
  stats::as.formula(
    paste(insight::safe_deparse(f$conditional), paste(random_terms, collapse = " + "), sep = " + "),
    env = environment(f$conditional)
  )
}
