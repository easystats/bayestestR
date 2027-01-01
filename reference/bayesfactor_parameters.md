# Bayes Factors (BF) for a Single Parameter

This method computes Bayes factors against the null (either a point or
an interval), based on prior and posterior samples of a single
parameter. This Bayes factor indicates the degree by which the mass of
the posterior distribution has shifted away from or closer to the null
value(s) (relative to the prior distribution), thus indicating if the
null value has become less or more likely given the observed data.\
\
When the null is an interval, the Bayes factor is computed by comparing
the prior and posterior odds of the parameter falling within or outside
the null interval (Morey & Rouder, 2011; Liao et al., 2020); When the
null is a point, a Savage-Dickey density ratio is computed, which is
also an approximation of a Bayes factor comparing the marginal
likelihoods of the model against a model in which the tested parameter
has been restricted to the point null (Wagenmakers et al., 2010; Heck,
2019).\
\
`bayesfactor_pointnull()` and `bayesfactor_rope()` are wrappers around
`bayesfactor_parameters()` with different defaults for the null to be
tested against (a point and a range, respectively; see details). The
`bf_*` functions are aliases of the main functions.\
\
**For more info, see [the Bayes factors
vignette](https://easystats.github.io/bayestestR/articles/bayes_factors.html).**

## Usage

``` r
bayesfactor_parameters(
  posterior,
  prior = NULL,
  direction = "two-sided",
  null = 0,
  ...,
  verbose = TRUE
)

bayesfactor_pointnull(
  posterior,
  prior = NULL,
  direction = "two-sided",
  null = 0,
  ...,
  verbose = TRUE
)

bayesfactor_rope(
  posterior,
  prior = NULL,
  direction = "two-sided",
  null = rope_range(posterior, verbose = FALSE),
  ...,
  verbose = TRUE
)

bf_parameters(...)

bf_pointnull(...)

bf_rope(...)

# S3 method for class 'data.frame'
bayesfactor_parameters(
  posterior,
  prior = NULL,
  direction = "two-sided",
  null = 0,
  rvar_col = NULL,
  density_method = "logspline",
  ...,
  verbose = TRUE
)

# S3 method for class 'numeric'
bayesfactor_parameters(
  posterior,
  prior = NULL,
  direction = "two-sided",
  null = 0,
  density_method = "logspline",
  ...,
  verbose = TRUE
)

# S3 method for class 'stanreg'
bayesfactor_parameters(
  posterior,
  prior = NULL,
  direction = "two-sided",
  null = 0,
  effects = "fixed",
  component = "conditional",
  parameters = NULL,
  ...,
  verbose = TRUE
)

# S3 method for class 'inla'
bayesfactor_parameters(
  posterior,
  prior = NULL,
  direction = "two-sided",
  null = 0,
  iterations = 40000,
  ...,
  verbose = TRUE
)
```

## Arguments

- posterior:

  A numerical vector, `stanreg` / `brmsfit` object, `emmGrid` or a data
  frame - representing a posterior distribution(s) from (see 'Details').

- prior:

  An object representing a prior distribution (see 'Obtaining Prior
  Densities' in `bayesfactor_parameters()`).

- direction:

  Test type (see 'Details'). One of `0`, `"two-sided"` (default, two
  tailed), `-1`, `"left"` (left tailed) or `1`, `"right"` (right
  tailed).

- null:

  Value of the null, either a scalar (for point-null) or a range (for a
  interval-null).

- ...:

  Arguments passed to and from other methods. (Can be used to pass
  arguments to internal
  [`logspline::logspline()`](https://rdrr.io/pkg/logspline/man/logspline.html).)

- verbose:

  Toggle off warnings.

- rvar_col:

  A single character - the name of an `rvar` column in the data frame to
  be processed. See example in
  [`p_direction()`](https://easystats.github.io/bayestestR/reference/p_direction.md).

- density_method:

  Method used to estimate the densities of posterior (and prior)
  samples. One of `"logspline"` (default, uses the logspline package) or
  `"kernel"` (uses a Gaussian kernel with the bandwidth of
  [`stats::bw.nrd0()`](https://rdrr.io/r/stats/bandwidth.html)). Only
  used by the methods for numeric vectors and data frames, and passed on
  from the other methods via `...`.

- effects:

  Should variables for fixed effects (`"fixed"`), random effects
  (`"random"`) or both (`"all"`) be returned? Only applies to mixed
  models. May be abbreviated.

  For models of from packages **brms** or **rstanarm** there are
  additional options:

  - `"fixed"` returns fixed effects.

  - `"random_variance"` return random effects parameters (variance and
    correlation components, e.g. those parameters that start with `sd_`
    or `cor_`).

  - `"grouplevel"` returns random effects group level estimates, i.e.
    those parameters that start with `r_`.

  - `"random"` returns both `"random_variance"` and `"grouplevel"`.

  - `"all"` returns fixed effects and random effects variances.

  - `"full"` returns all parameters.

- component:

  Which type of parameters to return, such as parameters for the
  conditional model, the zero-inflated part of the model, the dispersion
  term, etc. See details in section *Model Components*. May be
  abbreviated. Note that the *conditional* component also refers to the
  *count* or *mean* component - names may differ, depending on the
  modeling package. There are three convenient shortcuts (not applicable
  to *all* model classes):

  - `component = "all"` returns all possible parameters.

  - If `component = "location"`, location parameters such as
    `conditional`, `zero_inflated`, `smooth_terms`, or `instruments` are
    returned (everything that are fixed or random effects - depending on
    the `effects` argument - but no auxiliary parameters).

  - For `component = "distributional"` (or `"auxiliary"`), components
    like `sigma`, `dispersion`, `beta` or `precision` (and other
    auxiliary parameters) are returned.

- parameters:

  Regular expression pattern that describes the parameters that should
  be returned. Meta-parameters (like `lp__` or `prior_`) are filtered by
  default, so only parameters that typically appear in the
  [`summary()`](https://rdrr.io/r/base/summary.html) are returned. Use
  `parameters` to select specific parameters for the output.

- iterations:

  Number of posterior draws for models of class `inla`. The same number
  of draws is simulated from the priors.

## Value

A data frame containing the (log) Bayes factor representing evidence
*against* the null (Use
[`as.numeric()`](https://rdrr.io/r/base/numeric.html) to extract the
non-log Bayes factors; see examples).

## Details

This method is used to compute Bayes factors based on prior and
posterior distributions.\
\
The default `"logspline"` method requires the `logspline` package. Use
`density_method = "kernel"` to estimate densities with a Gaussian
kernel.
[`logspline::logspline()`](https://rdrr.io/pkg/logspline/man/logspline.html)
can fail or return wrong densities for about one million draws or more,
and for draws from distributions with heavy tails, such as Cauchy
priors. For such priors, use a known prior density or
`density_method = "kernel"`.

### One-sided & Dividing Tests (setting an order restriction):

One sided tests (controlled by `direction`) are conducted by restricting
the prior and posterior of the non-null values (the "alternative") to
one side of the null only (Morey & Wagenmakers, 2014). For example, if
we have a prior hypothesis that the parameter should be positive, the
alternative will be restricted to the region to the right of the null
(point or interval). For example, for a Bayes factor comparing the
"null" of `0-0.1` to the alternative `>0.1`, we would set
`bayesfactor_parameters(null = c(0, 0.1), direction = ">")`.\
\
It is also possible to compute a Bayes factor for **dividing**
hypotheses - that is, for a null and alternative that are complementary,
opposing one-sided hypotheses (Morey & Wagenmakers, 2014). For example,
for a Bayes factor comparing the "null" of `<0` to the alternative `>0`,
we would set `bayesfactor_parameters(null = c(-Inf, 0))`.

### Additional methods

The resulting output is supported by the following methods:

- [`as.numeric()`](https://rdrr.io/r/base/numeric.html): Extract the
  (possibly log-)Bayes factor values.

See
[bayesfactor_methods](https://easystats.github.io/bayestestR/reference/bayesfactor_methods.md).

## Note

There is also a
[`plot()`-method](https://easystats.github.io/see/articles/bayestestR.html)
implemented in the [see-package](https://easystats.github.io/see/).

## Obtaining Prior Densities

The computation of Bayes factors requires the prior density at the null
value / interval. This can be obtained in two ways:

- Via a known prior density.

- Estimated from *prior* MCMC samples.

### Known prior densities

**Using a known prior density is preferred, as it is more accurate and
stable than estimating the prior density from samples**. This is
especially important for point nulls, where the prior density at a
single point is required. See Oberauer, Musfeld, & Aust (2026) for a
full discussion.

For posterior draws and supported fitted models, supply one prior per
posterior column. For fitted models, use the columns returned by
[`insight::get_parameters()`](https://easystats.github.io/insight/reference/get_parameters.html)
for the selected parameters. Priors must be on the scale of those draws.
An unnamed list follows column order, and a named list must match the
column names. Each element can be one of:

- **Family name** such as `"norm"` to use
  [`dnorm()`](https://rdrr.io/r/stats/Normal.html) and
  [`pnorm()`](https://rdrr.io/r/stats/Normal.html) with their default
  parameters.

- **A distribution** from the **distributional** package, such as
  `distributional::dist_normal(0, 2)`. Its density and cumulative
  distribution function are evaluated directly.

- **Density function** such as `dnorm` or
  `function(x) dnorm(x, sd = 2)`. The function must accept a vector of
  values. A `log` argument, whether explicit or forwarded through `...`,
  is used to obtain the log density. For interval nulls or directional
  hypotheses, the function will be integrated numerically (which might
  not be exact - see limitations in
  [`stats::integrate()`](https://rdrr.io/r/stats/integrate.html)).

`bayesfactor_parameters()` can also accept a list of the null density /
probability under the prior distribution. *Only use this option if you
are 100% sure you know how to compute these!*

For results from **emmeans** or **marginaleffects**, use prior estimates
as described in *Obtaining prior samples*.

## Obtaining prior samples

- **A data frame** - representing the prior-estimates, matching
  `posterior` in column order or names.

  - If `posterior` is a numeric vector, `prior` should also be a
    *numeric vector*, representing the prior-estimates.

  - If `rvar_col` is specified for the posterior, `prior` should be *the
    name* of an `rvar` column\_ that represents the prior-estimates.

- **Supported Bayesian model (`stanreg`, `brmsfit`, etc.)**

  - `prior` should be *an equivalent model* with MCMC samples from the
    priors **only**. See
    [`unupdate()`](https://easystats.github.io/bayestestR/reference/unupdate.md).

  - If `prior` is set to `NULL`,
    [`unupdate()`](https://easystats.github.io/bayestestR/reference/unupdate.md)
    is called internally (not supported for `brmsfit_multiple` model).

    - For a `brmsfit` model fit with `sample_prior = "yes"`, stored
      prior draws are used when they can be matched to requested
      parameters. Note that Bayes factors are *not* estimated for
      parameters with improper priors and the overall intercept (see
      [`brms::brm()`](https://paulbuerkner.com/brms/reference/brm.html)) -
      which they shouldn't be estimated for anyway. (Not supported for
      [`bayesfactor_restricted()`](https://easystats.github.io/bayestestR/reference/bayesfactor_restricted.md).)

- **Output from a `{marginaleffects}` function** - `prior` should also
  be *an equivalent output* from a `{marginaleffects}` function based on
  a prior-model (See
  [`unupdate()`](https://easystats.github.io/bayestestR/reference/unupdate.md)).

- **Output from an `{emmeans}` function**

  - `prior` should also be *an equivalent output* from an `{emmeans}`
    function based on a prior-model (See
    [`unupdate()`](https://easystats.github.io/bayestestR/reference/unupdate.md)).

  - `prior` can also be *the original (posterior) model*, in which case
    the function will try to "unupdate" the estimates (not supported if
    the estimates have undergone any transformations – `"log"`,
    `"response"`, etc. – or any `regrid`ing).

## Prior and posterior considerations

In order to correctly and precisely estimate Bayes factors, a rule of
thumb are the 4 P's: **P**roper **P**riors and **P**lentiful
**P**osteriors.\
\
For the computation of Bayes factors, the model priors must be proper
priors (at the very least they should be *not flat*, and it is
preferable that they be *informative*) (Note that by default,
[`brms::brm()`](https://paulbuerkner.com/brms/reference/brm.html) uses
flat priors for fixed-effects); Wide priors result in smaller marginal
likelihoods, and thus models with wider priors are trivially less likely
than models with narrower priors - where, at the extreme, that a model
with completely flat priors is infinitely less favorable than a point
null model (this is called *the Jeffreys-Lindley-Bartlett paradox*).
Thus, you should only ever try (or want) to compute a Bayes factor when
you have an informed prior.\
\
Additionally, for models using MCMC estimation the number of posterior
samples needed for testing is substantially larger than for estimation
(the default of 4000 samples may not be enough in many cases). A
conservative rule of thumb is to obtain 10 times more samples than would
be required for estimation (*Gronau, Singmann, & Wagenmakers, 2017*). If
less than 40,000 samples are detected, a warning is issued.

## Interpreting Bayes Factors

A Bayes factor greater than 1 can be interpreted as evidence against the
null, at which one convention is that a Bayes factor greater than 3 can
be considered as "substantial" evidence against the null (and vice
versa, a Bayes factor smaller than 1/3 indicates substantial evidence in
favor of the null-model). See also
[`effectsize::interpret_bf()`](https://easystats.github.io/effectsize/reference/interpret_bf.html).

## Model components

Possible values for the `component` argument depend on the model class.
Following are valid options:

- `"all"`: returns all model components, applies to all models, but will
  only have an effect for models with more than just the conditional
  model component.

- `"conditional"`: only returns the conditional component, i.e. "fixed
  effects" terms from the model. Will only have an effect for models
  with more than just the conditional model component.

- `"smooth_terms"`: returns smooth terms, only applies to GAMs (or
  similar models that may contain smooth terms).

- `"zero_inflated"` (or `"zi"`): returns the zero-inflation component.

- `"location"`: returns location parameters such as `conditional`,
  `zero_inflated`, or `smooth_terms` (everything that are fixed or
  random effects - depending on the `effects` argument - but no
  auxiliary parameters).

- `"distributional"` (or `"auxiliary"`): components like `sigma`,
  `dispersion`, `beta` or `precision` (and other auxiliary parameters)
  are returned.

For models of class `brmsfit` (package **brms**), even more options are
possible for the `component` argument, which are not all documented in
detail here. See also
[`?insight::find_parameters`](https://easystats.github.io/insight/reference/find_parameters.BGGM.html).

## References

- Wagenmakers, E. J., Lodewyckx, T., Kuriyal, H., and Grasman, R.
  (2010). Bayesian hypothesis testing for psychologists: A tutorial on
  the Savage-Dickey method. Cognitive psychology, 60(3), 158-189.

- Heck, D. W. (2019). A caveat on the Savage–Dickey density ratio: The
  case of computing Bayes factors for regression parameters. British
  Journal of Mathematical and Statistical Psychology, 72(2), 316-333.

- Morey, R. D., & Wagenmakers, E. J. (2014). Simple relation between
  Bayesian order-restricted and point-null hypothesis tests. Statistics
  & Probability Letters, 92, 121-124.

- Morey, R. D., & Rouder, J. N. (2011). Bayes factor approaches for
  testing interval null hypotheses. Psychological methods, 16(4), 406.

- Liao, J. G., Midya, V., & Berg, A. (2020). Connecting and contrasting
  the Bayes factor and a modified ROPE procedure for testing interval
  null hypotheses. The American Statistician, 1-19.

- Wetzels, R., Matzke, D., Lee, M. D., Rouder, J. N., Iverson, G. J.,
  and Wagenmakers, E.-J. (2011). Statistical Evidence in Experimental
  Psychology: An Empirical Comparison Using 855 t Tests. Perspectives on
  Psychological Science, 6(3), 291–298.
  [doi:10.1177/1745691611406923](https://doi.org/10.1177/1745691611406923)

- Oberauer, K., Musfeld, P., & Aust, F. (2026). Reliability, bias, and
  computational cost of estimating the Bayes factor using bridge
  sampling and the Savage–Dickey density ratio. Behavior Research
  Methods, 58(8), 205.
  [doi:10.3758/s13428-026-03087-w](https://doi.org/10.3758/s13428-026-03087-w)

## See also

Other Bayes factors:
[`bayesfactor_inclusion()`](https://easystats.github.io/bayestestR/reference/bayesfactor_inclusion.md),
[`bayesfactor_models()`](https://easystats.github.io/bayestestR/reference/bayesfactor_models.md),
[`bayesfactor_restricted()`](https://easystats.github.io/bayestestR/reference/bayesfactor_restricted.md)

## Author

Mattan S. Ben-Shachar

## Examples

``` r
library(bayestestR)
posterior <- distribution_normal(1000, mean = .5, sd = .3)
(BF_pars <- bayesfactor_parameters(posterior, prior = "norm"))
#> Bayes Factor (Savage-Dickey density ratio)
#> 
#> BF  
#> ----
#> 1.21
#> 
#> * Evidence Against The Null: 0
#> 

as.numeric(BF_pars)
#> [1] 1.209764

# If the prior density isn't known, we can supply prior samples instead:
prior <- distribution_normal(1000, mean = 0, sd = 1)
bayesfactor_parameters(posterior, prior = prior, verbose = FALSE)
#> Bayes Factor (Savage-Dickey density ratio)
#> 
#> BF  
#> ----
#> 1.21
#> 
#> * Evidence Against The Null: 0
#> 
# \donttest{
# rstanarm models
# ---------------
library(rstanarm)
contrasts(sleep$group) <- contr.equalprior_pairs # see vingette
stan_model <- stan_lmer(
  extra ~ group + (1 | ID),
  data = sleep,
  prior = normal(0, 2, autoscale = FALSE),
  refresh = 0
)
# Since the prior is known exactly, we can also specify:
prior_d <- function(x, ...) dnorm(x, 0, 2, ...)
bayesfactor_parameters(stan_model, prior = prior_d, parameters = "group")
#> Bayes Factor (Savage-Dickey density ratio) 
#> 
#> Parameter |    BF
#> -----------------
#> group1    | 15.23
#> 
#> * Evidence Against The Null: 0
#> 

# Or we can samples from the prior (more computationally intensive)
# which gives less accurate and less stable results:
bayesfactor_parameters(stan_model, verbose = FALSE)
#> Bayes Factor (Savage-Dickey density ratio) 
#> 
#> Parameter   |    BF
#> -------------------
#> (Intercept) |  2.98
#> group1      | 15.28
#> 
#> * Evidence Against The Null: 0
#> 

# Test against a ROPE (Region of Practical Equivalence):
bayesfactor_parameters(stan_model,
  prior = prior_d,
  parameters = "group",
  null = rope_range(stan_model)
)
#> Bayes Factor (Null-Interval) 
#> 
#> Parameter |    BF
#> -----------------
#> group1    | 15.04
#> 
#> * Evidence Against The Null: [-0.202, 0.202]
#> 


# emmGrid objects
# ---------------
library(emmeans)
# (Do not support known priors)
group_diff <- pairs(emmeans(stan_model, ~group))
group_diff_prior <- pairs(emmeans(unupdate(stan_model), ~group))
#> Sampling priors, please wait...
bayesfactor_parameters(group_diff, prior = group_diff_prior, verbose = FALSE)
#> Bayes Factor (Savage-Dickey density ratio)
#> 
#> contrast        |    BF
#> -----------------------
#> group1 - group2 | 14.16
#> 
#> * Evidence Against The Null: 0
#> 
# }
# brms models
# -----------
# \dontrun{
library(brms)
contrasts(sleep$group) <- contr.equalprior_pairs # see vingette
my_custom_priors <-
  set_prior("student_t(3, 0, 1)", class = "b") +
  set_prior("student_t(3, 0, 1)", class = "sd", group = "ID")

brms_model <- suppressWarnings(brm(
  extra ~ group + (1 | ID),
  data = sleep,
  prior = my_custom_priors,
  sample_prior = "yes", # sample *also* from the prior
  refresh = 0
))
#> Compiling Stan program...
#> Start sampling

# The model sampled from the prior, which is available
# for the computation of the Bayes factor:
bayesfactor_parameters(brms_model, verbose = FALSE)
#> Bayes Factor (Savage-Dickey density ratio) 
#> 
#> Parameter |   BF
#> ----------------
#> group1    | 9.44
#> 
#> * Evidence Against The Null: 0
#> 
# }
```
