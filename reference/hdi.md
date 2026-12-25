# Highest Density Interval (HDI)

Compute the **Highest Density Interval (HDI)** of posterior
distributions. All points within this interval have a higher probability
density than points outside the interval. The HDI can be used in the
context of uncertainty characterisation of posterior distributions as
**Credible Interval (CI)**.\
\
`spi()` is an alias for `hdi(continuous = TRUE, method = "density")`;
`hdr()` is an alias for `hdi(continuous = FALSE)`.

## Usage

``` r
hdi(x, ...)

spi(x, ...)

hdr(x, ...)

# S3 method for class 'numeric'
hdi(x, ci = 0.95, verbose = TRUE, method = "samples", continuous = TRUE, ...)

# S3 method for class 'density'
hdi(x, ci = 0.95, verbose = TRUE, continuous = TRUE, ...)

# S3 method for class 'data.frame'
hdi(
  x,
  ci = 0.95,
  rvar_col = NULL,
  verbose = TRUE,
  method = "samples",
  continuous = TRUE,
  ...
)

# S3 method for class 'brmsfit'
hdi(
  x,
  ci = 0.95,
  effects = "fixed",
  component = "conditional",
  parameters = NULL,
  verbose = TRUE,
  method = "samples",
  continuous = TRUE,
  ...
)

# S3 method for class 'get_predicted'
hdi(x, ci = 0.95, use_iterations = FALSE, verbose = TRUE, ...)
```

## Arguments

- x:

  Vector representing a posterior distribution, or a data frame of such
  vectors. Can also be a Bayesian model. **bayestestR** supports a wide
  range of models (see, for example, `methods("hdi")`) and not all of
  those are documented in the 'Usage' section, because methods for other
  classes mostly resemble the arguments of the `.numeric` or
  `.data.frame`methods.

- ...:

  Currently not used.

- ci:

  Value or vector of probability of the (credible) interval - CI
  (between 0 and 1) to be estimated. Default to `.95` (95%).

- verbose:

  Toggle off warnings.

- method:

  The algorithm that finds the interval. Can be `"samples"` (default) or
  `"density"`. See section *Algorithms*.

- continuous:

  Logical. If `TRUE` (default), the interval is one continuous interval
  for each value of `ci` (aka the smallest-probability interval, SPI; or
  highest-density continuous interval, HDCI). If `FALSE`, the function
  returns the highest density region (HDR) of a kernel density estimate,
  which can consist of several disjoint intervals, returned as separate
  rows with the same `CI` value. See section *Algorithms*.

- rvar_col:

  A single character - the name of an `rvar` column in the data frame to
  be processed. See example in
  [`p_direction()`](https://easystats.github.io/bayestestR/reference/p_direction.md).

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

- use_iterations:

  Logical, if `TRUE` and `x` is a `get_predicted` object, (returned by
  [`insight::get_predicted()`](https://easystats.github.io/insight/reference/get_predicted.html)),
  the function is applied to the iterations instead of the predictions.
  This only applies to models that return iterations for predicted
  values (e.g., `brmsfit` models).

## Value

A data frame with following columns:

- `Parameter` The model parameter(s), if `x` is a model-object. If `x`
  is a vector, this column is missing.

- `CI` The probability of the credible interval.

- `CI_low`, `CI_high` The lower and upper credible interval limits for
  the parameters.

## Details

Unlike equal-tailed intervals (see
[`eti()`](https://easystats.github.io/bayestestR/reference/eti.md)) that
typically exclude 2.5% from each tail of the distribution and always
include the median, the HDI is *not* equal-tailed and therefore always
includes the mode(s) of posterior distributions. While this can be
useful to better represent the credibility mass of a distribution, the
HDI also has some limitations. The section *Algorithms* of `hdi()`
explains how the HDI is computed.

A 95% equal-tailed interval (ETI) has 2.5% of the distribution on either
side of its limits. It indicates the 2.5th percentile and the 97.5th
percentile. In symmetric distributions, the two methods of computing
credible intervals, the ETI and the HDI, return similar results.

This is not the case for skewed distributions. Indeed, it is possible
that parameter values in the ETI have lower credibility (are less
probable) than parameter values outside the ETI. This property seems
undesirable as a summary of the credible values in a distribution.

On the other hand, the ETI range does change when transformations are
applied to the distribution (for instance, for a log odds scale to
probabilities): the lower and higher bounds of the transformed
distribution will correspond to the transformed lower and higher bounds
of the original distribution. On the contrary, applying transformations
to the distribution will change the resulting HDI.

The [95% or 89% Credible Intervals
(CI)](https://easystats.github.io/bayestestR/articles/credible_interval.html)
are two reasonable ranges to characterize the uncertainty related to the
estimation (see
[here](https://easystats.github.io/bayestestR/articles/credible_interval.html)
for a discussion about the differences between these two values).

For `density` objects (see
[`stats::density()`](https://rdrr.io/r/stats/density.html)), the
interval is computed from the density grid. It is the shortest
continuous interval that contains the proportion `ci` of the density
mass on the grid. With `continuous = FALSE`, it is the region of highest
density on this grid.

## Note

There is also a
[`plot()`-method](https://easystats.github.io/see/articles/bayestestR.html)
implemented in the [see-package](https://easystats.github.io/see/).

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

## Algorithms

For `continuous = TRUE` (the default), both methods return one
continuous interval for each value of `ci`. For multimodal
distributions, this interval can include values of low density between
the modes.

- `method = "samples"` (default) sorts the `n` draws and takes the
  narrowest window of `ceiling(ci * n) + 1` neighboring sorted draws.
  The bounds are the first and the last draw of that window.

- `method = "density"` uses the SPIn algorithm of Liu, Gelman and Zheng
  (2015), adapted from the **SPIn** package. It starts from the
  narrowest window of the sorted draws. Then it replaces each bound with
  a weighted average of the sorted draws near it. The weights come from
  quadratic programming, with an objective that uses a kernel density
  estimate ([`stats::density()`](https://rdrr.io/r/stats/density.html)).
  Liu et al. (2015) report that these bounds have a lower Monte Carlo
  error than the bounds of the samples method. This method needs the
  **quadprog** package. `spi()` is an alias for this method.

With `continuous = FALSE`, `hdi()` returns the highest density region
instead. It estimates the density of each draw using
[`stats::density()`](https://rdrr.io/r/stats/density.html) and chooses a
density threshold to include approximately the proportion `ci` of the
draws. Ties at the threshold can increase the included proportion. A
multimodal distribution can give several intervals, each in its own row.
This setting ignores `method`. `hdr()` is an alias for this method. Note
that this method might not be stable if the distribution has heavy tails
(e.g., Cauchy), resulting in multiple short intervals.

## References

- Kruschke, J. (2014). Doing Bayesian data analysis: A tutorial with R,
  JAGS, and Stan. Academic Press.

- Liu, Y., Gelman, A., & Zheng, T. (2015). Simulation-efficient shortest
  probability intervals. Statistics and Computing, 25(4), 809–819.
  https://doi.org/10.1007/s11222-015-9563-8

- McElreath, R. (2015). Statistical rethinking: A Bayesian course with
  examples in R and Stan. Chapman and Hall/CRC.

## See also

Other interval functions, such as `hdi()`,
[`eti()`](https://easystats.github.io/bayestestR/reference/eti.md),
[`bci()`](https://easystats.github.io/bayestestR/reference/bci.md),
[`si()`](https://easystats.github.io/bayestestR/reference/si.md).

Other ci:
[`bci()`](https://easystats.github.io/bayestestR/reference/bci.md),
[`ci()`](https://easystats.github.io/bayestestR/reference/ci.md),
[`eti()`](https://easystats.github.io/bayestestR/reference/eti.md),
[`si()`](https://easystats.github.io/bayestestR/reference/si.md)

## Author

Credits go to **ggdistribute** and
[**HDInterval**](https://github.com/mikemeredith/HDInterval). The code
of `method = "density"` was adapted from the **SPIn** package, and
slightly modified to be more robust for Stan models. Credits go to Ying
Liu for the original SPI algorithm and R implementation.

## Examples

``` r
library(bayestestR)

posterior <- rnorm(1000)
hdi(posterior, ci = 0.89)
#> 89% HDI: [-1.46, 1.79]
hdi(posterior, ci = c(0.80, 0.90, 0.95))
#> Highest Density Interval
#> 
#> 80% HDI       |       90% HDI |       95% HDI
#> ---------------------------------------------
#> [-1.39, 1.24] | [-1.59, 1.77] | [-2.10, 1.80]

hdi(iris[1:4])
#> Identical densities found along different segments of the distribution,
#>   choosing rightmost.
#> Highest Density Interval
#> 
#> Parameter    |      95% HDI
#> ---------------------------
#> Sepal.Length | [4.60, 7.70]
#> Sepal.Width  | [2.20, 3.90]
#> Petal.Length | [1.00, 6.10]
#> Petal.Width  | [0.10, 2.30]
hdi(iris[1:4], ci = c(0.80, 0.90, 0.95))
#> Identical densities found along different segments of the distribution,
#>   choosing rightmost.
#> Identical densities found along different segments of the distribution,
#>   choosing rightmost.
#> Identical densities found along different segments of the distribution,
#>   choosing rightmost.
#> Highest Density Interval
#> 
#> Parameter    |      80% HDI |      90% HDI |      95% HDI
#> ---------------------------------------------------------
#> Sepal.Length | [4.90, 6.90] | [4.40, 6.90] | [4.60, 7.70]
#> Sepal.Width  | [2.50, 3.60] | [2.40, 3.80] | [2.20, 3.90]
#> Petal.Length | [1.30, 5.50] | [1.10, 5.80] | [1.00, 6.10]
#> Petal.Width  | [0.10, 1.90] | [0.20, 2.30] | [0.10, 2.30]
# \donttest{
model <- suppressWarnings(
  rstanarm::stan_glm(mpg ~ wt + gear, data = mtcars, chains = 2, iter = 200, refresh = 0)
)
hdi(model)
#> Highest Density Interval 
#> 
#> Parameter   |        95% HDI
#> ----------------------------
#> (Intercept) | [29.21, 49.50]
#> wt          | [-6.99, -4.05]
#> gear        | [-2.18,  1.68]
hdi(model, ci = c(0.80, 0.90, 0.95))
#> Highest Density Interval 
#> 
#> Parameter   |        80% HDI |        90% HDI |        95% HDI
#> --------------------------------------------------------------
#> (Intercept) | [31.68, 46.67] | [29.21, 47.18] | [29.21, 49.50]
#> wt          | [-6.30, -4.23] | [-6.70, -4.11] | [-6.99, -4.05]
#> gear        | [-1.53,  1.08] | [-1.89,  1.41] | [-2.18,  1.68]

hdi(emmeans::emtrends(model, ~1, "wt", data = mtcars))
#> Highest Density Interval
#> 
#> X1      |        95% HDI
#> ------------------------
#> overall | [-6.99, -4.05]

model <- brms::brm(mpg ~ wt + cyl, data = mtcars)
#> Compiling Stan program...
#> Start sampling
#> 
#> SAMPLING FOR MODEL 'anon_model' NOW (CHAIN 1).
#> Chain 1: 
#> Chain 1: Gradient evaluation took 1.1e-05 seconds
#> Chain 1: 1000 transitions using 10 leapfrog steps per transition would take 0.11 seconds.
#> Chain 1: Adjust your expectations accordingly!
#> Chain 1: 
#> Chain 1: 
#> Chain 1: Iteration:    1 / 2000 [  0%]  (Warmup)
#> Chain 1: Iteration:  200 / 2000 [ 10%]  (Warmup)
#> Chain 1: Iteration:  400 / 2000 [ 20%]  (Warmup)
#> Chain 1: Iteration:  600 / 2000 [ 30%]  (Warmup)
#> Chain 1: Iteration:  800 / 2000 [ 40%]  (Warmup)
#> Chain 1: Iteration: 1000 / 2000 [ 50%]  (Warmup)
#> Chain 1: Iteration: 1001 / 2000 [ 50%]  (Sampling)
#> Chain 1: Iteration: 1200 / 2000 [ 60%]  (Sampling)
#> Chain 1: Iteration: 1400 / 2000 [ 70%]  (Sampling)
#> Chain 1: Iteration: 1600 / 2000 [ 80%]  (Sampling)
#> Chain 1: Iteration: 1800 / 2000 [ 90%]  (Sampling)
#> Chain 1: Iteration: 2000 / 2000 [100%]  (Sampling)
#> Chain 1: 
#> Chain 1:  Elapsed Time: 0.013 seconds (Warm-up)
#> Chain 1:                0.009 seconds (Sampling)
#> Chain 1:                0.022 seconds (Total)
#> Chain 1: 
#> 
#> SAMPLING FOR MODEL 'anon_model' NOW (CHAIN 2).
#> Chain 2: 
#> Chain 2: Gradient evaluation took 3e-06 seconds
#> Chain 2: 1000 transitions using 10 leapfrog steps per transition would take 0.03 seconds.
#> Chain 2: Adjust your expectations accordingly!
#> Chain 2: 
#> Chain 2: 
#> Chain 2: Iteration:    1 / 2000 [  0%]  (Warmup)
#> Chain 2: Iteration:  200 / 2000 [ 10%]  (Warmup)
#> Chain 2: Iteration:  400 / 2000 [ 20%]  (Warmup)
#> Chain 2: Iteration:  600 / 2000 [ 30%]  (Warmup)
#> Chain 2: Iteration:  800 / 2000 [ 40%]  (Warmup)
#> Chain 2: Iteration: 1000 / 2000 [ 50%]  (Warmup)
#> Chain 2: Iteration: 1001 / 2000 [ 50%]  (Sampling)
#> Chain 2: Iteration: 1200 / 2000 [ 60%]  (Sampling)
#> Chain 2: Iteration: 1400 / 2000 [ 70%]  (Sampling)
#> Chain 2: Iteration: 1600 / 2000 [ 80%]  (Sampling)
#> Chain 2: Iteration: 1800 / 2000 [ 90%]  (Sampling)
#> Chain 2: Iteration: 2000 / 2000 [100%]  (Sampling)
#> Chain 2: 
#> Chain 2:  Elapsed Time: 0.013 seconds (Warm-up)
#> Chain 2:                0.009 seconds (Sampling)
#> Chain 2:                0.022 seconds (Total)
#> Chain 2: 
#> 
#> SAMPLING FOR MODEL 'anon_model' NOW (CHAIN 3).
#> Chain 3: 
#> Chain 3: Gradient evaluation took 2e-06 seconds
#> Chain 3: 1000 transitions using 10 leapfrog steps per transition would take 0.02 seconds.
#> Chain 3: Adjust your expectations accordingly!
#> Chain 3: 
#> Chain 3: 
#> Chain 3: Iteration:    1 / 2000 [  0%]  (Warmup)
#> Chain 3: Iteration:  200 / 2000 [ 10%]  (Warmup)
#> Chain 3: Iteration:  400 / 2000 [ 20%]  (Warmup)
#> Chain 3: Iteration:  600 / 2000 [ 30%]  (Warmup)
#> Chain 3: Iteration:  800 / 2000 [ 40%]  (Warmup)
#> Chain 3: Iteration: 1000 / 2000 [ 50%]  (Warmup)
#> Chain 3: Iteration: 1001 / 2000 [ 50%]  (Sampling)
#> Chain 3: Iteration: 1200 / 2000 [ 60%]  (Sampling)
#> Chain 3: Iteration: 1400 / 2000 [ 70%]  (Sampling)
#> Chain 3: Iteration: 1600 / 2000 [ 80%]  (Sampling)
#> Chain 3: Iteration: 1800 / 2000 [ 90%]  (Sampling)
#> Chain 3: Iteration: 2000 / 2000 [100%]  (Sampling)
#> Chain 3: 
#> Chain 3:  Elapsed Time: 0.013 seconds (Warm-up)
#> Chain 3:                0.01 seconds (Sampling)
#> Chain 3:                0.023 seconds (Total)
#> Chain 3: 
#> 
#> SAMPLING FOR MODEL 'anon_model' NOW (CHAIN 4).
#> Chain 4: 
#> Chain 4: Gradient evaluation took 2e-06 seconds
#> Chain 4: 1000 transitions using 10 leapfrog steps per transition would take 0.02 seconds.
#> Chain 4: Adjust your expectations accordingly!
#> Chain 4: 
#> Chain 4: 
#> Chain 4: Iteration:    1 / 2000 [  0%]  (Warmup)
#> Chain 4: Iteration:  200 / 2000 [ 10%]  (Warmup)
#> Chain 4: Iteration:  400 / 2000 [ 20%]  (Warmup)
#> Chain 4: Iteration:  600 / 2000 [ 30%]  (Warmup)
#> Chain 4: Iteration:  800 / 2000 [ 40%]  (Warmup)
#> Chain 4: Iteration: 1000 / 2000 [ 50%]  (Warmup)
#> Chain 4: Iteration: 1001 / 2000 [ 50%]  (Sampling)
#> Chain 4: Iteration: 1200 / 2000 [ 60%]  (Sampling)
#> Chain 4: Iteration: 1400 / 2000 [ 70%]  (Sampling)
#> Chain 4: Iteration: 1600 / 2000 [ 80%]  (Sampling)
#> Chain 4: Iteration: 1800 / 2000 [ 90%]  (Sampling)
#> Chain 4: Iteration: 2000 / 2000 [100%]  (Sampling)
#> Chain 4: 
#> Chain 4:  Elapsed Time: 0.011 seconds (Warm-up)
#> Chain 4:                0.011 seconds (Sampling)
#> Chain 4:                0.022 seconds (Total)
#> Chain 4: 
hdi(model)
#> Highest Density Interval 
#> 
#> Parameter   |        95% HDI
#> ----------------------------
#> (Intercept) | [36.42, 43.53]
#> wt          | [-4.78, -1.71]
#> cyl         | [-2.34, -0.63]
hdi(model, ci = c(0.80, 0.90, 0.95))
#> Highest Density Interval 
#> 
#> Parameter   |        80% HDI |        90% HDI |        95% HDI
#> --------------------------------------------------------------
#> (Intercept) | [37.25, 41.90] | [36.80, 42.70] | [36.42, 43.53]
#> wt          | [-4.20, -2.19] | [-4.47, -1.89] | [-4.78, -1.71]
#> cyl         | [-2.07, -0.97] | [-2.23, -0.80] | [-2.34, -0.63]

bf <- BayesFactor::ttestBF(x = rnorm(100, 1, 1))
hdi(bf)
#> Highest Density Interval
#> 
#> Parameter  |      95% HDI
#> -------------------------
#> Difference | [0.77, 1.19]
hdi(bf, ci = c(0.80, 0.90, 0.95))
#> Highest Density Interval
#> 
#> Parameter  |      80% HDI |      90% HDI |      95% HDI
#> -------------------------------------------------------
#> Difference | [0.85, 1.12] | [0.82, 1.17] | [0.78, 1.20]
# }
```
