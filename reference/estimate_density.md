# Density Estimation

This function is a wrapper over different methods of density estimation.
By default, it uses the base R `density` with by default uses a
different smoothing bandwidth (`"SJ"`) from the legacy default
implemented the base R `density` function (`"nrd0"`). However, Deng and
Wickham suggest that `method = "KernSmooth"` is the fastest and the most
accurate.

## Usage

``` r
estimate_density(x, ...)

# S3 method for class 'data.frame'
estimate_density(
  x,
  method = "kernel",
  precision = 2^10,
  extend = FALSE,
  extend_scale = 0.1,
  bw = "SJ",
  ci = NULL,
  select = NULL,
  by = NULL,
  rvar_col = NULL,
  ...
)

# S3 method for class 'brmsfit'
estimate_density(
  x,
  method = "kernel",
  precision = 2^10,
  extend = FALSE,
  extend_scale = 0.1,
  bw = "SJ",
  effects = "fixed",
  component = "conditional",
  parameters = NULL,
  ...
)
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

- method:

  Density estimation method. Can be `"kernel"` (default), `"logspline"`
  or `"KernSmooth"`.

- precision:

  Number of points of density data. See the `n` parameter in `density`.

- extend:

  Extend the range of the x axis by a factor of `extend_scale`.

- extend_scale:

  Ratio of range by which to extend the x axis. A value of `0.1` means
  that the x axis will be extended by `1/10` of the range of the data.

- bw:

  See the eponymous argument in `density`. Here, the default has been
  changed for `"SJ"`, which is recommended.

- ci:

  The confidence interval threshold. Only used when `method = "kernel"`.
  This feature is experimental, use with caution.

- select:

  Character vector of column names. If `NULL` (the default), all numeric
  variables will be selected. Other arguments from
  [`datawizard::extract_column_names()`](https://easystats.github.io/datawizard/reference/extract_column_names.html)
  (such as `exclude`) can also be used.

- by:

  Optional character vector. If not `NULL` and input is a data frame,
  density estimation is performed for each group (subsets) indicated by
  `by`. See examples.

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

## References

Deng, H., & Wickham, H. (2011). Density estimation in R. Electronic
publication.

## Examples

``` r
library(bayestestR)

set.seed(1)
x <- rnorm(250, mean = 1)

# Basic usage
density_kernel <- estimate_density(x) # default method is "kernel"

hist(x, prob = TRUE)
lines(density_kernel$x, density_kernel$y, col = "black", lwd = 2)
lines(density_kernel$x, density_kernel$CI_low, col = "gray", lty = 2)
lines(density_kernel$x, density_kernel$CI_high, col = "gray", lty = 2)
legend("topright",
  legend = c("Estimate", "95% CI"),
  col = c("black", "gray"), lwd = 2, lty = c(1, 2)
)


# Other Methods
density_logspline <- estimate_density(x, method = "logspline")
density_KernSmooth <- estimate_density(x, method = "KernSmooth")
density_mixture <- estimate_density(x, method = "mixture")


hist(x, prob = TRUE)
lines(density_kernel$x, density_kernel$y, col = "black", lwd = 2)
lines(density_logspline$x, density_logspline$y, col = "red", lwd = 2)
lines(density_KernSmooth$x, density_KernSmooth$y, col = "blue", lwd = 2)
lines(density_mixture$x, density_mixture$y, col = "green", lwd = 2)


# Extension
density_extended <- estimate_density(x, extend = TRUE)
density_default <- estimate_density(x, extend = FALSE)

hist(x, prob = TRUE)
lines(density_extended$x, density_extended$y, col = "red", lwd = 3)
lines(density_default$x, density_default$y, col = "black", lwd = 3)


# Multiple columns
head(estimate_density(iris))
#>      Parameter        x          y
#> 1 Sepal.Length 4.300000 0.09643086
#> 2 Sepal.Length 4.303519 0.09759152
#> 3 Sepal.Length 4.307038 0.09875679
#> 4 Sepal.Length 4.310557 0.09993469
#> 5 Sepal.Length 4.314076 0.10111692
#> 6 Sepal.Length 4.317595 0.10230788
head(estimate_density(iris, select = "Sepal.Width"))
#>     Parameter        x          y
#> 1 Sepal.Width 2.000000 0.04647877
#> 2 Sepal.Width 2.002346 0.04729167
#> 3 Sepal.Width 2.004692 0.04811925
#> 4 Sepal.Width 2.007038 0.04895638
#> 5 Sepal.Width 2.009384 0.04980346
#> 6 Sepal.Width 2.011730 0.05066768

# Grouped data
head(estimate_density(iris, by = "Species"))
#>      Parameter        x         y Species
#> 1 Sepal.Length 4.300000 0.2354858  setosa
#> 2 Sepal.Length 4.301466 0.2374750  setosa
#> 3 Sepal.Length 4.302933 0.2394634  setosa
#> 4 Sepal.Length 4.304399 0.2414506  setosa
#> 5 Sepal.Length 4.305865 0.2434373  setosa
#> 6 Sepal.Length 4.307331 0.2454216  setosa
head(estimate_density(iris$Petal.Width, by = iris$Species))
#>           x        y  Group
#> 1 0.1000000 9.011849 setosa
#> 2 0.1004888 8.955321 setosa
#> 3 0.1009775 8.792006 setosa
#> 4 0.1014663 8.527789 setosa
#> 5 0.1019550 8.171922 setosa
#> 6 0.1024438 7.736494 setosa
# \donttest{
# rstanarm models
# -----------------------------------------------
library(rstanarm)
model <- suppressWarnings(
  stan_glm(mpg ~ wt + gear, data = mtcars, chains = 2, iter = 200, refresh = 0)
)
head(estimate_density(model))
#>     Parameter        x           y
#> 1 (Intercept) 24.19242 0.002028542
#> 2 (Intercept) 24.22067 0.002051099
#> 3 (Intercept) 24.24892 0.002073742
#> 4 (Intercept) 24.27717 0.002096471
#> 5 (Intercept) 24.30542 0.002119371
#> 6 (Intercept) 24.33367 0.002142358

library(emmeans)
head(estimate_density(emtrends(model, ~1, "wt", data = mtcars)))
#>        X1         x          y
#> 1 overall -7.810281 0.01753665
#> 2 overall -7.806283 0.01762645
#> 3 overall -7.802285 0.01771463
#> 4 overall -7.798287 0.01780030
#> 5 overall -7.794289 0.01788463
#> 6 overall -7.790292 0.01796733

# brms models
# -----------------------------------------------
library(brms)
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
#> Chain 1:  Elapsed Time: 0.012 seconds (Warm-up)
#> Chain 1:                0.01 seconds (Sampling)
#> Chain 1:                0.022 seconds (Total)
#> Chain 1: 
#> 
#> SAMPLING FOR MODEL 'anon_model' NOW (CHAIN 2).
#> Chain 2: 
#> Chain 2: Gradient evaluation took 2e-06 seconds
#> Chain 2: 1000 transitions using 10 leapfrog steps per transition would take 0.02 seconds.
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
#> Chain 2:                0.011 seconds (Sampling)
#> Chain 2:                0.024 seconds (Total)
#> Chain 2: 
#> 
#> SAMPLING FOR MODEL 'anon_model' NOW (CHAIN 3).
#> Chain 3: 
#> Chain 3: Gradient evaluation took 2.5e-05 seconds
#> Chain 3: 1000 transitions using 10 leapfrog steps per transition would take 0.25 seconds.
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
#> Chain 3:  Elapsed Time: 0.012 seconds (Warm-up)
#> Chain 3:                0.012 seconds (Sampling)
#> Chain 3:                0.024 seconds (Total)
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
#> Chain 4:  Elapsed Time: 0.012 seconds (Warm-up)
#> Chain 4:                0.01 seconds (Sampling)
#> Chain 4:                0.022 seconds (Total)
#> Chain 4: 
estimate_density(model)
#>        Parameter             x            y
#> 1    b_Intercept 33.8533592681 0.0015276047
#> 2    b_Intercept 33.8657967774 0.0015671741
#> 3    b_Intercept 33.8782342867 0.0016063987
#> 4    b_Intercept 33.8906717960 0.0016452342
#> 5    b_Intercept 33.9031093053 0.0016836380
#> 6    b_Intercept 33.9155468146 0.0017215698
#> 7    b_Intercept 33.9279843239 0.0017589020
#> 8    b_Intercept 33.9404218332 0.0017956021
#> 9    b_Intercept 33.9528593425 0.0018317059
#> 10   b_Intercept 33.9652968518 0.0018671891
#> 11   b_Intercept 33.9777343611 0.0019020310
#> 12   b_Intercept 33.9901718704 0.0019362136
#> 13   b_Intercept 34.0026093797 0.0019695335
#> 14   b_Intercept 34.0150468890 0.0020021729
#> 15   b_Intercept 34.0274843983 0.0020341338
#> 16   b_Intercept 34.0399219076 0.0020654227
#> 17   b_Intercept 34.0523594169 0.0020960504
#> 18   b_Intercept 34.0647969262 0.0021259561
#> 19   b_Intercept 34.0772344354 0.0021551579
#> 20   b_Intercept 34.0896719447 0.0021837890
#> 21   b_Intercept 34.1021094540 0.0022118870
#> 22   b_Intercept 34.1145469633 0.0022394937
#> 23   b_Intercept 34.1269844726 0.0022666557
#> 24   b_Intercept 34.1394219819 0.0022933523
#> 25   b_Intercept 34.1518594912 0.0023197501
#> 26   b_Intercept 34.1642970005 0.0023459287
#> 27   b_Intercept 34.1767345098 0.0023719592
#> 28   b_Intercept 34.1891720191 0.0023979163
#> 29   b_Intercept 34.2016095284 0.0024238903
#> 30   b_Intercept 34.2140470377 0.0024500221
#> 31   b_Intercept 34.2264845470 0.0024763988
#> 32   b_Intercept 34.2389220563 0.0025031128
#> 33   b_Intercept 34.2513595656 0.0025302583
#> 34   b_Intercept 34.2637970749 0.0025579317
#> 35   b_Intercept 34.2762345842 0.0025864004
#> 36   b_Intercept 34.2886720935 0.0026157173
#> 37   b_Intercept 34.3011096028 0.0026459393
#> 38   b_Intercept 34.3135471121 0.0026771669
#> 39   b_Intercept 34.3259846214 0.0027095007
#> 40   b_Intercept 34.3384221307 0.0027431158
#> 41   b_Intercept 34.3508596399 0.0027783842
#> 42   b_Intercept 34.3632971492 0.0028151268
#> 43   b_Intercept 34.3757346585 0.0028534353
#> 44   b_Intercept 34.3881721678 0.0028933984
#> 45   b_Intercept 34.4006096771 0.0029351020
#> 46   b_Intercept 34.4130471864 0.0029789774
#> 47   b_Intercept 34.4254846957 0.0030249973
#> 48   b_Intercept 34.4379222050 0.0030730414
#> 49   b_Intercept 34.4503597143 0.0031231719
#> 50   b_Intercept 34.4627972236 0.0031754464
#> 51   b_Intercept 34.4752347329 0.0032299658
#> 52   b_Intercept 34.4876722422 0.0032873293
#> 53   b_Intercept 34.5001097515 0.0033469976
#> 54   b_Intercept 34.5125472608 0.0034089959
#> 55   b_Intercept 34.5249847701 0.0034733431
#> 56   b_Intercept 34.5374222794 0.0035400523
#> 57   b_Intercept 34.5498597887 0.0036094719
#> 58   b_Intercept 34.5622972980 0.0036815738
#> 59   b_Intercept 34.5747348073 0.0037560186
#> 60   b_Intercept 34.5871723166 0.0038327834
#> 61   b_Intercept 34.5996098259 0.0039118394
#> 62   b_Intercept 34.6120473351 0.0039931520
#> 63   b_Intercept 34.6244848444 0.0040772498
#> 64   b_Intercept 34.6369223537 0.0041634992
#> 65   b_Intercept 34.6493598630 0.0042518109
#> 66   b_Intercept 34.6617973723 0.0043421200
#> 67   b_Intercept 34.6742348816 0.0044343568
#> 68   b_Intercept 34.6866723909 0.0045286383
#> 69   b_Intercept 34.6991099002 0.0046249443
#> 70   b_Intercept 34.7115474095 0.0047228740
#> 71   b_Intercept 34.7239849188 0.0048223385
#> 72   b_Intercept 34.7364224281 0.0049232467
#> 73   b_Intercept 34.7488599374 0.0050255059
#> 74   b_Intercept 34.7612974467 0.0051292771
#> 75   b_Intercept 34.7737349560 0.0052341932
#> 76   b_Intercept 34.7861724653 0.0053401011
#> 77   b_Intercept 34.7986099746 0.0054469066
#> 78   b_Intercept 34.8110474839 0.0055545169
#> 79   b_Intercept 34.8234849932 0.0056628847
#> 80   b_Intercept 34.8359225025 0.0057719544
#> 81   b_Intercept 34.8483600118 0.0058815005
#> 82   b_Intercept 34.8607975211 0.0059914457
#> 83   b_Intercept 34.8732350304 0.0061017168
#> 84   b_Intercept 34.8856725396 0.0062122448
#> 85   b_Intercept 34.8981100489 0.0063229863
#> 86   b_Intercept 34.9105475582 0.0064338405
#> 87   b_Intercept 34.9229850675 0.0065447505
#> 88   b_Intercept 34.9354225768 0.0066556804
#> 89   b_Intercept 34.9478600861 0.0067666009
#> 90   b_Intercept 34.9602975954 0.0068774873
#> 91   b_Intercept 34.9727351047 0.0069883157
#> 92   b_Intercept 34.9851726140 0.0070990995
#> 93   b_Intercept 34.9976101233 0.0072098525
#> 94   b_Intercept 35.0100476326 0.0073205961
#> 95   b_Intercept 35.0224851419 0.0074313593
#> 96   b_Intercept 35.0349226512 0.0075422026
#> 97   b_Intercept 35.0473601605 0.0076532048
#> 98   b_Intercept 35.0597976698 0.0077644256
#> 99   b_Intercept 35.0722351791 0.0078759405
#> 100  b_Intercept 35.0846726884 0.0079878325
#> 101  b_Intercept 35.0971101977 0.0081001965
#> 102  b_Intercept 35.1095477070 0.0082133389
#> 103  b_Intercept 35.1219852163 0.0083272495
#> 104  b_Intercept 35.1344227256 0.0084420530
#> 105  b_Intercept 35.1468602348 0.0085578798
#> 106  b_Intercept 35.1592977441 0.0086748664
#> 107  b_Intercept 35.1717352534 0.0087933562
#> 108  b_Intercept 35.1841727627 0.0089136185
#> 109  b_Intercept 35.1966102720 0.0090356144
#> 110  b_Intercept 35.2090477813 0.0091595083
#> 111  b_Intercept 35.2214852906 0.0092854679
#> 112  b_Intercept 35.2339227999 0.0094136643
#> 113  b_Intercept 35.2463603092 0.0095449613
#> 114  b_Intercept 35.2587978185 0.0096790524
#> 115  b_Intercept 35.2712353278 0.0098160499
#> 116  b_Intercept 35.2836728371 0.0099561335
#> 117  b_Intercept 35.2961103464 0.0100994830
#> 118  b_Intercept 35.3085478557 0.0102466350
#> 119  b_Intercept 35.3209853650 0.0103981886
#> 120  b_Intercept 35.3334228743 0.0105536765
#> 121  b_Intercept 35.3458603836 0.0107132691
#> 122  b_Intercept 35.3582978929 0.0108771336
#> 123  b_Intercept 35.3707354022 0.0110454340
#> 124  b_Intercept 35.3831729115 0.0112193945
#> 125  b_Intercept 35.3956104208 0.0113985039
#> 126  b_Intercept 35.4080479301 0.0115826180
#> 127  b_Intercept 35.4204854393 0.0117718721
#> 128  b_Intercept 35.4329229486 0.0119663951
#> 129  b_Intercept 35.4453604579 0.0121666533
#> 130  b_Intercept 35.4577979672 0.0123736836
#> 131  b_Intercept 35.4702354765 0.0125863982
#> 132  b_Intercept 35.4826729858 0.0128048846
#> 133  b_Intercept 35.4951104951 0.0130292223
#> 134  b_Intercept 35.5075480044 0.0132594828
#> 135  b_Intercept 35.5199855137 0.0134968510
#> 136  b_Intercept 35.5324230230 0.0137408615
#> 137  b_Intercept 35.5448605323 0.0139909698
#> 138  b_Intercept 35.5572980416 0.0142471966
#> 139  b_Intercept 35.5697355509 0.0145095543
#> 140  b_Intercept 35.5821730602 0.0147782138
#> 141  b_Intercept 35.5946105695 0.0150545407
#> 142  b_Intercept 35.6070480788 0.0153369493
#> 143  b_Intercept 35.6194855881 0.0156253999
#> 144  b_Intercept 35.6319230974 0.0159198437
#> 145  b_Intercept 35.6443606067 0.0162202238
#> 146  b_Intercept 35.6567981160 0.0165273394
#> 147  b_Intercept 35.6692356253 0.0168409420
#> 148  b_Intercept 35.6816731346 0.0171601730
#> 149  b_Intercept 35.6941106438 0.0174849282
#> 150  b_Intercept 35.7065481531 0.0178150961
#> 151  b_Intercept 35.7189856624 0.0181505582
#> 152  b_Intercept 35.7314231717 0.0184925370
#> 153  b_Intercept 35.7438606810 0.0188394713
#> 154  b_Intercept 35.7562981903 0.0191911767
#> 155  b_Intercept 35.7687356996 0.0195474993
#> 156  b_Intercept 35.7811732089 0.0199082798
#> 157  b_Intercept 35.7936107182 0.0202738232
#> 158  b_Intercept 35.8060482275 0.0206440575
#> 159  b_Intercept 35.8184857368 0.0210181029
#> 160  b_Intercept 35.8309232461 0.0213957788
#> 161  b_Intercept 35.8433607554 0.0217769025
#> 162  b_Intercept 35.8557982647 0.0221612894
#> 163  b_Intercept 35.8682357740 0.0225494125
#> 164  b_Intercept 35.8806732833 0.0229404023
#> 165  b_Intercept 35.8931107926 0.0233339467
#> 166  b_Intercept 35.9055483019 0.0237298588
#> 167  b_Intercept 35.9179858112 0.0241279526
#> 168  b_Intercept 35.9304233205 0.0245281852
#> 169  b_Intercept 35.9428608298 0.0249304862
#> 170  b_Intercept 35.9552983390 0.0253342878
#> 171  b_Intercept 35.9677358483 0.0257394188
#> 172  b_Intercept 35.9801733576 0.0261457120
#> 173  b_Intercept 35.9926108669 0.0265530044
#> 174  b_Intercept 36.0050483762 0.0269612590
#> 175  b_Intercept 36.0174858855 0.0273701515
#> 176  b_Intercept 36.0299233948 0.0277794842
#> 177  b_Intercept 36.0423609041 0.0281891262
#> 178  b_Intercept 36.0547984134 0.0285989529
#> 179  b_Intercept 36.0672359227 0.0290088422
#> 180  b_Intercept 36.0796734320 0.0294186243
#> 181  b_Intercept 36.0921109413 0.0298281955
#> 182  b_Intercept 36.1045484506 0.0302374743
#> 183  b_Intercept 36.1169859599 0.0306463866
#> 184  b_Intercept 36.1294234692 0.0310548666
#> 185  b_Intercept 36.1418609785 0.0314627612
#> 186  b_Intercept 36.1542984878 0.0318700371
#> 187  b_Intercept 36.1667359971 0.0322767238
#> 188  b_Intercept 36.1791735064 0.0326828038
#> 189  b_Intercept 36.1916110157 0.0330882681
#> 190  b_Intercept 36.2040485250 0.0334931078
#> 191  b_Intercept 36.2164860343 0.0338971887
#> 192  b_Intercept 36.2289235435 0.0343007064
#> 193  b_Intercept 36.2413610528 0.0347036995
#> 194  b_Intercept 36.2537985621 0.0351062140
#> 195  b_Intercept 36.2662360714 0.0355083036
#> 196  b_Intercept 36.2786735807 0.0359099959
#> 197  b_Intercept 36.2911110900 0.0363114074
#> 198  b_Intercept 36.3035485993 0.0367126768
#> 199  b_Intercept 36.3159861086 0.0371138990
#> 200  b_Intercept 36.3284236179 0.0375151748
#> 201  b_Intercept 36.3408611272 0.0379166114
#> 202  b_Intercept 36.3532986365 0.0383184501
#> 203  b_Intercept 36.3657361458 0.0387207927
#> 204  b_Intercept 36.3781736551 0.0391237666
#> 205  b_Intercept 36.3906111644 0.0395275109
#> 206  b_Intercept 36.4030486737 0.0399321691
#> 207  b_Intercept 36.4154861830 0.0403380226
#> 208  b_Intercept 36.4279236923 0.0407454105
#> 209  b_Intercept 36.4403612016 0.0411543036
#> 210  b_Intercept 36.4527987109 0.0415648701
#> 211  b_Intercept 36.4652362202 0.0419772819
#> 212  b_Intercept 36.4776737295 0.0423917143
#> 213  b_Intercept 36.4901112387 0.0428089132
#> 214  b_Intercept 36.5025487480 0.0432287676
#> 215  b_Intercept 36.5149862573 0.0436513434
#> 216  b_Intercept 36.5274237666 0.0440768351
#> 217  b_Intercept 36.5398612759 0.0445054397
#> 218  b_Intercept 36.5522987852 0.0449376025
#> 219  b_Intercept 36.5647362945 0.0453741534
#> 220  b_Intercept 36.5771738038 0.0458145937
#> 221  b_Intercept 36.5896113131 0.0462591371
#> 222  b_Intercept 36.6020488224 0.0467080000
#> 223  b_Intercept 36.6144863317 0.0471614015
#> 224  b_Intercept 36.6269238410 0.0476205446
#> 225  b_Intercept 36.6393613503 0.0480852853
#> 226  b_Intercept 36.6517988596 0.0485554225
#> 227  b_Intercept 36.6642363689 0.0490311905
#> 228  b_Intercept 36.6766738782 0.0495128255
#> 229  b_Intercept 36.6891113875 0.0500007825
#> 230  b_Intercept 36.7015488968 0.0504967904
#> 231  b_Intercept 36.7139864061 0.0509995828
#> 232  b_Intercept 36.7264239154 0.0515094081
#> 233  b_Intercept 36.7388614247 0.0520265161
#> 234  b_Intercept 36.7512989340 0.0525511580
#> 235  b_Intercept 36.7637364432 0.0530848700
#> 236  b_Intercept 36.7761739525 0.0536277934
#> 237  b_Intercept 36.7886114618 0.0541792091
#> 238  b_Intercept 36.8010489711 0.0547393707
#> 239  b_Intercept 36.8134864804 0.0553085314
#> 240  b_Intercept 36.8259239897 0.0558869433
#> 241  b_Intercept 36.8383614990 0.0564776400
#> 242  b_Intercept 36.8507990083 0.0570782859
#> 243  b_Intercept 36.8632365176 0.0576891136
#> 244  b_Intercept 36.8756740269 0.0583103607
#> 245  b_Intercept 36.8881115362 0.0589422605
#> 246  b_Intercept 36.9005490455 0.0595864149
#> 247  b_Intercept 36.9129865548 0.0602435703
#> 248  b_Intercept 36.9254240641 0.0609122019
#> 249  b_Intercept 36.9378615734 0.0615925076
#> 250  b_Intercept 36.9502990827 0.0622846769
#> 251  b_Intercept 36.9627365920 0.0629888911
#> 252  b_Intercept 36.9751741013 0.0637083866
#> 253  b_Intercept 36.9876116106 0.0644407984
#> 254  b_Intercept 37.0000491199 0.0651858246
#> 255  b_Intercept 37.0124866292 0.0659435831
#> 256  b_Intercept 37.0249241384 0.0667141793
#> 257  b_Intercept 37.0373616477 0.0674988521
#> 258  b_Intercept 37.0497991570 0.0682990683
#> 259  b_Intercept 37.0622366663 0.0691123687
#> 260  b_Intercept 37.0746741756 0.0699387732
#> 261  b_Intercept 37.0871116849 0.0707782853
#> 262  b_Intercept 37.0995491942 0.0716308923
#> 263  b_Intercept 37.1119867035 0.0724993008
#> 264  b_Intercept 37.1244242128 0.0733815645
#> 265  b_Intercept 37.1368617221 0.0742766771
#> 266  b_Intercept 37.1492992314 0.0751845220
#> 267  b_Intercept 37.1617367407 0.0761049645
#> 268  b_Intercept 37.1741742500 0.0770385042
#> 269  b_Intercept 37.1866117593 0.0779869816
#> 270  b_Intercept 37.1990492686 0.0789473475
#> 271  b_Intercept 37.2114867779 0.0799193584
#> 272  b_Intercept 37.2239242872 0.0809027530
#> 273  b_Intercept 37.2363617965 0.0818972519
#> 274  b_Intercept 37.2487993058 0.0829043737
#> 275  b_Intercept 37.2612368151 0.0839228267
#> 276  b_Intercept 37.2736743244 0.0849511337
#> 277  b_Intercept 37.2861118337 0.0859889167
#> 278  b_Intercept 37.2985493429 0.0870357829
#> 279  b_Intercept 37.3109868522 0.0880914802
#> 280  b_Intercept 37.3234243615 0.0891573517
#> 281  b_Intercept 37.3358618708 0.0902306728
#> 282  b_Intercept 37.3482993801 0.0913109741
#> 283  b_Intercept 37.3607368894 0.0923977760
#> 284  b_Intercept 37.3731743987 0.0934905893
#> 285  b_Intercept 37.3856119080 0.0945895851
#> 286  b_Intercept 37.3980494173 0.0956939294
#> 287  b_Intercept 37.4104869266 0.0968023498
#> 288  b_Intercept 37.4229244359 0.0979143188
#> 289  b_Intercept 37.4353619452 0.0990293058
#> 290  b_Intercept 37.4477994545 0.1001467775
#> 291  b_Intercept 37.4602369638 0.1012664672
#> 292  b_Intercept 37.4726744731 0.1023871821
#> 293  b_Intercept 37.4851119824 0.1035083660
#> 294  b_Intercept 37.4975494917 0.1046294927
#> 295  b_Intercept 37.5099870010 0.1057500405
#> 296  b_Intercept 37.5224245103 0.1068692904
#> 297  b_Intercept 37.5348620196 0.1079863462
#> 298  b_Intercept 37.5472995289 0.1091009235
#> 299  b_Intercept 37.5597370381 0.1102125465
#> 300  b_Intercept 37.5721745474 0.1113207502
#> 301  b_Intercept 37.5846120567 0.1124250807
#> 302  b_Intercept 37.5970495660 0.1135239342
#> 303  b_Intercept 37.6094870753 0.1146175182
#> 304  b_Intercept 37.6219245846 0.1157056657
#> 305  b_Intercept 37.6343620939 0.1167880054
#> 306  b_Intercept 37.6467996032 0.1178641819
#> 307  b_Intercept 37.6592371125 0.1189333424
#> 308  b_Intercept 37.6716746218 0.1199940995
#> 309  b_Intercept 37.6841121311 0.1210475347
#> 310  b_Intercept 37.6965496404 0.1220933953
#> 311  b_Intercept 37.7089871497 0.1231314468
#> 312  b_Intercept 37.7214246590 0.1241614734
#> 313  b_Intercept 37.7338621683 0.1251816051
#> 314  b_Intercept 37.7462996776 0.1261925396
#> 315  b_Intercept 37.7587371869 0.1271948444
#> 316  b_Intercept 37.7711746962 0.1281884131
#> 317  b_Intercept 37.7836122055 0.1291731574
#> 318  b_Intercept 37.7960497148 0.1301486539
#> 319  b_Intercept 37.8084872241 0.1311130382
#> 320  b_Intercept 37.8209247334 0.1320684553
#> 321  b_Intercept 37.8333622426 0.1330149193
#> 322  b_Intercept 37.8457997519 0.1339524602
#> 323  b_Intercept 37.8582372612 0.1348811237
#> 324  b_Intercept 37.8706747705 0.1357995603
#> 325  b_Intercept 37.8831122798 0.1367083024
#> 326  b_Intercept 37.8955497891 0.1376085047
#> 327  b_Intercept 37.9079872984 0.1385002957
#> 328  b_Intercept 37.9204248077 0.1393838158
#> 329  b_Intercept 37.9328623170 0.1402591771
#> 330  b_Intercept 37.9452998263 0.1411244854
#> 331  b_Intercept 37.9577373356 0.1419821715
#> 332  b_Intercept 37.9701748449 0.1428324369
#> 333  b_Intercept 37.9826123542 0.1436754914
#> 334  b_Intercept 37.9950498635 0.1445115527
#> 335  b_Intercept 38.0074873728 0.1453400250
#> 336  b_Intercept 38.0199248821 0.1461611275
#> 337  b_Intercept 38.0323623914 0.1469761347
#> 338  b_Intercept 38.0447999007 0.1477853003
#> 339  b_Intercept 38.0572374100 0.1485888827
#> 340  b_Intercept 38.0696749193 0.1493871442
#> 341  b_Intercept 38.0821124286 0.1501791989
#> 342  b_Intercept 38.0945499379 0.1509665398
#> 343  b_Intercept 38.1069874471 0.1517495882
#> 344  b_Intercept 38.1194249564 0.1525286223
#> 345  b_Intercept 38.1318624657 0.1533039218
#> 346  b_Intercept 38.1442999750 0.1540754831
#> 347  b_Intercept 38.1567374843 0.1548434547
#> 348  b_Intercept 38.1691749936 0.1556087571
#> 349  b_Intercept 38.1816125029 0.1563716722
#> 350  b_Intercept 38.1940500122 0.1571324809
#> 351  b_Intercept 38.2064875215 0.1578914637
#> 352  b_Intercept 38.2189250308 0.1586486651
#> 353  b_Intercept 38.2313625401 0.1594047178
#> 354  b_Intercept 38.2438000494 0.1601599865
#> 355  b_Intercept 38.2562375587 0.1609147407
#> 356  b_Intercept 38.2686750680 0.1616692466
#> 357  b_Intercept 38.2811125773 0.1624237912
#> 358  b_Intercept 38.2935500866 0.1631788171
#> 359  b_Intercept 38.3059875959 0.1639345646
#> 360  b_Intercept 38.3184251052 0.1646912774
#> 361  b_Intercept 38.3308626145 0.1654491939
#> 362  b_Intercept 38.3433001238 0.1662085475
#> 363  b_Intercept 38.3557376331 0.1669699351
#> 364  b_Intercept 38.3681751423 0.1677335384
#> 365  b_Intercept 38.3806126516 0.1684993912
#> 366  b_Intercept 38.3930501609 0.1692676874
#> 367  b_Intercept 38.4054876702 0.1700386134
#> 368  b_Intercept 38.4179251795 0.1708124242
#> 369  b_Intercept 38.4303626888 0.1715900519
#> 370  b_Intercept 38.4428001981 0.1723709195
#> 371  b_Intercept 38.4552377074 0.1731551582
#> 372  b_Intercept 38.4676752167 0.1739428885
#> 373  b_Intercept 38.4801127260 0.1747342198
#> 374  b_Intercept 38.4925502353 0.1755298176
#> 375  b_Intercept 38.5049877446 0.1763297387
#> 376  b_Intercept 38.5174252539 0.1771335418
#> 377  b_Intercept 38.5298627632 0.1779412641
#> 378  b_Intercept 38.5423002725 0.1787529290
#> 379  b_Intercept 38.5547377818 0.1795685468
#> 380  b_Intercept 38.5671752911 0.1803891701
#> 381  b_Intercept 38.5796128004 0.1812137149
#> 382  b_Intercept 38.5920503097 0.1820420862
#> 383  b_Intercept 38.6044878190 0.1828742099
#> 384  b_Intercept 38.6169253283 0.1837099973
#> 385  b_Intercept 38.6293628376 0.1845497284
#> 386  b_Intercept 38.6418003468 0.1853933759
#> 387  b_Intercept 38.6542378561 0.1862401894
#> 388  b_Intercept 38.6666753654 0.1870899937
#> 389  b_Intercept 38.6791128747 0.1879425997
#> 390  b_Intercept 38.6915503840 0.1887978038
#> 391  b_Intercept 38.7039878933 0.1896558528
#> 392  b_Intercept 38.7164254026 0.1905159424
#> 393  b_Intercept 38.7288629119 0.1913777032
#> 394  b_Intercept 38.7413004212 0.1922408534
#> 395  b_Intercept 38.7537379305 0.1931050986
#> 396  b_Intercept 38.7661754398 0.1939701566
#> 397  b_Intercept 38.7786129491 0.1948355729
#> 398  b_Intercept 38.7910504584 0.1957008473
#> 399  b_Intercept 38.8034879677 0.1965656215
#> 400  b_Intercept 38.8159254770 0.1974295278
#> 401  b_Intercept 38.8283629863 0.1982921895
#> 402  b_Intercept 38.8408004956 0.1991527543
#> 403  b_Intercept 38.8532380049 0.2000108396
#> 404  b_Intercept 38.8656755142 0.2008661676
#> 405  b_Intercept 38.8781130235 0.2017183196
#> 406  b_Intercept 38.8905505328 0.2025668710
#> 407  b_Intercept 38.9029880420 0.2034111804
#> 408  b_Intercept 38.9154255513 0.2042497274
#> 409  b_Intercept 38.9278630606 0.2050830229
#> 410  b_Intercept 38.9403005699 0.2059106208
#> 411  b_Intercept 38.9527380792 0.2067320734
#> 412  b_Intercept 38.9651755885 0.2075469317
#> 413  b_Intercept 38.9776130978 0.2083534331
#> 414  b_Intercept 38.9900506071 0.2091512866
#> 415  b_Intercept 39.0024881164 0.2099408451
#> 416  b_Intercept 39.0149256257 0.2107216621
#> 417  b_Intercept 39.0273631350 0.2114932931
#> 418  b_Intercept 39.0398006443 0.2122551823
#> 419  b_Intercept 39.0522381536 0.2130040693
#> 420  b_Intercept 39.0646756629 0.2137421259
#> 421  b_Intercept 39.0771131722 0.2144689315
#> 422  b_Intercept 39.0895506815 0.2151840716
#> 423  b_Intercept 39.1019881908 0.2158871381
#> 424  b_Intercept 39.1144257001 0.2165759714
#> 425  b_Intercept 39.1268632094 0.2172498050
#> 426  b_Intercept 39.1393007187 0.2179101074
#> 427  b_Intercept 39.1517382280 0.2185565201
#> 428  b_Intercept 39.1641757373 0.2191886948
#> 429  b_Intercept 39.1766132465 0.2198062940
#> 430  b_Intercept 39.1890507558 0.2204050177
#> 431  b_Intercept 39.2014882651 0.2209879594
#> 432  b_Intercept 39.2139257744 0.2215551913
#> 433  b_Intercept 39.2263632837 0.2221064516
#> 434  b_Intercept 39.2388007930 0.2226414934
#> 435  b_Intercept 39.2512383023 0.2231584079
#> 436  b_Intercept 39.2636758116 0.2236555323
#> 437  b_Intercept 39.2761133209 0.2241356770
#> 438  b_Intercept 39.2885508302 0.2245986914
#> 439  b_Intercept 39.3009883395 0.2250444423
#> 440  b_Intercept 39.3134258488 0.2254728148
#> 441  b_Intercept 39.3258633581 0.2258797887
#> 442  b_Intercept 39.3383008674 0.2262681796
#> 443  b_Intercept 39.3507383767 0.2266389712
#> 444  b_Intercept 39.3631758860 0.2269921597
#> 445  b_Intercept 39.3756133953 0.2273277604
#> 446  b_Intercept 39.3880509046 0.2276446615
#> 447  b_Intercept 39.4004884139 0.2279403564
#> 448  b_Intercept 39.4129259232 0.2282187284
#> 449  b_Intercept 39.4253634325 0.2284799037
#> 450  b_Intercept 39.4378009417 0.2287240261
#> 451  b_Intercept 39.4502384510 0.2289512572
#> 452  b_Intercept 39.4626759603 0.2291586840
#> 453  b_Intercept 39.4751134696 0.2293482434
#> 454  b_Intercept 39.4875509789 0.2295217045
#> 455  b_Intercept 39.4999884882 0.2296793185
#> 456  b_Intercept 39.5124259975 0.2298213496
#> 457  b_Intercept 39.5248635068 0.2299476070
#> 458  b_Intercept 39.5373010161 0.2300552645
#> 459  b_Intercept 39.5497385254 0.2301484502
#> 460  b_Intercept 39.5621760347 0.2302274820
#> 461  b_Intercept 39.5746135440 0.2302926830
#> 462  b_Intercept 39.5870510533 0.2303443806
#> 463  b_Intercept 39.5994885626 0.2303809516
#> 464  b_Intercept 39.6119260719 0.2304032873
#> 465  b_Intercept 39.6243635812 0.2304133711
#> 466  b_Intercept 39.6368010905 0.2304115281
#> 467  b_Intercept 39.6492385998 0.2303980787
#> 468  b_Intercept 39.6616761091 0.2303733377
#> 469  b_Intercept 39.6741136184 0.2303347036
#> 470  b_Intercept 39.6865511277 0.2302855634
#> 471  b_Intercept 39.6989886370 0.2302262173
#> 472  b_Intercept 39.7114261462 0.2301569193
#> 473  b_Intercept 39.7238636555 0.2300779097
#> 474  b_Intercept 39.7363011648 0.2299883103
#> 475  b_Intercept 39.7487386741 0.2298880531
#> 476  b_Intercept 39.7611761834 0.2297788153
#> 477  b_Intercept 39.7736136927 0.2296607373
#> 478  b_Intercept 39.7860512020 0.2295339398
#> 479  b_Intercept 39.7984887113 0.2293985245
#> 480  b_Intercept 39.8109262206 0.2292525105
#> 481  b_Intercept 39.8233637299 0.2290977079
#> 482  b_Intercept 39.8358012392 0.2289344373
#> 483  b_Intercept 39.8482387485 0.2287626806
#> 484  b_Intercept 39.8606762578 0.2285823997
#> 485  b_Intercept 39.8731137671 0.2283927881
#> 486  b_Intercept 39.8855512764 0.2281927550
#> 487  b_Intercept 39.8979887857 0.2279838458
#> 488  b_Intercept 39.9104262950 0.2277659146
#> 489  b_Intercept 39.9228638043 0.2275388002
#> 490  b_Intercept 39.9353013136 0.2273023265
#> 491  b_Intercept 39.9477388229 0.2270542304
#> 492  b_Intercept 39.9601763322 0.2267955123
#> 493  b_Intercept 39.9726138414 0.2265266290
#> 494  b_Intercept 39.9850513507 0.2262473412
#> 495  b_Intercept 39.9974888600 0.2259574033
#> 496  b_Intercept 40.0099263693 0.2256559837
#> 497  b_Intercept 40.0223638786 0.2253407042
#> 498  b_Intercept 40.0348013879 0.2250138122
#> 499  b_Intercept 40.0472388972 0.2246750548
#> 500  b_Intercept 40.0596764065 0.2243241833
#> 501  b_Intercept 40.0721139158 0.2239609543
#> 502  b_Intercept 40.0845514251 0.2235828668
#> 503  b_Intercept 40.0969889344 0.2231904535
#> 504  b_Intercept 40.1094264437 0.2227848585
#> 505  b_Intercept 40.1218639530 0.2223658985
#> 506  b_Intercept 40.1343014623 0.2219334049
#> 507  b_Intercept 40.1467389716 0.2214869861
#> 508  b_Intercept 40.1591764809 0.2210230486
#> 509  b_Intercept 40.1716139902 0.2205451182
#> 510  b_Intercept 40.1840514995 0.2200531320
#> 511  b_Intercept 40.1964890088 0.2195470480
#> 512  b_Intercept 40.2089265181 0.2190268449
#> 513  b_Intercept 40.2213640274 0.2184905505
#> 514  b_Intercept 40.2338015367 0.2179382337
#> 515  b_Intercept 40.2462390459 0.2173719632
#> 516  b_Intercept 40.2586765552 0.2167918485
#> 517  b_Intercept 40.2711140645 0.2161980216
#> 518  b_Intercept 40.2835515738 0.2155906363
#> 519  b_Intercept 40.2959890831 0.2149664439
#> 520  b_Intercept 40.3084265924 0.2143290375
#> 521  b_Intercept 40.3208641017 0.2136789018
#> 522  b_Intercept 40.3333016110 0.2130163121
#> 523  b_Intercept 40.3457391203 0.2123415616
#> 524  b_Intercept 40.3581766296 0.2116537608
#> 525  b_Intercept 40.3706141389 0.2109526566
#> 526  b_Intercept 40.3830516482 0.2102406820
#> 527  b_Intercept 40.3954891575 0.2095182198
#> 528  b_Intercept 40.4079266668 0.2087856643
#> 529  b_Intercept 40.4203641761 0.2080434203
#> 530  b_Intercept 40.4328016854 0.2072899452
#> 531  b_Intercept 40.4452391947 0.2065274921
#> 532  b_Intercept 40.4576767040 0.2057569711
#> 533  b_Intercept 40.4701142133 0.2049788248
#> 534  b_Intercept 40.4825517226 0.2041934977
#> 535  b_Intercept 40.4949892319 0.2034010010
#> 536  b_Intercept 40.5074267412 0.2026011645
#> 537  b_Intercept 40.5198642504 0.2017958274
#> 538  b_Intercept 40.5323017597 0.2009854256
#> 539  b_Intercept 40.5447392690 0.2001703893
#> 540  b_Intercept 40.5571767783 0.1993511429
#> 541  b_Intercept 40.5696142876 0.1985274943
#> 542  b_Intercept 40.5820517969 0.1977004492
#> 543  b_Intercept 40.5944893062 0.1968707055
#> 544  b_Intercept 40.6069268155 0.1960386337
#> 545  b_Intercept 40.6193643248 0.1952045926
#> 546  b_Intercept 40.6318018341 0.1943688857
#> 547  b_Intercept 40.6442393434 0.1935317427
#> 548  b_Intercept 40.6566768527 0.1926938485
#> 549  b_Intercept 40.6691143620 0.1918554822
#> 550  b_Intercept 40.6815518713 0.1910169079
#> 551  b_Intercept 40.6939893806 0.1901783746
#> 552  b_Intercept 40.7064268899 0.1893402124
#> 553  b_Intercept 40.7188643992 0.1885027229
#> 554  b_Intercept 40.7313019085 0.1876660394
#> 555  b_Intercept 40.7437394178 0.1868303170
#> 556  b_Intercept 40.7561769271 0.1859956951
#> 557  b_Intercept 40.7686144364 0.1851623010
#> 558  b_Intercept 40.7810519456 0.1843306430
#> 559  b_Intercept 40.7934894549 0.1835004420
#> 560  b_Intercept 40.8059269642 0.1826717433
#> 561  b_Intercept 40.8183644735 0.1818445770
#> 562  b_Intercept 40.8308019828 0.1810189580
#> 563  b_Intercept 40.8432394921 0.1801950760
#> 564  b_Intercept 40.8556770014 0.1793729297
#> 565  b_Intercept 40.8681145107 0.1785522248
#> 566  b_Intercept 40.8805520200 0.1777328923
#> 567  b_Intercept 40.8929895293 0.1769148499
#> 568  b_Intercept 40.9054270386 0.1760980028
#> 569  b_Intercept 40.9178645479 0.1752824574
#> 570  b_Intercept 40.9303020572 0.1744677959
#> 571  b_Intercept 40.9427395665 0.1736538345
#> 572  b_Intercept 40.9551770758 0.1728404121
#> 573  b_Intercept 40.9676145851 0.1720273579
#> 574  b_Intercept 40.9800520944 0.1712144820
#> 575  b_Intercept 40.9924896037 0.1704014773
#> 576  b_Intercept 41.0049271130 0.1695881023
#> 577  b_Intercept 41.0173646223 0.1687741404
#> 578  b_Intercept 41.0298021316 0.1679593691
#> 579  b_Intercept 41.0422396409 0.1671435609
#> 580  b_Intercept 41.0546771501 0.1663261225
#> 581  b_Intercept 41.0671146594 0.1655068987
#> 582  b_Intercept 41.0795521687 0.1646857333
#> 583  b_Intercept 41.0919896780 0.1638623806
#> 584  b_Intercept 41.1044271873 0.1630365942
#> 585  b_Intercept 41.1168646966 0.1622079523
#> 586  b_Intercept 41.1293022059 0.1613755901
#> 587  b_Intercept 41.1417397152 0.1605398693
#> 588  b_Intercept 41.1541772245 0.1597005522
#> 589  b_Intercept 41.1666147338 0.1588574052
#> 590  b_Intercept 41.1790522431 0.1580101992
#> 591  b_Intercept 41.1914897524 0.1571578728
#> 592  b_Intercept 41.2039272617 0.1563004526
#> 593  b_Intercept 41.2163647710 0.1554381750
#> 594  b_Intercept 41.2288022803 0.1545708510
#> 595  b_Intercept 41.2412397896 0.1536983008
#> 596  b_Intercept 41.2536772989 0.1528202236
#> 597  b_Intercept 41.2661148082 0.1519350857
#> 598  b_Intercept 41.2785523175 0.1510441510
#> 599  b_Intercept 41.2909898268 0.1501473044
#> 600  b_Intercept 41.3034273361 0.1492444438
#> 601  b_Intercept 41.3158648453 0.1483354801
#> 602  b_Intercept 41.3283023546 0.1474194220
#> 603  b_Intercept 41.3407398639 0.1464962696
#> 604  b_Intercept 41.3531773732 0.1455668363
#> 605  b_Intercept 41.3656148825 0.1446311191
#> 606  b_Intercept 41.3780523918 0.1436891311
#> 607  b_Intercept 41.3904899011 0.1427409008
#> 608  b_Intercept 41.4029274104 0.1417848401
#> 609  b_Intercept 41.4153649197 0.1408226574
#> 610  b_Intercept 41.4278024290 0.1398545296
#> 611  b_Intercept 41.4402399383 0.1388805812
#> 612  b_Intercept 41.4526774476 0.1379009529
#> 613  b_Intercept 41.4651149569 0.1369152147
#> 614  b_Intercept 41.4775524662 0.1359233589
#> 615  b_Intercept 41.4899899755 0.1349265305
#> 616  b_Intercept 41.5024274848 0.1339249621
#> 617  b_Intercept 41.5148649941 0.1329189008
#> 618  b_Intercept 41.5273025034 0.1319086079
#> 619  b_Intercept 41.5397400127 0.1308935501
#> 620  b_Intercept 41.5521775220 0.1298748996
#> 621  b_Intercept 41.5646150313 0.1288531552
#> 622  b_Intercept 41.5770525406 0.1278286505
#> 623  b_Intercept 41.5894900498 0.1268017294
#> 624  b_Intercept 41.6019275591 0.1257726277
#> 625  b_Intercept 41.6143650684 0.1247417080
#> 626  b_Intercept 41.6268025777 0.1237097636
#> 627  b_Intercept 41.6392400870 0.1226771820
#> 628  b_Intercept 41.6516775963 0.1216443548
#> 629  b_Intercept 41.6641151056 0.1206116770
#> 630  b_Intercept 41.6765526149 0.1195797915
#> 631  b_Intercept 41.6889901242 0.1185492190
#> 632  b_Intercept 41.7014276335 0.1175203054
#> 633  b_Intercept 41.7138651428 0.1164934468
#> 634  b_Intercept 41.7263026521 0.1154690359
#> 635  b_Intercept 41.7387401614 0.1144476087
#> 636  b_Intercept 41.7511776707 0.1134303727
#> 637  b_Intercept 41.7636151800 0.1124170130
#> 638  b_Intercept 41.7760526893 0.1114078841
#> 639  b_Intercept 41.7884901986 0.1104033307
#> 640  b_Intercept 41.8009277079 0.1094036874
#> 641  b_Intercept 41.8133652172 0.1084102303
#> 642  b_Intercept 41.8258027265 0.1074231436
#> 643  b_Intercept 41.8382402358 0.1064420940
#> 644  b_Intercept 41.8506777450 0.1054673390
#> 645  b_Intercept 41.8631152543 0.1044991207
#> 646  b_Intercept 41.8755527636 0.1035377294
#> 647  b_Intercept 41.8879902729 0.1025852959
#> 648  b_Intercept 41.9004277822 0.1016401430
#> 649  b_Intercept 41.9128652915 0.1007024148
#> 650  b_Intercept 41.9253028008 0.0997722380
#> 651  b_Intercept 41.9377403101 0.0988497216
#> 652  b_Intercept 41.9501778194 0.0979359945
#> 653  b_Intercept 41.9626153287 0.0970312749
#> 654  b_Intercept 41.9750528380 0.0961344333
#> 655  b_Intercept 41.9874903473 0.0952454763
#> 656  b_Intercept 41.9999278566 0.0943643945
#> 657  b_Intercept 42.0123653659 0.0934911617
#> 658  b_Intercept 42.0248028752 0.0926276978
#> 659  b_Intercept 42.0372403845 0.0917721055
#> 660  b_Intercept 42.0496778938 0.0909240902
#> 661  b_Intercept 42.0621154031 0.0900835417
#> 662  b_Intercept 42.0745529124 0.0892503378
#> 663  b_Intercept 42.0869904217 0.0884250280
#> 664  b_Intercept 42.0994279310 0.0876079724
#> 665  b_Intercept 42.1118654403 0.0867976857
#> 666  b_Intercept 42.1243029495 0.0859939909
#> 667  b_Intercept 42.1367404588 0.0851967051
#> 668  b_Intercept 42.1491779681 0.0844056398
#> 669  b_Intercept 42.1616154774 0.0836218591
#> 670  b_Intercept 42.1740529867 0.0828441060
#> 671  b_Intercept 42.1864904960 0.0820718228
#> 672  b_Intercept 42.1989280053 0.0813048079
#> 673  b_Intercept 42.2113655146 0.0805428608
#> 674  b_Intercept 42.2238030239 0.0797860736
#> 675  b_Intercept 42.2362405332 0.0790348633
#> 676  b_Intercept 42.2486780425 0.0782879907
#> 677  b_Intercept 42.2611155518 0.0775452764
#> 678  b_Intercept 42.2735530611 0.0768065472
#> 679  b_Intercept 42.2859905704 0.0760716365
#> 680  b_Intercept 42.2984280797 0.0753410238
#> 681  b_Intercept 42.3108655890 0.0746141559
#> 682  b_Intercept 42.3233030983 0.0738905655
#> 683  b_Intercept 42.3357406076 0.0731701355
#> 684  b_Intercept 42.3481781169 0.0724527586
#> 685  b_Intercept 42.3606156262 0.0717384199
#> 686  b_Intercept 42.3730531355 0.0710276360
#> 687  b_Intercept 42.3854906447 0.0703196066
#> 688  b_Intercept 42.3979281540 0.0696142842
#> 689  b_Intercept 42.4103656633 0.0689116318
#> 690  b_Intercept 42.4228031726 0.0682116225
#> 691  b_Intercept 42.4352406819 0.0675146404
#> 692  b_Intercept 42.4476781912 0.0668206262
#> 693  b_Intercept 42.4601157005 0.0661292630
#> 694  b_Intercept 42.4725532098 0.0654405799
#> 695  b_Intercept 42.4849907191 0.0647546142
#> 696  b_Intercept 42.4974282284 0.0640714114
#> 697  b_Intercept 42.5098657377 0.0633918349
#> 698  b_Intercept 42.5223032470 0.0627152116
#> 699  b_Intercept 42.5347407563 0.0620416054
#> 700  b_Intercept 42.5471782656 0.0613710997
#> 701  b_Intercept 42.5596157749 0.0607037830
#> 702  b_Intercept 42.5720532842 0.0600401536
#> 703  b_Intercept 42.5844907935 0.0593805189
#> 704  b_Intercept 42.5969283028 0.0587244462
#> 705  b_Intercept 42.6093658121 0.0580720408
#> 706  b_Intercept 42.6218033214 0.0574234086
#> 707  b_Intercept 42.6342408307 0.0567786565
#> 708  b_Intercept 42.6466783400 0.0561388968
#> 709  b_Intercept 42.6591158492 0.0555034690
#> 710  b_Intercept 42.6715533585 0.0548723156
#> 711  b_Intercept 42.6839908678 0.0542455354
#> 712  b_Intercept 42.6964283771 0.0536232240
#> 713  b_Intercept 42.7088658864 0.0530058669
#> 714  b_Intercept 42.7213033957 0.0523941239
#> 715  b_Intercept 42.7337409050 0.0517871697
#> 716  b_Intercept 42.7461784143 0.0511850749
#> 717  b_Intercept 42.7586159236 0.0505879041
#> 718  b_Intercept 42.7710534329 0.0499957164
#> 719  b_Intercept 42.7834909422 0.0494096213
#> 720  b_Intercept 42.7959284515 0.0488290063
#> 721  b_Intercept 42.8083659608 0.0482535264
#> 722  b_Intercept 42.8208034701 0.0476832025
#> 723  b_Intercept 42.8332409794 0.0471180486
#> 724  b_Intercept 42.8456784887 0.0465583273
#> 725  b_Intercept 42.8581159980 0.0460049714
#> 726  b_Intercept 42.8705535073 0.0454567625
#> 727  b_Intercept 42.8829910166 0.0449136729
#> 728  b_Intercept 42.8954285259 0.0443756681
#> 729  b_Intercept 42.9078660352 0.0438427069
#> 730  b_Intercept 42.9203035445 0.0433155863
#> 731  b_Intercept 42.9327410537 0.0427938911
#> 732  b_Intercept 42.9451785630 0.0422770098
#> 733  b_Intercept 42.9576160723 0.0417648639
#> 734  b_Intercept 42.9700535816 0.0412573698
#> 735  b_Intercept 42.9824910909 0.0407545047
#> 736  b_Intercept 42.9949286002 0.0402572406
#> 737  b_Intercept 43.0073661095 0.0397642585
#> 738  b_Intercept 43.0198036188 0.0392754477
#> 739  b_Intercept 43.0322411281 0.0387906943
#> 740  b_Intercept 43.0446786374 0.0383098815
#> 741  b_Intercept 43.0571161467 0.0378333909
#> 742  b_Intercept 43.0695536560 0.0373610423
#> 743  b_Intercept 43.0819911653 0.0368921685
#> 744  b_Intercept 43.0944286746 0.0364266431
#> 745  b_Intercept 43.1068661839 0.0359643396
#> 746  b_Intercept 43.1193036932 0.0355051314
#> 747  b_Intercept 43.1317412025 0.0350496129
#> 748  b_Intercept 43.1441787118 0.0345969014
#> 749  b_Intercept 43.1566162211 0.0341468217
#> 750  b_Intercept 43.1690537304 0.0336992574
#> 751  b_Intercept 43.1814912397 0.0332540956
#> 752  b_Intercept 43.1939287489 0.0328114486
#> 753  b_Intercept 43.2063662582 0.0323713157
#> 754  b_Intercept 43.2188037675 0.0319332018
#> 755  b_Intercept 43.2312412768 0.0314970201
#> 756  b_Intercept 43.2436787861 0.0310626898
#> 757  b_Intercept 43.2561162954 0.0306301355
#> 758  b_Intercept 43.2685538047 0.0301996550
#> 759  b_Intercept 43.2809913140 0.0297708750
#> 760  b_Intercept 43.2934288233 0.0293436626
#> 761  b_Intercept 43.3058663326 0.0289179830
#> 762  b_Intercept 43.3183038419 0.0284938090
#> 763  b_Intercept 43.3307413512 0.0280712235
#> 764  b_Intercept 43.3431788605 0.0276504271
#> 765  b_Intercept 43.3556163698 0.0272311167
#> 766  b_Intercept 43.3680538791 0.0268133109
#> 767  b_Intercept 43.3804913884 0.0263970361
#> 768  b_Intercept 43.3929288977 0.0259823265
#> 769  b_Intercept 43.4053664070 0.0255695522
#> 770  b_Intercept 43.4178039163 0.0251586300
#> 771  b_Intercept 43.4302414256 0.0247494878
#> 772  b_Intercept 43.4426789349 0.0243422032
#> 773  b_Intercept 43.4551164442 0.0239368602
#> 774  b_Intercept 43.4675539534 0.0235336262
#> 775  b_Intercept 43.4799914627 0.0231331046
#> 776  b_Intercept 43.4924289720 0.0227349082
#> 777  b_Intercept 43.5048664813 0.0223391546
#> 778  b_Intercept 43.5173039906 0.0219459659
#> 779  b_Intercept 43.5297414999 0.0215554684
#> 780  b_Intercept 43.5421790092 0.0211682738
#> 781  b_Intercept 43.5546165185 0.0207844916
#> 782  b_Intercept 43.5670540278 0.0204039132
#> 783  b_Intercept 43.5794915371 0.0200266805
#> 784  b_Intercept 43.5919290464 0.0196529362
#> 785  b_Intercept 43.6043665557 0.0192828273
#> 786  b_Intercept 43.6168040650 0.0189176227
#> 787  b_Intercept 43.6292415743 0.0185564476
#> 788  b_Intercept 43.6416790836 0.0181994420
#> 789  b_Intercept 43.6541165929 0.0178467434
#> 790  b_Intercept 43.6665541022 0.0174984872
#> 791  b_Intercept 43.6789916115 0.0171553977
#> 792  b_Intercept 43.6914291208 0.0168178264
#> 793  b_Intercept 43.7038666301 0.0164851700
#> 794  b_Intercept 43.7163041394 0.0161575399
#> 795  b_Intercept 43.7287416486 0.0158350426
#> 796  b_Intercept 43.7411791579 0.0155177787
#> 797  b_Intercept 43.7536166672 0.0152071958
#> 798  b_Intercept 43.7660541765 0.0149022640
#> 799  b_Intercept 43.7784916858 0.0146028729
#> 800  b_Intercept 43.7909291951 0.0143090837
#> 801  b_Intercept 43.8033667044 0.0140209505
#> 802  b_Intercept 43.8158042137 0.0137390359
#> 803  b_Intercept 43.8282417230 0.0134639706
#> 804  b_Intercept 43.8406792323 0.0131946802
#> 805  b_Intercept 43.8531167416 0.0129311718
#> 806  b_Intercept 43.8655542509 0.0126734447
#> 807  b_Intercept 43.8779917602 0.0124214902
#> 808  b_Intercept 43.8904292695 0.0121765051
#> 809  b_Intercept 43.9028667788 0.0119376050
#> 810  b_Intercept 43.9153042881 0.0117043530
#> 811  b_Intercept 43.9277417974 0.0114766937
#> 812  b_Intercept 43.9401793067 0.0112545650
#> 813  b_Intercept 43.9526168160 0.0110381932
#> 814  b_Intercept 43.9650543253 0.0108283665
#> 815  b_Intercept 43.9774918346 0.0106237601
#> 816  b_Intercept 43.9899293439 0.0104242731
#> 817  b_Intercept 44.0023668531 0.0102297991
#> 818  b_Intercept 44.0148043624 0.0100402264
#> 819  b_Intercept 44.0272418717 0.0098562567
#> 820  b_Intercept 44.0396793810 0.0096773342
#> 821  b_Intercept 44.0521168903 0.0095028412
#> 822  b_Intercept 44.0645543996 0.0093326431
#> 823  b_Intercept 44.0769919089 0.0091666025
#> 824  b_Intercept 44.0894294182 0.0090046602
#> 825  b_Intercept 44.1018669275 0.0088475247
#> 826  b_Intercept 44.1143044368 0.0086940090
#> 827  b_Intercept 44.1267419461 0.0085439690
#> 828  b_Intercept 44.1391794554 0.0083972606
#> 829  b_Intercept 44.1516169647 0.0082537404
#> 830  b_Intercept 44.1640544740 0.0081136735
#> 831  b_Intercept 44.1764919833 0.0079768160
#> 832  b_Intercept 44.1889294926 0.0078426210
#> 833  b_Intercept 44.2013670019 0.0077109565
#> 834  b_Intercept 44.2138045112 0.0075816934
#> 835  b_Intercept 44.2262420205 0.0074547061
#> 836  b_Intercept 44.2386795298 0.0073303952
#> 837  b_Intercept 44.2511170391 0.0072080647
#> 838  b_Intercept 44.2635545483 0.0070875811
#> 839  b_Intercept 44.2759920576 0.0069688438
#> 840  b_Intercept 44.2884295669 0.0068517571
#> 841  b_Intercept 44.3008670762 0.0067363880
#> 842  b_Intercept 44.3133045855 0.0066226989
#> 843  b_Intercept 44.3257420948 0.0065103555
#> 844  b_Intercept 44.3381796041 0.0063992932
#> 845  b_Intercept 44.3506171134 0.0062894528
#> 846  b_Intercept 44.3630546227 0.0061807805
#> 847  b_Intercept 44.3754921320 0.0060734744
#> 848  b_Intercept 44.3879296413 0.0059672751
#> 849  b_Intercept 44.4003671506 0.0058621019
#> 850  b_Intercept 44.4128046599 0.0057579318
#> 851  b_Intercept 44.4252421692 0.0056547465
#> 852  b_Intercept 44.4376796785 0.0055526054
#> 853  b_Intercept 44.4501171878 0.0054516248
#> 854  b_Intercept 44.4625546971 0.0053516085
#> 855  b_Intercept 44.4749922064 0.0052525630
#> 856  b_Intercept 44.4874297157 0.0051544983
#> 857  b_Intercept 44.4998672250 0.0050574274
#> 858  b_Intercept 44.5123047343 0.0049615746
#> 859  b_Intercept 44.5247422436 0.0048668535
#> 860  b_Intercept 44.5371797528 0.0047732062
#> 861  b_Intercept 44.5496172621 0.0046806596
#> 862  b_Intercept 44.5620547714 0.0045892420
#> 863  b_Intercept 44.5744922807 0.0044990328
#> 864  b_Intercept 44.5869297900 0.0044103154
#> 865  b_Intercept 44.5993672993 0.0043228439
#> 866  b_Intercept 44.6118048086 0.0042366499
#> 867  b_Intercept 44.6242423179 0.0041517650
#> 868  b_Intercept 44.6366798272 0.0040682199
#> 869  b_Intercept 44.6491173365 0.0039862781
#> 870  b_Intercept 44.6615548458 0.0039059172
#> 871  b_Intercept 44.6739923551 0.0038270026
#> 872  b_Intercept 44.6864298644 0.0037495586
#> 873  b_Intercept 44.6988673737 0.0036736076
#> 874  b_Intercept 44.7113048830 0.0035991806
#> 875  b_Intercept 44.7237423923 0.0035267123
#> 876  b_Intercept 44.7361799016 0.0034558004
#> 877  b_Intercept 44.7486174109 0.0033864549
#> 878  b_Intercept 44.7610549202 0.0033186832
#> 879  b_Intercept 44.7734924295 0.0032524906
#> 880  b_Intercept 44.7859299388 0.0031880850
#> 881  b_Intercept 44.7983674481 0.0031254956
#> 882  b_Intercept 44.8108049573 0.0030644771
#> 883  b_Intercept 44.8232424666 0.0030050201
#> 884  b_Intercept 44.8356799759 0.0029471129
#> 885  b_Intercept 44.8481174852 0.0028907413
#> 886  b_Intercept 44.8605549945 0.0028362645
#> 887  b_Intercept 44.8729925038 0.0027833106
#> 888  b_Intercept 44.8854300131 0.0027318134
#> 889  b_Intercept 44.8978675224 0.0026817464
#> 890  b_Intercept 44.9103050317 0.0026330813
#> 891  b_Intercept 44.9227425410 0.0025859146
#> 892  b_Intercept 44.9351800503 0.0025403142
#> 893  b_Intercept 44.9476175596 0.0024959913
#> 894  b_Intercept 44.9600550689 0.0024529093
#> 895  b_Intercept 44.9724925782 0.0024110303
#> 896  b_Intercept 44.9849300875 0.0023703156
#> 897  b_Intercept 44.9973675968 0.0023309568
#> 898  b_Intercept 45.0098051061 0.0022927189
#> 899  b_Intercept 45.0222426154 0.0022554914
#> 900  b_Intercept 45.0346801247 0.0022192327
#> 901  b_Intercept 45.0471176340 0.0021839010
#> 902  b_Intercept 45.0595551433 0.0021495048
#> 903  b_Intercept 45.0719926525 0.0021161125
#> 904  b_Intercept 45.0844301618 0.0020834896
#> 905  b_Intercept 45.0968676711 0.0020515954
#> 906  b_Intercept 45.1093051804 0.0020203897
#> 907  b_Intercept 45.1217426897 0.0019898327
#> 908  b_Intercept 45.1341801990 0.0019599865
#> 909  b_Intercept 45.1466177083 0.0019307408
#> 910  b_Intercept 45.1590552176 0.0019020020
#> 911  b_Intercept 45.1714927269 0.0018737348
#> 912  b_Intercept 45.1839302362 0.0018459052
#> 913  b_Intercept 45.1963677455 0.0018184896
#> 914  b_Intercept 45.2088052548 0.0017915248
#> 915  b_Intercept 45.2212427641 0.0017648793
#> 916  b_Intercept 45.2336802734 0.0017385252
#> 917  b_Intercept 45.2461177827 0.0017124355
#> 918  b_Intercept 45.2585552920 0.0016865847
#> 919  b_Intercept 45.2709928013 0.0016609750
#> 920  b_Intercept 45.2834303106 0.0016355672
#> 921  b_Intercept 45.2958678199 0.0016103138
#> 922  b_Intercept 45.3083053292 0.0015851959
#> 923  b_Intercept 45.3207428385 0.0015601957
#> 924  b_Intercept 45.3331803478 0.0015352966
#> 925  b_Intercept 45.3456178570 0.0015105001
#> 926  b_Intercept 45.3580553663 0.0014857665
#> 927  b_Intercept 45.3704928756 0.0014610841
#> 928  b_Intercept 45.3829303849 0.0014364427
#> 929  b_Intercept 45.3953678942 0.0014118333
#> 930  b_Intercept 45.4078054035 0.0013872496
#> 931  b_Intercept 45.4202429128 0.0013626829
#> 932  b_Intercept 45.4326804221 0.0013381255
#> 933  b_Intercept 45.4451179314 0.0013135744
#> 934  b_Intercept 45.4575554407 0.0012890275
#> 935  b_Intercept 45.4699929500 0.0012644839
#> 936  b_Intercept 45.4824304593 0.0012399449
#> 937  b_Intercept 45.4948679686 0.0012154126
#> 938  b_Intercept 45.5073054779 0.0011908904
#> 939  b_Intercept 45.5197429872 0.0011663826
#> 940  b_Intercept 45.5321804965 0.0011418944
#> 941  b_Intercept 45.5446180058 0.0011174349
#> 942  b_Intercept 45.5570555151 0.0010930198
#> 943  b_Intercept 45.5694930244 0.0010686530
#> 944  b_Intercept 45.5819305337 0.0010443444
#> 945  b_Intercept 45.5943680430 0.0010201048
#> 946  b_Intercept 45.6068055522 0.0009959453
#> 947  b_Intercept 45.6192430615 0.0009719016
#> 948  b_Intercept 45.6316805708 0.0009479812
#> 949  b_Intercept 45.6441180801 0.0009241913
#> 950  b_Intercept 45.6565555894 0.0009005467
#> 951  b_Intercept 45.6689930987 0.0008770630
#> 952  b_Intercept 45.6814306080 0.0008537655
#> 953  b_Intercept 45.6938681173 0.0008307158
#> 954  b_Intercept 45.7063056266 0.0008078898
#> 955  b_Intercept 45.7187431359 0.0007853051
#> 956  b_Intercept 45.7311806452 0.0007629796
#> 957  b_Intercept 45.7436181545 0.0007409313
#> 958  b_Intercept 45.7560556638 0.0007192339
#> 959  b_Intercept 45.7684931731 0.0006978976
#> 960  b_Intercept 45.7809306824 0.0006769078
#> 961  b_Intercept 45.7933681917 0.0006562825
#> 962  b_Intercept 45.8058057010 0.0006360398
#> 963  b_Intercept 45.8182432103 0.0006162031
#> 964  b_Intercept 45.8306807196 0.0005969053
#> 965  b_Intercept 45.8431182289 0.0005780556
#> 966  b_Intercept 45.8555557382 0.0005596703
#> 967  b_Intercept 45.8679932475 0.0005417649
#> 968  b_Intercept 45.8804307567 0.0005243547
#> 969  b_Intercept 45.8928682660 0.0005075263
#> 970  b_Intercept 45.9053057753 0.0004913054
#> 971  b_Intercept 45.9177432846 0.0004756296
#> 972  b_Intercept 45.9301807939 0.0004605099
#> 973  b_Intercept 45.9426183032 0.0004459565
#> 974  b_Intercept 45.9550558125 0.0004319786
#> 975  b_Intercept 45.9674933218 0.0004187389
#> 976  b_Intercept 45.9799308311 0.0004061067
#> 977  b_Intercept 45.9923683404 0.0003940739
#> 978  b_Intercept 46.0048058497 0.0003826440
#> 979  b_Intercept 46.0172433590 0.0003718191
#> 980  b_Intercept 46.0296808683 0.0003616623
#> 981  b_Intercept 46.0421183776 0.0003522188
#> 982  b_Intercept 46.0545558869 0.0003433770
#> 983  b_Intercept 46.0669933962 0.0003351326
#> 984  b_Intercept 46.0794309055 0.0003274800
#> 985  b_Intercept 46.0918684148 0.0003204128
#> 986  b_Intercept 46.1043059241 0.0003140493
#> 987  b_Intercept 46.1167434334 0.0003082774
#> 988  b_Intercept 46.1291809427 0.0003030530
#> 989  b_Intercept 46.1416184519 0.0002983632
#> 990  b_Intercept 46.1540559612 0.0002941938
#> 991  b_Intercept 46.1664934705 0.0002905621
#> 992  b_Intercept 46.1789309798 0.0002875134
#> 993  b_Intercept 46.1913684891 0.0002849214
#> 994  b_Intercept 46.2038059984 0.0002827668
#> 995  b_Intercept 46.2162435077 0.0002810293
#> 996  b_Intercept 46.2286810170 0.0002796880
#> 997  b_Intercept 46.2411185263 0.0002787854
#> 998  b_Intercept 46.2535560356 0.0002782498
#> 999  b_Intercept 46.2659935449 0.0002780243
#> 1000 b_Intercept 46.2784310542 0.0002780848
#> 1001 b_Intercept 46.2908685635 0.0002784068
#> 1002 b_Intercept 46.3033060728 0.0002789722
#> 1003 b_Intercept 46.3157435821 0.0002797880
#> 1004 b_Intercept 46.3281810914 0.0002807704
#> 1005 b_Intercept 46.3406186007 0.0002818943
#> 1006 b_Intercept 46.3530561100 0.0002831345
#> 1007 b_Intercept 46.3654936193 0.0002844660
#> 1008 b_Intercept 46.3779311286 0.0002858683
#> 1009 b_Intercept 46.3903686379 0.0002873016
#> 1010 b_Intercept 46.4028061472 0.0002887348
#> 1011 b_Intercept 46.4152436564 0.0002901451
#> 1012 b_Intercept 46.4276811657 0.0002915101
#> 1013 b_Intercept 46.4401186750 0.0002928081
#> 1014 b_Intercept 46.4525561843 0.0002939837
#> 1015 b_Intercept 46.4649936936 0.0002950366
#> 1016 b_Intercept 46.4774312029 0.0002959487
#> 1017 b_Intercept 46.4898687122 0.0002967029
#> 1018 b_Intercept 46.5023062215 0.0002972831
#> 1019 b_Intercept 46.5147437308 0.0002976481
#> 1020 b_Intercept 46.5271812401 0.0002977693
#> 1021 b_Intercept 46.5396187494 0.0002976658
#> 1022 b_Intercept 46.5520562587 0.0002973272
#> 1023 b_Intercept 46.5644937680 0.0002967444
#> 1024 b_Intercept 46.5769312773 0.0002959091
#> 1025        b_wt -5.9904549366 0.0031303533
#> 1026        b_wt -5.9844822200 0.0031968343
#> 1027        b_wt -5.9785095033 0.0032621301
#> 1028        b_wt -5.9725367867 0.0033263856
#> 1029        b_wt -5.9665640701 0.0033895841
#> 1030        b_wt -5.9605913535 0.0034517148
#> 1031        b_wt -5.9546186369 0.0035127719
#> 1032        b_wt -5.9486459202 0.0035726526
#> 1033        b_wt -5.9426732036 0.0036313044
#> 1034        b_wt -5.9367004870 0.0036889124
#> 1035        b_wt -5.9307277704 0.0037454972
#> 1036        b_wt -5.9247550538 0.0038010831
#> 1037        b_wt -5.9187823372 0.0038556979
#> 1038        b_wt -5.9128096205 0.0039092736
#> 1039        b_wt -5.9068369039 0.0039618366
#> 1040        b_wt -5.9008641873 0.0040135590
#> 1041        b_wt -5.8948914707 0.0040644818
#> 1042        b_wt -5.8889187541 0.0041146468
#> 1043        b_wt -5.8829460375 0.0041640967
#> 1044        b_wt -5.8769733208 0.0042127979
#> 1045        b_wt -5.8710006042 0.0042608161
#> 1046        b_wt -5.8650278876 0.0043082781
#> 1047        b_wt -5.8590551710 0.0043552255
#> 1048        b_wt -5.8530824544 0.0044016990
#> 1049        b_wt -5.8471097378 0.0044477381
#> 1050        b_wt -5.8411370211 0.0044933324
#> 1051        b_wt -5.8351643045 0.0045385472
#> 1052        b_wt -5.8291915879 0.0045834588
#> 1053        b_wt -5.8232188713 0.0046280990
#> 1054        b_wt -5.8172461547 0.0046724980
#> 1055        b_wt -5.8112734380 0.0047166849
#> 1056        b_wt -5.8053007214 0.0047606650
#> 1057        b_wt -5.7993280048 0.0048044884
#> 1058        b_wt -5.7933552882 0.0048481982
#> 1059        b_wt -5.7873825716 0.0048918204
#> 1060        b_wt -5.7814098550 0.0049353817
#> 1061        b_wt -5.7754371383 0.0049789092
#> 1062        b_wt -5.7694644217 0.0050224390
#> 1063        b_wt -5.7634917051 0.0050660166
#> 1064        b_wt -5.7575189885 0.0051096773
#> 1065        b_wt -5.7515462719 0.0051534599
#> 1066        b_wt -5.7455735553 0.0051974063
#> 1067        b_wt -5.7396008386 0.0052415624
#> 1068        b_wt -5.7336281220 0.0052860440
#> 1069        b_wt -5.7276554054 0.0053309011
#> 1070        b_wt -5.7216826888 0.0053761826
#> 1071        b_wt -5.7157099722 0.0054219610
#> 1072        b_wt -5.7097372555 0.0054683142
#> 1073        b_wt -5.7037645389 0.0055153262
#> 1074        b_wt -5.6977918223 0.0055632722
#> 1075        b_wt -5.6918191057 0.0056121758
#> 1076        b_wt -5.6858463891 0.0056621088
#> 1077        b_wt -5.6798736725 0.0057131877
#> 1078        b_wt -5.6739009558 0.0057655345
#> 1079        b_wt -5.6679282392 0.0058192768
#> 1080        b_wt -5.6619555226 0.0058749321
#> 1081        b_wt -5.6559828060 0.0059324077
#> 1082        b_wt -5.6500100894 0.0059917960
#> 1083        b_wt -5.6440373728 0.0060532470
#> 1084        b_wt -5.6380646561 0.0061169134
#> 1085        b_wt -5.6320919395 0.0061829495
#> 1086        b_wt -5.6261192229 0.0062521634
#> 1087        b_wt -5.6201465063 0.0063242164
#> 1088        b_wt -5.6141737897 0.0063992123
#> 1089        b_wt -5.6082010731 0.0064773037
#> 1090        b_wt -5.6022283564 0.0065586402
#> 1091        b_wt -5.5962556398 0.0066433682
#> 1092        b_wt -5.5902829232 0.0067325671
#> 1093        b_wt -5.5843102066 0.0068255371
#> 1094        b_wt -5.5783374900 0.0069223847
#> 1095        b_wt -5.5723647733 0.0070232244
#> 1096        b_wt -5.5663920567 0.0071281630
#> 1097        b_wt -5.5604193401 0.0072373465
#> 1098        b_wt -5.5544466235 0.0073518908
#> 1099        b_wt -5.5484739069 0.0074708421
#> 1100        b_wt -5.5425011903 0.0075942567
#> 1101        b_wt -5.5365284736 0.0077221808
#> 1102        b_wt -5.5305557570 0.0078546502
#> 1103        b_wt -5.5245830404 0.0079918111
#> 1104        b_wt -5.5186103238 0.0081346008
#> 1105        b_wt -5.5126376072 0.0082819696
#> 1106        b_wt -5.5066648906 0.0084338990
#> 1107        b_wt -5.5006921739 0.0085903619
#> 1108        b_wt -5.4947194573 0.0087513229
#> 1109        b_wt -5.4887467407 0.0089169203
#> 1110        b_wt -5.4827740241 0.0090878259
#> 1111        b_wt -5.4768013075 0.0092630287
#> 1112        b_wt -5.4708285908 0.0094424586
#> 1113        b_wt -5.4648558742 0.0096260420
#> 1114        b_wt -5.4588831576 0.0098137026
#> 1115        b_wt -5.4529104410 0.0100055826
#> 1116        b_wt -5.4469377244 0.0102021150
#> 1117        b_wt -5.4409650078 0.0104024353
#> 1118        b_wt -5.4349922911 0.0106064691
#> 1119        b_wt -5.4290195745 0.0108141453
#> 1120        b_wt -5.4230468579 0.0110253974
#> 1121        b_wt -5.4170741413 0.0112404115
#> 1122        b_wt -5.4111014247 0.0114594919
#> 1123        b_wt -5.4051287081 0.0116819639
#> 1124        b_wt -5.3991559914 0.0119077998
#> 1125        b_wt -5.3931832748 0.0121369810
#> 1126        b_wt -5.3872105582 0.0123694988
#> 1127        b_wt -5.3812378416 0.0126056484
#> 1128        b_wt -5.3752651250 0.0128457240
#> 1129        b_wt -5.3692924083 0.0130892090
#> 1130        b_wt -5.3633196917 0.0133361535
#> 1131        b_wt -5.3573469751 0.0135866187
#> 1132        b_wt -5.3513742585 0.0138406763
#> 1133        b_wt -5.3454015419 0.0140988008
#> 1134        b_wt -5.3394288253 0.0143613244
#> 1135        b_wt -5.3334561086 0.0146278053
#> 1136        b_wt -5.3274833920 0.0148983670
#> 1137        b_wt -5.3215106754 0.0151731404
#> 1138        b_wt -5.3155379588 0.0154522630
#> 1139        b_wt -5.3095652422 0.0157364347
#> 1140        b_wt -5.3035925256 0.0160259669
#> 1141        b_wt -5.2976198089 0.0163204023
#> 1142        b_wt -5.2916470923 0.0166198982
#> 1143        b_wt -5.2856743757 0.0169246123
#> 1144        b_wt -5.2797016591 0.0172347016
#> 1145        b_wt -5.2737289425 0.0175510891
#> 1146        b_wt -5.2677562259 0.0178739306
#> 1147        b_wt -5.2617835092 0.0182026979
#> 1148        b_wt -5.2558107926 0.0185375271
#> 1149        b_wt -5.2498380760 0.0188785476
#> 1150        b_wt -5.2438653594 0.0192258818
#> 1151        b_wt -5.2378926428 0.0195806212
#> 1152        b_wt -5.2319199261 0.0199426335
#> 1153        b_wt -5.2259472095 0.0203113219
#> 1154        b_wt -5.2199744929 0.0206867588
#> 1155        b_wt -5.2140017763 0.0210690068
#> 1156        b_wt -5.2080290597 0.0214581186
#> 1157        b_wt -5.2020563431 0.0218552742
#> 1158        b_wt -5.1960836264 0.0222600003
#> 1159        b_wt -5.1901109098 0.0226716840
#> 1160        b_wt -5.1841381932 0.0230903264
#> 1161        b_wt -5.1781654766 0.0235159208
#> 1162        b_wt -5.1721927600 0.0239484532
#> 1163        b_wt -5.1662200434 0.0243891325
#> 1164        b_wt -5.1602473267 0.0248371935
#> 1165        b_wt -5.1542746101 0.0252920821
#> 1166        b_wt -5.1483018935 0.0257537583
#> 1167        b_wt -5.1423291769 0.0262221805
#> 1168        b_wt -5.1363564603 0.0266973059
#> 1169        b_wt -5.1303837436 0.0271803734
#> 1170        b_wt -5.1244110270 0.0276704291
#> 1171        b_wt -5.1184383104 0.0281670423
#> 1172        b_wt -5.1124655938 0.0286701818
#> 1173        b_wt -5.1064928772 0.0291798212
#> 1174        b_wt -5.1005201606 0.0296959395
#> 1175        b_wt -5.0945474439 0.0302198759
#> 1176        b_wt -5.0885747273 0.0307505582
#> 1177        b_wt -5.0826020107 0.0312877110
#> 1178        b_wt -5.0766292941 0.0318313520
#> 1179        b_wt -5.0706565775 0.0323815071
#> 1180        b_wt -5.0646838609 0.0329382098
#> 1181        b_wt -5.0587111442 0.0335030047
#> 1182        b_wt -5.0527384276 0.0340746745
#> 1183        b_wt -5.0467657110 0.0346530959
#> 1184        b_wt -5.0407929944 0.0352383428
#> 1185        b_wt -5.0348202778 0.0358304948
#> 1186        b_wt -5.0288475611 0.0364296369
#> 1187        b_wt -5.0228748445 0.0370375989
#> 1188        b_wt -5.0169021279 0.0376529004
#> 1189        b_wt -5.0109294113 0.0382755450
#> 1190        b_wt -5.0049566947 0.0389056334
#> 1191        b_wt -4.9989839781 0.0395432667
#> 1192        b_wt -4.9930112614 0.0401885587
#> 1193        b_wt -4.9870385448 0.0408435890
#> 1194        b_wt -4.9810658282 0.0415065221
#> 1195        b_wt -4.9750931116 0.0421774457
#> 1196        b_wt -4.9691203950 0.0428564428
#> 1197        b_wt -4.9631476784 0.0435435908
#> 1198        b_wt -4.9571749617 0.0442391025
#> 1199        b_wt -4.9512022451 0.0449448884
#> 1200        b_wt -4.9452295285 0.0456590487
#> 1201        b_wt -4.9392568119 0.0463816241
#> 1202        b_wt -4.9332840953 0.0471126482
#> 1203        b_wt -4.9273113787 0.0478521475
#> 1204        b_wt -4.9213386620 0.0486004159
#> 1205        b_wt -4.9153659454 0.0493590764
#> 1206        b_wt -4.9093932288 0.0501262441
#> 1207        b_wt -4.9034205122 0.0509019117
#> 1208        b_wt -4.8974477956 0.0516860677
#> 1209        b_wt -4.8914750789 0.0524786966
#> 1210        b_wt -4.8855023623 0.0532801808
#> 1211        b_wt -4.8795296457 0.0540918276
#> 1212        b_wt -4.8735569291 0.0549118712
#> 1213        b_wt -4.8675842125 0.0557402912
#> 1214        b_wt -4.8616114959 0.0565770691
#> 1215        b_wt -4.8556387792 0.0574221896
#> 1216        b_wt -4.8496660626 0.0582761639
#> 1217        b_wt -4.8436933460 0.0591400538
#> 1218        b_wt -4.8377206294 0.0600122762
#> 1219        b_wt -4.8317479128 0.0608928470
#> 1220        b_wt -4.8257751962 0.0617817898
#> 1221        b_wt -4.8198024795 0.0626791367
#> 1222        b_wt -4.8138297629 0.0635855943
#> 1223        b_wt -4.8078570463 0.0645020755
#> 1224        b_wt -4.8018843297 0.0654271688
#> 1225        b_wt -4.7959116131 0.0663609567
#> 1226        b_wt -4.7899388964 0.0673035306
#> 1227        b_wt -4.7839661798 0.0682549905
#> 1228        b_wt -4.7779934632 0.0692163012
#> 1229        b_wt -4.7720207466 0.0701882536
#> 1230        b_wt -4.7660480300 0.0711695341
#> 1231        b_wt -4.7600753134 0.0721602783
#> 1232        b_wt -4.7541025967 0.0731606248
#> 1233        b_wt -4.7481298801 0.0741707147
#> 1234        b_wt -4.7421571635 0.0751917880
#> 1235        b_wt -4.7361844469 0.0762244217
#> 1236        b_wt -4.7302117303 0.0772673134
#> 1237        b_wt -4.7242390137 0.0783205929
#> 1238        b_wt -4.7182662970 0.0793843828
#> 1239        b_wt -4.7122935804 0.0804587980
#> 1240        b_wt -4.7063208638 0.0815452910
#> 1241        b_wt -4.7003481472 0.0826440544
#> 1242        b_wt -4.6943754306 0.0837537553
#> 1243        b_wt -4.6884027139 0.0848744406
#> 1244        b_wt -4.6824299973 0.0860061412
#> 1245        b_wt -4.6764572807 0.0871488715
#> 1246        b_wt -4.6704845641 0.0883041574
#> 1247        b_wt -4.6645118475 0.0894716741
#> 1248        b_wt -4.6585391309 0.0906500923
#> 1249        b_wt -4.6525664142 0.0918393268
#> 1250        b_wt -4.6465936976 0.0930392749
#> 1251        b_wt -4.6406209810 0.0942498164
#> 1252        b_wt -4.6346482644 0.0954723909
#> 1253        b_wt -4.6286755478 0.0967061793
#> 1254        b_wt -4.6227028312 0.0979499604
#> 1255        b_wt -4.6167301145 0.0992035372
#> 1256        b_wt -4.6107573979 0.1004667041
#> 1257        b_wt -4.6047846813 0.1017392488
#> 1258        b_wt -4.5988119647 0.1030224507
#> 1259        b_wt -4.5928392481 0.1043152095
#> 1260        b_wt -4.5868665315 0.1056165471
#> 1261        b_wt -4.5808938148 0.1069262593
#> 1262        b_wt -4.5749210982 0.1082441525
#> 1263        b_wt -4.5689483816 0.1095700462
#> 1264        b_wt -4.5629756650 0.1109051894
#> 1265        b_wt -4.5570029484 0.1122484954
#> 1266        b_wt -4.5510302317 0.1135993479
#> 1267        b_wt -4.5450575151 0.1149576982
#> 1268        b_wt -4.5390847985 0.1163235312
#> 1269        b_wt -4.5331120819 0.1176968675
#> 1270        b_wt -4.5271393653 0.1190793267
#> 1271        b_wt -4.5211666487 0.1204699902
#> 1272        b_wt -4.5151939320 0.1218686680
#> 1273        b_wt -4.5092212154 0.1232756244
#> 1274        b_wt -4.5032484988 0.1246911736
#> 1275        b_wt -4.4972757822 0.1261156801
#> 1276        b_wt -4.4913030656 0.1275517636
#> 1277        b_wt -4.4853303490 0.1289984526
#> 1278        b_wt -4.4793576323 0.1304559833
#> 1279        b_wt -4.4733849157 0.1319250051
#> 1280        b_wt -4.4674121991 0.1334062158
#> 1281        b_wt -4.4614394825 0.1349003611
#> 1282        b_wt -4.4554667659 0.1364117365
#> 1283        b_wt -4.4494940492 0.1379386242
#> 1284        b_wt -4.4435213326 0.1394816329
#> 1285        b_wt -4.4375486160 0.1410417202
#> 1286        b_wt -4.4315758994 0.1426198700
#> 1287        b_wt -4.4256031828 0.1442170892
#> 1288        b_wt -4.4196304662 0.1458397830
#> 1289        b_wt -4.4136577495 0.1474844789
#> 1290        b_wt -4.4076850329 0.1491520645
#> 1291        b_wt -4.4017123163 0.1508435719
#> 1292        b_wt -4.3957395997 0.1525600188
#> 1293        b_wt -4.3897668831 0.1543026157
#> 1294        b_wt -4.3837941665 0.1560791425
#> 1295        b_wt -4.3778214498 0.1578840944
#> 1296        b_wt -4.3718487332 0.1597182995
#> 1297        b_wt -4.3658760166 0.1615825301
#> 1298        b_wt -4.3599033000 0.1634774980
#> 1299        b_wt -4.3539305834 0.1654045911
#> 1300        b_wt -4.3479578668 0.1673712118
#> 1301        b_wt -4.3419851501 0.1693704870
#> 1302        b_wt -4.3360124335 0.1714026994
#> 1303        b_wt -4.3300397169 0.1734680391
#> 1304        b_wt -4.3240670003 0.1755666009
#> 1305        b_wt -4.3180942837 0.1776996467
#> 1306        b_wt -4.3121215670 0.1798727921
#> 1307        b_wt -4.3061488504 0.1820785130
#> 1308        b_wt -4.3001761338 0.1843163362
#> 1309        b_wt -4.2942034172 0.1865856837
#> 1310        b_wt -4.2882307006 0.1888858732
#> 1311        b_wt -4.2822579840 0.1912176581
#> 1312        b_wt -4.2762852673 0.1935839067
#> 1313        b_wt -4.2703125507 0.1959774803
#> 1314        b_wt -4.2643398341 0.1983971551
#> 1315        b_wt -4.2583671175 0.2008416220
#> 1316        b_wt -4.2523944009 0.2033094904
#> 1317        b_wt -4.2464216843 0.2058006472
#> 1318        b_wt -4.2404489676 0.2083151099
#> 1319        b_wt -4.2344762510 0.2108471592
#> 1320        b_wt -4.2285035344 0.2133950611
#> 1321        b_wt -4.2225308178 0.2159570437
#> 1322        b_wt -4.2165581012 0.2185313031
#> 1323        b_wt -4.2105853845 0.2211166615
#> 1324        b_wt -4.2046126679 0.2237110907
#> 1325        b_wt -4.1986399513 0.2263110022
#> 1326        b_wt -4.1926672347 0.2289145598
#> 1327        b_wt -4.1866945181 0.2315199495
#> 1328        b_wt -4.1807218015 0.2341253850
#> 1329        b_wt -4.1747490848 0.2367286986
#> 1330        b_wt -4.1687763682 0.2393271982
#> 1331        b_wt -4.1628036516 0.2419196150
#> 1332        b_wt -4.1568309350 0.2445044533
#> 1333        b_wt -4.1508582184 0.2470802916
#> 1334        b_wt -4.1448855018 0.2496457874
#> 1335        b_wt -4.1389127851 0.2521981599
#> 1336        b_wt -4.1329400685 0.2547354426
#> 1337        b_wt -4.1269673519 0.2572583443
#> 1338        b_wt -4.1209946353 0.2597660391
#> 1339        b_wt -4.1150219187 0.2622578036
#> 1340        b_wt -4.1090492020 0.2647330181
#> 1341        b_wt -4.1030764854 0.2671888840
#> 1342        b_wt -4.0971037688 0.2696250157
#> 1343        b_wt -4.0911310522 0.2720433883
#> 1344        b_wt -4.0851583356 0.2744439584
#> 1345        b_wt -4.0791856190 0.2768267818
#> 1346        b_wt -4.0732129023 0.2791920106
#> 1347        b_wt -4.0672401857 0.2815374608
#> 1348        b_wt -4.0612674691 0.2838643701
#> 1349        b_wt -4.0552947525 0.2861751556
#> 1350        b_wt -4.0493220359 0.2884704320
#> 1351        b_wt -4.0433493193 0.2907508809
#> 1352        b_wt -4.0373766026 0.2930172461
#> 1353        b_wt -4.0314038860 0.2952684182
#> 1354        b_wt -4.0254311694 0.2975065796
#> 1355        b_wt -4.0194584528 0.2997338994
#> 1356        b_wt -4.0134857362 0.3019513519
#> 1357        b_wt -4.0075130196 0.3041599315
#> 1358        b_wt -4.0015403029 0.3063606484
#> 1359        b_wt -3.9955675863 0.3085536029
#> 1360        b_wt -3.9895948697 0.3107409135
#> 1361        b_wt -3.9836221531 0.3129240966
#> 1362        b_wt -3.9776494365 0.3151041347
#> 1363        b_wt -3.9716767198 0.3172819878
#> 1364        b_wt -3.9657040032 0.3194585893
#> 1365        b_wt -3.9597312866 0.3216350301
#> 1366        b_wt -3.9537585700 0.3238125114
#> 1367        b_wt -3.9477858534 0.3259918023
#> 1368        b_wt -3.9418131368 0.3281736162
#> 1369        b_wt -3.9358404201 0.3303586177
#> 1370        b_wt -3.9298677035 0.3325474210
#> 1371        b_wt -3.9238949869 0.3347416432
#> 1372        b_wt -3.9179222703 0.3369412141
#> 1373        b_wt -3.9119495537 0.3391462940
#> 1374        b_wt -3.9059768371 0.3413572024
#> 1375        b_wt -3.9000041204 0.3435742067
#> 1376        b_wt -3.8940314038 0.3457975224
#> 1377        b_wt -3.8880586872 0.3480287766
#> 1378        b_wt -3.8820859706 0.3502668358
#> 1379        b_wt -3.8761132540 0.3525114945
#> 1380        b_wt -3.8701405373 0.3547627152
#> 1381        b_wt -3.8641678207 0.3570204222
#> 1382        b_wt -3.8581951041 0.3592845039
#> 1383        b_wt -3.8522223875 0.3615562118
#> 1384        b_wt -3.8462496709 0.3638339128
#> 1385        b_wt -3.8402769543 0.3661172659
#> 1386        b_wt -3.8343042376 0.3684060135
#> 1387        b_wt -3.8283315210 0.3706998811
#> 1388        b_wt -3.8223588044 0.3729985786
#> 1389        b_wt -3.8163860878 0.3753028092
#> 1390        b_wt -3.8104133712 0.3776110340
#> 1391        b_wt -3.8044406546 0.3799229176
#> 1392        b_wt -3.7984679379 0.3822381277
#> 1393        b_wt -3.7924952213 0.3845563297
#> 1394        b_wt -3.7865225047 0.3868772178
#> 1395        b_wt -3.7805497881 0.3892008323
#> 1396        b_wt -3.7745770715 0.3915262016
#> 1397        b_wt -3.7686043548 0.3938529907
#> 1398        b_wt -3.7626316382 0.3961808642
#> 1399        b_wt -3.7566589216 0.3985094862
#> 1400        b_wt -3.7506862050 0.4008385179
#> 1401        b_wt -3.7447134884 0.4031674766
#> 1402        b_wt -3.7387407718 0.4054959212
#> 1403        b_wt -3.7327680551 0.4078234917
#> 1404        b_wt -3.7267953385 0.4101498179
#> 1405        b_wt -3.7208226219 0.4124745177
#> 1406        b_wt -3.7148499053 0.4147970800
#> 1407        b_wt -3.7088771887 0.4171164833
#> 1408        b_wt -3.7029044721 0.4194326951
#> 1409        b_wt -3.6969317554 0.4217452298
#> 1410        b_wt -3.6909590388 0.4240535752
#> 1411        b_wt -3.6849863222 0.4263571916
#> 1412        b_wt -3.6790136056 0.4286551406
#> 1413        b_wt -3.6730408890 0.4309457075
#> 1414        b_wt -3.6670681724 0.4332292419
#> 1415        b_wt -3.6610954557 0.4355050175
#> 1416        b_wt -3.6551227391 0.4377722704
#> 1417        b_wt -3.6491500225 0.4400301979
#> 1418        b_wt -3.6431773059 0.4422770981
#> 1419        b_wt -3.6372045893 0.4445104727
#> 1420        b_wt -3.6312318726 0.4467311759
#> 1421        b_wt -3.6252591560 0.4489381902
#> 1422        b_wt -3.6192864394 0.4511304615
#> 1423        b_wt -3.6133137228 0.4533069003
#> 1424        b_wt -3.6073410062 0.4554646971
#> 1425        b_wt -3.6013682896 0.4576007649
#> 1426        b_wt -3.5953955729 0.4597166739
#> 1427        b_wt -3.5894228563 0.4618111762
#> 1428        b_wt -3.5834501397 0.4638830048
#> 1429        b_wt -3.5774774231 0.4659308757
#> 1430        b_wt -3.5715047065 0.4679506201
#> 1431        b_wt -3.5655319899 0.4699391331
#> 1432        b_wt -3.5595592732 0.4718988722
#> 1433        b_wt -3.5535865566 0.4738285285
#> 1434        b_wt -3.5476138400 0.4757268021
#> 1435        b_wt -3.5416411234 0.4775924053
#> 1436        b_wt -3.5356684068 0.4794197391
#> 1437        b_wt -3.5296956901 0.4812065162
#> 1438        b_wt -3.5237229735 0.4829560938
#> 1439        b_wt -3.5177502569 0.4846673243
#> 1440        b_wt -3.5117775403 0.4863390978
#> 1441        b_wt -3.5058048237 0.4879703448
#> 1442        b_wt -3.4998321071 0.4895541872
#> 1443        b_wt -3.4938593904 0.4910899855
#> 1444        b_wt -3.4878866738 0.4925818015
#> 1445        b_wt -3.4819139572 0.4940288419
#> 1446        b_wt -3.4759412406 0.4954303705
#> 1447        b_wt -3.4699685240 0.4967857086
#> 1448        b_wt -3.4639958074 0.4980870300
#> 1449        b_wt -3.4580230907 0.4993358810
#> 1450        b_wt -3.4520503741 0.5005366605
#> 1451        b_wt -3.4460776575 0.5016890233
#> 1452        b_wt -3.4401049409 0.5027926834
#> 1453        b_wt -3.4341322243 0.5038474134
#> 1454        b_wt -3.4281595077 0.5048448409
#> 1455        b_wt -3.4221867910 0.5057887753
#> 1456        b_wt -3.4162140744 0.5066835141
#> 1457        b_wt -3.4102413578 0.5075291232
#> 1458        b_wt -3.4042686412 0.5083257138
#> 1459        b_wt -3.3982959246 0.5090734398
#> 1460        b_wt -3.3923232079 0.5097637139
#> 1461        b_wt -3.3863504913 0.5104022639
#> 1462        b_wt -3.3803777747 0.5109928899
#> 1463        b_wt -3.3744050581 0.5115359239
#> 1464        b_wt -3.3684323415 0.5120317190
#> 1465        b_wt -3.3624596249 0.5124806464
#> 1466        b_wt -3.3564869082 0.5128740513
#> 1467        b_wt -3.3505141916 0.5132190321
#> 1468        b_wt -3.3445414750 0.5135186209
#> 1469        b_wt -3.3385687584 0.5137732266
#> 1470        b_wt -3.3325960418 0.5139832550
#> 1471        b_wt -3.3266233252 0.5141491070
#> 1472        b_wt -3.3206506085 0.5142619972
#> 1473        b_wt -3.3146778919 0.5143299256
#> 1474        b_wt -3.3087051753 0.5143550421
#> 1475        b_wt -3.3027324587 0.5143376780
#> 1476        b_wt -3.2967597421 0.5142781474
#> 1477        b_wt -3.2907870254 0.5141767469
#> 1478        b_wt -3.2848143088 0.5140243676
#> 1479        b_wt -3.2788415922 0.5138297233
#> 1480        b_wt -3.2728688756 0.5135941049
#> 1481        b_wt -3.2668961590 0.5133177085
#> 1482        b_wt -3.2609234424 0.5130007142
#> 1483        b_wt -3.2549507257 0.5126432874
#> 1484        b_wt -3.2489780091 0.5122358388
#> 1485        b_wt -3.2430052925 0.5117879010
#> 1486        b_wt -3.2370325759 0.5113000262
#> 1487        b_wt -3.2310598593 0.5107723344
#> 1488        b_wt -3.2250871427 0.5102049458
#> 1489        b_wt -3.2191144260 0.5095978006
#> 1490        b_wt -3.2131417094 0.5089414386
#> 1491        b_wt -3.2071689928 0.5082458761
#> 1492        b_wt -3.2011962762 0.5075112849
#> 1493        b_wt -3.1952235596 0.5067378571
#> 1494        b_wt -3.1892508429 0.5059258078
#> 1495        b_wt -3.1832781263 0.5050746212
#> 1496        b_wt -3.1773054097 0.5041765576
#> 1497        b_wt -3.1713326931 0.5032409478
#> 1498        b_wt -3.1653599765 0.5022681860
#> 1499        b_wt -3.1593872599 0.5012587076
#> 1500        b_wt -3.1534145432 0.5002129913
#> 1501        b_wt -3.1474418266 0.4991303330
#> 1502        b_wt -3.1414691100 0.4980051630
#> 1503        b_wt -3.1354963934 0.4968459790
#> 1504        b_wt -3.1295236768 0.4956535275
#> 1505        b_wt -3.1235509602 0.4944286066
#> 1506        b_wt -3.1175782435 0.4931720661
#> 1507        b_wt -3.1116055269 0.4918833270
#> 1508        b_wt -3.1056328103 0.4905592901
#> 1509        b_wt -3.0996600937 0.4892072685
#> 1510        b_wt -3.0936873771 0.4878283892
#> 1511        b_wt -3.0877146605 0.4864238245
#> 1512        b_wt -3.0817419438 0.4849947908
#> 1513        b_wt -3.0757692272 0.4835411446
#> 1514        b_wt -3.0697965106 0.4820621655
#> 1515        b_wt -3.0638237940 0.4805635820
#> 1516        b_wt -3.0578510774 0.4790468063
#> 1517        b_wt -3.0518783607 0.4775132748
#> 1518        b_wt -3.0459056441 0.4759644454
#> 1519        b_wt -3.0399329275 0.4744008501
#> 1520        b_wt -3.0339602109 0.4728235881
#> 1521        b_wt -3.0279874943 0.4712365258
#> 1522        b_wt -3.0220147777 0.4696411671
#> 1523        b_wt -3.0160420610 0.4680390094
#> 1524        b_wt -3.0100693444 0.4664315409
#> 1525        b_wt -3.0040966278 0.4648200720
#> 1526        b_wt -2.9981239112 0.4632066151
#> 1527        b_wt -2.9921511946 0.4615931381
#> 1528        b_wt -2.9861784780 0.4599809993
#> 1529        b_wt -2.9802057613 0.4583715202
#> 1530        b_wt -2.9742330447 0.4567659823
#> 1531        b_wt -2.9682603281 0.4551663948
#> 1532        b_wt -2.9622876115 0.4535746871
#> 1533        b_wt -2.9563148949 0.4519911549
#> 1534        b_wt -2.9503421782 0.4504167955
#> 1535        b_wt -2.9443694616 0.4488525452
#> 1536        b_wt -2.9383967450 0.4472992773
#> 1537        b_wt -2.9324240284 0.4457594289
#> 1538        b_wt -2.9264513118 0.4442340380
#> 1539        b_wt -2.9204785952 0.4427221554
#> 1540        b_wt -2.9145058785 0.4412242695
#> 1541        b_wt -2.9085331619 0.4397407949
#> 1542        b_wt -2.9025604453 0.4382720719
#> 1543        b_wt -2.8965877287 0.4368205288
#> 1544        b_wt -2.8906150121 0.4353858971
#> 1545        b_wt -2.8846422955 0.4339664941
#> 1546        b_wt -2.8786695788 0.4325622410
#> 1547        b_wt -2.8726968622 0.4311729841
#> 1548        b_wt -2.8667241456 0.4297984958
#> 1549        b_wt -2.8607514290 0.4284406469
#> 1550        b_wt -2.8547787124 0.4270979225
#> 1551        b_wt -2.8488059957 0.4257683859
#> 1552        b_wt -2.8428332791 0.4244514189
#> 1553        b_wt -2.8368605625 0.4231463384
#> 1554        b_wt -2.8308878459 0.4218523972
#> 1555        b_wt -2.8249151293 0.4205703222
#> 1556        b_wt -2.8189424127 0.4192978573
#> 1557        b_wt -2.8129696960 0.4180331756
#> 1558        b_wt -2.8069969794 0.4167752213
#> 1559        b_wt -2.8010242628 0.4155228917
#> 1560        b_wt -2.7950515462 0.4142750398
#> 1561        b_wt -2.7890788296 0.4130307180
#> 1562        b_wt -2.7831061130 0.4117877677
#> 1563        b_wt -2.7771333963 0.4105446867
#> 1564        b_wt -2.7711606797 0.4093001441
#> 1565        b_wt -2.7651879631 0.4080527878
#> 1566        b_wt -2.7592152465 0.4068012473
#> 1567        b_wt -2.7532425299 0.4055425448
#> 1568        b_wt -2.7472698133 0.4042756197
#> 1569        b_wt -2.7412970966 0.4029993719
#> 1570        b_wt -2.7353243800 0.4017124071
#> 1571        b_wt -2.7293516634 0.4004133407
#> 1572        b_wt -2.7233789468 0.3991008009
#> 1573        b_wt -2.7174062302 0.3977697232
#> 1574        b_wt -2.7114335135 0.3964210867
#> 1575        b_wt -2.7054607969 0.3950541716
#> 1576        b_wt -2.6994880803 0.3936677620
#> 1577        b_wt -2.6935153637 0.3922606839
#> 1578        b_wt -2.6875426471 0.3908318086
#> 1579        b_wt -2.6815699305 0.3893743301
#> 1580        b_wt -2.6755972138 0.3878918877
#> 1581        b_wt -2.6696244972 0.3863840728
#> 1582        b_wt -2.6636517806 0.3848500834
#> 1583        b_wt -2.6576790640 0.3832891874
#> 1584        b_wt -2.6517063474 0.3817007255
#> 1585        b_wt -2.6457336308 0.3800769206
#> 1586        b_wt -2.6397609141 0.3784241239
#> 1587        b_wt -2.6337881975 0.3767421697
#> 1588        b_wt -2.6278154809 0.3750308472
#> 1589        b_wt -2.6218427643 0.3732900319
#> 1590        b_wt -2.6158700477 0.3715193722
#> 1591        b_wt -2.6098973310 0.3697121657
#> 1592        b_wt -2.6039246144 0.3678758658
#> 1593        b_wt -2.5979518978 0.3660108327
#> 1594        b_wt -2.5919791812 0.3641175117
#> 1595        b_wt -2.5860064646 0.3621964325
#> 1596        b_wt -2.5800337480 0.3602475292
#> 1597        b_wt -2.5740610313 0.3582665399
#> 1598        b_wt -2.5680883147 0.3562605308
#> 1599        b_wt -2.5621155981 0.3542304570
#> 1600        b_wt -2.5561428815 0.3521773390
#> 1601        b_wt -2.5501701649 0.3501022597
#> 1602        b_wt -2.5441974483 0.3480055733
#> 1603        b_wt -2.5382247316 0.3458857164
#> 1604        b_wt -2.5322520150 0.3437484129
#> 1605        b_wt -2.5262792984 0.3415950090
#> 1606        b_wt -2.5203065818 0.3394268802
#> 1607        b_wt -2.5143338652 0.3372454277
#> 1608        b_wt -2.5083611485 0.3350515161
#> 1609        b_wt -2.5023884319 0.3328457982
#> 1610        b_wt -2.4964157153 0.3306320474
#> 1611        b_wt -2.4904429987 0.3284117013
#> 1612        b_wt -2.4844702821 0.3261861841
#> 1613        b_wt -2.4784975655 0.3239569026
#> 1614        b_wt -2.4725248488 0.3217252091
#> 1615        b_wt -2.4665521322 0.3194929691
#> 1616        b_wt -2.4605794156 0.3172618541
#> 1617        b_wt -2.4546066990 0.3150330780
#> 1618        b_wt -2.4486339824 0.3128078033
#> 1619        b_wt -2.4426612658 0.3105871388
#> 1620        b_wt -2.4366885491 0.3083727488
#> 1621        b_wt -2.4307158325 0.3061665697
#> 1622        b_wt -2.4247431159 0.3039684579
#> 1623        b_wt -2.4187703993 0.3017791599
#> 1624        b_wt -2.4127976827 0.2995993482
#> 1625        b_wt -2.4068249661 0.2974296204
#> 1626        b_wt -2.4008522494 0.2952716434
#> 1627        b_wt -2.3948795328 0.2931265388
#> 1628        b_wt -2.3889068162 0.2909929398
#> 1629        b_wt -2.3829340996 0.2888710165
#> 1630        b_wt -2.3769613830 0.2867608634
#> 1631        b_wt -2.3709886663 0.2846624996
#> 1632        b_wt -2.3650159497 0.2825772200
#> 1633        b_wt -2.3590432331 0.2805049688
#> 1634        b_wt -2.3530705165 0.2784438545
#> 1635        b_wt -2.3470977999 0.2763935176
#> 1636        b_wt -2.3411250833 0.2743535401
#> 1637        b_wt -2.3351523666 0.2723234477
#> 1638        b_wt -2.3291796500 0.2703038332
#> 1639        b_wt -2.3232069334 0.2682936669
#> 1640        b_wt -2.3172342168 0.2662911498
#> 1641        b_wt -2.3112615002 0.2642955685
#> 1642        b_wt -2.3052887836 0.2623061809
#> 1643        b_wt -2.2993160669 0.2603222194
#> 1644        b_wt -2.2933433503 0.2583433963
#> 1645        b_wt -2.2873706337 0.2563683153
#> 1646        b_wt -2.2813979171 0.2543956800
#> 1647        b_wt -2.2754252005 0.2524246685
#> 1648        b_wt -2.2694524838 0.2504544640
#> 1649        b_wt -2.2634797672 0.2484842584
#> 1650        b_wt -2.2575070506 0.2465129310
#> 1651        b_wt -2.2515343340 0.2445394429
#> 1652        b_wt -2.2455616174 0.2425631652
#> 1653        b_wt -2.2395889008 0.2405834146
#> 1654        b_wt -2.2336161841 0.2385995425
#> 1655        b_wt -2.2276434675 0.2366109372
#> 1656        b_wt -2.2216707509 0.2346159401
#> 1657        b_wt -2.2156980343 0.2326144126
#> 1658        b_wt -2.2097253177 0.2306063551
#> 1659        b_wt -2.2037526011 0.2285914142
#> 1660        b_wt -2.1977798844 0.2265692897
#> 1661        b_wt -2.1918071678 0.2245397364
#> 1662        b_wt -2.1858344512 0.2225010615
#> 1663        b_wt -2.1798617346 0.2204541800
#> 1664        b_wt -2.1738890180 0.2183995656
#> 1665        b_wt -2.1679163014 0.2163372951
#> 1666        b_wt -2.1619435847 0.2142675047
#> 1667        b_wt -2.1559708681 0.2121903894
#> 1668        b_wt -2.1499981515 0.2101048464
#> 1669        b_wt -2.1440254349 0.2080125366
#> 1670        b_wt -2.1380527183 0.2059142237
#> 1671        b_wt -2.1320800016 0.2038104151
#> 1672        b_wt -2.1261072850 0.2017016703
#> 1673        b_wt -2.1201345684 0.1995885993
#> 1674        b_wt -2.1141618518 0.1974713131
#> 1675        b_wt -2.1081891352 0.1953515154
#> 1676        b_wt -2.1022164186 0.1932301176
#> 1677        b_wt -2.0962437019 0.1911079674
#> 1678        b_wt -2.0902709853 0.1889859469
#> 1679        b_wt -2.0842982687 0.1868649704
#> 1680        b_wt -2.0783255521 0.1847468547
#> 1681        b_wt -2.0723528355 0.1826324240
#> 1682        b_wt -2.0663801189 0.1805226652
#> 1683        b_wt -2.0604074022 0.1784186098
#> 1684        b_wt -2.0544346856 0.1763213000
#> 1685        b_wt -2.0484619690 0.1742317994
#> 1686        b_wt -2.0424892524 0.1721538342
#> 1687        b_wt -2.0365165358 0.1700864863
#> 1688        b_wt -2.0305438191 0.1680307956
#> 1689        b_wt -2.0245711025 0.1659877893
#> 1690        b_wt -2.0185983859 0.1639584804
#> 1691        b_wt -2.0126256693 0.1619441323
#> 1692        b_wt -2.0066529527 0.1599495815
#> 1693        b_wt -2.0006802361 0.1579722487
#> 1694        b_wt -1.9947075194 0.1560130104
#> 1695        b_wt -1.9887348028 0.1540727088
#> 1696        b_wt -1.9827620862 0.1521521501
#> 1697        b_wt -1.9767893696 0.1502527909
#> 1698        b_wt -1.9708166530 0.1483796802
#> 1699        b_wt -1.9648439364 0.1465288789
#> 1700        b_wt -1.9588712197 0.1447009556
#> 1701        b_wt -1.9528985031 0.1428964308
#> 1702        b_wt -1.9469257865 0.1411157757
#> 1703        b_wt -1.9409530699 0.1393605835
#> 1704        b_wt -1.9349803533 0.1376352711
#> 1705        b_wt -1.9290076366 0.1359350559
#> 1706        b_wt -1.9230349200 0.1342601230
#> 1707        b_wt -1.9170622034 0.1326106057
#> 1708        b_wt -1.9110894868 0.1309865849
#> 1709        b_wt -1.9051167702 0.1293896835
#> 1710        b_wt -1.8991440536 0.1278230979
#> 1711        b_wt -1.8931713369 0.1262818005
#> 1712        b_wt -1.8871986203 0.1247655973
#> 1713        b_wt -1.8812259037 0.1232742482
#> 1714        b_wt -1.8752531871 0.1218074689
#> 1715        b_wt -1.8692804705 0.1203667755
#> 1716        b_wt -1.8633077539 0.1189539173
#> 1717        b_wt -1.8573350372 0.1175641716
#> 1718        b_wt -1.8513623206 0.1161970403
#> 1719        b_wt -1.8453896040 0.1148519935
#> 1720        b_wt -1.8394168874 0.1135284719
#> 1721        b_wt -1.8334441708 0.1122277533
#> 1722        b_wt -1.8274714542 0.1109502678
#> 1723        b_wt -1.8214987375 0.1096919994
#> 1724        b_wt -1.8155260209 0.1084522679
#> 1725        b_wt -1.8095533043 0.1072303795
#> 1726        b_wt -1.8035805877 0.1060256286
#> 1727        b_wt -1.7976078711 0.1048389647
#> 1728        b_wt -1.7916351544 0.1036698771
#> 1729        b_wt -1.7856624378 0.1025152661
#> 1730        b_wt -1.7796897212 0.1013744061
#> 1731        b_wt -1.7737170046 0.1002465758
#> 1732        b_wt -1.7677442880 0.0991310596
#> 1733        b_wt -1.7617715714 0.0980284569
#> 1734        b_wt -1.7557988547 0.0969377968
#> 1735        b_wt -1.7498261381 0.0958569203
#> 1736        b_wt -1.7438534215 0.0947851800
#> 1737        b_wt -1.7378807049 0.0937219468
#> 1738        b_wt -1.7319079883 0.0926666109
#> 1739        b_wt -1.7259352717 0.0916194826
#> 1740        b_wt -1.7199625550 0.0905795679
#> 1741        b_wt -1.7139898384 0.0895455346
#> 1742        b_wt -1.7080171218 0.0885169038
#> 1743        b_wt -1.7020444052 0.0874932239
#> 1744        b_wt -1.6960716886 0.0864740707
#> 1745        b_wt -1.6900989719 0.0854596038
#> 1746        b_wt -1.6841262553 0.0844490954
#> 1747        b_wt -1.6781535387 0.0834418501
#> 1748        b_wt -1.6721808221 0.0824376063
#> 1749        b_wt -1.6662081055 0.0814361326
#> 1750        b_wt -1.6602353889 0.0804372277
#> 1751        b_wt -1.6542626722 0.0794410963
#> 1752        b_wt -1.6482899556 0.0784473677
#> 1753        b_wt -1.6423172390 0.0774557756
#> 1754        b_wt -1.6363445224 0.0764662821
#> 1755        b_wt -1.6303718058 0.0754788768
#> 1756        b_wt -1.6243990892 0.0744935773
#> 1757        b_wt -1.6184263725 0.0735108524
#> 1758        b_wt -1.6124536559 0.0725305823
#> 1759        b_wt -1.6064809393 0.0715527492
#> 1760        b_wt -1.6005082227 0.0705775073
#> 1761        b_wt -1.5945355061 0.0696050322
#> 1762        b_wt -1.5885627894 0.0686355201
#> 1763        b_wt -1.5825900728 0.0676699036
#> 1764        b_wt -1.5766173562 0.0667080587
#> 1765        b_wt -1.5706446396 0.0657500851
#> 1766        b_wt -1.5646719230 0.0647962697
#> 1767        b_wt -1.5586992064 0.0638469115
#> 1768        b_wt -1.5527264897 0.0629023204
#> 1769        b_wt -1.5467537731 0.0619640298
#> 1770        b_wt -1.5407810565 0.0610315858
#> 1771        b_wt -1.5348083399 0.0601051313
#> 1772        b_wt -1.5288356233 0.0591850104
#> 1773        b_wt -1.5228629067 0.0582715692
#> 1774        b_wt -1.5168901900 0.0573651542
#> 1775        b_wt -1.5109174734 0.0564679426
#> 1776        b_wt -1.5049447568 0.0555788472
#> 1777        b_wt -1.4989720402 0.0546980280
#> 1778        b_wt -1.4929993236 0.0538258102
#> 1779        b_wt -1.4870266070 0.0529625115
#> 1780        b_wt -1.4810538903 0.0521084412
#> 1781        b_wt -1.4750811737 0.0512663577
#> 1782        b_wt -1.4691084571 0.0504343426
#> 1783        b_wt -1.4631357405 0.0496125790
#> 1784        b_wt -1.4571630239 0.0488013105
#> 1785        b_wt -1.4511903072 0.0480007666
#> 1786        b_wt -1.4452175906 0.0472112465
#> 1787        b_wt -1.4392448740 0.0464356811
#> 1788        b_wt -1.4332721574 0.0456715336
#> 1789        b_wt -1.4272994408 0.0449189449
#> 1790        b_wt -1.4213267242 0.0441780386
#> 1791        b_wt -1.4153540075 0.0434489212
#> 1792        b_wt -1.4093812909 0.0427319546
#> 1793        b_wt -1.4034085743 0.0420297139
#> 1794        b_wt -1.3974358577 0.0413394822
#> 1795        b_wt -1.3914631411 0.0406612697
#> 1796        b_wt -1.3854904245 0.0399950699
#> 1797        b_wt -1.3795177078 0.0393408599
#> 1798        b_wt -1.3735449912 0.0386990523
#> 1799        b_wt -1.3675722746 0.0380716643
#> 1800        b_wt -1.3615995580 0.0374560252
#> 1801        b_wt -1.3556268414 0.0368520279
#> 1802        b_wt -1.3496541247 0.0362595521
#> 1803        b_wt -1.3436814081 0.0356784644
#> 1804        b_wt -1.3377086915 0.0351092073
#> 1805        b_wt -1.3317359749 0.0345531692
#> 1806        b_wt -1.3257632583 0.0340079161
#> 1807        b_wt -1.3197905417 0.0334732570
#> 1808        b_wt -1.3138178250 0.0329489931
#> 1809        b_wt -1.3078451084 0.0324349183
#> 1810        b_wt -1.3018723918 0.0319314836
#> 1811        b_wt -1.2958996752 0.0314394975
#> 1812        b_wt -1.2899269586 0.0309568882
#> 1813        b_wt -1.2839542420 0.0304834254
#> 1814        b_wt -1.2779815253 0.0300188770
#> 1815        b_wt -1.2720088087 0.0295630099
#> 1816        b_wt -1.2660360921 0.0291162716
#> 1817        b_wt -1.2600633755 0.0286790221
#> 1818        b_wt -1.2540906589 0.0282496028
#> 1819        b_wt -1.2481179422 0.0278277890
#> 1820        b_wt -1.2421452256 0.0274133602
#> 1821        b_wt -1.2361725090 0.0270061000
#> 1822        b_wt -1.2301997924 0.0266064579
#> 1823        b_wt -1.2242270758 0.0262145053
#> 1824        b_wt -1.2182543592 0.0258289813
#> 1825        b_wt -1.2122816425 0.0254497036
#> 1826        b_wt -1.2063089259 0.0250764972
#> 1827        b_wt -1.2003362093 0.0247091953
#> 1828        b_wt -1.1943634927 0.0243482720
#> 1829        b_wt -1.1883907761 0.0239936484
#> 1830        b_wt -1.1824180595 0.0236443983
#> 1831        b_wt -1.1764453428 0.0233004015
#> 1832        b_wt -1.1704726262 0.0229615461
#> 1833        b_wt -1.1644999096 0.0226277291
#> 1834        b_wt -1.1585271930 0.0222994820
#> 1835        b_wt -1.1525544764 0.0219766555
#> 1836        b_wt -1.1465817598 0.0216585727
#> 1837        b_wt -1.1406090431 0.0213451748
#> 1838        b_wt -1.1346363265 0.0210364106
#> 1839        b_wt -1.1286636099 0.0207322355
#> 1840        b_wt -1.1226908933 0.0204332657
#> 1841        b_wt -1.1167181767 0.0201392947
#> 1842        b_wt -1.1107454600 0.0198498096
#> 1843        b_wt -1.1047727434 0.0195647955
#> 1844        b_wt -1.0988000268 0.0192842415
#> 1845        b_wt -1.0928273102 0.0190081398
#> 1846        b_wt -1.0868545936 0.0187371988
#> 1847        b_wt -1.0808818770 0.0184711187
#> 1848        b_wt -1.0749091603 0.0182094844
#> 1849        b_wt -1.0689364437 0.0179522966
#> 1850        b_wt -1.0629637271 0.0176995556
#> 1851        b_wt -1.0569910105 0.0174512612
#> 1852        b_wt -1.0510182939 0.0172081918
#> 1853        b_wt -1.0450455773 0.0169699066
#> 1854        b_wt -1.0390728606 0.0167360494
#> 1855        b_wt -1.0331001440 0.0165066079
#> 1856        b_wt -1.0271274274 0.0162815661
#> 1857        b_wt -1.0211547108 0.0160609048
#> 1858        b_wt -1.0151819942 0.0158454231
#> 1859        b_wt -1.0092092775 0.0156345185
#> 1860        b_wt -1.0032365609 0.0154278787
#> 1861        b_wt -0.9972638443 0.0152254595
#> 1862        b_wt -0.9912911277 0.0150272121
#> 1863        b_wt -0.9853184111 0.0148330826
#> 1864        b_wt -0.9793456945 0.0146438270
#> 1865        b_wt -0.9733729778 0.0144587083
#> 1866        b_wt -0.9674002612 0.0142774587
#> 1867        b_wt -0.9614275446 0.0140999981
#> 1868        b_wt -0.9554548280 0.0139262418
#> 1869        b_wt -0.9494821114 0.0137561010
#> 1870        b_wt -0.9435093948 0.0135902271
#> 1871        b_wt -0.9375366781 0.0134278206
#> 1872        b_wt -0.9315639615 0.0132686637
#> 1873        b_wt -0.9255912449 0.0131126485
#> 1874        b_wt -0.9196185283 0.0129596649
#> 1875        b_wt -0.9136458117 0.0128096000
#> 1876        b_wt -0.9076730951 0.0126629570
#> 1877        b_wt -0.9017003784 0.0125189670
#> 1878        b_wt -0.8957276618 0.0123774638
#> 1879        b_wt -0.8897549452 0.0122383276
#> 1880        b_wt -0.8837822286 0.0121014380
#> 1881        b_wt -0.8778095120 0.0119666748
#> 1882        b_wt -0.8718367953 0.0118343728
#> 1883        b_wt -0.8658640787 0.0117038798
#> 1884        b_wt -0.8598913621 0.0115750746
#> 1885        b_wt -0.8539186455 0.0114478406
#> 1886        b_wt -0.8479459289 0.0113220627
#> 1887        b_wt -0.8419732123 0.0111976431
#> 1888        b_wt -0.8360004956 0.0110747010
#> 1889        b_wt -0.8300277790 0.0109528070
#> 1890        b_wt -0.8240550624 0.0108318558
#> 1891        b_wt -0.8180823458 0.0107117444
#> 1892        b_wt -0.8121096292 0.0105923720
#> 1893        b_wt -0.8061369126 0.0104736546
#> 1894        b_wt -0.8001641959 0.0103555614
#> 1895        b_wt -0.7941914793 0.0102378589
#> 1896        b_wt -0.7882187627 0.0101204595
#> 1897        b_wt -0.7822460461 0.0100032778
#> 1898        b_wt -0.7762733295 0.0098862311
#> 1899        b_wt -0.7703006128 0.0097692366
#> 1900        b_wt -0.7643278962 0.0096521788
#> 1901        b_wt -0.7583551796 0.0095349758
#> 1902        b_wt -0.7523824630 0.0094175583
#> 1903        b_wt -0.7464097464 0.0092998600
#> 1904        b_wt -0.7404370298 0.0091818168
#> 1905        b_wt -0.7344643131 0.0090633384
#> 1906        b_wt -0.7284915965 0.0089442779
#> 1907        b_wt -0.7225188799 0.0088246632
#> 1908        b_wt -0.7165461633 0.0087044451
#> 1909        b_wt -0.7105734467 0.0085835775
#> 1910        b_wt -0.7046007301 0.0084620169
#> 1911        b_wt -0.6986280134 0.0083396645
#> 1912        b_wt -0.6926552968 0.0082163879
#> 1913        b_wt -0.6866825802 0.0080922903
#> 1914        b_wt -0.6807098636 0.0079673462
#> 1915        b_wt -0.6747371470 0.0078415341
#> 1916        b_wt -0.6687644303 0.0077148359
#> 1917        b_wt -0.6627917137 0.0075871554
#> 1918        b_wt -0.6568189971 0.0074584147
#> 1919        b_wt -0.6508462805 0.0073287617
#> 1920        b_wt -0.6448735639 0.0071982012
#> 1921        b_wt -0.6389008473 0.0070667424
#> 1922        b_wt -0.6329281306 0.0069343992
#> 1923        b_wt -0.6269554140 0.0068011029
#> 1924        b_wt -0.6209826974 0.0066668573
#> 1925        b_wt -0.6150099808 0.0065318258
#> 1926        b_wt -0.6090372642 0.0063960487
#> 1927        b_wt -0.6030645476 0.0062595711
#> 1928        b_wt -0.5970918309 0.0061224431
#> 1929        b_wt -0.5911191143 0.0059846591
#> 1930        b_wt -0.5851463977 0.0058463078
#> 1931        b_wt -0.5791736811 0.0057075388
#> 1932        b_wt -0.5732009645 0.0055684280
#> 1933        b_wt -0.5672282479 0.0054290557
#> 1934        b_wt -0.5612555312 0.0052895063
#> 1935        b_wt -0.5552828146 0.0051498759
#> 1936        b_wt -0.5493100980 0.0050103084
#> 1937        b_wt -0.5433373814 0.0048709129
#> 1938        b_wt -0.5373646648 0.0047317933
#> 1939        b_wt -0.5313919481 0.0045930557
#> 1940        b_wt -0.5254192315 0.0044548090
#> 1941        b_wt -0.5194465149 0.0043172813
#> 1942        b_wt -0.5134737983 0.0041806103
#> 1943        b_wt -0.5075010817 0.0040448472
#> 1944        b_wt -0.5015283651 0.0039101076
#> 1945        b_wt -0.4955556484 0.0037765074
#> 1946        b_wt -0.4895829318 0.0036441620
#> 1947        b_wt -0.4836102152 0.0035134441
#> 1948        b_wt -0.4776374986 0.0033844079
#> 1949        b_wt -0.4716647820 0.0032570415
#> 1950        b_wt -0.4656920654 0.0031314529
#> 1951        b_wt -0.4597193487 0.0030077470
#> 1952        b_wt -0.4537466321 0.0028860264
#> 1953        b_wt -0.4477739155 0.0027667960
#> 1954        b_wt -0.4418011989 0.0026499575
#> 1955        b_wt -0.4358284823 0.0025354450
#> 1956        b_wt -0.4298557656 0.0024233400
#> 1957        b_wt -0.4238830490 0.0023137194
#> 1958        b_wt -0.4179103324 0.0022066553
#> 1959        b_wt -0.4119376158 0.0021027504
#> 1960        b_wt -0.4059648992 0.0020017160
#> 1961        b_wt -0.3999921826 0.0019034512
#> 1962        b_wt -0.3940194659 0.0018079996
#> 1963        b_wt -0.3880467493 0.0017153993
#> 1964        b_wt -0.3820740327 0.0016256831
#> 1965        b_wt -0.3761013161 0.0015395026
#> 1966        b_wt -0.3701285995 0.0014563829
#> 1967        b_wt -0.3641558829 0.0013762118
#> 1968        b_wt -0.3581831662 0.0012989929
#> 1969        b_wt -0.3522104496 0.0012247246
#> 1970        b_wt -0.3462377330 0.0011534007
#> 1971        b_wt -0.3402650164 0.0010856706
#> 1972        b_wt -0.3342922998 0.0010209173
#> 1973        b_wt -0.3283195831 0.0009590383
#> 1974        b_wt -0.3223468665 0.0009000035
#> 1975        b_wt -0.3163741499 0.0008437797
#> 1976        b_wt -0.3104014333 0.0007903301
#> 1977        b_wt -0.3044287167 0.0007402601
#> 1978        b_wt -0.2984560001 0.0006928775
#> 1979        b_wt -0.2924832834 0.0006481032
#> 1980        b_wt -0.2865105668 0.0006058864
#> 1981        b_wt -0.2805378502 0.0005661739
#> 1982        b_wt -0.2745651336 0.0005289218
#> 1983        b_wt -0.2685924170 0.0004946356
#> 1984        b_wt -0.2626197004 0.0004626458
#> 1985        b_wt -0.2566469837 0.0004328934
#> 1986        b_wt -0.2506742671 0.0004053191
#> 1987        b_wt -0.2447015505 0.0003798632
#> 1988        b_wt -0.2387288339 0.0003565049
#> 1989        b_wt -0.2327561173 0.0003355868
#> 1990        b_wt -0.2267834007 0.0003165683
#> 1991        b_wt -0.2208106840 0.0002993911
#> 1992        b_wt -0.2148379674 0.0002839975
#> 1993        b_wt -0.2088652508 0.0002703303
#> 1994        b_wt -0.2028925342 0.0002583891
#> 1995        b_wt -0.1969198176 0.0002483907
#> 1996        b_wt -0.1909471009 0.0002399169
#> 1997        b_wt -0.1849743843 0.0002329154
#> 1998        b_wt -0.1790016677 0.0002273348
#> 1999        b_wt -0.1730289511 0.0002231246
#> 2000        b_wt -0.1670562345 0.0002202981
#> 2001        b_wt -0.1610835179 0.0002189794
#> 2002        b_wt -0.1551108012 0.0002188536
#> 2003        b_wt -0.1491380846 0.0002198743
#> 2004        b_wt -0.1431653680 0.0002219961
#> 2005        b_wt -0.1371926514 0.0002251737
#> 2006        b_wt -0.1312199348 0.0002294249
#> 2007        b_wt -0.1252472182 0.0002348029
#> 2008        b_wt -0.1192745015 0.0002410746
#> 2009        b_wt -0.1133017849 0.0002481962
#> 2010        b_wt -0.1073290683 0.0002561242
#> 2011        b_wt -0.1013563517 0.0002648149
#> 2012        b_wt -0.0953836351 0.0002742774
#> 2013        b_wt -0.0894109184 0.0002845079
#> 2014        b_wt -0.0834382018 0.0002953380
#> 2015        b_wt -0.0774654852 0.0003067223
#> 2016        b_wt -0.0714927686 0.0003186152
#> 2017        b_wt -0.0655200520 0.0003309703
#> 2018        b_wt -0.0595473354 0.0003437739
#> 2019        b_wt -0.0535746187 0.0003569773
#> 2020        b_wt -0.0476019021 0.0003704672
#> 2021        b_wt -0.0416291855 0.0003841944
#> 2022        b_wt -0.0356564689 0.0003981092
#> 2023        b_wt -0.0296837523 0.0004121616
#> 2024        b_wt -0.0237110357 0.0004263024
#> 2025        b_wt -0.0177383190 0.0004404558
#> 2026        b_wt -0.0117656024 0.0004545594
#> 2027        b_wt -0.0057928858 0.0004685619
#> 2028        b_wt  0.0001798308 0.0004824121
#> 2029        b_wt  0.0061525474 0.0004960592
#> 2030        b_wt  0.0121252641 0.0005094108
#> 2031        b_wt  0.0180979807 0.0005223916
#> 2032        b_wt  0.0240706973 0.0005349867
#> 2033        b_wt  0.0300434139 0.0005471484
#> 2034        b_wt  0.0360161305 0.0005588305
#> 2035        b_wt  0.0419888471 0.0005699878
#> 2036        b_wt  0.0479615638 0.0005804869
#> 2037        b_wt  0.0539342804 0.0005902842
#> 2038        b_wt  0.0599069970 0.0005994065
#> 2039        b_wt  0.0658797136 0.0006078180
#> 2040        b_wt  0.0718524302 0.0006154853
#> 2041        b_wt  0.0778251468 0.0006223771
#> 2042        b_wt  0.0837978635 0.0006283321
#> 2043        b_wt  0.0897705801 0.0006333641
#> 2044        b_wt  0.0957432967 0.0006375314
#> 2045        b_wt  0.1017160133 0.0006408175
#> 2046        b_wt  0.1076887299 0.0006432085
#> 2047        b_wt  0.1136614465 0.0006446935
#> 2048        b_wt  0.1196341632 0.0006451061
#> 2049       b_cyl -3.1821461570 0.0018219529
#> 2050       b_cyl -3.1790660593 0.0018617103
#> 2051       b_cyl -3.1759859616 0.0019017805
#> 2052       b_cyl -3.1729058638 0.0019421647
#> 2053       b_cyl -3.1698257661 0.0019829116
#> 2054       b_cyl -3.1667456684 0.0020240724
#> 2055       b_cyl -3.1636655707 0.0020657008
#> 2056       b_cyl -3.1605854730 0.0021079093
#> 2057       b_cyl -3.1575053753 0.0021508326
#> 2058       b_cyl -3.1544252776 0.0021944420
#> 2059       b_cyl -3.1513451799 0.0022388003
#> 2060       b_cyl -3.1482650822 0.0022839706
#> 2061       b_cyl -3.1451849845 0.0023300165
#> 2062       b_cyl -3.1421048868 0.0023771524
#> 2063       b_cyl -3.1390247891 0.0024254487
#> 2064       b_cyl -3.1359446914 0.0024748548
#> 2065       b_cyl -3.1328645936 0.0025254311
#> 2066       b_cyl -3.1297844959 0.0025772364
#> 2067       b_cyl -3.1267043982 0.0026303279
#> 2068       b_cyl -3.1236243005 0.0026850405
#> 2069       b_cyl -3.1205442028 0.0027412701
#> 2070       b_cyl -3.1174641051 0.0027989720
#> 2071       b_cyl -3.1143840074 0.0028581883
#> 2072       b_cyl -3.1113039097 0.0029189575
#> 2073       b_cyl -3.1082238120 0.0029813145
#> 2074       b_cyl -3.1051437143 0.0030457029
#> 2075       b_cyl -3.1020636166 0.0031117733
#> 2076       b_cyl -3.0989835189 0.0031795187
#> 2077       b_cyl -3.0959034212 0.0032489513
#> 2078       b_cyl -3.0928233235 0.0033200791
#> 2079       b_cyl -3.0897432257 0.0033929689
#> 2080       b_cyl -3.0866631280 0.0034679346
#> 2081       b_cyl -3.0835830303 0.0035445811
#> 2082       b_cyl -3.0805029326 0.0036228925
#> 2083       b_cyl -3.0774228349 0.0037028486
#> 2084       b_cyl -3.0743427372 0.0037844257
#> 2085       b_cyl -3.0712626395 0.0038677339
#> 2086       b_cyl -3.0681825418 0.0039528541
#> 2087       b_cyl -3.0651024441 0.0040394706
#> 2088       b_cyl -3.0620223464 0.0041275414
#> 2089       b_cyl -3.0589422487 0.0042170220
#> 2090       b_cyl -3.0558621510 0.0043078658
#> 2091       b_cyl -3.0527820533 0.0044001984
#> 2092       b_cyl -3.0497019555 0.0044939169
#> 2093       b_cyl -3.0466218578 0.0045888097
#> 2094       b_cyl -3.0435417601 0.0046848239
#> 2095       b_cyl -3.0404616624 0.0047819066
#> 2096       b_cyl -3.0373815647 0.0048800055
#> 2097       b_cyl -3.0343014670 0.0049792393
#> 2098       b_cyl -3.0312213693 0.0050794198
#> 2099       b_cyl -3.0281412716 0.0051804343
#> 2100       b_cyl -3.0250611739 0.0052822396
#> 2101       b_cyl -3.0219810762 0.0053847951
#> 2102       b_cyl -3.0189009785 0.0054880634
#> 2103       b_cyl -3.0158208808 0.0055921656
#> 2104       b_cyl -3.0127407831 0.0056969143
#> 2105       b_cyl -3.0096606853 0.0058022787
#> 2106       b_cyl -3.0065805876 0.0059082450
#> 2107       b_cyl -3.0035004899 0.0060148047
#> 2108       b_cyl -3.0004203922 0.0061219746
#> 2109       b_cyl -2.9973402945 0.0062298799
#> 2110       b_cyl -2.9942601968 0.0063384031
#> 2111       b_cyl -2.9911800991 0.0064475685
#> 2112       b_cyl -2.9881000014 0.0065574064
#> 2113       b_cyl -2.9850199037 0.0066679537
#> 2114       b_cyl -2.9819398060 0.0067793247
#> 2115       b_cyl -2.9788597083 0.0068916765
#> 2116       b_cyl -2.9757796106 0.0070049410
#> 2117       b_cyl -2.9726995129 0.0071191915
#> 2118       b_cyl -2.9696194152 0.0072345076
#> 2119       b_cyl -2.9665393174 0.0073509749
#> 2120       b_cyl -2.9634592197 0.0074688774
#> 2121       b_cyl -2.9603791220 0.0075883570
#> 2122       b_cyl -2.9572990243 0.0077093674
#> 2123       b_cyl -2.9542189266 0.0078320259
#> 2124       b_cyl -2.9511388289 0.0079564545
#> 2125       b_cyl -2.9480587312 0.0080827798
#> 2126       b_cyl -2.9449786335 0.0082115584
#> 2127       b_cyl -2.9418985358 0.0083427540
#> 2128       b_cyl -2.9388184381 0.0084763578
#> 2129       b_cyl -2.9357383404 0.0086125158
#> 2130       b_cyl -2.9326582427 0.0087513761
#> 2131       b_cyl -2.9295781450 0.0088930890
#> 2132       b_cyl -2.9264980472 0.0090385921
#> 2133       b_cyl -2.9234179495 0.0091874298
#> 2134       b_cyl -2.9203378518 0.0093396879
#> 2135       b_cyl -2.9172577541 0.0094955195
#> 2136       b_cyl -2.9141776564 0.0096550765
#> 2137       b_cyl -2.9110975587 0.0098186313
#> 2138       b_cyl -2.9080174610 0.0099872215
#> 2139       b_cyl -2.9049373633 0.0101600850
#> 2140       b_cyl -2.9018572656 0.0103373616
#> 2141       b_cyl -2.8987771679 0.0105191879
#> 2142       b_cyl -2.8956970702 0.0107056967
#> 2143       b_cyl -2.8926169725 0.0108974238
#> 2144       b_cyl -2.8895368748 0.0110950449
#> 2145       b_cyl -2.8864567771 0.0112977965
#> 2146       b_cyl -2.8833766793 0.0115057846
#> 2147       b_cyl -2.8802965816 0.0117191096
#> 2148       b_cyl -2.8772164839 0.0119378660
#> 2149       b_cyl -2.8741363862 0.0121628946
#> 2150       b_cyl -2.8710562885 0.0123942920
#> 2151       b_cyl -2.8679761908 0.0126314064
#> 2152       b_cyl -2.8648960931 0.0128742956
#> 2153       b_cyl -2.8618159954 0.0131230110
#> 2154       b_cyl -2.8587358977 0.0133775966
#> 2155       b_cyl -2.8556558000 0.0136391909
#> 2156       b_cyl -2.8525757023 0.0139071921
#> 2157       b_cyl -2.8494956046 0.0141811514
#> 2158       b_cyl -2.8464155069 0.0144610724
#> 2159       b_cyl -2.8433354091 0.0147469515
#> 2160       b_cyl -2.8402553114 0.0150387778
#> 2161       b_cyl -2.8371752137 0.0153379259
#> 2162       b_cyl -2.8340951160 0.0156431008
#> 2163       b_cyl -2.8310150183 0.0159541051
#> 2164       b_cyl -2.8279349206 0.0162708883
#> 2165       b_cyl -2.8248548229 0.0165933927
#> 2166       b_cyl -2.8217747252 0.0169216981
#> 2167       b_cyl -2.8186946275 0.0172568727
#> 2168       b_cyl -2.8156145298 0.0175974882
#> 2169       b_cyl -2.8125344321 0.0179434506
#> 2170       b_cyl -2.8094543344 0.0182946599
#> 2171       b_cyl -2.8063742367 0.0186510103
#> 2172       b_cyl -2.8032941390 0.0190127671
#> 2173       b_cyl -2.8002140412 0.0193802748
#> 2174       b_cyl -2.7971339435 0.0197524727
#> 2175       b_cyl -2.7940538458 0.0201292244
#> 2176       b_cyl -2.7909737481 0.0205103886
#> 2177       b_cyl -2.7878936504 0.0208958194
#> 2178       b_cyl -2.7848135527 0.0212858679
#> 2179       b_cyl -2.7817334550 0.0216803065
#> 2180       b_cyl -2.7786533573 0.0220784241
#> 2181       b_cyl -2.7755732596 0.0224800514
#> 2182       b_cyl -2.7724931619 0.0228850157
#> 2183       b_cyl -2.7694130642 0.0232931407
#> 2184       b_cyl -2.7663329665 0.0237047342
#> 2185       b_cyl -2.7632528688 0.0241192318
#> 2186       b_cyl -2.7601727710 0.0245362049
#> 2187       b_cyl -2.7570926733 0.0249554622
#> 2188       b_cyl -2.7540125756 0.0253768105
#> 2189       b_cyl -2.7509324779 0.0258000545
#> 2190       b_cyl -2.7478523802 0.0262253161
#> 2191       b_cyl -2.7447722825 0.0266519843
#> 2192       b_cyl -2.7416921848 0.0270798103
#> 2193       b_cyl -2.7386120871 0.0275085936
#> 2194       b_cyl -2.7355319894 0.0279381337
#> 2195       b_cyl -2.7324518917 0.0283682363
#> 2196       b_cyl -2.7293717940 0.0287986863
#> 2197       b_cyl -2.7262916963 0.0292291542
#> 2198       b_cyl -2.7232115986 0.0296594450
#> 2199       b_cyl -2.7201315008 0.0300893664
#> 2200       b_cyl -2.7170514031 0.0305187284
#> 2201       b_cyl -2.7139713054 0.0309472694
#> 2202       b_cyl -2.7108912077 0.0313746102
#> 2203       b_cyl -2.7078111100 0.0318007236
#> 2204       b_cyl -2.7047310123 0.0322254438
#> 2205       b_cyl -2.7016509146 0.0326486109
#> 2206       b_cyl -2.6985708169 0.0330700717
#> 2207       b_cyl -2.6954907192 0.0334894221
#> 2208       b_cyl -2.6924106215 0.0339064381
#> 2209       b_cyl -2.6893305238 0.0343212632
#> 2210       b_cyl -2.6862504261 0.0347337945
#> 2211       b_cyl -2.6831703284 0.0351439406
#> 2212       b_cyl -2.6800902307 0.0355516220
#> 2213       b_cyl -2.6770101329 0.0359563109
#> 2214       b_cyl -2.6739300352 0.0363581834
#> 2215       b_cyl -2.6708499375 0.0367574441
#> 2216       b_cyl -2.6677698398 0.0371540980
#> 2217       b_cyl -2.6646897421 0.0375481674
#> 2218       b_cyl -2.6616096444 0.0379396932
#> 2219       b_cyl -2.6585295467 0.0383282046
#> 2220       b_cyl -2.6554494490 0.0387143250
#> 2221       b_cyl -2.6523693513 0.0390982746
#> 2222       b_cyl -2.6492892536 0.0394802147
#> 2223       b_cyl -2.6462091559 0.0398603302
#> 2224       b_cyl -2.6431290582 0.0402388067
#> 2225       b_cyl -2.6400489605 0.0406157002
#> 2226       b_cyl -2.6369688627 0.0409917067
#> 2227       b_cyl -2.6338887650 0.0413671553
#> 2228       b_cyl -2.6308086673 0.0417424015
#> 2229       b_cyl -2.6277285696 0.0421178279
#> 2230       b_cyl -2.6246484719 0.0424939312
#> 2231       b_cyl -2.6215683742 0.0428715254
#> 2232       b_cyl -2.6184882765 0.0432509951
#> 2233       b_cyl -2.6154081788 0.0436328723
#> 2234       b_cyl -2.6123280811 0.0440177140
#> 2235       b_cyl -2.6092479834 0.0444061018
#> 2236       b_cyl -2.6061678857 0.0447992667
#> 2237       b_cyl -2.6030877880 0.0451982896
#> 2238       b_cyl -2.6000076903 0.0456032522
#> 2239       b_cyl -2.5969275926 0.0460148544
#> 2240       b_cyl -2.5938474948 0.0464338124
#> 2241       b_cyl -2.5907673971 0.0468608572
#> 2242       b_cyl -2.5876872994 0.0472984791
#> 2243       b_cyl -2.5846072017 0.0477470456
#> 2244       b_cyl -2.5815271040 0.0482065275
#> 2245       b_cyl -2.5784470063 0.0486777025
#> 2246       b_cyl -2.5753669086 0.0491613486
#> 2247       b_cyl -2.5722868109 0.0496582435
#> 2248       b_cyl -2.5692067132 0.0501726095
#> 2249       b_cyl -2.5661266155 0.0507028329
#> 2250       b_cyl -2.5630465178 0.0512491193
#> 2251       b_cyl -2.5599664201 0.0518121918
#> 2252       b_cyl -2.5568863224 0.0523927559
#> 2253       b_cyl -2.5538062246 0.0529917719
#> 2254       b_cyl -2.5507261269 0.0536145994
#> 2255       b_cyl -2.5476460292 0.0542573109
#> 2256       b_cyl -2.5445659315 0.0549204688
#> 2257       b_cyl -2.5414858338 0.0556046028
#> 2258       b_cyl -2.5384057361 0.0563102089
#> 2259       b_cyl -2.5353256384 0.0570392381
#> 2260       b_cyl -2.5322455407 0.0577952026
#> 2261       b_cyl -2.5291654430 0.0585740997
#> 2262       b_cyl -2.5260853453 0.0593762078
#> 2263       b_cyl -2.5230052476 0.0602017634
#> 2264       b_cyl -2.5199251499 0.0610509613
#> 2265       b_cyl -2.5168450522 0.0619267773
#> 2266       b_cyl -2.5137649545 0.0628299713
#> 2267       b_cyl -2.5106848567 0.0637570942
#> 2268       b_cyl -2.5076047590 0.0647081070
#> 2269       b_cyl -2.5045246613 0.0656829325
#> 2270       b_cyl -2.5014445636 0.0666814551
#> 2271       b_cyl -2.4983644659 0.0677074635
#> 2272       b_cyl -2.4952843682 0.0687588329
#> 2273       b_cyl -2.4922042705 0.0698331063
#> 2274       b_cyl -2.4891241728 0.0709299874
#> 2275       b_cyl -2.4860440751 0.0720491555
#> 2276       b_cyl -2.4829639774 0.0731902667
#> 2277       b_cyl -2.4798838797 0.0743575940
#> 2278       b_cyl -2.4768037820 0.0755467070
#> 2279       b_cyl -2.4737236843 0.0767563064
#> 2280       b_cyl -2.4706435865 0.0779859730
#> 2281       b_cyl -2.4675634888 0.0792352831
#> 2282       b_cyl -2.4644833911 0.0805040080
#> 2283       b_cyl -2.4614032934 0.0817960771
#> 2284       b_cyl -2.4583231957 0.0831062329
#> 2285       b_cyl -2.4552430980 0.0844340798
#> 2286       b_cyl -2.4521630003 0.0857792364
#> 2287       b_cyl -2.4490829026 0.0871413372
#> 2288       b_cyl -2.4460028049 0.0885210407
#> 2289       b_cyl -2.4429227072 0.0899201266
#> 2290       b_cyl -2.4398426095 0.0913350048
#> 2291       b_cyl -2.4367625118 0.0927654351
#> 2292       b_cyl -2.4336824141 0.0942112050
#> 2293       b_cyl -2.4306023163 0.0956721295
#> 2294       b_cyl -2.4275222186 0.0971497478
#> 2295       b_cyl -2.4244421209 0.0986444176
#> 2296       b_cyl -2.4213620232 0.1001538636
#> 2297       b_cyl -2.4182819255 0.1016780694
#> 2298       b_cyl -2.4152018278 0.1032170483
#> 2299       b_cyl -2.4121217301 0.1047708424
#> 2300       b_cyl -2.4090416324 0.1063420272
#> 2301       b_cyl -2.4059615347 0.1079297553
#> 2302       b_cyl -2.4028814370 0.1095327486
#> 2303       b_cyl -2.3998013393 0.1111511978
#> 2304       b_cyl -2.3967212416 0.1127853154
#> 2305       b_cyl -2.3936411439 0.1144353346
#> 2306       b_cyl -2.3905610462 0.1161051303
#> 2307       b_cyl -2.3874809484 0.1177923014
#> 2308       b_cyl -2.3844008507 0.1194964215
#> 2309       b_cyl -2.3813207530 0.1212178066
#> 2310       b_cyl -2.3782406553 0.1229567814
#> 2311       b_cyl -2.3751605576 0.1247138010
#> 2312       b_cyl -2.3720804599 0.1264939146
#> 2313       b_cyl -2.3690003622 0.1282928705
#> 2314       b_cyl -2.3659202645 0.1301110070
#> 2315       b_cyl -2.3628401668 0.1319486583
#> 2316       b_cyl -2.3597600691 0.1338061537
#> 2317       b_cyl -2.3566799714 0.1356850226
#> 2318       b_cyl -2.3535998737 0.1375887138
#> 2319       b_cyl -2.3505197760 0.1395133860
#> 2320       b_cyl -2.3474396782 0.1414593116
#> 2321       b_cyl -2.3443595805 0.1434267485
#> 2322       b_cyl -2.3412794828 0.1454159392
#> 2323       b_cyl -2.3381993851 0.1474295686
#> 2324       b_cyl -2.3351192874 0.1494688711
#> 2325       b_cyl -2.3320391897 0.1515306476
#> 2326       b_cyl -2.3289590920 0.1536150374
#> 2327       b_cyl -2.3258789943 0.1557221589
#> 2328       b_cyl -2.3227988966 0.1578521096
#> 2329       b_cyl -2.3197187989 0.1600086892
#> 2330       b_cyl -2.3166387012 0.1621905410
#> 2331       b_cyl -2.3135586035 0.1643953495
#> 2332       b_cyl -2.3104785058 0.1666230848
#> 2333       b_cyl -2.3073984081 0.1688736934
#> 2334       b_cyl -2.3043183103 0.1711470983
#> 2335       b_cyl -2.3012382126 0.1734480026
#> 2336       b_cyl -2.2981581149 0.1757724545
#> 2337       b_cyl -2.2950780172 0.1781191553
#> 2338       b_cyl -2.2919979195 0.1804878903
#> 2339       b_cyl -2.2889178218 0.1828784204
#> 2340       b_cyl -2.2858377241 0.1852905427
#> 2341       b_cyl -2.2827576264 0.1877292784
#> 2342       b_cyl -2.2796775287 0.1901886747
#> 2343       b_cyl -2.2765974310 0.1926683539
#> 2344       b_cyl -2.2735173333 0.1951679147
#> 2345       b_cyl -2.2704372356 0.1976869321
#> 2346       b_cyl -2.2673571379 0.2002259594
#> 2347       b_cyl -2.2642770401 0.2027871123
#> 2348       b_cyl -2.2611969424 0.2053659099
#> 2349       b_cyl -2.2581168447 0.2079618017
#> 2350       b_cyl -2.2550367470 0.2105742175
#> 2351       b_cyl -2.2519566493 0.2132025681
#> 2352       b_cyl -2.2488765516 0.2158477766
#> 2353       b_cyl -2.2457964539 0.2185096045
#> 2354       b_cyl -2.2427163562 0.2211850049
#> 2355       b_cyl -2.2396362585 0.2238733028
#> 2356       b_cyl -2.2365561608 0.2265738134
#> 2357       b_cyl -2.2334760631 0.2292858430
#> 2358       b_cyl -2.2303959654 0.2320102268
#> 2359       b_cyl -2.2273158677 0.2347453303
#> 2360       b_cyl -2.2242357699 0.2374893292
#> 2361       b_cyl -2.2211556722 0.2402415184
#> 2362       b_cyl -2.2180755745 0.2430011986
#> 2363       b_cyl -2.2149954768 0.2457676777
#> 2364       b_cyl -2.2119153791 0.2485413314
#> 2365       b_cyl -2.2088352814 0.2513202913
#> 2366       b_cyl -2.2057551837 0.2541036198
#> 2367       b_cyl -2.2026750860 0.2568907145
#> 2368       b_cyl -2.1995949883 0.2596809971
#> 2369       b_cyl -2.1965148906 0.2624739150
#> 2370       b_cyl -2.1934347929 0.2652692910
#> 2371       b_cyl -2.1903546952 0.2680659967
#> 2372       b_cyl -2.1872745975 0.2708636295
#> 2373       b_cyl -2.1841944998 0.2736618270
#> 2374       b_cyl -2.1811144020 0.2764602669
#> 2375       b_cyl -2.1780343043 0.2792586503
#> 2376       b_cyl -2.1749542066 0.2820566231
#> 2377       b_cyl -2.1718741089 0.2848540763
#> 2378       b_cyl -2.1687940112 0.2876509357
#> 2379       b_cyl -2.1657139135 0.2904471738
#> 2380       b_cyl -2.1626338158 0.2932428091
#> 2381       b_cyl -2.1595537181 0.2960378747
#> 2382       b_cyl -2.1564736204 0.2988325720
#> 2383       b_cyl -2.1533935227 0.3016272164
#> 2384       b_cyl -2.1503134250 0.3044220832
#> 2385       b_cyl -2.1472333273 0.3072174896
#> 2386       b_cyl -2.1441532296 0.3100137940
#> 2387       b_cyl -2.1410731318 0.3128117076
#> 2388       b_cyl -2.1379930341 0.3156118667
#> 2389       b_cyl -2.1349129364 0.3184146442
#> 2390       b_cyl -2.1318328387 0.3212205919
#> 2391       b_cyl -2.1287527410 0.3240302878
#> 2392       b_cyl -2.1256726433 0.3268443343
#> 2393       b_cyl -2.1225925456 0.3296646043
#> 2394       b_cyl -2.1195124479 0.3324912665
#> 2395       b_cyl -2.1164323502 0.3353247045
#> 2396       b_cyl -2.1133522525 0.3381656000
#> 2397       b_cyl -2.1102721548 0.3410146389
#> 2398       b_cyl -2.1071920571 0.3438725092
#> 2399       b_cyl -2.1041119594 0.3467426536
#> 2400       b_cyl -2.1010318617 0.3496235190
#> 2401       b_cyl -2.0979517639 0.3525157155
#> 2402       b_cyl -2.0948716662 0.3554198851
#> 2403       b_cyl -2.0917915685 0.3583366531
#> 2404       b_cyl -2.0887114708 0.3612672863
#> 2405       b_cyl -2.0856313731 0.3642149642
#> 2406       b_cyl -2.0825512754 0.3671773496
#> 2407       b_cyl -2.0794711777 0.3701549364
#> 2408       b_cyl -2.0763910800 0.3731481898
#> 2409       b_cyl -2.0733109823 0.3761575450
#> 2410       b_cyl -2.0702308846 0.3791850898
#> 2411       b_cyl -2.0671507869 0.3822324544
#> 2412       b_cyl -2.0640706892 0.3852972078
#> 2413       b_cyl -2.0609905915 0.3883796019
#> 2414       b_cyl -2.0579104937 0.3914798553
#> 2415       b_cyl -2.0548303960 0.3945981528
#> 2416       b_cyl -2.0517502983 0.3977374084
#> 2417       b_cyl -2.0486702006 0.4008970584
#> 2418       b_cyl -2.0455901029 0.4040750899
#> 2419       b_cyl -2.0425100052 0.4072715041
#> 2420       b_cyl -2.0394299075 0.4104862718
#> 2421       b_cyl -2.0363498098 0.4137193338
#> 2422       b_cyl -2.0332697121 0.4169742410
#> 2423       b_cyl -2.0301896144 0.4202482078
#> 2424       b_cyl -2.0271095167 0.4235399492
#> 2425       b_cyl -2.0240294190 0.4268492544
#> 2426       b_cyl -2.0209493213 0.4301758889
#> 2427       b_cyl -2.0178692236 0.4335195952
#> 2428       b_cyl -2.0147891258 0.4368842250
#> 2429       b_cyl -2.0117090281 0.4402652396
#> 2430       b_cyl -2.0086289304 0.4436621439
#> 2431       b_cyl -2.0055488327 0.4470745695
#> 2432       b_cyl -2.0024687350 0.4505021313
#> 2433       b_cyl -1.9993886373 0.4539450387
#> 2434       b_cyl -1.9963085396 0.4574051856
#> 2435       b_cyl -1.9932284419 0.4608788869
#> 2436       b_cyl -1.9901483442 0.4643656790
#> 2437       b_cyl -1.9870682465 0.4678650875
#> 2438       b_cyl -1.9839881488 0.4713766275
#> 2439       b_cyl -1.9809080511 0.4749008382
#> 2440       b_cyl -1.9778279534 0.4784377576
#> 2441       b_cyl -1.9747478556 0.4819849209
#> 2442       b_cyl -1.9716677579 0.4855418023
#> 2443       b_cyl -1.9685876602 0.4891078719
#> 2444       b_cyl -1.9655075625 0.4926825972
#> 2445       b_cyl -1.9624274648 0.4962665134
#> 2446       b_cyl -1.9593473671 0.4998585650
#> 2447       b_cyl -1.9562672694 0.5034572907
#> 2448       b_cyl -1.9531871717 0.5070621647
#> 2449       b_cyl -1.9501070740 0.5106726672
#> 2450       b_cyl -1.9470269763 0.5142882853
#> 2451       b_cyl -1.9439468786 0.5179092738
#> 2452       b_cyl -1.9408667809 0.5215343337
#> 2453       b_cyl -1.9377866832 0.5251627173
#> 2454       b_cyl -1.9347065854 0.5287939815
#> 2455       b_cyl -1.9316264877 0.5324277008
#> 2456       b_cyl -1.9285463900 0.5360634681
#> 2457       b_cyl -1.9254662923 0.5397011680
#> 2458       b_cyl -1.9223861946 0.5433399662
#> 2459       b_cyl -1.9193060969 0.5469795432
#> 2460       b_cyl -1.9162259992 0.5506196256
#> 2461       b_cyl -1.9131459015 0.5542599669
#> 2462       b_cyl -1.9100658038 0.5579003410
#> 2463       b_cyl -1.9069857061 0.5615404699
#> 2464       b_cyl -1.9039056084 0.5651802357
#> 2465       b_cyl -1.9008255107 0.5688195577
#> 2466       b_cyl -1.8977454130 0.5724583846
#> 2467       b_cyl -1.8946653153 0.5760966948
#> 2468       b_cyl -1.8915852175 0.5797344567
#> 2469       b_cyl -1.8885051198 0.5833717182
#> 2470       b_cyl -1.8854250221 0.5870086712
#> 2471       b_cyl -1.8823449244 0.5906454441
#> 2472       b_cyl -1.8792648267 0.5942821867
#> 2473       b_cyl -1.8761847290 0.5979190691
#> 2474       b_cyl -1.8731046313 0.6015563753
#> 2475       b_cyl -1.8700245336 0.6051944244
#> 2476       b_cyl -1.8669444359 0.6088334067
#> 2477       b_cyl -1.8638643382 0.6124735620
#> 2478       b_cyl -1.8607842405 0.6161151335
#> 2479       b_cyl -1.8577041428 0.6197583658
#> 2480       b_cyl -1.8546240451 0.6234039464
#> 2481       b_cyl -1.8515439473 0.6270519599
#> 2482       b_cyl -1.8484638496 0.6307024829
#> 2483       b_cyl -1.8453837519 0.6343557098
#> 2484       b_cyl -1.8423036542 0.6380118167
#> 2485       b_cyl -1.8392235565 0.6416709600
#> 2486       b_cyl -1.8361434588 0.6453340890
#> 2487       b_cyl -1.8330633611 0.6490005761
#> 2488       b_cyl -1.8299832634 0.6526704012
#> 2489       b_cyl -1.8269031657 0.6563435643
#> 2490       b_cyl -1.8238230680 0.6600200330
#> 2491       b_cyl -1.8207429703 0.6636998508
#> 2492       b_cyl -1.8176628726 0.6673834362
#> 2493       b_cyl -1.8145827749 0.6710698626
#> 2494       b_cyl -1.8115026772 0.6747589052
#> 2495       b_cyl -1.8084225794 0.6784503071
#> 2496       b_cyl -1.8053424817 0.6821437795
#> 2497       b_cyl -1.8022623840 0.6858391087
#> 2498       b_cyl -1.7991822863 0.6895358596
#> 2499       b_cyl -1.7961021886 0.6932333192
#> 2500       b_cyl -1.7930220909 0.6969310558
#> 2501       b_cyl -1.7899419932 0.7006286215
#> 2502       b_cyl -1.7868618955 0.7043255550
#> 2503       b_cyl -1.7837817978 0.7080211254
#> 2504       b_cyl -1.7807017001 0.7117146164
#> 2505       b_cyl -1.7776216024 0.7154056963
#> 2506       b_cyl -1.7745415047 0.7190938940
#> 2507       b_cyl -1.7714614070 0.7227787491
#> 2508       b_cyl -1.7683813092 0.7264598154
#> 2509       b_cyl -1.7653012115 0.7301357391
#> 2510       b_cyl -1.7622211138 0.7338064776
#> 2511       b_cyl -1.7591410161 0.7374720093
#> 2512       b_cyl -1.7560609184 0.7411320370
#> 2513       b_cyl -1.7529808207 0.7447862996
#> 2514       b_cyl -1.7499007230 0.7484345751
#> 2515       b_cyl -1.7468206253 0.7520751469
#> 2516       b_cyl -1.7437405276 0.7557092707
#> 2517       b_cyl -1.7406604299 0.7593370556
#> 2518       b_cyl -1.7375803322 0.7629585332
#> 2519       b_cyl -1.7345002345 0.7665737819
#> 2520       b_cyl -1.7314201368 0.7701827435
#> 2521       b_cyl -1.7283400391 0.7737845366
#> 2522       b_cyl -1.7252599413 0.7773808611
#> 2523       b_cyl -1.7221798436 0.7809720468
#> 2524       b_cyl -1.7190997459 0.7845584603
#> 2525       b_cyl -1.7160196482 0.7881405030
#> 2526       b_cyl -1.7129395505 0.7917183387
#> 2527       b_cyl -1.7098594528 0.7952923594
#> 2528       b_cyl -1.7067793551 0.7988637754
#> 2529       b_cyl -1.7036992574 0.8024331080
#> 2530       b_cyl -1.7006191597 0.8060008823
#> 2531       b_cyl -1.6975390620 0.8095676231
#> 2532       b_cyl -1.6944589643 0.8131338844
#> 2533       b_cyl -1.6913788666 0.8167004210
#> 2534       b_cyl -1.6882987689 0.8202677304
#> 2535       b_cyl -1.6852186711 0.8238362179
#> 2536       b_cyl -1.6821385734 0.8274062456
#> 2537       b_cyl -1.6790584757 0.8309781278
#> 2538       b_cyl -1.6759783780 0.8345525635
#> 2539       b_cyl -1.6728982803 0.8381295089
#> 2540       b_cyl -1.6698181826 0.8417088060
#> 2541       b_cyl -1.6667380849 0.8452903747
#> 2542       b_cyl -1.6636579872 0.8488740452
#> 2543       b_cyl -1.6605778895 0.8524595553
#> 2544       b_cyl -1.6574977918 0.8560466671
#> 2545       b_cyl -1.6544176941 0.8596342984
#> 2546       b_cyl -1.6513375964 0.8632216583
#> 2547       b_cyl -1.6482574987 0.8668078695
#> 2548       b_cyl -1.6451774009 0.8703919350
#> 2549       b_cyl -1.6420973032 0.8739725951
#> 2550       b_cyl -1.6390172055 0.8775469552
#> 2551       b_cyl -1.6359371078 0.8811142203
#> 2552       b_cyl -1.6328570101 0.8846726912
#> 2553       b_cyl -1.6297769124 0.8882205442
#> 2554       b_cyl -1.6266968147 0.8917558329
#> 2555       b_cyl -1.6236167170 0.8952750574
#> 2556       b_cyl -1.6205366193 0.8987730271
#> 2557       b_cyl -1.6174565216 0.9022499769
#> 2558       b_cyl -1.6143764239 0.9057033093
#> 2559       b_cyl -1.6112963262 0.9091303255
#> 2560       b_cyl -1.6082162285 0.9125282287
#> 2561       b_cyl -1.6051361308 0.9158893054
#> 2562       b_cyl -1.6020560330 0.9192088839
#> 2563       b_cyl -1.5989759353 0.9224880670
#> 2564       b_cyl -1.5958958376 0.9257236195
#> 2565       b_cyl -1.5928157399 0.9289122525
#> 2566       b_cyl -1.5897356422 0.9320506293
#> 2567       b_cyl -1.5866555445 0.9351245295
#> 2568       b_cyl -1.5835754468 0.9381345781
#> 2569       b_cyl -1.5804953491 0.9410816664
#> 2570       b_cyl -1.5774152514 0.9439623490
#> 2571       b_cyl -1.5743351537 0.9467731906
#> 2572       b_cyl -1.5712550560 0.9495107721
#> 2573       b_cyl -1.5681749583 0.9521523692
#> 2574       b_cyl -1.5650948606 0.9547094771
#> 2575       b_cyl -1.5620147628 0.9571810420
#> 2576       b_cyl -1.5589346651 0.9595639178
#> 2577       b_cyl -1.5558545674 0.9618550356
#> 2578       b_cyl -1.5527744697 0.9640490417
#> 2579       b_cyl -1.5496943720 0.9661207893
#> 2580       b_cyl -1.5466142743 0.9680903326
#> 2581       b_cyl -1.5435341766 0.9699551894
#> 2582       b_cyl -1.5404540789 0.9717130083
#> 2583       b_cyl -1.5373739812 0.9733615730
#> 2584       b_cyl -1.5342938835 0.9748901653
#> 2585       b_cyl -1.5312137858 0.9762834424
#> 2586       b_cyl -1.5281336881 0.9775607658
#> 2587       b_cyl -1.5250535904 0.9787207973
#> 2588       b_cyl -1.5219734927 0.9797623703
#> 2589       b_cyl -1.5188933949 0.9806844925
#> 2590       b_cyl -1.5158132972 0.9814709037
#> 2591       b_cyl -1.5127331995 0.9821199354
#> 2592       b_cyl -1.5096531018 0.9826477296
#> 2593       b_cyl -1.5065730041 0.9830543294
#> 2594       b_cyl -1.5034929064 0.9833399643
#> 2595       b_cyl -1.5004128087 0.9835050497
#> 2596       b_cyl -1.4973327110 0.9835289348
#> 2597       b_cyl -1.4942526133 0.9834245110
#> 2598       b_cyl -1.4911725156 0.9832030361
#> 2599       b_cyl -1.4880924179 0.9828659441
#> 2600       b_cyl -1.4850123202 0.9824148378
#> 2601       b_cyl -1.4819322225 0.9818514850
#> 2602       b_cyl -1.4788521247 0.9811531637
#> 2603       b_cyl -1.4757720270 0.9803448800
#> 2604       b_cyl -1.4726919293 0.9794325600
#> 2605       b_cyl -1.4696118316 0.9784187827
#> 2606       b_cyl -1.4665317339 0.9773062450
#> 2607       b_cyl -1.4634516362 0.9760959051
#> 2608       b_cyl -1.4603715385 0.9747714170
#> 2609       b_cyl -1.4572914408 0.9733591927
#> 2610       b_cyl -1.4542113431 0.9718624243
#> 2611       b_cyl -1.4511312454 0.9702843540
#> 2612       b_cyl -1.4480511477 0.9686282664
#> 2613       b_cyl -1.4449710500 0.9668924540
#> 2614       b_cyl -1.4418909523 0.9650734696
#> 2615       b_cyl -1.4388108545 0.9631888535
#> 2616       b_cyl -1.4357307568 0.9612419145
#> 2617       b_cyl -1.4326506591 0.9592359251
#> 2618       b_cyl -1.4295705614 0.9571741142
#> 2619       b_cyl -1.4264904637 0.9550537168
#> 2620       b_cyl -1.4234103660 0.9528786402
#> 2621       b_cyl -1.4203302683 0.9506590220
#> 2622       b_cyl -1.4172501706 0.9483976385
#> 2623       b_cyl -1.4141700729 0.9460971533
#> 2624       b_cyl -1.4110899752 0.9437601115
#> 2625       b_cyl -1.4080098775 0.9413835421
#> 2626       b_cyl -1.4049297798 0.9389735908
#> 2627       b_cyl -1.4018496821 0.9365350909
#> 2628       b_cyl -1.3987695844 0.9340697832
#> 2629       b_cyl -1.3956894866 0.9315792510
#> 2630       b_cyl -1.3926093889 0.9290649174
#> 2631       b_cyl -1.3895292912 0.9265232677
#> 2632       b_cyl -1.3864491935 0.9239598766
#> 2633       b_cyl -1.3833690958 0.9213761967
#> 2634       b_cyl -1.3802889981 0.9187727308
#> 2635       b_cyl -1.3772089004 0.9161498249
#> 2636       b_cyl -1.3741288027 0.9135073554
#> 2637       b_cyl -1.3710487050 0.9108408160
#> 2638       b_cyl -1.3679686073 0.9081546247
#> 2639       b_cyl -1.3648885096 0.9054483297
#> 2640       b_cyl -1.3618084119 0.9027213635
#> 2641       b_cyl -1.3587283142 0.8999730491
#> 2642       b_cyl -1.3556482164 0.8972010064
#> 2643       b_cyl -1.3525681187 0.8944009174
#> 2644       b_cyl -1.3494880210 0.8915760435
#> 2645       b_cyl -1.3464079233 0.8887252712
#> 2646       b_cyl -1.3433278256 0.8858474475
#> 2647       b_cyl -1.3402477279 0.8829413882
#> 2648       b_cyl -1.3371676302 0.8800021321
#> 2649       b_cyl -1.3340875325 0.8770271173
#> 2650       b_cyl -1.3310074348 0.8740193984
#> 2651       b_cyl -1.3279273371 0.8709778283
#> 2652       b_cyl -1.3248472394 0.8679013030
#> 2653       b_cyl -1.3217671417 0.8647887689
#> 2654       b_cyl -1.3186870440 0.8616326398
#> 2655       b_cyl -1.3156069463 0.8584346542
#> 2656       b_cyl -1.3125268485 0.8551975055
#> 2657       b_cyl -1.3094467508 0.8519205952
#> 2658       b_cyl -1.3063666531 0.8486034287
#> 2659       b_cyl -1.3032865554 0.8452456187
#> 2660       b_cyl -1.3002064577 0.8418377264
#> 2661       b_cyl -1.2971263600 0.8383872440
#> 2662       b_cyl -1.2940462623 0.8348959460
#> 2663       b_cyl -1.2909661646 0.8313641194
#> 2664       b_cyl -1.2878860669 0.8277921734
#> 2665       b_cyl -1.2848059692 0.8241801576
#> 2666       b_cyl -1.2817258715 0.8205198730
#> 2667       b_cyl -1.2786457738 0.8168221896
#> 2668       b_cyl -1.2755656761 0.8130881690
#> 2669       b_cyl -1.2724855783 0.8093189728
#> 2670       b_cyl -1.2694054806 0.8055158584
#> 2671       b_cyl -1.2663253829 0.8016782186
#> 2672       b_cyl -1.2632452852 0.7978041079
#> 2673       b_cyl -1.2601651875 0.7939015884
#> 2674       b_cyl -1.2570850898 0.7899723276
#> 2675       b_cyl -1.2540049921 0.7860180369
#> 2676       b_cyl -1.2509248944 0.7820404651
#> 2677       b_cyl -1.2478447967 0.7780392138
#> 2678       b_cyl -1.2447646990 0.7740164422
#> 2679       b_cyl -1.2416846013 0.7699770726
#> 2680       b_cyl -1.2386045036 0.7659228948
#> 2681       b_cyl -1.2355244059 0.7618556755
#> 2682       b_cyl -1.2324443082 0.7577771522
#> 2683       b_cyl -1.2293642104 0.7536878428
#> 2684       b_cyl -1.2262841127 0.7495908067
#> 2685       b_cyl -1.2232040150 0.7454884192
#> 2686       b_cyl -1.2201239173 0.7413821049
#> 2687       b_cyl -1.2170438196 0.7372732115
#> 2688       b_cyl -1.2139637219 0.7331630061
#> 2689       b_cyl -1.2108836242 0.7290530053
#> 2690       b_cyl -1.2078035265 0.7249445884
#> 2691       b_cyl -1.2047234288 0.7208385833
#> 2692       b_cyl -1.2016433311 0.7167357245
#> 2693       b_cyl -1.1985632334 0.7126366457
#> 2694       b_cyl -1.1954831357 0.7085419201
#> 2695       b_cyl -1.1924030380 0.7044532402
#> 2696       b_cyl -1.1893229402 0.7003696693
#> 2697       b_cyl -1.1862428425 0.6962912719
#> 2698       b_cyl -1.1831627448 0.6922180181
#> 2699       b_cyl -1.1800826471 0.6881497863
#> 2700       b_cyl -1.1770025494 0.6840866253
#> 2701       b_cyl -1.1739224517 0.6800286417
#> 2702       b_cyl -1.1708423540 0.6759743661
#> 2703       b_cyl -1.1677622563 0.6719232328
#> 2704       b_cyl -1.1646821586 0.6678746160
#> 2705       b_cyl -1.1616020609 0.6638278334
#> 2706       b_cyl -1.1585219632 0.6597821376
#> 2707       b_cyl -1.1554418655 0.6557363069
#> 2708       b_cyl -1.1523617678 0.6516893310
#> 2709       b_cyl -1.1492816700 0.6476403300
#> 2710       b_cyl -1.1462015723 0.6435884119
#> 2711       b_cyl -1.1431214746 0.6395326769
#> 2712       b_cyl -1.1400413769 0.6354712192
#> 2713       b_cyl -1.1369612792 0.6314030432
#> 2714       b_cyl -1.1338811815 0.6273277879
#> 2715       b_cyl -1.1308010838 0.6232446374
#> 2716       b_cyl -1.1277209861 0.6191528113
#> 2717       b_cyl -1.1246408884 0.6150515681
#> 2718       b_cyl -1.1215607907 0.6109378151
#> 2719       b_cyl -1.1184806930 0.6068124525
#> 2720       b_cyl -1.1154005953 0.6026754746
#> 2721       b_cyl -1.1123204976 0.5985264596
#> 2722       b_cyl -1.1092403999 0.5943650551
#> 2723       b_cyl -1.1061603021 0.5901909185
#> 2724       b_cyl -1.1030802044 0.5860005632
#> 2725       b_cyl -1.1000001067 0.5817972645
#> 2726       b_cyl -1.0969200090 0.5775811092
#> 2727       b_cyl -1.0938399113 0.5733522667
#> 2728       b_cyl -1.0907598136 0.5691109888
#> 2729       b_cyl -1.0876797159 0.5648569636
#> 2730       b_cyl -1.0845996182 0.5605891574
#> 2731       b_cyl -1.0815195205 0.5563106911
#> 2732       b_cyl -1.0784394228 0.5520222725
#> 2733       b_cyl -1.0753593251 0.5477246839
#> 2734       b_cyl -1.0722792274 0.5434187796
#> 2735       b_cyl -1.0691991297 0.5391048525
#> 2736       b_cyl -1.0661190319 0.5347841965
#> 2737       b_cyl -1.0630389342 0.5304590777
#> 2738       b_cyl -1.0599588365 0.5261306924
#> 2739       b_cyl -1.0568787388 0.5218002822
#> 2740       b_cyl -1.0537986411 0.5174691304
#> 2741       b_cyl -1.0507185434 0.5131389986
#> 2742       b_cyl -1.0476384457 0.5088118908
#> 2743       b_cyl -1.0445583480 0.5044891231
#> 2744       b_cyl -1.0414782503 0.5001721094
#> 2745       b_cyl -1.0383981526 0.4958622673
#> 2746       b_cyl -1.0353180549 0.4915610142
#> 2747       b_cyl -1.0322379572 0.4872723649
#> 2748       b_cyl -1.0291578595 0.4829966079
#> 2749       b_cyl -1.0260777618 0.4787345496
#> 2750       b_cyl -1.0229976640 0.4744874900
#> 2751       b_cyl -1.0199175663 0.4702566905
#> 2752       b_cyl -1.0168374686 0.4660433890
#> 2753       b_cyl -1.0137573709 0.4618541049
#> 2754       b_cyl -1.0106772732 0.4576852833
#> 2755       b_cyl -1.0075971755 0.4535378839
#> 2756       b_cyl -1.0045170778 0.4494127998
#> 2757       b_cyl -1.0014369801 0.4453108555
#> 2758       b_cyl -0.9983568824 0.4412341137
#> 2759       b_cyl -0.9952767847 0.4371873779
#> 2760       b_cyl -0.9921966870 0.4331660955
#> 2761       b_cyl -0.9891165893 0.4291706676
#> 2762       b_cyl -0.9860364916 0.4252014184
#> 2763       b_cyl -0.9829563938 0.4212585951
#> 2764       b_cyl -0.9798762961 0.4173451568
#> 2765       b_cyl -0.9767961984 0.4134625951
#> 2766       b_cyl -0.9737161007 0.4096066031
#> 2767       b_cyl -0.9706360030 0.4057770211
#> 2768       b_cyl -0.9675559053 0.4019736262
#> 2769       b_cyl -0.9644758076 0.3981961352
#> 2770       b_cyl -0.9613957099 0.3944480988
#> 2771       b_cyl -0.9583156122 0.3907275932
#> 2772       b_cyl -0.9552355145 0.3870313951
#> 2773       b_cyl -0.9521554168 0.3833589617
#> 2774       b_cyl -0.9490753191 0.3797097206
#> 2775       b_cyl -0.9459952214 0.3760830742
#> 2776       b_cyl -0.9429151236 0.3724827604
#> 2777       b_cyl -0.9398350259 0.3689045180
#> 2778       b_cyl -0.9367549282 0.3653465132
#> 2779       b_cyl -0.9336748305 0.3618081125
#> 2780       b_cyl -0.9305947328 0.3582886940
#> 2781       b_cyl -0.9275146351 0.3547876508
#> 2782       b_cyl -0.9244345374 0.3513087878
#> 2783       b_cyl -0.9213544397 0.3478468637
#> 2784       b_cyl -0.9182743420 0.3444013601
#> 2785       b_cyl -0.9151942443 0.3409718519
#> 2786       b_cyl -0.9121141466 0.3375579586
#> 2787       b_cyl -0.9090340489 0.3341600776
#> 2788       b_cyl -0.9059539512 0.3307803205
#> 2789       b_cyl -0.9028738535 0.3274152828
#> 2790       b_cyl -0.8997937557 0.3240648853
#> 2791       b_cyl -0.8967136580 0.3207291069
#> 2792       b_cyl -0.8936335603 0.3174079849
#> 2793       b_cyl -0.8905534626 0.3141031323
#> 2794       b_cyl -0.8874733649 0.3108157698
#> 2795       b_cyl -0.8843932672 0.3075438056
#> 2796       b_cyl -0.8813131695 0.3042875975
#> 2797       b_cyl -0.8782330718 0.3010475540
#> 2798       b_cyl -0.8751529741 0.2978241325
#> 2799       b_cyl -0.8720728764 0.2946205899
#> 2800       b_cyl -0.8689927787 0.2914370728
#> 2801       b_cyl -0.8659126810 0.2882723210
#> 2802       b_cyl -0.8628325833 0.2851270051
#> 2803       b_cyl -0.8597524855 0.2820018197
#> 2804       b_cyl -0.8566723878 0.2788974808
#> 2805       b_cyl -0.8535922901 0.2758193848
#> 2806       b_cyl -0.8505121924 0.2727654308
#> 2807       b_cyl -0.8474320947 0.2697350956
#> 2808       b_cyl -0.8443519970 0.2667291246
#> 2809       b_cyl -0.8412718993 0.2637482536
#> 2810       b_cyl -0.8381918016 0.2607932054
#> 2811       b_cyl -0.8351117039 0.2578717702
#> 2812       b_cyl -0.8320316062 0.2549781646
#> 2813       b_cyl -0.8289515085 0.2521128142
#> 2814       b_cyl -0.8258714108 0.2492762881
#> 2815       b_cyl -0.8227913131 0.2464691174
#> 2816       b_cyl -0.8197112154 0.2436931667
#> 2817       b_cyl -0.8166311176 0.2409542877
#> 2818       b_cyl -0.8135510199 0.2382462970
#> 2819       b_cyl -0.8104709222 0.2355694686
#> 2820       b_cyl -0.8073908245 0.2329240266
#> 2821       b_cyl -0.8043107268 0.2303101439
#> 2822       b_cyl -0.8012306291 0.2277310187
#> 2823       b_cyl -0.7981505314 0.2251888920
#> 2824       b_cyl -0.7950704337 0.2226784411
#> 2825       b_cyl -0.7919903360 0.2201995561
#> 2826       b_cyl -0.7889102383 0.2177520807
#> 2827       b_cyl -0.7858301406 0.2153358132
#> 2828       b_cyl -0.7827500429 0.2129550391
#> 2829       b_cyl -0.7796699452 0.2106082061
#> 2830       b_cyl -0.7765898474 0.2082914002
#> 2831       b_cyl -0.7735097497 0.2060042047
#> 2832       b_cyl -0.7704296520 0.2037461736
#> 2833       b_cyl -0.7673495543 0.2015168336
#> 2834       b_cyl -0.7642694566 0.1993211655
#> 2835       b_cyl -0.7611893589 0.1971545203
#> 2836       b_cyl -0.7581092612 0.1950145876
#> 2837       b_cyl -0.7550291635 0.1929007968
#> 2838       b_cyl -0.7519490658 0.1908125696
#> 2839       b_cyl -0.7488689681 0.1887493214
#> 2840       b_cyl -0.7457888704 0.1867163684
#> 2841       b_cyl -0.7427087727 0.1847070572
#> 2842       b_cyl -0.7396286750 0.1827205537
#> 2843       b_cyl -0.7365485773 0.1807562861
#> 2844       b_cyl -0.7334684795 0.1788136914
#> 2845       b_cyl -0.7303883818 0.1768930561
#> 2846       b_cyl -0.7273082841 0.1749972979
#> 2847       b_cyl -0.7242281864 0.1731212324
#> 2848       b_cyl -0.7211480887 0.1712643645
#> 2849       b_cyl -0.7180679910 0.1694262132
#> 2850       b_cyl -0.7149878933 0.1676063114
#> 2851       b_cyl -0.7119077956 0.1658058043
#> 2852       b_cyl -0.7088276979 0.1640253736
#> 2853       b_cyl -0.7057476002 0.1622616023
#> 2854       b_cyl -0.7026675025 0.1605140983
#> 2855       b_cyl -0.6995874048 0.1587824809
#> 2856       b_cyl -0.6965073071 0.1570663797
#> 2857       b_cyl -0.6934272093 0.1553675523
#> 2858       b_cyl -0.6903471116 0.1536850676
#> 2859       b_cyl -0.6872670139 0.1520168092
#> 2860       b_cyl -0.6841869162 0.1503624451
#> 2861       b_cyl -0.6811068185 0.1487216467
#> 2862       b_cyl -0.6780267208 0.1470940878
#> 2863       b_cyl -0.6749466231 0.1454818806
#> 2864       b_cyl -0.6718665254 0.1438828804
#> 2865       b_cyl -0.6687864277 0.1422959102
#> 2866       b_cyl -0.6657063300 0.1407206399
#> 2867       b_cyl -0.6626262323 0.1391567366
#> 2868       b_cyl -0.6595461346 0.1376038645
#> 2869       b_cyl -0.6564660369 0.1360641965
#> 2870       b_cyl -0.6533859391 0.1345347800
#> 2871       b_cyl -0.6503058414 0.1330151121
#> 2872       b_cyl -0.6472257437 0.1315048400
#> 2873       b_cyl -0.6441456460 0.1300036091
#> 2874       b_cyl -0.6410655483 0.1285113697
#> 2875       b_cyl -0.6379854506 0.1270291604
#> 2876       b_cyl -0.6349053529 0.1255546741
#> 2877       b_cyl -0.6318252552 0.1240875627
#> 2878       b_cyl -0.6287451575 0.1226274835
#> 2879       b_cyl -0.6256650598 0.1211741004
#> 2880       b_cyl -0.6225849621 0.1197276118
#> 2881       b_cyl -0.6195048644 0.1182880568
#> 2882       b_cyl -0.6164247667 0.1168540489
#> 2883       b_cyl -0.6133446690 0.1154253170
#> 2884       b_cyl -0.6102645712 0.1140016068
#> 2885       b_cyl -0.6071844735 0.1125826822
#> 2886       b_cyl -0.6041043758 0.1111689314
#> 2887       b_cyl -0.6010242781 0.1097599981
#> 2888       b_cyl -0.5979441804 0.1083551953
#> 2889       b_cyl -0.5948640827 0.1069544143
#> 2890       b_cyl -0.5917839850 0.1055575729
#> 2891       b_cyl -0.5887038873 0.1041646155
#> 2892       b_cyl -0.5856237896 0.1027762662
#> 2893       b_cyl -0.5825436919 0.1013920903
#> 2894       b_cyl -0.5794635942 0.1000118931
#> 2895       b_cyl -0.5763834965 0.0986357792
#> 2896       b_cyl -0.5733033988 0.0972638814
#> 2897       b_cyl -0.5702233010 0.0958963602
#> 2898       b_cyl -0.5671432033 0.0945346212
#> 2899       b_cyl -0.5640631056 0.0931779462
#> 2900       b_cyl -0.5609830079 0.0918265306
#> 2901       b_cyl -0.5579029102 0.0904806767
#> 2902       b_cyl -0.5548228125 0.0891407073
#> 2903       b_cyl -0.5517427148 0.0878071922
#> 2904       b_cyl -0.5486626171 0.0864819721
#> 2905       b_cyl -0.5455825194 0.0851640147
#> 2906       b_cyl -0.5425024217 0.0838537294
#> 2907       b_cyl -0.5394223240 0.0825515340
#> 2908       b_cyl -0.5363422263 0.0812578530
#> 2909       b_cyl -0.5332621286 0.0799739346
#> 2910       b_cyl -0.5301820309 0.0787012982
#> 2911       b_cyl -0.5271019331 0.0774387755
#> 2912       b_cyl -0.5240218354 0.0761867892
#> 2913       b_cyl -0.5209417377 0.0749457541
#> 2914       b_cyl -0.5178616400 0.0737160760
#> 2915       b_cyl -0.5147815423 0.0724998419
#> 2916       b_cyl -0.5117014446 0.0712974810
#> 2917       b_cyl -0.5086213469 0.0701078477
#> 2918       b_cyl -0.5055412492 0.0689312636
#> 2919       b_cyl -0.5024611515 0.0677680307
#> 2920       b_cyl -0.4993810538 0.0666184304
#> 2921       b_cyl -0.4963009561 0.0654854152
#> 2922       b_cyl -0.4932208584 0.0643676925
#> 2923       b_cyl -0.4901407607 0.0632644066
#> 2924       b_cyl -0.4870606629 0.0621757081
#> 2925       b_cyl -0.4839805652 0.0611017238
#> 2926       b_cyl -0.4809004675 0.0600425561
#> 2927       b_cyl -0.4778203698 0.0590018835
#> 2928       b_cyl -0.4747402721 0.0579764869
#> 2929       b_cyl -0.4716601744 0.0569660321
#> 2930       b_cyl -0.4685800767 0.0559704928
#> 2931       b_cyl -0.4654999790 0.0549898227
#> 2932       b_cyl -0.4624198813 0.0540243921
#> 2933       b_cyl -0.4593397836 0.0530770532
#> 2934       b_cyl -0.4562596859 0.0521442274
#> 2935       b_cyl -0.4531795882 0.0512257745
#> 2936       b_cyl -0.4500994905 0.0503215426
#> 2937       b_cyl -0.4470193928 0.0494313689
#> 2938       b_cyl -0.4439392950 0.0485561914
#> 2939       b_cyl -0.4408591973 0.0476970975
#> 2940       b_cyl -0.4377790996 0.0468513778
#> 2941       b_cyl -0.4346990019 0.0460188361
#> 2942       b_cyl -0.4316189042 0.0451992752
#> 2943       b_cyl -0.4285388065 0.0443924975
#> 2944       b_cyl -0.4254587088 0.0435999469
#> 2945       b_cyl -0.4223786111 0.0428212830
#> 2946       b_cyl -0.4192985134 0.0420546981
#> 2947       b_cyl -0.4162184157 0.0413000175
#> 2948       b_cyl -0.4131383180 0.0405570739
#> 2949       b_cyl -0.4100582203 0.0398257078
#> 2950       b_cyl -0.4069781226 0.0391078450
#> 2951       b_cyl -0.4038980248 0.0384020670
#> 2952       b_cyl -0.4008179271 0.0377073729
#> 2953       b_cyl -0.3977378294 0.0370236582
#> 2954       b_cyl -0.3946577317 0.0363508285
#> 2955       b_cyl -0.3915776340 0.0356888003
#> 2956       b_cyl -0.3884975363 0.0350400229
#> 2957       b_cyl -0.3854174386 0.0344021619
#> 2958       b_cyl -0.3823373409 0.0337749029
#> 2959       b_cyl -0.3792572432 0.0331582180
#> 2960       b_cyl -0.3761771455 0.0325520875
#> 2961       b_cyl -0.3730970478 0.0319567731
#> 2962       b_cyl -0.3700169501 0.0313745003
#> 2963       b_cyl -0.3669368524 0.0308027818
#> 2964       b_cyl -0.3638567546 0.0302416335
#> 2965       b_cyl -0.3607766569 0.0296910746
#> 2966       b_cyl -0.3576965592 0.0291511272
#> 2967       b_cyl -0.3546164615 0.0286226457
#> 2968       b_cyl -0.3515363638 0.0281068148
#> 2969       b_cyl -0.3484562661 0.0276016885
#> 2970       b_cyl -0.3453761684 0.0271072890
#> 2971       b_cyl -0.3422960707 0.0266236354
#> 2972       b_cyl -0.3392159730 0.0261507434
#> 2973       b_cyl -0.3361358753 0.0256900209
#> 2974       b_cyl -0.3330557776 0.0252415120
#> 2975       b_cyl -0.3299756799 0.0248037698
#> 2976       b_cyl -0.3268955822 0.0243767769
#> 2977       b_cyl -0.3238154845 0.0239605082
#> 2978       b_cyl -0.3207353867 0.0235549307
#> 2979       b_cyl -0.3176552890 0.0231619174
#> 2980       b_cyl -0.3145751913 0.0227803204
#> 2981       b_cyl -0.3114950936 0.0224091972
#> 2982       b_cyl -0.3084149959 0.0220484636
#> 2983       b_cyl -0.3053348982 0.0216980257
#> 2984       b_cyl -0.3022548005 0.0213577803
#> 2985       b_cyl -0.2991747028 0.0210299143
#> 2986       b_cyl -0.2960946051 0.0207122019
#> 2987       b_cyl -0.2930145074 0.0204041995
#> 2988       b_cyl -0.2899344097 0.0201057538
#> 2989       b_cyl -0.2868543120 0.0198167034
#> 2990       b_cyl -0.2837742143 0.0195370778
#> 2991       b_cyl -0.2806941165 0.0192685920
#> 2992       b_cyl -0.2776140188 0.0190088322
#> 2993       b_cyl -0.2745339211 0.0187576010
#> 2994       b_cyl -0.2714538234 0.0185146964
#> 2995       b_cyl -0.2683737257 0.0182799123
#> 2996       b_cyl -0.2652936280 0.0180536002
#> 2997       b_cyl -0.2622135303 0.0178363223
#> 2998       b_cyl -0.2591334326 0.0176263687
#> 2999       b_cyl -0.2560533349 0.0174235201
#> 3000       b_cyl -0.2529732372 0.0172275570
#> 3001       b_cyl -0.2498931395 0.0170382596
#> 3002       b_cyl -0.2468130418 0.0168561770
#> 3003       b_cyl -0.2437329441 0.0166810471
#> 3004       b_cyl -0.2406528464 0.0165117759
#> 3005       b_cyl -0.2375727486 0.0163481512
#> 3006       b_cyl -0.2344926509 0.0161899630
#> 3007       b_cyl -0.2314125532 0.0160370042
#> 3008       b_cyl -0.2283324555 0.0158899062
#> 3009       b_cyl -0.2252523578 0.0157479178
#> 3010       b_cyl -0.2221722601 0.0156104211
#> 3011       b_cyl -0.2190921624 0.0154772260
#> 3012       b_cyl -0.2160120647 0.0153481459
#> 3013       b_cyl -0.2129319670 0.0152229969
#> 3014       b_cyl -0.2098518693 0.0151023917
#> 3015       b_cyl -0.2067717716 0.0149853609
#> 3016       b_cyl -0.2036916739 0.0148716089
#> 3017       b_cyl -0.2006115762 0.0147609661
#> 3018       b_cyl -0.1975314784 0.0146532648
#> 3019       b_cyl -0.1944513807 0.0145483850
#> 3020       b_cyl -0.1913712830 0.0144466763
#> 3021       b_cyl -0.1882911853 0.0143472972
#> 3022       b_cyl -0.1852110876 0.0142500838
#> 3023       b_cyl -0.1821309899 0.0141548722
#> 3024       b_cyl -0.1790508922 0.0140614975
#> 3025       b_cyl -0.1759707945 0.0139698943
#> 3026       b_cyl -0.1728906968 0.0138799943
#> 3027       b_cyl -0.1698105991 0.0137913071
#> 3028       b_cyl -0.1667305014 0.0137036596
#> 3029       b_cyl -0.1636504037 0.0136168764
#> 3030       b_cyl -0.1605703060 0.0135307800
#> 3031       b_cyl -0.1574902082 0.0134452180
#> 3032       b_cyl -0.1544101105 0.0133599144
#> 3033       b_cyl -0.1513300128 0.0132746136
#> 3034       b_cyl -0.1482499151 0.0131891251
#> 3035       b_cyl -0.1451698174 0.0131032564
#> 3036       b_cyl -0.1420897197 0.0130168134
#> 3037       b_cyl -0.1390096220 0.0129294119
#> 3038       b_cyl -0.1359295243 0.0128408291
#> 3039       b_cyl -0.1328494266 0.0127509398
#> 3040       b_cyl -0.1297693289 0.0126595467
#> 3041       b_cyl -0.1266892312 0.0125664534
#> 3042       b_cyl -0.1236091335 0.0124714648
#> 3043       b_cyl -0.1205290358 0.0123738463
#> 3044       b_cyl -0.1174489381 0.0122737384
#> 3045       b_cyl -0.1143688403 0.0121710412
#> 3046       b_cyl -0.1112887426 0.0120655799
#> 3047       b_cyl -0.1082086449 0.0119571854
#> 3048       b_cyl -0.1051285472 0.0118456473
#> 3049       b_cyl -0.1020484495 0.0117299842
#> 3050       b_cyl -0.0989683518 0.0116108328
#> 3051       b_cyl -0.0958882541 0.0114880700
#> 3052       b_cyl -0.0928081564 0.0113615831
#> 3053       b_cyl -0.0897280587 0.0112312702
#> 3054       b_cyl -0.0866479610 0.0110967749
#> 3055       b_cyl -0.0835678633 0.0109574724
#> 3056       b_cyl -0.0804877656 0.0108140908
#> 3057       b_cyl -0.0774076679 0.0106666004
#> 3058       b_cyl -0.0743275701 0.0105149859
#> 3059       b_cyl -0.0712474724 0.0103592461
#> 3060       b_cyl -0.0681673747 0.0101989164
#> 3061       b_cyl -0.0650872770 0.0100339496
#> 3062       b_cyl -0.0620071793 0.0098650087
#> 3063       b_cyl -0.0589270816 0.0096921771
#> 3064       b_cyl -0.0558469839 0.0095155528
#> 3065       b_cyl -0.0527668862 0.0093352484
#> 3066       b_cyl -0.0496867885 0.0091508290
#> 3067       b_cyl -0.0466066908 0.0089627924
#> 3068       b_cyl -0.0435265931 0.0087716427
#> 3069       b_cyl -0.0404464954 0.0085775685
#> 3070       b_cyl -0.0373663977 0.0083807702
#> 3071       b_cyl -0.0342863000 0.0081814595
#> 3072       b_cyl -0.0312062022 0.0079794398
# }
```
