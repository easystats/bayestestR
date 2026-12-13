# Using bayestestR with Non-Bayesian Draws

The functions of *bayestestR* describe a distribution of numeric draws.
They do not check where the draws come from. This vignette applies them
to bootstrap draws and to simulated draws. No Stan model is needed.

## Draws from a bootstrap

[`parameters::bootstrap_model()`](https://easystats.github.io/parameters/reference/bootstrap_model.html)
refits a model to resampled data. It returns one row per resample and
one column per parameter.

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`bayestestR`](https://easystats.github.io/bayestestR/)`)`\
\
`model`` ``<-`` `[`lm`](https://rdrr.io/r/stats/lm.html)`(``mpg`` ``~`` ``wt`` ``+`` ``hp``, data ``=`` ``mtcars``)`\
`draws`` ``<-`` ``parameters``::`[`bootstrap_model`](https://easystats.github.io/parameters/reference/bootstrap_model.html)`(``model``, iterations ``=`` ``500``, verbose ``=`` ``FALSE``)`\
[`head`](https://rdrr.io/r/utils/head.html)`(``draws``, ``3``)`

    >   (Intercept)   wt     hp
    > 1          40 -4.7 -0.033
    > 2          39 -4.6 -0.030
    > 3          38 -3.4 -0.045

## Intervals and point estimates

[`eti()`](https://easystats.github.io/bayestestR/reference/eti.md)
returns percentile intervals of the draws.
[`hdi()`](https://easystats.github.io/bayestestR/reference/hdi.md)
returns the narrowest interval that contains the requested share of the
draws.

\
[`eti`](https://easystats.github.io/bayestestR/reference/eti.md)`(``draws``, ci ``=`` ``0.95``)`

    > Equal-Tailed Interval
    > 
    > Parameter   |        95% ETI
    > ----------------------------
    > (Intercept) | [32.77, 41.23]
    > wt          | [-5.33, -2.58]
    > hp          | [-0.05, -0.02]

\
[`hdi`](https://easystats.github.io/bayestestR/reference/hdi.md)`(``draws``, ci ``=`` ``0.95``)`

    > Highest Density Interval
    > 
    > Parameter   |        95% HDI
    > ----------------------------
    > (Intercept) | [32.97, 41.33]
    > wt          | [-5.36, -2.63]
    > hp          | [-0.05, -0.02]

[`describe_posterior()`](https://easystats.github.io/bayestestR/reference/describe_posterior.md)
combines point estimates, intervals and indices.

\
[`describe_posterior`](https://easystats.github.io/bayestestR/reference/describe_posterior.md)`(`\
`  ``draws``,`\
`  centrality ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"median"``, ``"mean"``, ``"map"``)``,`\
`  ci ``=`` ``0.95``,`\
`  ci_method ``=`` ``"eti"``,`\
`  test ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"p_direction"``, ``"equivalence_test"``)``,`\
`  rope_range ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``-``0.5``, ``0.5``)`\
`)`

    > Summary of Posterior Distribution
    > 
    > Parameter   | Median |  Mean |   MAP |         95% CI |   pd |          ROPE
    > ----------------------------------------------------------------------------
    > (Intercept) |  37.40 | 37.23 | 37.71 | [32.77, 41.23] | 100% | [-0.50, 0.50]
    > wt          |  -3.81 | -3.85 | -3.65 | [-5.33, -2.58] | 100% | [-0.50, 0.50]
    > hp          |  -0.03 | -0.03 | -0.03 | [-0.05, -0.02] | 100% | [-0.50, 0.50]
    > 
    > Parameter   | % in ROPE | Equivalence (ROPE)
    > --------------------------------------------
    > (Intercept) |        0% |           Rejected
    > wt          |        0% |           Rejected
    > hp          |      100% |           Accepted

## Equivalence test

[`equivalence_test()`](https://easystats.github.io/bayestestR/reference/equivalence_test.md)
compares the interval to a region of practical equivalence (ROPE). The
ROPE is a range of effects that you consider negligible. It applies on
the scale of each parameter.

\
[`equivalence_test`](https://easystats.github.io/bayestestR/reference/equivalence_test.md)`(``draws``, range ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``-``0.5``, ``0.5``)``, ci ``=`` ``0.95``)`

    > # Test for Practical Equivalence
    > 
    >   ROPE: [-0.50 0.50]
    > 
    > Parameter   |       H0 | inside ROPE |        95% ETI
    > -----------------------------------------------------
    > (Intercept) | Rejected |      0.00 % | [32.77, 41.23]
    > wt          | Rejected |      0.00 % | [-5.33, -2.58]
    > hp          | Accepted |    100.00 % | [-0.05, -0.02]

## Simulated draws

Any numeric vector or data frame works as input. The next example uses
draws from a normal distribution.

\
`x`` ``<-`` `[`rnorm`](https://rdrr.io/r/stats/Normal.html)`(``2000``, mean ``=`` ``1``, sd ``=`` ``2``)`\
[`hdi`](https://easystats.github.io/bayestestR/reference/hdi.md)`(``x``, ci ``=`` ``0.9``)`

    > 90% HDI: [-2.16, 4.54]

\
[`p_direction`](https://easystats.github.io/bayestestR/reference/p_direction.md)`(``x``)`

    > Probability of Direction
    > 
    > Parameter |     pd
    > ------------------
    > Posterior | 68.70%

## Interpretation

Bootstrap draws describe the sampling variability of an estimate. They
do not contain a prior, so they are no posterior distribution. The
intervals are confidence intervals of the bootstrap distribution. The
probability of direction is the share of bootstrap draws with the sign
of the median. Prior-based indices, such as Bayes factors, require a
prior and a likelihood. They have no meaning for bootstrap draws.
