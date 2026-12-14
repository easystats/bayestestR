# Posterior-based Wald-type Statistic

Computes the posterior-based Wald-type statistic (PWS) of Liu et al.
(2022) to test a point null value of one or several parameters.

## Usage

``` r
p_wald(x, ...)

# S3 method for class 'numeric'
p_wald(x, null = 0, ...)

# S3 method for class 'data.frame'
p_wald(x, null = 0, joint = FALSE, ...)

# S3 method for class 'stanreg'
p_wald(
  x,
  null = 0,
  joint = FALSE,
  effects = "fixed",
  component = "location",
  parameters = NULL,
  ...
)

# S3 method for class 'brmsfit'
p_wald(
  x,
  null = 0,
  joint = FALSE,
  effects = "fixed",
  component = "conditional",
  parameters = NULL,
  ...
)
```

## Arguments

- x:

  Vector of posterior draws, a data frame of posterior draws (one column
  per parameter), or a Bayesian model (`stanreg` or `brmsfit`).

- ...:

  Currently not used.

- null:

  The null value(s) to test. A single value is recycled for all
  parameters. Otherwise, one value per parameter.

- joint:

  Logical. If `FALSE` (default), each parameter is tested separately. If
  `TRUE`, one joint test of all parameters is returned.

- effects, component, parameters:

  Passed to
  [`insight::get_parameters()`](https://easystats.github.io/insight/reference/get_parameters.html)
  for Bayesian models.

## Value

A data frame with the columns `Parameter`, `Statistic` (PWS), `df` and
`p`.

## Details

For `p` parameters with posterior mean \\(\bar{\theta}\\) and posterior
covariance matrix \\(V\\), the statistic is the posterior expectation of
the quadratic form \\((\theta - \theta_0)' V^{-1} (\theta -
\theta_0)\\). It equals \\(p + (\bar{\theta} - \theta_0)' V^{-1}
(\bar{\theta} - \theta_0)\\), and it is computed from the posterior
draws. Under the null hypothesis, \\(PWS - p\\) follows asymptotically a
\\(\chi^2\\) distribution with `p` degrees of freedom. The p-value is
the upper tail probability of this distribution at \\(PWS - p\\). The
test is a frequentist-style test based on the posterior. It does not
depend on the prior width in the way Bayes factors do, and it is defined
for improper priors. The asymptotic result requires a large sample, and
the posterior should be close to normal.

## References

Liu, X., Li, Y., Yu, J., & Zeng, T. (2022). Posterior-based Wald-type
statistics for hypothesis testing. Journal of Econometrics, 230(1),
83-113.
[doi:10.1016/j.jeconom.2021.07.008](https://doi.org/10.1016/j.jeconom.2021.07.008)

## Examples

``` r
set.seed(123)
x <- rnorm(1000, mean = 1, sd = 0.5)
p_wald(x)
#>   Parameter Statistic df          p
#> 1 Posterior  5.137275  1 0.04194864
p_wald(x, null = 1)
#>   Parameter Statistic df         p
#> 1 Posterior  1.000265  1 0.9870181

df <- data.frame(a = rnorm(1000, 1), b = rnorm(1000, 0))
p_wald(df)
#>   Parameter Statistic df         p
#> 1         a  2.067076  1 0.3016069
#> 2         b  1.000423  1 0.9835905
p_wald(df, joint = TRUE)
#>   Parameter Statistic df         p
#> 1     Joint  3.069376  2 0.5858521
```
