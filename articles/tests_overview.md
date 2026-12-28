# Overview of Indices and Tests by Hypothesis

The package offers many indices and tests of an effect. Each one answers
a different question. This vignette groups them by the hypothesis they
address and names the argument that defines that hypothesis. The
comparison of the indices is in the [indices of existence and
significance](https://easystats.github.io/bayestestR/articles/indicesExistenceComparison.md)
vignette. Recommendations for reporting are in the
[guidelines](https://easystats.github.io/bayestestR/articles/guidelines.md).
The [Bayes
factors](https://easystats.github.io/bayestestR/articles/bayes_factors.md),
[ROPE](https://easystats.github.io/bayestestR/articles/region_of_practical_equivalence.md)
and [probability of
direction](https://easystats.github.io/bayestestR/articles/probability_of_direction.md)
vignettes describe single indices in detail.

All examples use simulated draws, so no model needs to be fitted.

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`bayestestR`](https://easystats.github.io/bayestestR/)`)`\
\
`posterior`` ``<-`` `[`distribution_normal`](https://easystats.github.io/bayestestR/reference/distribution.md)`(``40000``, mean ``=`` ``0.5``, sd ``=`` ``0.2``)`\
`prior`` ``<-`` `[`distribution_normal`](https://easystats.github.io/bayestestR/reference/distribution.md)`(``40000``, mean ``=`` ``0``, sd ``=`` ``1``)`

## Summary Table

| Hypothesis | Index or test | Argument that defines it | Bayes factor counterpart |
|:---|:---|:---|:---|
| Point null | [`p_map()`](https://easystats.github.io/bayestestR/reference/p_map.md) | `null` | [`bayesfactor_pointnull()`](https://easystats.github.io/bayestestR/reference/bayesfactor_parameters.md) |
| ROPE | [`rope()`](https://easystats.github.io/bayestestR/reference/rope.md), [`p_rope()`](https://easystats.github.io/bayestestR/reference/rope.md), [`equivalence_test()`](https://easystats.github.io/bayestestR/reference/equivalence_test.md) | `range`, `ci` | [`bayesfactor_rope()`](https://easystats.github.io/bayestestR/reference/bayesfactor_parameters.md) |
| Direction | [`p_direction()`](https://easystats.github.io/bayestestR/reference/p_direction.md) | `null` | `bayesfactor_parameters(direction = )` |
| Practical significance | [`p_significance()`](https://easystats.github.io/bayestestR/reference/p_significance.md) | `threshold` | none |
| Order restriction | none | `hypothesis` | [`bayesfactor_restricted()`](https://easystats.github.io/bayestestR/reference/bayesfactor_restricted.md) |
| Models | none | `denominator` | [`bayesfactor_models()`](https://easystats.github.io/bayestestR/reference/bayesfactor_models.md), [`bayesfactor_inclusion()`](https://easystats.github.io/bayestestR/reference/bayesfactor_inclusion.md) |

## Against a Point Null

A point null states that the effect is exactly equal to one value,
usually zero.
[`p_map()`](https://easystats.github.io/bayestestR/reference/p_map.md)
returns the Maximum A Posteriori based p-value. It is the ratio of the
posterior density at the null to the density at the mode. The null is
set with `null`.
[`p_pointnull()`](https://easystats.github.io/bayestestR/reference/p_map.md)
is an alias of
[`p_map()`](https://easystats.github.io/bayestestR/reference/p_map.md)
and returns the same values.

\
[`p_map`](https://easystats.github.io/bayestestR/reference/p_map.md)`(``posterior``)`

    > MAP-based p-value
    > 
    > Parameter | p (MAP)
    > -------------------
    > Posterior |   0.046

\
[`p_map`](https://easystats.github.io/bayestestR/reference/p_map.md)`(``posterior``, null ``=`` ``0.2``)`

    > MAP-based p-value
    > 
    > Parameter | p (MAP)
    > -------------------
    > Posterior |   0.331

[`bayesfactor_pointnull()`](https://easystats.github.io/bayestestR/reference/bayesfactor_parameters.md)
computes the Savage-Dickey Bayes factor for a point null. It compares
the prior density with the posterior density at the null. It needs the
prior draws, which are passed with `prior`. The value is the evidence
against the null, so values above 1 support an effect. The null is set
with `null`, and a single value is a point null.

\
[`bayesfactor_pointnull`](https://easystats.github.io/bayestestR/reference/bayesfactor_parameters.md)`(``posterior``, prior ``=`` ``prior``, null ``=`` ``0``)`

    > Bayes Factor (Savage-Dickey density ratio)
    > 
    > BF  
    > ----
    > 4.55
    > 
    > * Evidence Against The Null: 0

## Against a ROPE

A region of practical equivalence (ROPE) is an interval of values
treated as equal to the null. The interval is set with `range`. The
default is
[`rope_range()`](https://easystats.github.io/bayestestR/reference/rope_range.md),
which gives -0.1 to 0.1 standard deviations of the outcome for a model,
and -0.1 to 0.1 for a plain vector of draws.

[`rope()`](https://easystats.github.io/bayestestR/reference/rope.md)
returns the proportion of the credible interval inside the ROPE. The
`ci` argument sets the credible interval and `ci_method` sets its type.

\
[`rope`](https://easystats.github.io/bayestestR/reference/rope.md)`(``posterior``, range ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``-``0.1``, ``0.1``)``, ci ``=`` ``0.95``)`

    > # Proportion of samples inside the ROPE [-0.10, 0.10]:
    > 
    > Inside ROPE
    > -----------
    > 0.00 %

[`p_rope()`](https://easystats.github.io/bayestestR/reference/rope.md)
returns the proportion of the whole posterior inside the ROPE. It
estimates the probability that the effect is negligible.

\
[`p_rope`](https://easystats.github.io/bayestestR/reference/rope.md)`(``posterior``, range ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``-``0.1``, ``0.1``)``)`

    > # Proportion of samples inside the ROPE [-0.10, 0.10]:
    > 
    > Inside ROPE
    > -----------
    > 2.14 %

[`equivalence_test()`](https://easystats.github.io/bayestestR/reference/equivalence_test.md)
applies the decision rule of Kruschke. It rejects the null if the
credible interval lies fully outside the ROPE. It accepts the null if
the interval lies fully inside. It withholds a decision otherwise. The
arguments are `range` and `ci`.

\
[`equivalence_test`](https://easystats.github.io/bayestestR/reference/equivalence_test.md)`(``posterior``, range ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``-``0.1``, ``0.1``)``, ci ``=`` ``0.95``)`

    > # Test for Practical Equivalence
    > 
    >   ROPE: [-0.10 0.10]
    > 
    > H0       | inside ROPE |      95% ETI
    > -------------------------------------
    > Rejected |      0.00 % | [0.11, 0.89]

[`bayesfactor_rope()`](https://easystats.github.io/bayestestR/reference/bayesfactor_parameters.md)
compares the prior and posterior mass inside the ROPE. If `null` is a
single value, it returns the point null Bayes factor.

\
[`bayesfactor_rope`](https://easystats.github.io/bayestestR/reference/bayesfactor_parameters.md)`(``posterior``, prior ``=`` ``prior``, null ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``-``0.1``, ``0.1``)``)`

    > Bayes Factor (Null-Interval)
    > 
    > BF  
    > ----
    > 3.96
    > 
    > * Evidence Against The Null: [-0.100, 0.100]

## Against Direction

The probability of direction,
[`p_direction()`](https://easystats.github.io/bayestestR/reference/p_direction.md),
is the proportion of the posterior that has the sign of the median. It
ranges from 0.5 to 1. The argument `null` sets the value that separates
the two directions. It is close to the frequentist p-value, and
`as_p = TRUE` converts it to a two-sided p-value.

\
[`p_direction`](https://easystats.github.io/bayestestR/reference/p_direction.md)`(``posterior``)`

    > Probability of Direction
    > 
    > Parameter |     pd
    > ------------------
    > Posterior | 99.38%

\
[`p_direction`](https://easystats.github.io/bayestestR/reference/p_direction.md)`(``posterior``, null ``=`` ``0.2``, as_p ``=`` ``TRUE``)`

    > Probability of Direction
    > 
    > Parameter |     p
    > -----------------
    > Posterior | 0.134

The Bayes factor for a directional hypothesis uses
[`bayesfactor_parameters()`](https://easystats.github.io/bayestestR/reference/bayesfactor_parameters.md)
with `direction`. The values are `"two-sided"` (default), `"left"` (or
`-1`) and `"right"` (or `1`). A one-sided test compares the evidence in
the given direction only.

\
[`bayesfactor_parameters`](https://easystats.github.io/bayestestR/reference/bayesfactor_parameters.md)`(``posterior``, prior ``=`` ``prior``, direction ``=`` ``"right"``, null ``=`` ``0``)`

    > Bayes Factor (Savage-Dickey density ratio)
    > 
    > BF  
    > ----
    > 9.05
    > 
    > * Evidence Against The Null: 0
    > *                 Direction: Right-Sided test

## Against a Region of Practical Significance

[`p_significance()`](https://easystats.github.io/bayestestR/reference/p_significance.md)
returns the probability that the effect is larger than a threshold in
the direction of the median. It is a one-sided counterpart of
[`p_rope()`](https://easystats.github.io/bayestestR/reference/rope.md).
The threshold is set with `threshold`. A single number defines a
symmetric interval around zero, and a vector of length two defines an
asymmetric interval.

\
[`p_significance`](https://easystats.github.io/bayestestR/reference/p_significance.md)`(``posterior``, threshold ``=`` ``0.1``)`

    > Practical Significance (threshold: 0.10)
    > 
    > Parameter |   ps
    > ----------------
    > Posterior | 0.98

\
[`p_significance`](https://easystats.github.io/bayestestR/reference/p_significance.md)`(``posterior``, threshold ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``-``0.2``, ``0.1``)``)`

    > Practical Significance (threshold: -0.20)
    > 
    > Parameter |   ps
    > ----------------
    > Posterior | 0.98

## Other Bayes Factors

The following functions do not test one parameter against a null.

[`bayesfactor_restricted()`](https://easystats.github.io/bayestestR/reference/bayesfactor_restricted.md)
compares a model with an order restriction against the unrestricted
model. The restriction is a logical condition set with `hypothesis`. Use
it for confirmatory analyses.

\
`# Independent random draws; deterministic quantile draws are perfectly ordered.`\
`posterior_df`` ``<-`` `[`data.frame`](https://rdrr.io/r/base/data.frame.html)`(`\
`  effect_a ``=`` `[`rnorm`](https://rdrr.io/r/stats/Normal.html)`(``40000``, ``0.5``, ``0.2``)``,`\
`  effect_b ``=`` `[`rnorm`](https://rdrr.io/r/stats/Normal.html)`(``40000``, ``0.1``, ``0.2``)`\
`)`\
`prior_df`` ``<-`` `[`data.frame`](https://rdrr.io/r/base/data.frame.html)`(`\
`  effect_a ``=`` `[`rnorm`](https://rdrr.io/r/stats/Normal.html)`(``40000``, ``0``, ``1``)``,`\
`  effect_b ``=`` `[`rnorm`](https://rdrr.io/r/stats/Normal.html)`(``40000``, ``0``, ``1``)`\
`)`\
\
[`bayesfactor_restricted`](https://easystats.github.io/bayestestR/reference/bayesfactor_restricted.md)`(`\
`  ``posterior_df``,`\
`  hypothesis ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"effect_a > effect_b"``, ``"effect_a > 0 & effect_b > 0"``)``,`\
`  prior ``=`` ``prior_df`\
`)`

    > Bayes Factor (Order-Restriction)
    > 
    > Hypothesis                  P(Prior) P(Posterior)   BF
    > effect_a > effect_b             0.50         0.92 1.84
    > effect_a > 0 & effect_b > 0     0.25         0.69 2.80
    > 
    > * Bayes factors for the restricted model vs. the un-restricted model.

[`bayesfactor_models()`](https://easystats.github.io/bayestestR/reference/bayesfactor_models.md)
compares fitted models and takes the models as arguments. The
denominator model is set with `denominator`.
[`bayesfactor_inclusion()`](https://easystats.github.io/bayestestR/reference/bayesfactor_inclusion.md)
takes the output of
[`bayesfactor_models()`](https://easystats.github.io/bayestestR/reference/bayesfactor_models.md)
and returns the evidence for including a predictor, averaged over
models. Both need fitted models and are not run here. See the [Bayes
factors
vignette](https://easystats.github.io/bayestestR/articles/bayes_factors.md)
for examples.

[`si()`](https://easystats.github.io/bayestestR/reference/si.md)
computes support intervals. These are the parameter values whose Bayes
factor against the observed data exceeds a threshold given by `BF`. It
needs the prior as well.

\
[`si`](https://easystats.github.io/bayestestR/reference/si.md)`(``posterior``, prior ``=`` ``prior``, BF ``=`` ``1``)`

    > BF = 1 SI: [0.16, 0.88]

## Aliases

Each `bayesfactor_*` function has a `bf_*` alias. The alias is the same
function under a shorter name. The pairs are:

- [`bf_parameters()`](https://easystats.github.io/bayestestR/reference/bayesfactor_parameters.md)
  for
  [`bayesfactor_parameters()`](https://easystats.github.io/bayestestR/reference/bayesfactor_parameters.md)
- [`bf_pointnull()`](https://easystats.github.io/bayestestR/reference/bayesfactor_parameters.md)
  for
  [`bayesfactor_pointnull()`](https://easystats.github.io/bayestestR/reference/bayesfactor_parameters.md)
- [`bf_rope()`](https://easystats.github.io/bayestestR/reference/bayesfactor_parameters.md)
  for
  [`bayesfactor_rope()`](https://easystats.github.io/bayestestR/reference/bayesfactor_parameters.md)
- [`bf_restricted()`](https://easystats.github.io/bayestestR/reference/bayesfactor_restricted.md)
  for
  [`bayesfactor_restricted()`](https://easystats.github.io/bayestestR/reference/bayesfactor_restricted.md)
- [`bf_models()`](https://easystats.github.io/bayestestR/reference/bayesfactor_models.md)
  for
  [`bayesfactor_models()`](https://easystats.github.io/bayestestR/reference/bayesfactor_models.md)
- [`bf_inclusion()`](https://easystats.github.io/bayestestR/reference/bayesfactor_inclusion.md)
  for
  [`bayesfactor_inclusion()`](https://easystats.github.io/bayestestR/reference/bayesfactor_inclusion.md)

Two more aliases exist.
[`pd()`](https://easystats.github.io/bayestestR/reference/p_direction.md)
is the alias of
[`p_direction()`](https://easystats.github.io/bayestestR/reference/p_direction.md),
and
[`p_pointnull()`](https://easystats.github.io/bayestestR/reference/p_map.md)
is the alias of
[`p_map()`](https://easystats.github.io/bayestestR/reference/p_map.md).

\
[`identical`](https://rdrr.io/r/base/identical.html)`(``bf_pointnull``, ``bayesfactor_pointnull``)`

    > [1] FALSE

\
[`identical`](https://rdrr.io/r/base/identical.html)`(``pd``, ``p_direction``)`

    > [1] TRUE

\
[`identical`](https://rdrr.io/r/base/identical.html)`(``p_pointnull``, ``p_map``)`

    > [1] TRUE

[`bayesfactor_pointnull()`](https://easystats.github.io/bayestestR/reference/bayesfactor_parameters.md)
and
[`bayesfactor_rope()`](https://easystats.github.io/bayestestR/reference/bayesfactor_parameters.md)
call
[`bayesfactor_parameters()`](https://easystats.github.io/bayestestR/reference/bayesfactor_parameters.md).
They differ in the default of `null`. A point null is the default of
[`bayesfactor_pointnull()`](https://easystats.github.io/bayestestR/reference/bayesfactor_parameters.md),
and
[`rope_range()`](https://easystats.github.io/bayestestR/reference/rope_range.md)
is the default of
[`bayesfactor_rope()`](https://easystats.github.io/bayestestR/reference/bayesfactor_parameters.md).
[`bayesfactor()`](https://easystats.github.io/bayestestR/reference/bayesfactor.md)
is a generic that selects the method from the input.
