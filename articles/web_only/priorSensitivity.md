# In-Depth 2: Sensitivity of Bayesian Indices to the Prior

This article shows how the location and the scale of a normal prior
change the posterior-based indices (`pd`, the percentage in the ROPE)
and the Bayes factor. The model is a normal likelihood with known
standard error and a normal prior for the mean. The posterior is
available in closed form, so no sampling is needed and the results are
exactly reproducible.

For a prior N(\mu_0, \tau^2) and an observed mean \bar{y} with standard
error s, the posterior is normal with precision 1/\tau^2 + 1/s^2 and
mean equal to the precision-weighted average of \mu_0 and \bar{y}. A
narrow prior (small \tau) or a small sample (large s) gives the prior a
large weight.

## Simulation

The observed mean is 0.5 and the standard deviation of the outcome is 1.
The sample size is 20 or 200. The prior location is -1, 0 or 1. The
prior scale is 0.1, 0.5, 1 or 10. The posterior is represented by
quantiles of its normal distribution
([`distribution_normal()`](https://easystats.github.io/bayestestR/reference/distribution.md)).
The Bayes factor is computed in closed form, because the density of
posterior draws is not accurate in the tails.

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`bayestestR`](https://easystats.github.io/bayestestR/)`)`\
\
`y_bar`` ``<-`` ``0.5`\
`n_draws`` ``<-`` ``10000`\
\
`grid`` ``<-`` `[`expand.grid`](https://rdrr.io/r/base/expand.grid.html)`(`\
`  n ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``20``, ``200``)``,`\
`  prior_location ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``-``1``, ``0``, ``1``)``,`\
`  prior_scale ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``0.1``, ``0.5``, ``1``, ``10``)`\
`)`\
\
`compute_indices`` ``<-`` ``function``(``n``, ``prior_location``, ``prior_scale``)`` ``{`\
`  ``se`` ``<-`` ``1`` ``/`` `[`sqrt`](https://rdrr.io/r/base/MathFun.html)`(``n``)`\
`  ``precision`` ``<-`` ``1`` ``/`` ``prior_scale``^``2`` ``+`` ``1`` ``/`` ``se``^``2`\
`  ``post_sd`` ``<-`` `[`sqrt`](https://rdrr.io/r/base/MathFun.html)`(``1`` ``/`` ``precision``)`\
`  ``post_mean`` ``<-`` ``(``prior_location`` ``/`` ``prior_scale``^``2`` ``+`` ``y_bar`` ``/`` ``se``^``2``)`` ``/`` ``precision`\
\
`  ``posterior`` ``<-`` `[`distribution_normal`](https://easystats.github.io/bayestestR/reference/distribution.md)`(``n_draws``, ``post_mean``, ``post_sd``)`\
\
`  `[`data.frame`](https://rdrr.io/r/base/data.frame.html)`(`\
`    pd ``=`` `[`as.numeric`](https://rdrr.io/r/base/numeric.html)`(`[`p_direction`](https://easystats.github.io/bayestestR/reference/p_direction.md)`(``posterior``)``)``,`\
`    in_rope ``=`` `[`as.numeric`](https://rdrr.io/r/base/numeric.html)`(`[`rope`](https://easystats.github.io/bayestestR/reference/rope.md)`(``posterior``, range ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``-``0.1``, ``0.1``)``, ci ``=`` ``1``)``)``,`\
`    ``# Savage-Dickey ratio in closed form: prior density over posterior density`\
`    ``# at the null value (BF10, on the log scale to avoid overflow)`\
`    log_bf ``=`` ``stats``::`[`dnorm`](https://rdrr.io/r/stats/Normal.html)`(``0``, ``prior_location``, ``prior_scale``, log ``=`` ``TRUE``)`` ``-`\
`      ``stats``::`[`dnorm`](https://rdrr.io/r/stats/Normal.html)`(``0``, ``post_mean``, ``post_sd``, log ``=`` ``TRUE``)`\
`  ``)`\
`}`\
\
`indices`` ``<-`` `[`do.call`](https://rdrr.io/r/base/do.call.html)`(`\
`  ``rbind``,`\
`  `[`Map`](https://rdrr.io/r/base/funprog.html)`(``compute_indices``, ``grid``$``n``, ``grid``$``prior_location``, ``grid``$``prior_scale``)`\
`)`\
`results`` ``<-`` `[`cbind`](https://rdrr.io/r/base/cbind.html)`(``grid``, ``indices``)`\
`results``$``log10_bf`` ``<-`` ``results``$``log_bf`` ``/`` `[`log`](https://rdrr.io/r/base/Log.html)`(``10``)`

## Posterior-based indices

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`ggplot2`](https://ggplot2.tidyverse.org)`)`\
\
`results``$``prior_location`` ``<-`` `[`factor`](https://rdrr.io/r/base/factor.html)`(``results``$``prior_location``)`\
`results``$``n`` ``<-`` `[`factor`](https://rdrr.io/r/base/factor.html)`(`[`paste`](https://rdrr.io/r/base/paste.html)`(``"n ="``, ``results``$``n``)``, levels ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"n = 20"``, ``"n = 200"``)``)`\
\
[`ggplot`](https://ggplot2.tidyverse.org/reference/ggplot.html)`(``results``, `[`aes`](https://ggplot2.tidyverse.org/reference/aes.html)`(``x ``=`` `[`factor`](https://rdrr.io/r/base/factor.html)`(``prior_scale``)``, y ``=`` ``pd``, color ``=`` ``prior_location``, group ``=`` ``prior_location``)``)`` ``+`\
`  `[`geom_line`](https://ggplot2.tidyverse.org/reference/geom_path.html)`(``)`` ``+`\
`  `[`geom_point`](https://ggplot2.tidyverse.org/reference/geom_point.html)`(``)`` ``+`\
`  `[`facet_wrap`](https://ggplot2.tidyverse.org/reference/facet_wrap.html)`(``~``n``)`` ``+`\
`  `[`labs`](https://ggplot2.tidyverse.org/reference/labs.html)`(``x ``=`` ``"Prior scale"``, y ``=`` ``"pd"``, color ``=`` ``"Prior location"``)`` ``+`\
`  `[`theme_minimal`](https://ggplot2.tidyverse.org/reference/ggtheme.html)`(``)`

![](priorSensitivity_files/figure-html/unnamed-chunk-3-1.png)

A wide prior (scale 10) gives the same `pd` for every prior location.
The posterior then reflects the data. A narrow prior (scale 0.1) moves
the posterior to the prior location. With a prior located at -1 and
scale 0.1, `pd` supports a negative effect although the data show a
positive mean. The larger sample size reduces this influence, because
the data weigh more than the prior.

\
[`ggplot`](https://ggplot2.tidyverse.org/reference/ggplot.html)`(``results``, `[`aes`](https://ggplot2.tidyverse.org/reference/aes.html)`(``x ``=`` `[`factor`](https://rdrr.io/r/base/factor.html)`(``prior_scale``)``, y ``=`` ``in_rope``, color ``=`` ``prior_location``, group ``=`` ``prior_location``)``)`` ``+`\
`  `[`geom_line`](https://ggplot2.tidyverse.org/reference/geom_path.html)`(``)`` ``+`\
`  `[`geom_point`](https://ggplot2.tidyverse.org/reference/geom_point.html)`(``)`` ``+`\
`  `[`facet_wrap`](https://ggplot2.tidyverse.org/reference/facet_wrap.html)`(``~``n``)`` ``+`\
`  `[`labs`](https://ggplot2.tidyverse.org/reference/labs.html)`(``x ``=`` ``"Prior scale"``, y ``=`` ``"Proportion of the posterior in the ROPE"``, color ``=`` ``"Prior location"``)`` ``+`\
`  `[`theme_minimal`](https://ggplot2.tidyverse.org/reference/ggtheme.html)`(``)`

![](priorSensitivity_files/figure-html/unnamed-chunk-4-1.png)

The proportion of the posterior in the ROPE follows the same pattern.
Narrow priors located inside the ROPE (location 0) increase it. Narrow
priors outside the ROPE decrease it.

## Bayes factor

The Bayes factor compares the density of the prior and of the posterior
at the null value (Savage-Dickey ratio). Values above 0 on the log10
scale favor a non-zero effect.

\
[`ggplot`](https://ggplot2.tidyverse.org/reference/ggplot.html)`(``results``, `[`aes`](https://ggplot2.tidyverse.org/reference/aes.html)`(``x ``=`` `[`factor`](https://rdrr.io/r/base/factor.html)`(``prior_scale``)``, y ``=`` ``log10_bf``, color ``=`` ``prior_location``, group ``=`` ``prior_location``)``)`` ``+`\
`  `[`geom_hline`](https://ggplot2.tidyverse.org/reference/geom_abline.html)`(``yintercept ``=`` ``0``, linetype ``=`` ``"dashed"``)`` ``+`\
`  `[`geom_line`](https://ggplot2.tidyverse.org/reference/geom_path.html)`(``)`` ``+`\
`  `[`geom_point`](https://ggplot2.tidyverse.org/reference/geom_point.html)`(``)`` ``+`\
`  `[`facet_wrap`](https://ggplot2.tidyverse.org/reference/facet_wrap.html)`(``~``n``)`` ``+`\
`  `[`labs`](https://ggplot2.tidyverse.org/reference/labs.html)`(``x ``=`` ``"Prior scale"``, y ``=`` ``"log10(BF10) against the point null"``, color ``=`` ``"Prior location"``)`` ``+`\
`  `[`theme_minimal`](https://ggplot2.tidyverse.org/reference/ggtheme.html)`(``)`

![](priorSensitivity_files/figure-html/unnamed-chunk-5-1.png)

Two patterns appear.

1.  For priors at 0 and 1, the Bayes factor against the null decreases
    as the prior becomes wider than scale 0.5. A wider prior spreads
    prior mass over implausible values, which favors the null
    (Jeffreys-Lindley-Bartlett paradox). With n = 20, the Bayes factor
    is 3.3 at scale 0.5 and 0.27 at scale 10 for the same data, so the
    evidence changes from favoring a non-zero effect to favoring the
    null. The locations 0 and 1 are equally distant from the observed
    mean of 0.5, so they give identical Bayes factors.
2.  A prior located away from the data (location -1) gives less evidence
    against the null than a prior at 0 or 1 with the same scale, unless
    the prior is very wide. A narrow prior at -1 with n = 20 gives a
    Bayes factor of about 10^{-7}, which supports the null, although the
    data show a positive mean.

## Interpretation

Posterior-based indices describe the posterior, which combines prior and
data. They describe the data only for wide priors. The Bayes factor
depends on the prior scale and location at every width, because it
compares the fit of the prior and of the null. Report the prior with
every index. Use
[`sensitivity_to_prior()`](https://easystats.github.io/bayestestR/reference/sensitivity_to_prior.md)
for fitted `stanreg` and `brms` models to check how much an index
changes when the prior is shifted.
