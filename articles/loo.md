# Leave-One-Out Cross-Validation

## Introduction

How well would my model predict *new* data? Leave-one-out (LOO)
cross-validation answers this by holding out one unit at a time,
refitting the model to the remaining data, and scoring the held-out unit
under the refitted posterior. The total score is the expected log
predictive density, \\ \mathrm{elpd}\_{\mathrm{loo}} = \sum\_{u=1}^n
\log p(y_u \mid y\_{-u}), \\ which rewards models that predict well and
automatically penalises overfitting, making it a natural criterion for
comparing models.

Computed naively, LOO needs \\n\\ refits. MCMC-based packages such as
[blavaan](https://blavaan.org) avoid this by importance-sampling over
posterior draws ([Vehtari et al., 2017](#ref-vehtari2017practical)), but
this still requires the full set of MCMC draws. INLAvaan instead
exploits its Laplace machinery:
[`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) approximates each
case-deletion posterior by a Taylor expansion around the full-data
posterior summary, so **the entire LOO is computed from a single fit**,
with no refitting and no sampling.

Two unit types are scored, resolved automatically from the model:

- **LOSO** (leave-one-*subject*-out): single-level models, one unit per
  row.
- **LOCO** (leave-one-*cluster*-out): two-level models, one unit per
  cluster – the relevant predictive question is “how well would the
  model predict a new cluster?”.

## Technical details in brief

[`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) computes
everything from the fit’s Laplace summary \\\mathcal{N}(\theta^\*,
\Omega)\\. An exact identity turns each held-out predictive density into
an expectation under the *full-data* posterior, evaluated in closed form
by Taylor-expanding the unit’s log-likelihood \\\ell_u(\theta) = \log
p(y_u \mid \theta)\\ about \\\theta^\*\\. With \\s_u\\ and \\H_u\\ the
gradient and Hessian of \\\ell_u\\ there, the two orders are \\
\begin{aligned} \log \mathrm{CPO}\_u^{(1)} &= \ell_u - \tfrac12 s_u^\top
\Omega\\ s_u, \\ \log \mathrm{CPO}\_u^{(2)} &= \ell_u - \tfrac12
s_u^\top (\Omega^{-1} + H_u)^{-1} s_u + \tfrac12 \log \lvert I + \Omega
H_u \rvert , \end{aligned} \\ the second order additionally handing back
the information the unit itself lent to the posterior. The headline
`elpd_loo` is the sum of the second-order terms, with standard error
\\\sqrt{n \\ \widehat{\mathrm{var}}(\log \mathrm{CPO}\_u)}\\; `looic`
\\= -2\\\mathrm{elpd}\_{\mathrm{loo}}\\, and `p_loo` (the **loo**
package’s effective number of parameters, matching
[`loo::loo()`](https://mc-stan.org/loo/reference/loo.html)) comes from
the analogous expansion of the pointwise predictive density.

Two checks, both free with the result, tell you whether to trust the
expansion. The first is an existence condition and is enforced
automatically: \\\log \mathrm{CPO}\_u^{(2)}\\ exists exactly when
\\\Omega^{-1} + H_u \succ 0\\, equivalently when the unit’s *leverage*
`k_max` (the largest eigenvalue of \\-\Omega H_u\\, reported in
`per_unit`) stays below 1. A unit at or above 1 carries as much
curvature as the whole posterior in some direction, so its true LOO term
genuinely is extreme. In such cases, the whole result then reverts to
first order, with a warning naming the units to inspect.

The second is a gap check, printed with every second-order result. The
first- and second-order totals of a settled expansion differ by
\\p_D/2\\, approached *from above*, so the printout reports the gap, the
reference \\p_D/2\\ (`pd_trace`, the trace form
\\\operatorname{tr}(-\Omega \sum_u H_u)\\), and the excess of one over
the other. A large positive excess says the expansion has not settled
over the sample. No threshold is applied, and the reading is left to the
user, but in our validation the gap was always within a few elpd units
of zero for well-behaved models.

## A first example

We fit the classic three-factor CFA to the Holzinger–Swineford data.

``` r

HS.model <- "
  visual  =~ x1 + x2 + x3
  textual =~ x4 + x5 + x6
  speed   =~ x7 + x8 + x9
"
fit <- acfa(HS.model, HolzingerSwineford1939, meanstructure = TRUE,
            silent = TRUE)

(res <- loo(fit))
#> ── Leave-one-subject-out ─────────────────────────── 301 subjects, second-order ──
#> 
#>          Estimate   SE
#> elpd_loo  -3769.1 43.0
#> p_loo        32.6  2.2
#> looic      7538.2 86.1
#> 
#> ── Curvature check ───────────────────────────────────────────────────────────────
#> 
#>   first-to-second-order gap        15.4
#>   pD/2 (trace)                     14.5
#>   excess over pD/2 (trace)        +6.1%
#> 
#> ℹ The gap approaches pD/2 (trace) from above. A large excess says the
#>   second-order expansion has not settled over the sample.
```

The printout ends with the gap check described above. The pointwise
contributions are available for inspection as well. E.g. a large
`score_norm` or an unusually low `log_cpo_2` flags a unit the model
predicts poorly, and `k_max` is the unit’s leverage:

``` r

head(res$per_unit)
#>   unit nobs    l_star score_norm     lpd_1     lpd_2 log_cpo_1 log_cpo_2
#> 1    1    1 -17.30935   6.644317 -17.19514 -17.24186 -17.42355 -17.47394
#> 2    2    1 -13.78295   5.438128 -13.69985 -13.77037 -13.86606 -13.94119
#> 3    3    1 -11.11053   3.790935 -11.07463 -11.16545 -11.14643 -11.23966
#> 4    4    1 -10.24828   2.578281 -10.23425 -10.28096 -10.26230 -10.31005
#> 5    5    1 -10.70037   2.975043 -10.68691 -10.73394 -10.71383 -10.76193
#> 6    6    1 -13.38507   5.005324 -13.32302 -13.41056 -13.44712 -13.53888
#>      det_term      k_max        k_min      k_sum       k_ssq   ok
#> 1 -0.04875940 0.03773268 -0.041253204 0.09401302 0.006991796 TRUE
#> 2 -0.07252235 0.05853821 -0.049106085 0.14060530 0.008761771 TRUE
#> 3 -0.09250773 0.04124999 -0.009619932 0.18260927 0.004724966 TRUE
#> 4 -0.04767083 0.02977491 -0.010311652 0.09429715 0.002062429 TRUE
#> 5 -0.04804164 0.03032607 -0.011282436 0.09500148 0.002135464 TRUE
#> 6 -0.08982306 0.06580123 -0.023157887 0.17547045 0.008109770 TRUE
```

Because elpd differences between models fitted to the *same* data are
paired, their standard errors should be computed from the pointwise
differences rather than the marginal SEs. `compare(..., loo = TRUE)`
does this automatically:

``` r

one.factor <- "g =~ x1 + x2 + x3 + x4 + x5 + x6 + x7 + x8 + x9"
fit1f <- acfa(one.factor, HolzingerSwineford1939, meanstructure = TRUE,
              silent = TRUE)

compare(fit, fit1f, loo = TRUE)
#> Bayesian Model Comparison (INLAvaan)
#> Models ordered by ELPD (Taylor LOO, second-order)
#> elpd_diff/se_diff are paired differences vs the best model
#> 
#>  Model npar Marg.Loglik    logBF      DIC     pD      ELPD     SE  p_loo
#>    fit   30   -3870.056    0.000 7535.054 29.576 -3769.122 43.027 32.576
#>  fit1f   27   -3976.704 -106.648 7757.323 26.899 -3877.911 46.770 27.101
#>  elpd_diff se_diff
#>       0.00   0.000
#>    -108.79  17.027
```

Models are sorted by descending elpd, and `elpd_diff` and `se_diff` are
relative to the best model. A common heuristic is that a difference
smaller than a couple of `se_diff` units is not practically meaningful
([Vehtari et al., 2017](#ref-vehtari2017practical)). Here the
three-factor model is preferred by a wide margin.

## Two-level models

For models fitted with a `cluster` argument,
[`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) automatically
switches to per-cluster scoring (LOCO). Here the covariates are modelled
jointly (`fixed.x = FALSE`) though the default `fixed.x = TRUE` is also
supported. See the practical considerations below for a discussion of
the two flavours.

``` r

model2l <- "
  level: 1
    fw =~ y1 + y2 + y3
    fw ~ x1 + x2 + x3
  level: 2
    fb =~ y1 + y2 + y3
    fb ~ w1 + w2
"
fit2l <- asem(model2l, Demo.twolevel, cluster = "cluster",
              meanstructure = TRUE, fixed.x = FALSE, silent = TRUE)
(loco <- loo(fit2l))  # type = "loco" is automatic
#> ── Leave-one-cluster-out ─────────────────────────── 200 clusters, second-order ──
#> 
#>          Estimate     SE
#> elpd_loo -23344.2  731.4
#> p_loo        34.4    2.1
#> looic     46688.4 1462.9
#> 
#> ── Curvature check ───────────────────────────────────────────────────────────────
#> 
#>   first-to-second-order gap        17.4
#>   pD/2 (trace)                     16.7
#>   excess over pD/2 (trace)        +4.2%
#> 
#> ℹ The gap approaches pD/2 (trace) from above. A large excess says the
#>   second-order expansion has not settled over the sample.
```

With the per unit dataframe stored, we can perform additional
diagnostics, such as to query the relationship between the second-order
log predictive density and the second-order log CPO. A unit sitting
above the diagonal in the plot below is one the full-data posterior
flatters, since its in-sample density exceeds its held-out one. The
vertical gap is exactly its contribution to `p_loo`.

``` r

plot(lpd_2 ~ log_cpo_2, loco$per_unit)
```

![](loo_files/figure-html/loco-perunit-1.png)

There is no need to score every unit each time. The `units` argument
restricts the pass to a chosen subset, given as cluster positions for
LOCO and case numbers for LOSO, and the reported totals then cover that
subset alone. This is useful when a full pass is expensive, or to
revisit the units the diagnostics above single out. Here we rescore the
three worst-predicted clusters:

``` r

worst <- with(loco$per_unit, unit[order(log_cpo_2)][1:3])
loo(fit2l, units = worst)
#> ── Leave-one-cluster-out ───────────────────────────── 3 clusters, second-order ──
#> 
#>          Estimate   SE
#> elpd_loo   -607.8  6.5
#> p_loo         1.9  0.4
#> looic      1215.7 13.0
#> 
#> ── Curvature check ───────────────────────────────────────────────────────────────
#> 
#>   first-to-second-order gap         0.6
#>   pD/2 (trace)                      0.5
#>   excess over pD/2 (trace)       +11.7%
#> 
#> ℹ The gap approaches pD/2 (trace) from above. A large excess says the
#>   second-order expansion has not settled over the sample.
```

## Storing the result with the fit

`loo(fit)` never modifies the fitted object – and under the default
`test = "standard"`, nothing is computed at fit time either: `loo(fit)`
and `waic(fit)` compute their results on demand. To compute and store
both at fit time instead, include `"loo"` (or `"waic"`) in `test` – the
WAIC comes from the same Taylor pass as the LOO, so either name stores
both, with no time budget:

``` r

fit <- acfa(HS.model, HolzingerSwineford1939, meanstructure = TRUE,
            test = c("standard", "loo"))
```

or ask for everything with `test = "full"`. On a model the casewise
machinery does not support, this warns and skips them, leaving the rest
of the fit unaffected; see
[`?inlavaan`](https://inlavaan.haziqj.ml/reference/inlavaan.md) for
which models qualify. Alternatively, store it afterwards with an
explicit reassignment:

``` r

fit <- add_loo(fit)
```

A stored result is returned instantly by `loo(fit)` and reused by
[`fitmeasures()`](https://inlavaan.haziqj.ml/reference/fitmeasures.md)
(where the blavaan-style names appear) and `compare(..., loo = TRUE)`:

``` r

fitmeasures(fit, c("elpd_loo", "se_loo", "p_loo", "looic"))
#>  elpd_loo     p_loo     looic    se_loo 
#> -3769.122    32.576  7538.243    86.054
```

## Scoring submodels without refitting

The `theta` and `Omega` arguments evaluate the LOO at an *arbitrary*
Gaussian posterior summary \\(\theta^\*, \Omega)\\ instead of the fit’s
own. Combined with Gaussian conditioning, this scores a constrained
submodel from the encompassing fit alone. For example, to score the
submodel with the `visual ~~ speed` covariance fixed to zero, condition
the summary on that parameter and re-evaluate:

``` r

int <- get_inlavaan_internal(fit)
theta <- int$theta_star
Omega <- int$Omega

p <- which(names(coef(fit)) == "visual~~speed")
theta_c <- theta - Omega[, p] * (theta[p] / Omega[p, p])
Omega_c <- Omega - tcrossprod(Omega[, p]) / Omega[p, p]

loo(fit, theta = theta_c, Omega = Omega_c)
#> ── Leave-one-subject-out ─────────────────────────── 301 subjects, second-order ──
#> 
#>          Estimate   SE
#> elpd_loo  -3786.2 45.0
#> p_loo        34.1  2.5
#> looic      7572.4 90.1
#> 
#> ℹ Evaluated at a user-supplied (theta, Sigma) summary.
#> 
#> ── Curvature check ───────────────────────────────────────────────────────────────
#> 
#>   first-to-second-order gap        16.3
#>   pD/2 (trace)                     15.3
#>   excess over pD/2 (trace)        +6.6%
#> 
#> ℹ The gap approaches pD/2 (trace) from above. A large excess says the
#>   second-order expansion has not settled over the sample.
```

No refit took place: the conditioned summary has the covariance locked
at zero (its row and column of `Omega_c` vanish), and the LOO machinery
automatically restricts to the remaining parameters. This pair of
arguments is the building block for custom model-search strategies –
screen many candidate restrictions by conditioning, score each with
[`loo()`](https://inlavaan.haziqj.ml/reference/loo.md), and only refit
the winners. INLAvaan deliberately provides just this evaluation API;
the search logic is yours to design.

## Practical considerations

- **Compare models at second order only** (the default). The first-order
  score overstates the elpd by \\p_D/2\\, which grows with model
  dimension. In our validation the second-order total is usually within
  about two elpd units of brute-force refits (at most 1.84 on a
  two-group CFA), while first order can be off by tens. Near-collinear
  covariates make the second order less accurate, and in one `fixed.x`
  test with a mean structure it was 16 elpd units off.
  [`compare()`](https://inlavaan.haziqj.ml/reference/compare.md) scores
  every model at one common order and states it.
- **Joint and conditional scores never mix.** With exogenous covariates
  the score follows the fitted likelihood: under `fixed.x = FALSE` a
  unit is scored by the joint predictive density of its outcomes *and*
  covariates, while under `fixed.x = TRUE` (lavaan’s default) it is
  scored by the density of its outcomes *given* its covariates, the
  familiar regression cross-validation convention. The two estimate
  different quantities, so `compare(..., loo = TRUE)` refuses to put
  them in one table. Within the conditional flavour, models with
  *different* covariate sets are directly comparable as long as the
  outcomes match (the covariate-selection setting); joint scores require
  identical variable sets across models. A fit with
  `conditional.x = TRUE` is scored in the conditional flavour too, with
  the same scores as the same model fitted with `fixed.x = TRUE` and
  `meanstructure = TRUE` (a `conditional.x` fit always has a mean
  structure).
- **Either mean treatment works.** With `meanstructure = FALSE` the
  saturated means are marginalised (see the “Mean structures” vignette),
  so absolute elpd values are meaningful and comparable with those of
  `meanstructure = TRUE` fits.
- **LOCO and LOSO answer different questions.** On two-level fits the
  default `type = "loco"` is the marginal predictive (a *new* cluster);
  `type = "loso"` scores the conditional one (a new row in an *observed*
  cluster) and warns, since the two are easily conflated ([Merkle et
  al., 2019](#ref-merkle2019bayesian)).
- **Missing data.** FIML fits are scored on the observed entries, so two
  such fits are comparable only when they share the same data *and* the
  same holes; see the [missing-data
  article](https://inlavaan.haziqj.ml/articles/missing.md).
- **Scope and cost.** Supported are continuous-indicator `ML` fits
  without sampling weights, single-level or two-level (two-level only
  without composites), single-group or multigroup. Parallelism is
  opt-in, through
  [`future::plan()`](https://future.futureverse.org/reference/plan.html)
  or `cores`, and `units` scores a subset.

## References

Merkle, E. C., Furr, D., & Rabe-Hesketh, S. (2019). Bayesian comparison
of latent variable models: Conditional versus marginal likelihoods.
*Psychometrika*, *84*(3), 802–829.
<https://doi.org/10.1007/s11336-019-09679-0>

Vehtari, A., Gelman, A., & Gabry, J. (2017). Practical Bayesian model
evaluation using leave-one-out cross-validation and WAIC. *Statistics
and Computing*, *27*(5), 1413–1432.
<https://doi.org/10.1007/s11222-016-9696-4>
