# Approximate Leave-One-Out Cross-Validation for INLAvaan Models

Computes leave-one-out (LOO) cross-validation for a fitted
[INLAvaan](https://inlavaan.haziqj.ml/reference/INLAvaan-package.md)
model from a single fit, with no refitting and no sampling, via a Taylor
approximation of the case-deletion posterior around the Laplace summary.
Single-level models are scored per subject (leave-one-subject-out,
LOSO); two-level models are scored per cluster (leave-one-cluster-out,
LOCO).

## Usage

``` r
loo(x, ...)

# S3 method for class 'INLAvaan'
loo(
  x,
  type = c("auto", "loso", "loco"),
  units = NULL,
  second_order = TRUE,
  theta = NULL,
  Omega = NULL,
  cores = NULL,
  verbose = FALSE,
  ...
)

# S3 method for class 'inlavaan_internal'
loo(
  x,
  type = c("auto", "loso", "loco"),
  units = NULL,
  second_order = TRUE,
  theta = NULL,
  Omega = NULL,
  cores = NULL,
  verbose = FALSE,
  ...
)

add_loo(object, cores = NULL, verbose = FALSE)

# S3 method for class 'inlavaan_loo'
print(x, ...)

# S3 method for class 'inlavaan_loo'
summary(object, ...)
```

## Arguments

- x:

  A fitted
  [INLAvaan](https://inlavaan.haziqj.ml/reference/INLAvaan-package.md)
  object (or its `inlavaan_internal` list).

- ...:

  Not used, beyond catching the deprecated argument name `Sigma` (see
  `Omega`).

- type:

  Unit type: `"auto"` (default) resolves to `"loso"` (per-subject) for
  single-level models and `"loco"` (per-cluster, marginal predictive)
  for two-level models. `"loco"` cannot be forced on a model without
  clusters; `"loso"` on a two-level model scores the conditional
  (leave-one-unit-out) predictive instead (with a warning; see Details).

- units:

  Optional integer vector of unit indices to score; defaults to all
  units. For LOSO these are case numbers (row numbers of the analysed
  dataset); for LOCO, cluster positions. A multigroup two-level fit
  numbers the clusters (or rows) of group 1 first, then those of group
  2, and so on. For a random-slope fit the per-cluster kernels return
  every cluster on each call, so this trims the reported table rather
  than the work.

- second_order:

  Logical; compute the second-order correction (default `TRUE`). `FALSE`
  skips the Hessian stage and reports first-order estimates, which
  cannot be compared across models of different dimension (see Details).

- theta, Omega:

  Optional posterior mean vector and covariance matrix (in the
  unconstrained parameter space, as stored in `theta_star` and `Omega`)
  at which to evaluate the LOO instead of the fit's own Laplace summary.
  See Details. They must be in the coordinates of the fit: an intercept
  that the fit centres is in its centred coordinate (see `centring` in
  [`inlavaan_control()`](https://inlavaan.haziqj.ml/reference/inlavaan_control.md)).
  So do not pass the `theta_star` of a centred fit to a fit that is not
  centred, or the other way round.

- cores:

  Number of cores for the finite-difference Hessians, which most models
  do not need (see Details). `NULL` (default) follows
  [`future::plan()`](https://future.futureverse.org/reference/plan.html),
  which is serial unless a plan is set. `1` is serial. `cores > 1` runs
  in parallel for this call when the packages future and parallelly are
  installed, and serially otherwise.

- verbose:

  Logical; print progress (default `FALSE`).

- object:

  A fitted
  [INLAvaan](https://inlavaan.haziqj.ml/reference/INLAvaan-package.md)
  object, or an `inlavaan_loo` result for
  [`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md).

## Value

An object of class `inlavaan_loo`: a list with elements

- `per_unit`:

  Data frame of pointwise results, one row per unit:

  `unit`

  :   Case number for LOSO, cluster position for LOCO.

  `group`

  :   Group membership (multigroup fits only).

  `nobs`

  :   1 for LOSO, the cluster size for LOCO.

  `l_star`

  :   Unit log-likelihood at the summary.

  `score_norm`

  :   Norm of the unit score \\s_u\\.

  `lpd_1`, `lpd_2`

  :   Pointwise log predictive density, at first and second order.

  `log_cpo_1`, `log_cpo_2`

  :   Pointwise LOO contributions, at first and second order.

  `det_term`

  :   \\\tfrac12 \log \|I + \Omega H_u\|\\, the determinant term of the
      second-order score.

  `k_max`, `k_min`, `k_sum`

  :   Leverage diagnostics (see Details).

  `k_ssq`

  :   \\\mathrm{tr}\[(\Omega H_u)^2\]\\, consumed by the closed-form
      [`waic()`](https://inlavaan.haziqj.ml/reference/waic.md) penalty.

  `ok`

  :   Whether the second-order \\\log \mathrm{CPO}\\ exists.

  `t_delta`

  :   Composite fits only: the drop in \\\ell_u\\ when the fixed
      indicator (co)variances are recomputed without the unit, already
      subtracted from the log CPO terms.

- `estimates`:

  Matrix with rows `elpd_loo`, `p_loo`, `looic` and columns `Estimate`,
  `SE`, at the highest order available to each.

- `elpd_1`, `elpd_2`, `se_1`, `se_2`, `p_loo_1`, `p_loo_2`:

  First- and second-order aggregates; the second-order ones are `NA`
  when any \\\log \mathrm{CPO}\_u^{(2)}\\ does not exist.

- `elpd_gap`, `pd_trace`:

  The two sides of the curvature check (see Details); both are `NA` at
  first order and partial totals under a `units` subset.

- `type`, `flavour`, `n_units`, `n_groups`, `n_ok`, `n_lpd_ok`,
  `second_order`, `use_second`, `theta_overridden`:

  Metadata.

[`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md) is
an alias for [`print()`](https://rdrr.io/r/base/print.html): it prints
the same output and returns the result invisibly.

`add_loo()` returns a copy of `object` with the LOO and WAIC results
stored alongside the fit (the input object is unchanged); reassign it,
e.g. `fit <- add_loo(fit)`. Only the default LOO is stored, so the
stored results always match `loo(fit)` and `waic(fit)`.

## Details

For a unit \\u\\ (a subject for LOSO, a cluster for LOCO) with
log-likelihood contribution \\\ell_u(\theta)\\, score \\s_u\\ and
Hessian \\H_u\\ evaluated at the posterior summary \\(\theta^\*,
\Omega)\\, the log conditional predictive ordinate is approximated to
first and second order by \$\$\log \mathrm{CPO}\_u^{(1)} = \ell_u -
\tfrac{1}{2} s_u' \Omega s_u,\$\$ \$\$\log \mathrm{CPO}\_u^{(2)} =
\ell_u - \tfrac{1}{2} s_u' (\Omega^{-1} + H_u)^{-1} s_u + \tfrac{1}{2}
\log \|I + \Omega H_u\|.\$\$ The reported `elpd_loo` is the sum of the
second-order terms (first-order when `second_order = FALSE`), with
standard error \\\sqrt{n \\ \mathrm{var}(\log \mathrm{CPO}\_u)}\\ and
`looic` \\= -2 \\ \mathrm{elpd}\\. `p_loo` is the **loo** package's
effective number of parameters, \\p\_{\mathrm{loo}} = \sum_u
(\mathrm{lpd}\_u - \log \mathrm{CPO}\_u)\\, where \\\mathrm{lpd}\_u\\ is
the analogous Taylor approximation of the full-posterior pointwise log
predictive density – the same definition
[`loo::loo()`](https://mc-stan.org/loo/reference/loo.html) reports, and
*not* the \\p_D\\ of the DIC.

\\\log \mathrm{CPO}\_u^{(2)}\\ exists exactly when \\\Omega^{-1} + H_u\\
is positive definite (recorded in `per_unit$ok`) and
\\\mathrm{lpd}\_u^{(2)}\\ exactly when \\\Omega^{-1} - H_u\\ is. A unit
failing the former drops every estimate to first order over all units
(with a warning), while one failing only the latter contributes its
first-order difference to `p_loo`.

The leverages `k_max`, `k_min`, and `k_sum` read these conditions off
the spectrum of \\-\Omega H_u\\ (`k_max < 1`, `k_min > -1`), with
`k_sum` summing across units to the trace form of \\p_D\\. `p_loo`
(cross-product form) and \\p_D\\ (second-derivative form) agree only in
the correct-specification limit, and printing a result reports the
first-to-second-order gap against its limit \\p_D/2\\ as a free check on
the Taylor truncation. Because the first-order elpd overstates the truth
by \\\tfrac12 p_D\\ in the limit, keep `second_order = TRUE` whenever
models of different dimension are compared.

`type = "auto"` resolves to the marginal per-cluster `"loco"` for
two-level fits and per-subject `"loso"` otherwise. Forcing `"loso"` on a
two-level model scores the *conditional* predictive of Merkle, Furr &
Rabe-Hesketh (2019) instead, and warns. Multigroup units are scored
against their own group's implied moments and identified by case number,
so [`compare()`](https://inlavaan.haziqj.ml/reference/compare.md) pairs
them across fits.

The score follows the fitted likelihood's treatment of exogenous
covariates, i.e. joint under `fixed.x = FALSE`, conditional under
`fixed.x = TRUE` (recorded as `"joint"` or `"conditional"` in the
result's `flavour` field), and the two flavours are never comparable
([`compare()`](https://inlavaan.haziqj.ml/reference/compare.md) refuses
to mix them). A single-level fit with `conditional.x = TRUE` is scored
conditionally too: each row by the density of its outcomes given its
covariates, from the implied intercepts, slopes and residual covariance
of the outcomes. With missing outcomes (`missing = "ml"`) a row is
scored on the outcomes it has. These are the scores of the same model
fitted with `fixed.x = TRUE`, `conditional.x = FALSE` and
`meanstructure = TRUE` (a `conditional.x` fit always has a mean
structure), at the same posterior, and
[`compare()`](https://inlavaan.haziqj.ml/reference/compare.md) accepts
both kinds of fit together.

For composites (`<~`), lavaan fixes the (co)variances of the indicators
at their sample values. Each unit is scored with them recomputed without
it (to first order under missing data), so `p_loo` counts them as
parameters.

A random-slope fit (lavaan's `rv()` modifier; see
[`inlavaan()`](https://inlavaan.haziqj.ml/reference/inlavaan.md)) is
scored leave-one-cluster-out only, conditional on the exogenous
covariates (`flavour` is `"conditional"`).

Supplying `theta`/`Omega` evaluates the LOO at an arbitrary Gaussian
posterior summary (a singular `Omega` is restricted to its
non-degenerate block), the building block for refit-free submodel
scoring. `Sigma` is the deprecated former name of `Omega`, still
accepted through `...` with a warning.

The LOO is stored with the fit when
[`inlavaan()`](https://inlavaan.haziqj.ml/reference/inlavaan.md)'s
`test` includes `"loo"` or `"waic"` (e.g. `test = "full"`), which also
stores the WAIC (see
[`waic()`](https://inlavaan.haziqj.ml/reference/waic.md)) from the same
Taylor pass, or afterwards with `add_loo()`; `loo(fit)` with default
arguments then returns the stored result. Under the default
`test = "standard"` nothing is stored and `loo(fit)` computes it on
demand. That pass is then kept with the fit, so a later `loo(fit)` or
[`waic()`](https://inlavaan.haziqj.ml/reference/waic.md) with default
arguments reuses it, with the same numbers and the same warnings.

The Hessian \\H_u\\ of a row of a single-level model, or of a cluster of
a two-level model with complete data, is computed in closed form in the
data, with only the second derivatives of the model-implied moments
taken by finite differences, once for all units. For the other units
(random slopes, two-level models with missing data, rows of a two-level
model), \\H_u\\ is a central difference of the analytic unit scores.
Only these differences run in parallel (see `cores`). Setting
`options(inlavaan.loo_hessian = "differences")` uses them for every
unit.

Supported models are continuous-indicator models fitted with the `ML`
estimator and without sampling weights, single-level or two-level
(two-level only without composites), single-group or multigroup, with or
without `conditional.x = TRUE`.

**Refused fits.** `loo()` stops with an error for a fit with categorical
data or an estimator other than `ML`, and for a fit with sampling
weights (lavaan's `sampling.weights` argument; the error has class
`inlavaan_loo_weights`). A weighted fit multiplies the log-likelihood of
each case by its sampling weight, but the casewise scores have no
weights, so they would score another model. `loo()` also stops for a
two-level fit with composites (class `inlavaan_loo_composites`), whose
casewise scores leave out the composites.
[`waic()`](https://inlavaan.haziqj.ml/reference/waic.md), `add_loo()`
and `compare(loo = TRUE)` refuse the same fits. For a fit refused for
its sampling weights or its composites,
[`fitMeasures()`](https://inlavaan.haziqj.ml/reference/fitmeasures.md)
leaves out a LOO or WAIC measure that is asked for by name, and warns.
If no other measure is asked for, it stops with the same error. In
`fit.measures` of
[`compare()`](https://inlavaan.haziqj.ml/reference/compare.md), such a
measure is `NA`, with a warning. When the `test` argument of
[`inlavaan()`](https://inlavaan.haziqj.ml/reference/inlavaan.md) asks
for `"loo"`, `"waic"` or `"full"`, such a fit warns, skips the LOO and
the WAIC, and keeps the reason in
`get_inlavaan_internal(fit, "test")$skipped`. A LOO or a WAIC that an
earlier version of INLAvaan stored with such a fit is not used.

**Accuracy.** Against MCMC on four single-level models with 60 to 301
cases, `elpd_loo` was about 0.5 to 2 above the MCMC value, and the gap
per case was larger in the smaller samples. So a difference of about 2
or less between two models can come from the approximation alone. With a
mean structure, centre a covariate whose mean lies far from zero before
the fit: such a covariate biases the second-order terms, and `loo()` may
not warn. The Accuracy paragraph of
[`waic()`](https://inlavaan.haziqj.ml/reference/waic.md) gives the
details.

## References

Alhyari, M., Jamil, H., Montcho, H., & Rue, H. (2026). *Deterministic
leave-one-cluster-out cross-validation for multilevel Bayesian
structural equation models*. arXiv:2609.00670.
[doi:10.48550/arXiv.2609.00670](https://doi.org/10.48550/arXiv.2609.00670)

Merkle, E. C., Furr, D., & Rabe-Hesketh, S. (2019). Bayesian comparison
of latent variable models: Conditional versus marginal likelihoods.
*Psychometrika*, *84*(3), 802–829.
[doi:10.1007/s11336-019-09679-0](https://doi.org/10.1007/s11336-019-09679-0)

## See also

[`fitmeasures()`](https://inlavaan.haziqj.ml/reference/fitmeasures.md),
[`compare()`](https://inlavaan.haziqj.ml/reference/compare.md),
[`inlavaan()`](https://inlavaan.haziqj.ml/reference/inlavaan.md)

## Examples

``` r
# \donttest{
HS.model <- "
  visual  =~ x1 + x2 + x3
  textual =~ x4 + x5 + x6
  speed   =~ x7 + x8 + x9
"
utils::data("HolzingerSwineford1939", package = "lavaan")
fit <- acfa(HS.model, HolzingerSwineford1939, meanstructure = TRUE)
#> ✔ Found the posterior mode in 105 iterations   [118ms]
#> ✔ Applied VB mean correction; max |δ| = 0.54σ  [106ms]
#> ✔ Fitted 30 skew-normal posterior marginals    [296ms]
#> ⠙ Drawing from the posterior and summarising.
#> ✔ Summarised 1,000 draws from the posterior    [353ms]
#> ℹ Computed posterior fit measures: PPP, DIC.

# Leave-one-subject-out (LOSO) from the single fit -- no refitting
res <- loo(fit)
res
#> ── Leave-one-subject-out ───────────────────────── 301 subjects, second-order ──
#> 
#>          Estimate   SE
#> elpd_loo  -3769.1 43.0
#> p_loo        32.6  2.2
#> looic      7538.2 86.1
#> 
#> ── Curvature check ─────────────────────────────────────────────────────────────
#> 
#>   first-to-second-order gap        15.4
#>   pD/2 (trace)                     14.5
#>   excess over pD/2 (trace)        +6.1%
#> 
#> ℹ The gap approaches pD/2 (trace) from above. A large excess says the
#>   second-order expansion has not settled over the sample.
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

# Score a submodel without refitting: condition the Laplace summary on the
# visual ~~ speed covariance being zero, then evaluate at that summary
int <- get_inlavaan_internal(fit)
theta <- int$theta_star
Omega <- int$Omega
p <- which(names(coef(fit)) == "visual~~speed")
theta_c <- theta - Omega[, p] * (theta[p] / Omega[p, p])
Omega_c <- Omega - tcrossprod(Omega[, p]) / Omega[p, p]
loo(fit, theta = theta_c, Omega = Omega_c)
#> ── Leave-one-subject-out ───────────────────────── 301 subjects, second-order ──
#> 
#>          Estimate   SE
#> elpd_loo  -3786.2 45.0
#> p_loo        34.1  2.5
#> looic      7572.4 90.1
#> 
#> ℹ Evaluated at a user-supplied (theta, Sigma) summary.
#> 
#> ── Curvature check ─────────────────────────────────────────────────────────────
#> 
#>   first-to-second-order gap        16.3
#>   pD/2 (trace)                     15.3
#>   excess over pD/2 (trace)        +6.6%
#> 
#> ℹ The gap approaches pD/2 (trace) from above. A large excess says the
#>   second-order expansion has not settled over the sample.

# Two-level models are scored per cluster (LOCO) automatically
utils::data("Demo.twolevel", package = "lavaan")
model2l <- "
  level: 1
    fw =~ y1 + y2 + y3
    fw ~ x1 + x2 + x3
  level: 2
    fb =~ y1 + y2 + y3
    fb ~ w1 + w2
"
fit2l <- asem(model2l, Demo.twolevel, cluster = "cluster",
              meanstructure = TRUE, fixed.x = FALSE)
#> ✔ Found the posterior mode in 194 iterations   [664ms]
#> ✔ Applied VB mean correction; max |δ| = 0.61σ  [290ms]
#> ⠙ Fitting 34/34 skew-normal posterior marginals
#> ⠙ Fitting 34/34 skew-normal posterior marginals
#> ✔ Fitted 34 skew-normal posterior marginals    [1.0s]
#> ⠙ Drawing from the posterior and summarising.
#> ✔ Summarised 1,000 draws from the posterior    [2.3s]
#> ℹ Computed posterior fit measures: PPP, DIC.
loo(fit2l)
#> ── Leave-one-cluster-out ───────────────────────── 200 clusters, second-order ──
#> 
#>          Estimate     SE
#> elpd_loo -23344.2  731.4
#> p_loo        34.4    2.1
#> looic     46688.4 1462.9
#> 
#> ── Curvature check ─────────────────────────────────────────────────────────────
#> 
#>   first-to-second-order gap        17.4
#>   pD/2 (trace)                     16.7
#>   excess over pD/2 (trace)        +4.2%
#> 
#> ℹ The gap approaches pD/2 (trace) from above. A large excess says the
#>   second-order expansion has not settled over the sample.
# }
```
