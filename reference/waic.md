# Widely Applicable Information Criterion for INLAvaan Models

Computes the WAIC of a fitted
[INLAvaan](https://inlavaan.haziqj.ml/reference/INLAvaan-package.md)
model in closed form from the fit's Laplace summary – the same per-unit
Taylor quantities behind
[`loo()`](https://inlavaan.haziqj.ml/reference/loo.md), with no
posterior draws and no Monte Carlo error. Single-level models are scored
per subject; two-level models are scored per cluster by default,
matching the units used by
[`loo()`](https://inlavaan.haziqj.ml/reference/loo.md). For a two-level
model `type = "loso"` instead scores the *conditional*
(leave-one-unit-out) WAIC; see Details.

## Usage

``` r
waic(x, ...)

# S3 method for class 'INLAvaan'
waic(
  x,
  type = c("auto", "loso", "loco"),
  units = NULL,
  second_order = TRUE,
  cores = NULL,
  verbose = FALSE,
  ...
)

# S3 method for class 'inlavaan_internal'
waic(
  x,
  type = c("auto", "loso", "loco"),
  units = NULL,
  second_order = TRUE,
  cores = NULL,
  verbose = FALSE,
  ...
)

# S3 method for class 'inlavaan_waic'
print(x, ...)

# S3 method for class 'inlavaan_waic'
summary(object, ...)
```

## Arguments

- x:

  A fitted
  [INLAvaan](https://inlavaan.haziqj.ml/reference/INLAvaan-package.md)
  object (or its `inlavaan_internal` list).

- ...:

  Not used.

- type:

  Unit type: `"auto"` (default) resolves to per-subject for single-level
  models and per-cluster (marginal WAIC) for two-level models. `"loso"`
  on a two-level model scores the conditional (leave-one-unit-out) WAIC
  instead (with a warning; see Details); `"loco"` cannot be forced on a
  model without clusters.

- units:

  Optional integer vector of unit indices to score; defaults to all
  units.

- second_order:

  Logical; include the second-order (Hessian) terms (default `TRUE`).
  `FALSE` gives the first-order WAIC, which equals the first-order LOO
  exactly – and inherits its bias: a first-order score overstates the
  elpd by \\\tfrac12 p_D\\ in the limit, so candidates of different
  dimension cannot be compared on it (see
  [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md)).

- cores:

  Number of cores for differentiating the unit scores. The default
  `NULL` runs serially; parallelism must be requested explicitly.

- verbose:

  Logical; print progress (default `FALSE`).

- object:

  A fitted
  [INLAvaan](https://inlavaan.haziqj.ml/reference/INLAvaan-package.md)
  object, or an `inlavaan_waic` result.

## Value

An object of class `inlavaan_waic`: a list with `per_unit` (pointwise
`lpd`, `p_waic`, `elpd_waic`, with the same `unit`/`group`
identification as
[`loo()`](https://inlavaan.haziqj.ml/reference/loo.md)), `estimates`
(matrix with rows `elpd_waic`, `p_waic`, `waic` and columns `Estimate`,
`SE`), `type`, `flavour`, `n_units`, `n_groups`, `n_lpd_ok` (units whose
second-order lpd exists), `second_order` (whether it was requested) and
`use_second` (whether it was used).
[`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md) is
an alias for [`print()`](https://rdrr.io/r/base/print.html): it prints
the same output and returns the result invisibly.

## Details

Writing \\\ell_u(\theta) = \log p(y_u \mid \theta)\\ and expanding it to
second order about \\\theta^\*\\, with the posterior taken as
\\N(\theta^\*, \Omega)\\, both WAIC terms are available in closed form.
\\\theta^\*\\ is the mode moved by the VB correction (see
`vb_correction` in
[`inlavaan()`](https://inlavaan.haziqj.ml/reference/inlavaan.md)), the
same centre as in
[`loo()`](https://inlavaan.haziqj.ml/reference/loo.md). The pointwise
log predictive density \\\mathrm{lpd}\_u\\ is the same Gaussian integral
[`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) computes, and the
penalty is the polynomial \$\$p\_{\mathrm{waic},u} =
\mathrm{Var}\[\ell_u(\theta)\] = s_u^\top \Omega\\ s_u + \tfrac12
\mathrm{tr}\\\left\[(H_u \Omega)^2\right\],\$\$ with \\s_u\\ and \\H_u\\
the unit's score and Hessian. Then \\\mathrm{elpd}\_{\mathrm{waic}} =
\sum_u (\mathrm{lpd}\_u - p\_{\mathrm{waic},u})\\ and \\\mathrm{WAIC} =
-2\\ \mathrm{elpd}\_{\mathrm{waic}}\\.

**Existence.** \\p\_{\mathrm{waic},u}\\ is a polynomial in the posterior
moments, so unlike the lpd and log CPO integrals of
[`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) it is finite for
every unit and carries no condition of its own. The second-order WAIC
therefore exists exactly where its lpd term does: where \\\Omega^{-1} -
H_u\\ is positive definite, equivalently \\k\_{\min} \> -1\\ for the
spectrum \\k\\ of \\-\Omega H_u\\. The log CPO condition \\k\_{\max} \<
1\\ is irrelevant here, since the WAIC reads no case-deletion term: a
unit whose deleted posterior is improper can still carry an exact
second-order WAIC. Where the lpd term fails, every estimate is reported
at *first order over all units* and warns –
\\\mathrm{elpd}\_{\mathrm{waic}}\\ is a headline predictive score, and
mixing two Taylor orders within one reported number is exactly what
[`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) refuses for
\\\mathrm{elpd}\_{\mathrm{loo}}\\ (the mixed alternative is reserved for
`p_loo`, a secondary diagnostic). That fallback is exact rather than
merely lower-order: the identity \\\mathrm{lpd}^{(1)}\_u -
p^{(1)}\_{\mathrm{waic},u} = \log \mathrm{CPO}^{(1)}\_u\\ holds
pointwise, so the first-order WAIC *is* the first-order LOO score. No
other threshold is applied: as in
[`loo()`](https://inlavaan.haziqj.ml/reference/loo.md), existence is the
only condition the package acts on.

The same model restrictions as
[`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) apply. `waic()`
stops with an error for a fit with categorical data or an estimator
other than `ML`, and for a fit with sampling weights (lavaan's
`sampling.weights` argument; the error has class
`inlavaan_loo_weights`), whose weighted log-likelihood the casewise
scores do not follow, and for a two-level fit with composites (class
`inlavaan_loo_composites`). The flavour rule applies too: fits with
`fixed.x = TRUE` or `conditional.x = TRUE` are scored conditionally on
the exogenous covariates, fits with `fixed.x = FALSE` jointly (see
[`loo()`](https://inlavaan.haziqj.ml/reference/loo.md)). For composites,
\\p\_{\mathrm{waic}}\\ also counts the indicator (co)variances that
lavaan fixes at their sample values, as `p_loo` does.

**Accuracy.** The WAIC and the LOO were checked against MCMC (blavaan,
with the same stated priors) on four single-level models with 60 to 301
cases, each fitted with and without a mean structure: the three-factor
model of `HolzingerSwineford1939`, a two-factor model on 60 of its rows,
the Political Democracy model, and a two-factor model with a covariate
(centred when the model has a mean structure). On every model,
`elpd_waic` and `elpd_loo` were about 0.5 to 2 above the MCMC values,
and `p_waic` was a little lower. The gap per case was larger in the
smaller samples. So a difference in elpd of about 2 or less between two
models can come from the approximation alone; compare such models with
MCMC if the choice matters. With a mean structure, a covariate whose
mean lies several of its standard deviations away from zero makes the
intercepts, the loadings and the slopes strongly correlated, and their
posterior curved. The second-order terms are then biased, by several
units of elpd in the model tested, and neither `waic()` nor
[`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) warns (the fit
itself may warn; see
[`diagnostics()`](https://inlavaan.haziqj.ml/reference/diagnostics.md)).
Further from zero, some units have no second-order term, and the
estimates fall to first order with a warning. Centring such a covariate
(subtracting its mean) before the fit avoids this, and changes only the
meaning of the intercepts.

**Marginal vs conditional WAIC (two-level models).** The default
per-cluster scoring is the *marginal* WAIC, which corresponds to
leave-one-cluster-out cross-validation – prediction for a *new* cluster.
Setting `type = "loso"` scores the *conditional* WAIC, corresponding to
leave-one-unit-out – prediction for a new observation within an
*observed* cluster. The two answer different questions and are easily
conflated (Merkle, Furr & Rabe-Hesketh, 2019); the per-cluster marginal
is the usual model-comparison target, so it is the default, and
`type = "loso"` warns. This matches `loo(type = "loso")` – the two read
the same estimand off the same expansion.

When [`inlavaan()`](https://inlavaan.haziqj.ml/reference/inlavaan.md)'s
`test` includes `"loo"` or `"waic"` (e.g. `test = "full"`), the WAIC is
derived at fit time from the same Taylor pass as the LOO at no extra
cost and stored with the fit: `waic(fit)` then returns the stored result
when called with default arguments, and
[`fitmeasures()`](https://inlavaan.haziqj.ml/reference/fitmeasures.md)
reports `waic`, `p_waic`, `se_waic` as part of `"all"` for free. Under
the default `test = "standard"` nothing is stored and `waic(fit)`
computes it on demand, or reuses the pass of an earlier `loo(fit)`,
which is kept with the fit. If the `loo` package is attached it masks
this generic, but dispatch on INLAvaan objects continues to work.

## See also

[`loo()`](https://inlavaan.haziqj.ml/reference/loo.md),
[`fitmeasures()`](https://inlavaan.haziqj.ml/reference/fitmeasures.md)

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
#> ✔ Found the posterior mode in 105 iterations   [99ms]
#> ✔ Applied VB mean correction; max |δ| = 0.54σ  [82ms]
#> ✔ Fitted 30 skew-normal posterior marginals    [265ms]
#> ⠙ Drawing from the posterior and summarising.
#> ⠹ Computing fit indices (PPP/DIC).
#> ✔ Summarised 1,000 draws from the posterior    [294ms]
#> ℹ Computed posterior fit measures: PPP, DIC.
waic(fit)
#> ── WAIC from the Laplace summary ───────────────── 301 subjects, second-order ──
#> 
#>           Estimate   SE
#> elpd_waic  -3769.0 43.0
#> p_waic        32.5  2.1
#> waic        7538.1 86.0
# }
```
