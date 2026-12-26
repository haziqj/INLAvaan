# Compare Bayesian Models Fitted with INLAvaan

Compare two or more Bayesian SEM fitted with INLAvaan, reporting
model-fit statistics and (optionally) fit indices side by side.

## Usage

``` r
compare(x, y, ..., fit.measures = NULL, loo = FALSE)

# S4 method for class 'INLAvaan'
compare(x, y, ..., fit.measures = NULL, loo = FALSE)

# S4 method for class 'INLAvaan'
anova(object, ...)
```

## Arguments

- x, y, ...:

  Two or more
  [INLAvaan](https://inlavaan.haziqj.ml/reference/INLAvaan-package.md)
  (or `inlavaan_internal`) objects fitted to the same data.

- fit.measures:

  Character vector of additional fit-measure names to include (e.g.
  `"BRMSEA"`, `"BCFI"`). Use `"all"` to include every measure returned
  by [fitMeasures()](https://rdrr.io/pkg/lavaan/man/fitMeasures.html).
  The default (`NULL`) shows only the core comparison statistics.

- loo:

  Logical; if `TRUE`, compare models by leave-one-out cross-validation
  with paired standard errors (see Details). Defaults to `FALSE`.

- object:

  An
  [INLAvaan](https://inlavaan.haziqj.ml/reference/INLAvaan-package.md)
  object (the `anova()` method, which is disabled and redirects to
  `compare()`).

## Value

A data frame of class `compare.inlavaan_internal` containing model fit
statistics, sorted by descending marginal log-likelihood (or by
descending ELPD when `loo = TRUE`).

## Details

All models appear in the comparison table. When incremental fit indices
(BCFI, BTLI, BNFI) are requested via `fit.measures`, they are scaled
against the independence (null) model, fitted once on the data of the
first model and shared by every model in the table (see
[`bfit_indices()`](https://inlavaan.haziqj.ml/reference/bfit_indices.md)).

The default table always includes:

- **npar**: Number of free parameters.

- **Marg.Loglik**: Approximated marginal log-likelihood.

- **logBF**: Natural-log Bayes factor relative to the best model.

- **DIC** / **pD**: Deviance Information Criterion and effective number
  of parameters (when the fit computed the DIC, i.e. `test` included
  `"dic"` during fitting; the default `"standard"` does).

Fit all models with the same `vb_correction` setting. `compare()` warns
when they differ.

The marginal log-likelihood normalises each prior on its own range, and
does not divide by the prior probability that the model-implied
covariance matrix is positive definite. The estimates do not depend on
this constant, but a Bayes factor between models with different
covariance structures leaves out the difference of their constants.
Merkle et al. (2023) call a prior that the positive definite requirement
changes in this way opaque, and show its effect on a Bayes factor.

With `control = list(cor_map = "xcpc")` (see
[`inlavaan_control()`](https://inlavaan.haziqj.ml/reference/inlavaan_control.md)),
the marginal log-likelihood divides the prior of each correlation block
by its mass on the positive definite matrices, so that a Bayes factor
between models with different correlation blocks is that of proper
priors. With `beta(1,1)` priors the mass is exact for most blocks (for
example `pi^2 / 16` for three variables that all correlate), and it is
computed numerically otherwise. A block that keeps the tanh map, because
of an equality constraint for example, is not normalised. When a fit has
a normalised block, `compare()` warns if another fit used the tanh map
on a block, or if the fits do not leave the same blocks unnormalised.

For binary items with covariates, the prior of a threshold is at the
means of the covariates of that model, or at covariates of 0 (see
`threshold_prior` in
[`inlavaan_control()`](https://inlavaan.haziqj.ml/reference/inlavaan_control.md)).
Use the same setting in all models, because a Bayes factor between two
settings compares the priors too.

Marginal likelihoods, Bayes factors and DIC of fits with composites
(`<~`) treat the indicator (co)variances that lavaan fixes at their
sample values as known, so `compare()` warns unless all models fix the
same ones. The LOO comparison (`loo = TRUE`) remains valid across such
models.

Set `fit.measures` to a character vector of measure names (anything
returned by
[fitMeasures()](https://rdrr.io/pkg/lavaan/man/fitMeasures.html)) to
append extra columns. Use `fit.measures = "all"` to include every
available measure. For a fit that
[`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) refuses because
of its sampling weights or its composites, a LOO or WAIC measure asked
for in `fit.measures` is `NA`, with a warning.

Set `loo = TRUE` to compare models by leave-one-out cross-validation
(see [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md)). This
appends **ELPD** / **SE** (the Taylor expected log predictive density
and its standard error), **p_loo**, and, against the best-ELPD model,
the difference **elpd_diff** with its *paired* standard error
**se_diff** computed from the pointwise contributions (the appropriate
uncertainty for nested or same-data comparisons). Every model is scored
at one common Taylor order, the lowest any of them can supply: if some
unit of some model has no second-order term, all models are compared at
first order, since otherwise a change of estimator between models would
read as a difference between the models themselves. The order used is
stated when the table is printed. The table is then sorted by descending
ELPD. All models must be fitted to the same data with matching units;
units are paired by id rather than by row order, so fits that stack
groups differently – a pooled fit against a multigroup fit, or
multigroup fits with different group orderings – still pair up unit by
unit. For missing-data (FIML) fits, "the same data" also means the same
observed entries: each unit is scored on the entries it has, so
comparisons require identical missingness patterns across models. All
models must also share the score flavour (see
[`loo()`](https://inlavaan.haziqj.ml/reference/loo.md)): mixing fits
with modelled covariates (`fixed.x = FALSE`, joint scores) and fixed
covariates (`fixed.x = TRUE`, conditional scores) is refused. Joint
scores additionally require identical variable sets across models, while
conditional scores require only matching outcome variables – covariate
sets may differ, which is the covariate-selection setting. Stored LOO
results (`test` including `"loo"` or `"full"`, or
[`add_loo()`](https://inlavaan.haziqj.ml/reference/loo.md)) are reused.
A fit that [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md)
refuses, such as one with sampling weights or a two-level one with
composites, is refused here too.

`compare()` warns when the models do not score the same variables, for
instance when a variable is a covariate in one model and an outcome in
another, or when the models differ in `fixed.x`. Their covariates may
differ. Without `loo = TRUE` it also warns when the fits do not have the
same number of observations, or have other data of the outcomes: other
rows, because a missing covariate removes its row, or another scale,
because only some of the fits have `std.ov = TRUE`. The order of the
rows does not matter.

When any of the models has random slopes (lavaan's `rv()` modifier; see
[`inlavaan()`](https://inlavaan.haziqj.ml/reference/inlavaan.md)),
`compare()` aborts unless all the models were fitted with
`fixed.x = TRUE`, score the same outcome variables, and share one
`integration.ngh` on the quadrature route. Their covariates may differ.
The fixed-slope model (the same path without `rv()`) is a valid
comparator for testing a random slope.

`anova()` is disabled for `INLAvaan` fits – there is no direct Bayesian
analogue of the classical likelihood-ratio test – and points here
instead.

## References

<https://lavaan.ugent.be/tutorial/groups.html>

Merkle, E. C., Ariyo, O., Winter, S. D., & Garnier-Villarreal, M.
(2023). Opaque prior distributions in Bayesian latent variable models.
*Methodology*, *19*(3), 228–255.
[doi:10.5964/meth.11167](https://doi.org/10.5964/meth.11167)

## See also

[`fitmeasures()`](https://inlavaan.haziqj.ml/reference/fitmeasures.md),
[`bfit_indices()`](https://inlavaan.haziqj.ml/reference/bfit_indices.md)

## Examples

``` r
# \donttest{
# Model comparison on multigroup analysis (measurement invariance)
HS.model <- "
  visual  =~ x1 + x2 + x3
  textual =~ x4 + x5 + x6
  speed   =~ x7 + x8 + x9
"
utils::data("HolzingerSwineford1939", package = "lavaan")

# Configural invariance
fit1 <- acfa(HS.model, data = HolzingerSwineford1939, group = "school")
#> ✔ Found the posterior mode in 138 iterations   [473ms]
#> ✔ Applied VB mean correction; max |δ| = 0.61σ  [286ms]
#> ⠙ Fitting 17/60 skew-normal posterior marginals
#> ⠙ Fitting 60/60 skew-normal posterior marginals
#> ✔ Fitted 60 skew-normal posterior marginals    [1.4s]
#> ⠙ Drawing from the posterior and summarising.
#> ✔ Summarised 1,000 draws from the posterior    [527ms]
#> ℹ Computed posterior fit measures: PPP, DIC.
#> Warning: The diagnostic checks flagged 2 potential issues, which concern the posterior
#> approximation:
#> ✖ Heavy tails for `speed=~x9`, `speed=~x9.g2`: the density is still over 5% of
#>   its peak 4σ either side of the mode, where the scan ends, so the tails beyond
#>   rest on the extrapolation of the skew-normal.
#> ℹ A loading with heavy tails can mean that the marker of its factor loads
#>   weakly; try `std.lv = TRUE`.
#> ✖ The posterior SD is probably too small for `visual~~visual` (16.90),
#>   `visual=~x3` (15.96), `visual=~x2` (10.15) and 2 others: the posterior curves
#>   away from the default scan (ridge bend > 1).
#> ℹ Refit with `marginal_scan = "laplace"` for more accurate posterior SDs. It is
#>   slower. `marginal_laplace_fallback = TRUE` rescans only the bent marginals.
#> ℹ For details run `diagnostics()` on the fit, for example
#>   `diagnostics(fit, type = "flagged")`; `?diagnostics` explains each check.

# Weak invariance
fit2 <- acfa(
  HS.model,
  data = HolzingerSwineford1939,
  group = "school",
  group.equal = "loadings"
)
#> ✔ Found the posterior mode in 121 iterations   [428ms]
#> ✔ Applied VB mean correction; max |δ| = 0.42σ  [259ms]
#> ⠙ Fitting 17/54 skew-normal posterior marginals
#> ⠙ Fitting 54/54 skew-normal posterior marginals
#> ✔ Fitted 54 skew-normal posterior marginals    [1.3s]
#> ⠙ Drawing from the posterior and summarising.
#> ✔ Summarised 1,000 draws from the posterior    [526ms]
#> ℹ Computed posterior fit measures: PPP, DIC.

# Strong invariance
fit3 <- acfa(
  HS.model,
  data = HolzingerSwineford1939,
  group = "school",
  group.equal = c("intercepts", "loadings")
)
#> ✔ Found the posterior mode in 120 iterations   [411ms]
#> ✔ Applied VB mean correction; max |δ| = 0.33σ  [220ms]
#> ⠙ Fitting 18/48 skew-normal posterior marginals
#> ⠙ Fitting 48/48 skew-normal posterior marginals
#> ✔ Fitted 48 skew-normal posterior marginals    [1.0s]
#> ⠙ Drawing from the posterior and summarising.
#> ✔ Summarised 1,000 draws from the posterior    [562ms]
#> ℹ Computed posterior fit measures: PPP, DIC.

# Compare models (fit1 = configural = baseline, always first argument)
compare(fit1, fit2, fit3)
#> Bayesian Model Comparison (INLAvaan)
#> Models ordered by marginal log-likelihood
#> 
#>  Model npar Marg.Loglik   logBF      DIC     pD
#>   fit3   48   -3889.775   0.000 7508.596 47.646
#>   fit2   54   -3907.471 -17.696 7480.774 53.686
#>   fit1   60   -3926.870 -37.095 7483.259 58.582

# With extra fit measures
compare(fit1, fit2, fit.measures = c("BRMSEA", "BMc"))
#> Bayesian Model Comparison (INLAvaan)
#> Models ordered by marginal log-likelihood
#> 
#>  Model npar Marg.Loglik   logBF      DIC     pD BRMSEA    BMc
#>   fit1   60   -3926.870 -19.399 7483.259 58.582 0.0954 0.8932
#>   fit2   54   -3907.471   0.000 7480.774 53.686 0.0926 0.8896

# With incremental indices (baseline = fit1, passed to fitMeasures())
compare(fit1, fit2, fit3, fit.measures = c("BCFI", "BTLI"))
#> Bayesian Model Comparison (INLAvaan)
#> Models ordered by marginal log-likelihood
#> 
#>  Model npar Marg.Loglik   logBF      DIC     pD   BCFI   BTLI
#>   fit1   60   -3926.870 -37.095 7483.259 58.582 0.9231 0.8879
#>   fit2   54   -3907.471 -17.696 7480.774 53.686 0.9204 0.8944
#>   fit3   48   -3889.775   0.000 7508.596 47.646 0.8821 0.8593
# }
```
