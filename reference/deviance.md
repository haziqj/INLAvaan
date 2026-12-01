# Deviance for INLAvaan Models

Extract the (Bayesian) deviance of a fitted `INLAvaan` model. Unlike
lavaan, which has no `deviance()` method, this follows the
BUGS/JAGS/Stan convention: "deviance" is \\-2\\ times the
log-likelihood, summarised over the posterior.

## Usage

``` r
# S3 method for class 'INLAvaan'
deviance(object, type = c("mean", "plugin"), ...)
```

## Arguments

- object:

  An object of class
  [INLAvaan](https://inlavaan.haziqj.ml/reference/INLAvaan-package.md).

- type:

  Character. `"mean"` (default) returns the posterior mean deviance
  \\\bar{D} = E\[-2\log p(y \mid \theta)\]\\, averaged over posterior
  draws. `"plugin"` returns the deviance evaluated at the centre of the
  posterior approximation, \\\hat{D} = -2\log p(y \mid \hat\theta)\\
  (matching `-2 * logLik(object, type = "plugin")`). INLAvaan
  approximates the posterior on a transformed scale (variances on the
  log scale, for example), and \\\hat\theta\\ is the mean after the VB
  correction on that scale, or the mode with `vb_correction = "none"`,
  mapped back to the model parameters. It is close to the posterior
  means that `coef(object)` returns, but it is not the same point. Both
  require the model to have been fitted with a `test` that includes
  `"dic"` (the default `"standard"` does).

- ...:

  Currently unused.

## Value

A length-one numeric of class `inlavaan_deviance`, with the effective
number of parameters (`pD`) and `DIC` attached as attributes.

## Details

\\\bar{D}\\ and \\\hat{D}\\ are the two ingredients of the Deviance
Information Criterion, \\DIC = \bar{D} + p_D\\ where \\p_D = \bar{D} -
\hat{D}\\ is the effective number of parameters. Use
[`compare()`](https://inlavaan.haziqj.ml/reference/compare.md) to
compare models by DIC (or Bayes factors, or LOO/WAIC) rather than
comparing raw deviances directly.

This \\p_D\\ is estimated from the posterior draws.
[`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) reaches the same
quantity in closed form as `pd_trace`, the trace \\\mathrm{tr}(\Sigma
\mathcal{I})\\; the two routes estimate one target but do not agree
exactly in a finite sample. Neither is `p_loo`, which estimates
something else entirely (see
[`loo()`](https://inlavaan.haziqj.ml/reference/loo.md)).

## See also

[`logLik()`](https://inlavaan.haziqj.ml/reference/logLik.md),
[`compare()`](https://inlavaan.haziqj.ml/reference/compare.md)

## Examples

``` r
# \donttest{
HS.model <- "
  visual  =~ x1 + x2 + x3
  textual =~ x4 + x5 + x6
  speed   =~ x7 + x8 + x9
"
utils::data("HolzingerSwineford1939", package = "lavaan")
fit <- acfa(HS.model, HolzingerSwineford1939, std.lv = TRUE, nsamp = 100,
            test = "standard", silent = TRUE)

deviance(fit)
#> Deviance: 7531.009
#> # ℹ pD = 19.835, DIC = 7550.844
#> 
attr(deviance(fit), "DIC")
#> [1] 7550.844
# }
```
