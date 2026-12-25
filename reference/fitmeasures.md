# Fit Measures for a Latent Variable Model estimated using INLA

Fit Measures for a Latent Variable Model estimated using INLA

## Usage

``` r
# S4 method for class 'INLAvaan'
fitMeasures(object, fit_measures = "all",
  baseline_model = NULL, h1_model = NULL, fm_args,
  output = "vector", level = NULL, ...)

# S4 method for class 'INLAvaan'
fitmeasures(object, fit_measures = "all",
  baseline_model = NULL, h1_model = NULL, fm_args,
  output = "vector", level = NULL, ...)
```

## Arguments

- object:

  An object of class
  [INLAvaan](https://inlavaan.haziqj.ml/reference/INLAvaan-package.md).

- fit_measures:

  If `"all"`, all fit measures available will be returned. If only a
  single or a few fit measures are specified by name, only those are
  computed and returned. The LOO measures `"elpd_loo"`, `"se_loo"`,
  `"p_loo"` and `"looic"` (see
  [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md)), and the WAIC
  measures `"elpd_waic"`, `"se_waic"`, `"p_waic"` and `"waic"` (see
  [`waic()`](https://inlavaan.haziqj.ml/reference/waic.md)), are
  included in `"all"` only when stored with the fit (`test` including
  `"loo"`, `"waic"` or `"full"` in
  [`inlavaan()`](https://inlavaan.haziqj.ml/reference/inlavaan.md), or
  [`add_loo()`](https://inlavaan.haziqj.ml/reference/loo.md)); otherwise
  they are computed on demand when requested by name, and recomputed on
  every call – store the result with `fit <- add_loo(fit)` (or call
  [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md)/[`waic()`](https://inlavaan.haziqj.ml/reference/waic.md)
  directly) for repeated access. For a fit that
  [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) refuses for its
  sampling weights or its composites, a LOO or WAIC measure asked for by
  name is left out with a warning. If no other measure is asked for, the
  call stops with the error of
  [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md). INLAvaan's
  stable spelling `fit.measures` is also accepted.

- baseline_model:

  The baseline (null) model for the incremental fit indices (BCFI, BTLI,
  BNFI). `NULL` (default) fits the independence model automatically, as
  lavaan does. Supply an
  [INLAvaan](https://inlavaan.haziqj.ml/reference/INLAvaan-package.md)
  object to use another baseline, or `FALSE` to skip the incremental
  indices. INLAvaan's stable spelling `baseline.model` is also accepted;
  see
  [`bfit_indices()`](https://inlavaan.haziqj.ml/reference/bfit_indices.md).

- h1_model:

  Ignored (included for compatibility with the lavaan generic).

- fm_args:

  Ignored (included for compatibility with the lavaan generic).

- output:

  Ignored (included for compatibility with the lavaan generic).

- level:

  Ignored (included for compatibility with the lavaan generic).

- ...:

  Additional arguments. Currently supports:

  `rescale`

  :   Character string controlling how the Bayesian chi-square is
      computed, following
      [`blavaan::blavFitIndices()`](https://blavaan.org/reference/blavFitIndices.html).
      Options are `"devM"` (default) which uses the deviance rescaled by
      `pD` from DIC, or `"MCMC"` which uses the classical chi-square
      (`(N-1) * F_ML`) and classical degrees of freedom (`p - npar`) at
      each posterior sample.

## Value

A named numeric vector of fit measures.

## See also

[`bfit_indices()`](https://inlavaan.haziqj.ml/reference/bfit_indices.md),
[`compare()`](https://inlavaan.haziqj.ml/reference/compare.md),
[`diagnostics()`](https://inlavaan.haziqj.ml/reference/diagnostics.md)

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
            silent = TRUE)

# All available fit measures
fitMeasures(fit)
#>         npar   margloglik          ppp          dic        p_dic       BRMSEA 
#>           21    -3838.101        0.000     7551.174       20.000        0.090 
#>    BGammaHat adjBGammaHat          BMc         BCFI         BTLI         BNFI 
#>        0.957        0.923        0.904        0.931        0.903        0.907 

# Specific measures
fitMeasures(fit, c("npar", "dic", "p_dic", "ppp"))
#>     npar      ppp      dic    p_dic 
#>       21    0.000 7551.174   20.000 
# }
```
