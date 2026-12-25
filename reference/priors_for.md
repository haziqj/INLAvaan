# Specify priors for a SEM

Specify priors for a SEM, similar to how
[`blavaan::dpriors()`](https://blavaan.org/reference/dpriors.html)
works.

## Usage

``` r
priors_for(...)
```

## Arguments

- ...:

  Named arguments specifying prior distributions for lavaan parameter
  types.

## Value

A named character vector of prior specifications, where names correspond
to lavaan parameter types (e.g., "lambda", "beta", "theta", etc.) and
values are character strings specifying the prior distribution (e.g.,
`"normal(0,10)"`, `"gamma(1,0.5)[sd]"`, `"gamma(1,1)[prec]"`, etc.).

## Details

This function provides a convenient way to specify prior distributions
for different types of parameters in a structural equation model (SEM).
It uses a registry of default priors for common lavaan parameter types
(e.g., loadings, regressions, residuals, etc.) and allows users to
override these defaults by passing named arguments.

The parameter names, and default settings, are:

- `nu = "normal(0,32)"`: Observed variable intercepts

- `alpha = "normal(0,10)"`: Latent variable intercepts

- `lambda = "normal(0,10)"`: Factor loadings

- `beta = "normal(0,10)"`: Regression coefficients

- `wmat = "normal(0,10)"`: Composite weights (`<~`)

- `theta = "gamma(1,.5)[sd]"`: Residual variances (prior on the standard
  deviation)

- `psi = "gamma(1,.5)[sd]"`: Latent variable variances (prior on the
  standard deviation)

- `rho = "beta(1,1)"`: Correlations (both latent and observed)

- `tau = "normal(0,1.5)"`: Thresholds of binary items. With covariates
  of the factors, the prior is on the thresholds at the means of the
  covariates, also when you set it here or with `prior()`. The entry
  `threshold_prior = "zero"` of
  [`inlavaan_control()`](https://inlavaan.haziqj.ml/reference/inlavaan_control.md)
  puts it at covariates of 0. The loadings of binary items are
  correlations, and the default prior of `lambda` becomes `"beta(1,1)"`
  for them (see the section "Ordinal and binary data" of
  [`inlavaan()`](https://inlavaan.haziqj.ml/reference/inlavaan.md))

Note that the normal distributions are parameterised using standard
deviations, and not variances. For example, `normal(0,10)` means a
normal distribution with mean 0 and standard deviation 10 (not variance
10).

## Scale qualifiers

A prior on a variance parameter (`theta`, `psi`) is a `normal` or a
`gamma` distribution. A qualifier after it states the scale that the
prior is on:

- `[var]`: Prior is on the variance \\\sigma^2\\. Example:
  `"gamma(1,0.5)[var]"` places a Gamma(1, 0.5) prior on the variance. A
  prior with no qualifier is also on the variance.

- `[sd]`: Prior is on the standard deviation \\\sigma\\. Example:
  `"gamma(1,0.5)[sd]"` places a Gamma(1, 0.5) prior on \\\sigma =
  \sqrt{\text{variance}}\\.

- `[prec]`: Prior is on the precision \\\tau = 1/\sigma^2\\. Example:
  `"gamma(1,1)[prec]"` places a Gamma(1, 1) prior on \\\tau =
  1/\text{variance}\\. This corresponds to an Inverse-Gamma prior on the
  variance.

The necessary Jacobian adjustment is applied automatically.

A `normal` prior on a variance, a standard deviation or a precision is
truncated at zero, so that it is a proper distribution on the positive
values. For example, `"normal(0,1)[sd]"` is a half-normal prior on the
standard deviation.

The qualifiers apply to priors on variances only. A qualifier on any
other parameter (a loading, a regression coefficient, an intercept, a
threshold, a correlation or covariance, or a composite weight) is an
error. A `beta` prior is for correlations (`rho`), and a `beta` prior on
a variance is an error.

blavaan reads a `gamma` prior with no qualifier as a prior on the
precision, whereas INLAvaan reads it as a prior on the variance. The
qualifiers `[var]`, `[sd]` and `[prec]` mean the same in both packages,
so use one of them when the same syntax is fitted with both. INLAvaan
shows a message, once per session, when a `gamma` prior on a variance
has no qualifier.

## Priors on correlations

A prior on a covariance, set with `rho` or in the model syntax, is a
prior on the correlation. The usual choice is `beta(a,b)`, stretched to
\\(-1, 1)\\, and `beta(1,1)` is uniform. A `normal` prior is also
possible, and is cut to \\(-1, 1)\\. For example, `"normal(0.3,0.2)"`
favours correlations around 0.3, while `"normal(0,1)"` is nearly flat. A
`gamma` prior allows positive correlations only, and needs a positive
starting value, for example `f1 ~~ start(0.3)*f2`.

The cut takes away part of the mass of the prior (32% for
`"normal(0,1)"`). The posterior does not depend on this constant, but
the marginal log-likelihood does. With `cor_map = "xcpc"` (see
[`inlavaan_control()`](https://inlavaan.haziqj.ml/reference/inlavaan_control.md))
it is corrected for a correlation that is in no equality constraint.
With the default `"tanh"` it is not, so a Bayes factor for or against
such a correlation is off by that mass.

## See also

[`inlavaan()`](https://inlavaan.haziqj.ml/reference/inlavaan.md),
[`acfa()`](https://inlavaan.haziqj.ml/reference/acfa.md),
[`asem()`](https://inlavaan.haziqj.ml/reference/asem.md),
[`agrowth()`](https://inlavaan.haziqj.ml/reference/agrowth.md)

## Examples

``` r
priors_for(nu = "normal(0,10)", lambda = "normal(0,1)", rho = "beta(3,3)")
#>                nu             alpha            lambda              beta 
#>    "normal(0,10)"    "normal(0,10)"     "normal(0,1)"    "normal(0,10)" 
#>              wmat             theta               psi               rho 
#>    "normal(0,10)" "gamma(1,.5)[sd]" "gamma(1,.5)[sd]"       "beta(3,3)" 
#>               tau 
#>   "normal(0,1.5)" 

# Precision-scale prior for residual variances (blavaan-style)
priors_for(theta = "gamma(1,1)[prec]")
#>                 nu              alpha             lambda               beta 
#>     "normal(0,32)"     "normal(0,10)"     "normal(0,10)"     "normal(0,10)" 
#>               wmat              theta                psi                rho 
#>     "normal(0,10)" "gamma(1,1)[prec]"  "gamma(1,.5)[sd]"        "beta(1,1)" 
#>                tau 
#>    "normal(0,1.5)" 

# Half-normal prior on the standard deviations of the latent variables
priors_for(psi = "normal(0,1)[sd]")
#>                nu             alpha            lambda              beta 
#>    "normal(0,32)"    "normal(0,10)"    "normal(0,10)"    "normal(0,10)" 
#>              wmat             theta               psi               rho 
#>    "normal(0,10)" "gamma(1,.5)[sd]" "normal(0,1)[sd]"       "beta(1,1)" 
#>               tau 
#>   "normal(0,1.5)" 
```
