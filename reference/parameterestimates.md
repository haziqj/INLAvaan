# Posterior summaries of the parameters as a data frame

The posterior summary of each parameter of an INLAvaan fit, as a numeric
data frame with the rows and the column names of
[`lavaan::parameterEstimates()`](https://rdrr.io/pkg/lavaan/man/parameterEstimates.html).
Use it for your own tables, or to collect the estimates of many fits in
a simulation.
[`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md)
prints the same numbers.

## Usage

``` r
parameterestimates(object, ..., level = 0.95)

parameterEstimates(object, ..., level = 0.95)
```

## Arguments

- object:

  An object of class
  [INLAvaan](https://inlavaan.haziqj.ml/reference/INLAvaan-package.md).
  Any other object, such as a lavaan or blavaan fit, is passed to
  [`lavaan::parameterEstimates()`](https://rdrr.io/pkg/lavaan/man/parameterEstimates.html)
  with all its arguments.

- ...:

  For an INLAvaan fit: `se` and `ci` (`FALSE` drops the columns), and
  the arguments of
  [`lavaan::parameterEstimates()`](https://rdrr.io/pkg/lavaan/man/parameterEstimates.html)
  that choose rows (`remove.eq`, `remove.ineq`, `remove.system.eq`,
  `remove.def`, `remove.nonfree`, `remove.unused`, `remove.step1`,
  `remove.aux`) and `plabel`. Arguments that ask for standardised
  estimates, R-square or other output give an error. `zstat`, `pvalue`,
  `boot.ci.type`, `cov.std`, `fmi.options` and `header` are accepted, so
  that code written for lavaan runs, and change nothing: there is never
  a z or p-value column. For other objects: any argument of
  [`lavaan::parameterEstimates()`](https://rdrr.io/pkg/lavaan/man/parameterEstimates.html).

- level:

  The probability of the equal-tailed credible interval, between 0
  and 1. Defaults to 0.95. Give it by name.

## Value

A data frame of class `c("lavaan.data.frame", "data.frame")`, with one
row per row of
[`lavaan::parameterEstimates()`](https://rdrr.io/pkg/lavaan/man/parameterEstimates.html)
and these columns, in this order: `lhs`, `op`, `rhs`, then `block`,
`level`, `group`, `efa` and `label` where lavaan gives them, then `est`,
`se`, `ci.lower` and `ci.upper`, and `plabel` if asked for. `est`, `se`,
`ci.lower` and `ci.upper` are numeric.

## Details

### Columns

`est` is the posterior mean, `se` the posterior standard deviation, and
`ci.lower` and `ci.upper` the bounds of the equal-tailed credible
interval at `level`. The other columns are those of
[`lavaan::parameterEstimates()`](https://rdrr.io/pkg/lavaan/man/parameterEstimates.html):
`block` and `group` for a model with several groups, `block` and `level`
for a two-level model, and `label` when the model has labels. There is
no z statistic and no p-value.

[`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) gives a
plain data frame. The class `lavaan.data.frame` only makes
[`print()`](https://rdrr.io/r/base/print.html) round the numbers to
three decimals.

### Where the interval comes from

The interval is equal-tailed: its bounds are the quantiles of the
posterior at \\(1 - \mathrm{level})/2\\ and \\(1 + \mathrm{level})/2\\.
A free parameter uses the quantiles of its skew-normal (or normal)
marginal. A covariance, a defined (`:=`) parameter, the variance or
intercept of a composite, or an intercept that the fit centres (see
`centring` in
[`inlavaan_control()`](https://inlavaan.haziqj.ml/reference/inlavaan_control.md))
uses the skew-normal fitted to its posterior draws, or the quantiles of
the draws themselves. The interval is never the mean plus or minus a
multiple of the standard deviation. No random numbers are drawn, so the
same call always gives the same numbers, and the interval at a lower
level lies inside the interval at a higher level.

The bounds of the rows summarised from draws carry Monte Carlo error,
which grows as `level` nears 1, because fewer draws lie in each tail.
For such a level, fit the model with a larger `nsamp`.

### Fixed parameters and other rows

A fixed parameter, such as a loading fixed to 1, has the value it is
fixed at in `est`, 0 in `se`, and both bounds at its value, as in
lavaan. An equality constraint such as `a == b` or `a == 0.8` is built
into the parameters, so the table has no rows for constraints. A defined
parameter that is undefined in almost every draw has `NA` in every
column.

`remove.nonfree = TRUE` keeps the meaning it has in lavaan: it drops
every row that is not a free parameter, so also the scaling parameters
and the variances and intercepts of composites, whose posteriors come
from the draws. To keep every row that has a posterior spread, keep the
rows with `se > 0` instead.

The variance and the intercept of a composite hold their posterior
means, as
[`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md)
shows them. In
[`lavaan::parameterEstimates()`](https://rdrr.io/pkg/lavaan/man/parameterEstimates.html)
they hold the values at the posterior means of the weights.

For a model with random slopes (lavaan's `rv()`), the level-1 regression
that carries a slope is fixed at 0, so it reads 0 in every column. The
slope's own rows are at level 2.

### lavaan and blavaan

INLAvaan exports `parameterEstimates()` and `parameterestimates()`,
which mask those of lavaan when INLAvaan is attached after lavaan. A
call on any object that is not an INLAvaan fit goes to
[`lavaan::parameterEstimates()`](https://rdrr.io/pkg/lavaan/man/parameterEstimates.html)
with all its arguments, so a lavaan or blavaan fit gets what lavaan
gives it. If lavaan is attached after INLAvaan, lavaan's functions mask
these, and an INLAvaan fit then gets only the posterior means. Call
`INLAvaan::parameterestimates()` in that case.

### Fits from earlier versions

Level 0.95 always works, because it reads the stored summary. Another
level needs the posterior draws of the parameters that are summarised
from draws with no skew-normal fitted to them (with
`marginal_method = "gaussian"`, for example). A fit made by an earlier
version did not keep them, so such a call stops. Fit the model again
with `fit <- update(fit)`.

## See also

[`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md),
[`standardisedsolution()`](https://inlavaan.haziqj.ml/reference/standardisedsolution.md),
[`coef()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md),
[`vcov()`](https://inlavaan.haziqj.ml/reference/vcov.md)

## Examples

``` r
HS.model <- "
  visual  =~ x1 + x2 + x3
  textual =~ x4 + x5 + x6
"
utils::data("HolzingerSwineford1939", package = "lavaan")
fit <- acfa(
  HS.model,
  data = HolzingerSwineford1939,
  test = "none",
  nsamp = 100,
  vb_correction = "none",
  silent = TRUE
)

# One row per parameter, with the columns of lavaan::parameterEstimates()
pe <- parameterestimates(fit)
head(pe)
#>       lhs op rhs   est    se ci.lower ci.upper
#> 1  visual =~  x1 1.000 0.000    1.000    1.000
#> 2  visual =~  x2 0.574 0.114    0.360    0.806
#> 3  visual =~  x3 0.725 0.116    0.509    0.964
#> 4 textual =~  x4 1.000 0.000    1.000    1.000
#> 5 textual =~  x5 1.118 0.066    0.994    1.253
#> 6 textual =~  x6 0.931 0.057    0.824    1.048

# 90% credible intervals of the free parameters
parameterestimates(fit, level = 0.90, remove.nonfree = TRUE)
#>        lhs op     rhs   est    se ci.lower ci.upper
#> 2   visual =~      x2 0.574 0.114    0.393    0.766
#> 3   visual =~      x3 0.725 0.116    0.542    0.922
#> 5  textual =~      x5 1.118 0.066    1.013    1.230
#> 6  textual =~      x6 0.931 0.057    0.840    1.028
#> 7       x1 ~~      x1 0.578 0.123    0.380    0.786
#> 8       x2 ~~      x2 1.135 0.109    0.964    1.323
#> 9       x3 ~~      x3 0.868 0.099    0.710    1.035
#> 10      x4 ~~      x4 0.379 0.049    0.301    0.463
#> 11      x5 ~~      x5 0.456 0.059    0.363    0.558
#> 12      x6 ~~      x6 0.363 0.045    0.292    0.439
#> 13  visual ~~  visual 0.816 0.148    0.594    1.077
#> 14 textual ~~ textual 0.986 0.113    0.810    1.181
#> 15  visual ~~ textual 0.398 0.081    0.271    0.536

# Plain numeric columns for a table of your own
pe <- as.data.frame(pe)
pe[pe$op == "=~", c("lhs", "rhs", "est", "ci.lower", "ci.upper")]
#>       lhs rhs       est  ci.lower  ci.upper
#> 1  visual  x1 1.0000000 1.0000000 1.0000000
#> 2  visual  x2 0.5740668 0.3595252 0.8056885
#> 3  visual  x3 0.7250528 0.5089828 0.9636969
#> 4 textual  x4 1.0000000 1.0000000 1.0000000
#> 5 textual  x5 1.1180800 0.9940323 1.2531842
#> 6 textual  x6 0.9310294 0.8236278 1.0478763
```
