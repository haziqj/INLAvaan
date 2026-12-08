# Item response theory parameters of binary items

Gives the discrimination and the difficulty of each item of a factor
model of binary items, from the posterior of its standardised loadings
and thresholds.

## Usage

``` r
irt_parameters(object, level = 0.95, nsamp = 4000)
```

## Arguments

- object:

  A fit of class
  [INLAvaan](https://inlavaan.haziqj.ml/reference/INLAvaan-package.md)
  whose items are all binary (see the section "Ordinal and binary data"
  of [`inlavaan()`](https://inlavaan.haziqj.ml/reference/inlavaan.md)).

- level:

  The level of the credible intervals. Default 0.95.

- nsamp:

  The number of posterior draws. Default 4000.

## Value

A data frame with a row for each item and the columns `item`, `factor`,
`a` (the discrimination), `a.lower`, `a.upper`, `b` (the difficulty),
`b.lower` and `b.upper`.

## Details

For item \\j\\, with standardised loading \\\lambda_j\\ and threshold
\\\tau_j\\, the parameters are \$\$a_j = \frac{c \lambda_j}{\sqrt{1 -
\lambda_j^2}}, \quad b_j = \frac{\tau_j}{\lambda_j},\$\$ so that the
probability of the second category is \\F\\a_j (\eta - b_j)\\\\, for a
factor \\\eta\\ with mean 0 and variance 1. Under the probit link \\F\\
is the normal distribution function and \\c = 1\\: the two-parameter
normal ogive model. With `link = "logit"` \\F\\ is the logistic
distribution function and \\c = \pi / \sqrt{3}\\: the two-parameter
logistic (2PL) model.

The estimates are posterior medians, where
[`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md)
gives posterior means. A difficulty divides by the loading, so it has no
posterior mean when the loading can be zero, however unlikely that is. A
discrimination has the same problem when the loading can reach 1. An
average of draws is then ruled by the few most extreme ones, while the
median and the interval are stable.

## See also

[`inlavaan()`](https://inlavaan.haziqj.ml/reference/inlavaan.md),
[`parameterestimates()`](https://inlavaan.haziqj.ml/reference/parameterestimates.md)

## Examples

``` r
# \donttest{
# The two-parameter logistic model for five items of the LSAT
fit <- acfa("ability =~ y1 + y2 + y3 + y4 + y5", lsat6, ordered = TRUE,
            std.lv = TRUE, link = "logit", silent = TRUE)
irt_parameters(fit)
#>  item  factor     a a.lower a.upper      b b.lower b.upper
#>    y1 ability 0.777   0.321   1.356 -3.528  -7.985  -2.305
#>    y2 ability 0.703   0.382   1.133 -1.399  -2.452  -0.948
#>    y3 ability 0.859   0.507   1.480 -0.287  -0.538  -0.108
#>    y4 ability 0.667   0.353   1.085 -1.907  -3.465  -1.286
#>    y5 ability 0.640   0.252   1.126 -3.188  -7.621  -2.049
#> # ℹ Posterior medians, with 95% credible intervals
#> 
# }
```
