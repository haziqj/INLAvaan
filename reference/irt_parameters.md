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

A data frame with three rows for each item (`par` is `"a"`, the
discrimination, `"b"`, the difficulty, or `"d"`, the intercept), and the
columns `item`, `factor`, `par`, `est`, `mad`, `ci.lower` and
`ci.upper`.

## Details

For item \\j\\, with standardised loading \\\lambda_j\\ and threshold
\\\tau_j\\, the parameters are \$\$a_j = \frac{c \lambda_j}{\sqrt{1 -
\lambda_j^2}}, \quad b_j = \frac{\tau_j}{\lambda_j}, \quad d_j = -a_j
b_j,\$\$ so that the probability of the second category is \\F\\a_j
(\eta - b_j)\\ = F(a_j \eta + d_j)\\, for a factor \\\eta\\ with mean 0
and variance 1. Under the probit link \\F\\ is the normal distribution
function and \\c = 1\\: the two-parameter normal ogive model. With
`link = "logit"` \\F\\ is the logistic distribution function and \\c =
\pi / \sqrt{3}\\: the two-parameter logistic (2PL) model.

The estimate is the posterior median, and `mad` is the median absolute
deviation, scaled to the SD of a normal distribution. Means and SDs are
not given: a loading near 1 gives a very large discrimination, and a
loading near 0 a very large difficulty of either sign.

## See also

[`inlavaan()`](https://inlavaan.haziqj.ml/reference/inlavaan.md),
[`parameterestimates()`](https://inlavaan.haziqj.ml/reference/parameterestimates.md)

## Examples

``` r
# \donttest{
# Four binary items from a two-parameter logistic model
set.seed(1)
eta <- rnorm(500)
a <- c(1.5, 1, 0.8, 1.2)
b <- c(-0.5, 0, 0.5, 1)
items <- sapply(1:4, function(j) rbinom(500, 1, plogis(a[j] * (eta - b[j]))))
dat <- as.data.frame(items)
fit <- acfa("f =~ V1 + V2 + V3 + V4", dat, ordered = TRUE, std.lv = TRUE,
            link = "logit", silent = TRUE)
irt_parameters(fit)
#>    item factor par        est        mad   ci.lower    ci.upper
#> 1    V1      f   a  1.8340335 0.55203479  1.1074612  4.08882645
#> 2    V1      f   b -0.4023534 0.09871668 -0.6269061 -0.23964089
#> 3    V1      f   d  0.7595547 0.19619701  0.4221778  1.43032347
#> 4    V2      f   a  0.7373574 0.17475511  0.4285510  1.13476683
#> 5    V2      f   b -0.2072048 0.14277213 -0.5381581  0.06354467
#> 6    V2      f   d  0.1521356 0.10110624 -0.0440377  0.35671895
#> 7    V3      f   a  0.8511860 0.18328480  0.5231431  1.30113344
#> 8    V3      f   b  0.3593312 0.13610135  0.1195421  0.68816787
#> 9    V3      f   d -0.3059172 0.10711539 -0.5122772 -0.10410524
#> 10   V4      f   a  0.9783818 0.22445742  0.5754650  1.50236550
#> 11   V4      f   b  1.0533341 0.21208252  0.7336172  1.66515958
#> 12   V4      f   d -1.0357804 0.13649006 -1.3312453 -0.78951108
# }
```
