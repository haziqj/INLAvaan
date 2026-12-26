# Positive Definite Correlations with the xcpc Map

By default (`cor_map = "tanh"`) INLAvaan puts each free correlation
through its own hyperbolic tangent. Each correlation then lies in \\(-1,
1)\\, but a matrix of such correlations need not be positive definite.
The option `control = list(cor_map = "xcpc")` maps each block of
correlations jointly, through the extended CPC map, onto the positive
definite correlation matrices, so every prior and posterior draw is a
valid correlation matrix.

## A five-factor CFA

We simulate \\n = 100\\ observations from a CFA with five highly
correlated factors and fit it under both maps.

``` r

pop <- "
  f1 =~ 0.7*y1  + 0.7*y2  + 0.7*y3
  f2 =~ 0.7*y4  + 0.7*y5  + 0.7*y6
  f3 =~ 0.7*y7  + 0.7*y8  + 0.7*y9
  f4 =~ 0.7*y10 + 0.7*y11 + 0.7*y12
  f5 =~ 0.7*y13 + 0.7*y14 + 0.7*y15
  f1 ~~ 0.8*f2 + 0.7*f3 + 0.6*f4 + 0.7*f5
  f2 ~~ 0.8*f3 + 0.7*f4 + 0.6*f5
  f3 ~~ 0.8*f4 + 0.7*f5
  f4 ~~ 0.8*f5
"
dat <- lavaan::simulateData(pop, sample.nobs = 100, standardized = TRUE)

mod <- "
  f1 =~ y1  + y2  + y3
  f2 =~ y4  + y5  + y6
  f3 =~ y7  + y8  + y9
  f4 =~ y10 + y11 + y12
  f5 =~ y13 + y14 + y15
"
fit_tanh <- acfa(mod, dat, std.lv = TRUE)
#> ✔ Found the posterior mode in 55 iterations    [246ms]
#> ✔ Applied VB mean correction; max |δ| = 0.35σ  [152ms]
#> ⠙ Fitting 20/40 skew-normal posterior marginals
#> ⠙ Fitting 40/40 skew-normal posterior marginals
#> ✔ Fitted 40 skew-normal posterior marginals    [734ms]
#> ⠙ Drawing from the posterior and summarising.
#> ✔ Summarised 1,000 draws from the posterior    [384ms]
#> ℹ Computed posterior fit measures: PPP, DIC.
#> Warning message:
#> The diagnostic checks flagged 1 potential issue, which concerns the posterior
#> approximation:
#> ✖ The covariance matrix of the latent variables (`psi`) is not positive definite
#>   in 26.9% of the posterior draws; summaries computed from the draws include
#>   them.
#> ℹ For details run `diagnostics()` on the fit, for example
#>   `diagnostics(fit, type = "flagged")`; `?diagnostics` explains each check.
fit_xcpc <- acfa(mod, dat, std.lv = TRUE, control = list(cor_map = "xcpc"))
#> ✔ Found the posterior mode in 41 iterations    [238ms]
#> ✔ Applied VB mean correction; max |δ| = 0.39σ  [166ms]
#> ⠙ Fitting 19/40 skew-normal posterior marginals
#> ⠙ Fitting 40/40 skew-normal posterior marginals
#> ✔ Fitted 40 skew-normal posterior marginals    [737ms]
#> ⠙ Drawing from the posterior and summarising.
#> ✔ Summarised 1,000 draws from the posterior    [425ms]
#> ℹ Computed posterior fit measures: PPP, DIC.
```

The tanh fit already warns that the factor correlation matrix is not
positive definite in part of its posterior draws.

## Prior draws

`sampling(prior = TRUE)` draws the parameters from the prior. We count
how many draws of the \\5 \times 5\\ factor correlation matrix are
positive definite.

``` r

cors <- c(
  "f1~~f2", "f1~~f3", "f1~~f4", "f1~~f5", "f2~~f3",
  "f2~~f4", "f2~~f5", "f3~~f4", "f3~~f5", "f4~~f5"
)
is_pd <- function(r) {
  R <- diag(5)
  ij <- t(combn(5, 2))
  R[ij] <- R[ij[, 2:1]] <- r
  min(eigen(R, symmetric = TRUE, only.values = TRUE)$values) > 0
}

prior_tanh <- sampling(fit_tanh, nsamp = 2000, prior = TRUE)
prior_xcpc <- sampling(fit_xcpc, nsamp = 2000, prior = TRUE)
c(
  tanh = mean(apply(prior_tanh[, cors], 1, is_pd)),
  xcpc = mean(apply(prior_xcpc[, cors], 1, is_pd))
)
#>  tanh  xcpc 
#> 0.021 1.000
```

Under tanh, the ten correlations are drawn independently, and almost
none of the matrices they form are correlation matrices. Under xcpc, the
prior is the same product of priors restricted to the positive definite
matrices, so every draw is valid. The restriction also narrows the prior
of each correlation, as a positive definite \\5 \times 5\\ correlation
matrix leaves little room near \\\pm 1\\:

``` r

rbind(
  data.frame(map = "tanh", r = prior_tanh[, "f1~~f2"]),
  data.frame(map = "xcpc", r = prior_xcpc[, "f1~~f2"])
) |>
  ggplot(aes(r, fill = map)) +
  geom_density(alpha = 0.5) +
  labs(x = "Prior draw of cor(f1, f2)", y = NULL) +
  theme_minimal()
```

![](xcpc_files/figure-html/fig-prior-1.png)

Figure 1: Prior draws of the correlation of f1 and f2. Restricted to
positive definite matrices, the prior puts less mass near plus or minus
one.

## Posterior draws

The same count on the posterior draws:

``` r

post_tanh <- sampling(fit_tanh, nsamp = 2000)
post_xcpc <- sampling(fit_xcpc, nsamp = 2000)
c(
  tanh = mean(apply(post_tanh[, cors], 1, is_pd)),
  xcpc = mean(apply(post_xcpc[, cors], 1, is_pd))
)
#>   tanh   xcpc 
#> 0.7485 1.0000
```

Far from the positive definite boundary, the two maps give the same
posterior. Near it, as here, the xcpc map keeps every draw valid and its
marginals are closer to MCMC. See
[`?inlavaan_control`](https://inlavaan.haziqj.ml/reference/inlavaan_control.md)
for `cor_map` and its companions `cor_order` and `cor_marginals`.
