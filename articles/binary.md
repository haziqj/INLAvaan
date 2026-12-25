# Factor Models of Binary Items

``` r

library(INLAvaan)
library(ggplot2)
set.seed(1)
```

This article explains every option that INLAvaan has for binary items,
and what each one does to the numbers. The running example is `lsat6`:
the answers of 1,000 people to five items of the Law School Admission
Test, coded 1 (right) and 0 (wrong).

``` r

mod <- "ability =~ y1 + y2 + y3 + y4 + y5"
fit <- acfa(mod, lsat6, ordered = TRUE)
summary(fit)
#> INLAvaan 0.4.2.9011 ended normally after 18 iterations
#> 
#>   Estimator                                      BAYES
#>   Optimization method                           NLMINB
#>   Number of model parameters                        10
#> 
#>   Number of observations                          1000
#> 
#> Model Test (User Model):
#> 
#>    Marginal log-likelihood                   -2495.917 
#>    PPP (M2, items and pairs)                     0.477 
#> 
#> Information Criteria:
#> 
#>    Deviance (DIC)                             4953.842 
#>    Effective parameters (pD)                    10.199 
#> 
#> Parameter Estimates:
#> 
#>    Parameterization                              DELTA
#>    Link function                                PROBIT
#>    Factors integrated out by                QUADRATURE
#>    Marginalisation method                     SKEWNORM
#>    Marginal scan                                LINEAR
#>    VB correction                               ONESTEP
#> 
#> Latent Variables:
#>                    Estimate       SD     2.5%    97.5%     NMAD         Prior
#>   ability =~                                                                 
#>     y1                0.372    0.107    0.162    0.580    0.001     beta(1,1)
#>     y2                0.388    0.085    0.225    0.558    0.003     beta(1,1)
#>     y3                0.462    0.092    0.290    0.651    0.015     beta(1,1)
#>     y4                0.366    0.086    0.200    0.537    0.002     beta(1,1)
#>     y5                0.330    0.096    0.142    0.519    0.002     beta(1,1)
#> 
#> Thresholds:
#>                    Estimate       SD     2.5%    97.5%     NMAD         Prior
#>     y1|t1            -1.431    0.059   -1.547   -1.317    0.001 normal(0,1.5)
#>     y2|t1            -0.550    0.042   -0.632   -0.468    0.000 normal(0,1.5)
#>     y3|t1            -0.133    0.040   -0.211   -0.055    0.000 normal(0,1.5)
#>     y4|t1            -0.715    0.044   -0.801   -0.630    0.000 normal(0,1.5)
#>     y5|t1            -1.125    0.050   -1.224   -1.027    0.001 normal(0,1.5)
#> 
#> Variances:
#>                    Estimate       SD     2.5%    97.5%     NMAD         Prior
#>    .y1                0.850    0.081    0.664    0.974                       
#>    .y2                0.842    0.067    0.689    0.949                       
#>    .y3                0.778    0.087    0.576    0.916                       
#>    .y4                0.859    0.064    0.711    0.960                       
#>    .y5                0.882    0.065    0.731    0.980                       
#>     ability           1.000
```

## Three kinds of options

It helps to ask of each option *what* it changes.

| Kind | Option | Values (default first) |
|:---|:---|:---|
| **The model** | `ordered` | which items are binary |
|  | `link` | `"probit"`, `"logit"` |
|  | `missing` | `"listwise"`, `"ml"` |
|  | `dp`, `prior()` | priors on loadings, thresholds, and factor correlations |
| **The computation** | `inner_int` | `"quadrature"` (1 to 3 factors), `"esn"` (4 or more), `"sn"`, `"mvc"`, `"laplace"` |
|  | `inner_nodes` | 121 (1 or 2 factors), 41 (3 factors), 81 (`"mvc"`, `"sn"`, `"esn"`) |
|  | `control = list(loading_map = )` | `"sphere"`, `"delta"`, `"theta"` |
|  | `control = list(cor_map = )` | `"tanh"`, `"xcpc"` |
| **The report** | `std.lv` | `TRUE`, `FALSE` |
|  | `parameterization` | `"delta"`, `"theta"` |
|  | [`irt_parameters()`](https://inlavaan.haziqj.ml/reference/irt_parameters.md) | called on the fit |

- A **model** option changes the posterior itself.
- A **computation** option changes how well that posterior is
  approximated. If two settings disagree, at least one of them is
  inaccurate.
- A **report** option changes neither. The same fit is converted to
  another scale, and its estimates are then posterior medians in place
  of means.

Two names look alike but are different things:
`parameterization = "theta"` is a report, and `loading_map = "theta"` is
a computation.

## The model

### From a latent response to a binary answer

Behind item \\j\\ of subject \\s\\ is a continuous latent response
\\y^\*\_{sj}\\, which follows an ordinary factor model: \\ y^\*\_{sj} =
\lambda_j \eta\_{sk} + \epsilon\_{sj}, \qquad \boldsymbol\eta_s \sim
\mathrm{N}(\mathbf 0, \boldsymbol\Psi), \qquad y\_{sj} = \begin{cases} 1
& \text{if } y^\*\_{sj} \> \tau_j, \\ 0 & \text{otherwise.} \end{cases}
\\ Here \\\eta\_{sk}\\ is the factor that item \\j\\ loads on, and
\\\tau_j\\ is the **threshold** of the item. A low threshold is easy to
pass, so \\\tau_1 = -1.43\\ above says that `y1` is an easy item.

Binary data do not reveal the mean or the variance of \\y^\*\_{sj}\\, so
both are fixed: the mean at 0 and the total variance at 1. With factor
variances of 1, this gives \\ \operatorname{Var}(\epsilon\_{sj}) =
\sigma_j^2 = 1 - \lambda_j^2 . \\ So \\\lambda_j\\ is the *correlation*
between the latent response and its factor, and it must lie in \\(-1,
1)\\. The residual variance is not a free parameter. The rows `.y1` to
`.y5` of the summary are the posterior of \\1 - \lambda_j^2\\.

This is lavaan’s **delta parameterisation** with `std.lv = TRUE`, and it
is always the model that INLAvaan fits. For binary items `std.lv = TRUE`
is also the default, unlike in lavaan, so there is no need to write it.

### The link

Given the factor, the probability of a 1 is \\ \Pr(y\_{sj} = 1 \mid
\eta\_{sk}) = F\\\left( c\\ \frac{\lambda_j \eta\_{sk} -
\tau_j}{\sigma_j} \right). \tag{1}\\

- `link = "probit"`: \\\epsilon\_{sj}\\ is normal, \\F\\ is the normal
  distribution function \\\Phi\\, and \\c = 1\\.
- `link = "logit"`: \\\epsilon\_{sj}\\ is logistic, \\F\\ is the
  logistic distribution function, and \\c = \pi/\sqrt 3 \approx 1.81\\.

It is well known that logit slopes are about 1.7 times as large as
probit slopes, because the logistic distribution is wider. Usually
nobody writes a constant for this: a slope has no upper limit, so it
simply absorbs the factor. That is also how INLAvaan reports *slopes*,
in
[`irt_parameters()`](https://inlavaan.haziqj.ml/reference/irt_parameters.md)
and on the theta scale ([below](#sec-scales)).

A standardised loading cannot absorb it. The standard logistic
distribution has variance \\\pi^2/3\\, not 1, so without \\c\\ the total
variance of \\y^\*\_{sj}\\ would not be 1, and \\\lambda_j\\ would not
be a correlation. The constant \\c\\ is the standard deviation of that
distribution, and it gives the two errors the same variance. A
standardised loading then means the same under both links, and the
estimates are close:

``` r

fit_logit <- acfa(mod, lsat6, ordered = TRUE, link = "logit")
round(cbind(probit = coef(fit), logit = coef(fit_logit)), 3)
#>             probit  logit
#> ability=~y1  0.372  0.393
#> ability=~y2  0.388  0.363
#> ability=~y3  0.462  0.436
#> ability=~y4  0.366  0.348
#> ability=~y5  0.330  0.330
#> y1|t1       -1.431 -1.390
#> y2|t1       -0.550 -0.507
#> y3|t1       -0.133 -0.123
#> y4|t1       -0.715 -0.662
#> y5|t1       -1.125 -1.064
compare(fit, fit_logit)
#> Bayesian Model Comparison (INLAvaan)
#> Models ordered by marginal log-likelihood
#> 
#>      Model npar Marg.Loglik  logBF      DIC     pD
#>        fit   10   -2495.917  0.000 4953.842 10.199
#>  fit_logit   10   -2495.960 -0.043 4953.562 10.094
```

The log Bayes factor is close to 0: these data cannot tell the two links
apart.

### Telling INLAvaan that the items are binary

`lsat6` holds the integers 0 and 1, which are read as *continuous*
unless you say otherwise. There are three ways to say it:
`ordered = TRUE`, the names of the items in `ordered`, or columns that
are already ordered factors. Without any of them, a 0/1 item is fitted
as a continuous variable with no message, as in lavaan. The exception is
when the call has an option that only binary models use, such as
`link = "logit"`. The fit then stops and tells you.

### Priors

| Parameter | Default prior | Name in [`priors_for()`](https://inlavaan.haziqj.ml/reference/priors_for.md) |
|:---|:---|:---|
| Loading \\\lambda_j\\ | `beta(1,1)`, uniform on \\(-1, 1)\\ | `lambda` |
| Threshold \\\tau_j\\ (with covariates, [at their means](#sec-covariates)) | `normal(0,1.5)` | `tau` |
| Factor correlation | `beta(1,1)`, uniform on \\(-1, 1)\\ | `rho` |

The usual prior of a loading, `normal(0,10)`, becomes `beta(1,1)` for
binary items. A `beta(a,b)` prior is stretched from \\(0, 1)\\ to \\(-1,
1)\\, and any other normal prior is cut to \\(-1, 1)\\. A gamma prior on
a loading is refused.

``` r

# For every loading
fit_dp <- acfa(
  mod, lsat6, ordered = TRUE,
  dp = priors_for(lambda = "beta(4,2)")
)
# For one loading
mod_prior <- "ability =~ prior('normal(0.6,0.1)')*y1 + y2 + y3 + y4 + y5"
fit_prior <- acfa(mod_prior, lsat6, ordered = TRUE)

round(cbind(
  default = coef(fit), all_beta42 = coef(fit_dp), y1_normal = coef(fit_prior)
)[1:5, ], 3)
#>             default all_beta42 y1_normal
#> ability=~y1   0.372      0.377     0.494
#> ability=~y2   0.388      0.391     0.382
#> ability=~y3   0.462      0.460     0.459
#> ability=~y4   0.366      0.370     0.352
#> ability=~y5   0.330      0.336     0.316
```

The priors are always on the standardised loadings, whatever the scale
of the report.

### Missing items

By default a subject with any missing item is left out
(`missing = "listwise"`). With `missing = "ml"` the subject stays, and
the items that were not answered leave their terms out of the
likelihood. This is full-information likelihood, which is valid when the
answers are missing at random. It needs `inner_int = "quadrature"`.

``` r

lsat6_mis <- lsat6
lsat6_mis[matrix(runif(5000) < 0.1, 1000)] <- NA
fit_list <- acfa(mod, lsat6_mis, ordered = TRUE)
fit_ml <- acfa(mod, lsat6_mis, ordered = TRUE, missing = "ml")
c(listwise = nobs(fit_list), ml = nobs(fit_ml))
#> listwise       ml 
#>      593     1000
```

## Integrating out the factors: `inner_int`

The factors are not observed, so the likelihood of a subject averages
over them: \\ p(\mathbf y_s \mid \boldsymbol\vartheta) = \int \prod\_{j}
\Pr(y\_{sj} \mid \boldsymbol\eta)\\ \mathrm{N}(\boldsymbol\eta; \mathbf
0, \boldsymbol\Psi)\\ d\boldsymbol\eta . \tag{2}\\

With continuous items this integral has a closed form. With binary items
it does not. `inner_int` chooses how it is computed. It is called
*inner* because it sits inside every evaluation of the log-posterior.
The usual INLAvaan steps (mode, Hessian, skew-normal marginals) are
built around it.

The integral depends on a subject only through the answers given, so it
is computed once for each distinct **response pattern**. Five items have
at most 32 patterns, so 1,000 subjects cost at most 32 integrals.

### `"quadrature"`: a sum over a grid

The integral is replaced by a sum over equally spaced points. For one
factor this is short enough to write by hand:

``` r

loglik_grid <- function(lambda, tau, y, points = 121) {
  eta <- seq(-6, 6, length.out = points)
  w <- dnorm(eta) / sum(dnorm(eta))
  z <- sweep(outer(eta, lambda), 2, tau) |> sweep(2, sqrt(1 - lambda^2), "/")
  log_lik <- y %*% t(pnorm(z, log.p = TRUE)) +
    (1 - y) %*% t(pnorm(-z, log.p = TRUE))
  log(drop(exp(log_lik) %*% w))
}

est <- coef(fit)
lambda <- unname(est[1:5])
tau <- unname(est[6:10])
y <- as.matrix(lsat6)
sapply(
  c(`11` = 11, `21` = 21, `41` = 41, `121` = 121),
  function(m) sum(loglik_grid(lambda, tau, y, m))
)
#>        11        21        41       121 
#> -2466.742 -2466.741 -2466.741 -2466.741
```

Four properties are worth knowing.

1.  **It is exact for practical purposes.** The error of this rule falls
    very fast as the points get closer. Here even 11 points are nearly
    enough, because the loadings are weak.
2.  **The points do not move with the parameters.** The gradient that
    the optimiser uses is therefore the exact gradient of the sum.
3.  **Several factors stay affordable, because each item is on one
    factor.** With two factors, \\p(\mathbf y) = \sum_a \sum_b W\_{ab}\\
    L_1(a)\\ L_2(b)\\, where \\L_k\\ is the probability of the items of
    factor \\k\\ and \\W\\ holds the normal weights. This is a matrix
    product. The cost still grows as points\\^2\\ for two factors and
    points\\^3\\ for three, which is why the method stops at three.
4.  **The weights are divided by their sum.** Without this, the
    likelihood would grow without bound as a factor correlation
    approaches \\\pm 1\\.

`inner_nodes` sets the number of points on each factor. An item with a
loading near 1 is almost a step function of its factor, and a
correlation near 1 makes a narrow ridge. Either can fall between the
points. So the fit computes the log-likelihood at the posterior mode
again with half the step, and warns if it moves by more than 0.05. The
warning names the `inner_nodes` to use.

### `"laplace"`: one Gaussian for each pattern

The Laplace approximation finds the mode of the integrand in
[Equation 2](#eq-integral) and puts a Gaussian there. It is the standard
choice in many mixed-model programs, and it is fast. With few binary
items for each factor it is also wrong, as `lsat6` shows:

``` r

fit_lap <- acfa(
  mod, lsat6, ordered = TRUE, inner_int = "laplace"
)
#> Warning message:
#> `inner_int = "laplace"` is for comparison only.
#> ℹ Its estimates can be far off with few items for each factor, however large the
#>   sample. Use "quadrature".
#> Warning message:
#> The diagnostic checks flagged 2 potential issues, which concern the posterior
#> approximation:
#> ✖ The fitted marginal puts more than 0.05 of its mass beyond the scanned window
#>   (4σ either side of the mode) for `ability=~y1` (1.00); its credible limits rely
#>   on extrapolation.
#> ✖ Heavy tails for `ability=~y1`: the density is still over 5% of its peak 4σ
#>   either side of the mode, where the scan ends, so the tails beyond rest on the
#>   extrapolation of the skew-normal.
#> ℹ The mode may be far from the posterior mass, or the log-posterior may have no
#>   maximum. Check that the model is identified, and that the priors keep each
#>   variance away from zero.
#> ℹ For details run `diagnostics()` on the fit, for example `diagnostics(fit)` and
#>   `diagnostics(fit, type = "param")`; `?diagnostics` explains each check.
round(cbind(quadrature = coef(fit), laplace = coef(fit_lap))[1:5, ], 3)
#>             quadrature laplace
#> ability=~y1      0.372   0.998
#> ability=~y2      0.388   0.373
#> ability=~y3      0.462   0.421
#> ability=~y4      0.366   0.352
#> ability=~y5      0.330   0.332
```

The posterior mean of the first loading is almost 1, and the second
warning says that something is wrong with its marginal. To see why, we
write the Laplace version of the log-likelihood by hand, and let the
first loading vary while the other parameters stay at their estimates.

``` r

patterns <- unique(y)
counts <- table(match(
  apply(y, 1, paste, collapse = ""),
  apply(patterns, 1, paste, collapse = "")
))

loglik_laplace <- function(lambda, tau, y) {
  sigma <- sqrt(1 - lambda^2)
  apply(y, 1, function(y_s) {
    sgn <- 2 * y_s - 1
    f <- function(eta) {
      sum(pnorm(sgn * (lambda * eta - tau) / sigma, log.p = TRUE)) +
        dnorm(eta, log = TRUE)
    }
    mode <- optimize(f, c(-6, 6), maximum = TRUE, tol = 1e-8)$maximum
    z <- sgn * (lambda * mode - tau) / sigma
    r <- exp(dnorm(z, log = TRUE) - pnorm(z, log.p = TRUE))
    curvature <- 1 + sum((lambda / sigma)^2 * r * (z + r))
    f(mode) + log(2 * pi) / 2 - log(curvature) / 2
  })
}

lambda_1 <- c(seq(0.05, 0.95, by = 0.025), seq(0.951, 0.998, by = 0.001))
curve_of <- function(loglik) {
  at <- function(l) sum(counts * loglik(c(l, lambda[-1]), tau, patterns))
  sapply(lambda_1, at) - at(lambda[1])
}
rbind(
  data.frame(method = "quadrature", lambda_1, value = curve_of(loglik_grid)),
  data.frame(method = "laplace", lambda_1, value = curve_of(loglik_laplace))
) |>
  ggplot(aes(lambda_1, value, colour = method)) +
  geom_line(linewidth = 0.8) +
  labs(x = expression(lambda[1]), y = "Log-likelihood", colour = NULL) +
  theme_minimal()
```

![](binary_files/figure-html/fig-laplace-1.png)

Figure 1: Log-likelihood of lsat6 as the first loading varies, with the
other parameters held at their estimates. Each curve is relative to its
value at a loading of 0.37. The Laplace curve turns up again and has a
false peak next to 1.

The Laplace curve has two peaks: a sensible one, and a much higher false
one next to 1. The optimiser stopped at the sensible one, with a first
loading of 0.47. The scan of the marginal then climbed the false peak,
so the marginal puts all its mass there.

The cause is the shape of the integrand. The distribution of \\\eta\\
given a pattern is skewed, most of all for patterns that are all right
or all wrong, and a Gaussian at its mode misses some of its mass. The
error depends on the parameters, so it moves the estimates. More
subjects do not help: the error is made once for each subject, and it
adds up. More *items* help, since each pattern then holds more
information about \\\eta\\. INLAvaan keeps this option for comparison
only, and warns when it is used.

### `"mvc"`, `"sn"` and `"esn"`: a distribution fitted to each pattern

The grid is too expensive from four factors on. These two options
replace it with a *variational lower bound*. For any density
\\q(\boldsymbol\eta)\\, \\ \log p(\mathbf y_s) \\\ge\\ \mathrm E_q\Big\[
\sum_j \log \Pr(y\_{sj} \mid \boldsymbol\eta) + \log \mathrm
N(\boldsymbol\eta; \mathbf 0, \boldsymbol\Psi) - \log q(\boldsymbol\eta)
\Big\], \\ with equality when \\q\\ is the exact distribution of
\\\boldsymbol\eta\\ given the pattern. For each pattern, INLAvaan finds
the \\q\\ that makes the right-hand side as large as possible, and uses
that value in place of \\\log p(\mathbf y_s)\\.

What matters is how flexible \\q\\ is. Here it is built from correlated
normal scores, \\ \eta_k = m_k + s_k\\ h(x_k), \qquad \mathbf x \sim
\mathrm N(\mathbf 0, \mathbf R), \\ where \\\mathbf R\\ is a correlation
matrix and \\h\\ bends a normal variable into a skewed one with mean 0
and variance 1:

- `"mvc"`: \\h(x) = x\\, so \\q\\ is Gaussian. Its mean and covariance
  are both fitted: a VB correction of the mean and the variance of the
  Laplace Gaussian;
- `"sn"`: \\h\\ gives a skew normal, with one shape for each factor;
- `"esn"`: \\h\\ gives an *extended* skew normal, with two shapes for
  each factor.

Each family holds the one before it, so the best `"esn"` bound is at
least as tight as the best `"sn"` bound, and that is at least as tight
as `"mvc"`. Every expectation over an item is a sum over one normal
score, however many factors there are. This is what makes four or more
factors possible, and it is also why each item must be on one factor.
For these options `inner_nodes` is the number of nodes in that sum.

``` r

fits <- list(
  quadrature = fit,
  esn = acfa(mod, lsat6, ordered = TRUE, inner_int = "esn"),
  sn = acfa(mod, lsat6, ordered = TRUE, inner_int = "sn"),
  laplace = fit_lap
)
round(sapply(fits, coef)[1:5, ], 3)
#>             quadrature   esn    sn laplace
#> ability=~y1      0.372 0.371 0.371   0.998
#> ability=~y2      0.388 0.389 0.388   0.373
#> ability=~y3      0.462 0.464 0.463   0.421
#> ability=~y4      0.366 0.364 0.365   0.352
#> ability=~y5      0.330 0.328 0.329   0.332
round(sapply(fits, function(f) as.numeric(logLik(f))), 3)
#> quadrature        esn         sn    laplace 
#>  -2495.917  -2495.917  -2495.919  -2496.500
```

Both bounds agree with quadrature to within a few hundredths of a
posterior standard deviation here. The marginal log-likelihood of the
Laplace fit looks harmless only because it is computed at the sensible
peak.

### Which one to use

| `inner_int` | Factors | Accuracy | Time of a fit |
|:---|:---|:---|:---|
| `"quadrature"` | 1 to 3 | exact up to the grid | below 1 s, a few seconds, and under a minute for 1, 2, and 3 factors (1,000 subjects, 5 items for each factor) |
| `"esn"` | any number, default from 4 | very close, experimental | minutes from 4 factors on |
| `"sn"` | any number | close | similar to `"esn"` |
| `"mvc"` | any number | a few tenths of a posterior SD off | a few times faster than `"esn"` |
| `"laplace"` | any number | can be far off | fast |

Leave `inner_int` alone unless you want to compare methods. With `"sn"`
and `"esn"`, `cores` spreads the patterns over several cores when there
are many of them (not on Windows).

## Fitting the loadings as angles: `loading_map`

### The wall at 1

INLAvaan finds the mode of the posterior, measures the curvature there,
and scans outwards along each direction. This works best when the
parameters can take any value and the posterior looks roughly Gaussian.

A standardised loading fits this badly. It has a wall at \\\pm 1\\, and
the posterior of a strong loading does not fall to zero there: an item
with \\\lambda_j = 1\\ is a perfect step function of the factor, which
is a legitimate model with a positive likelihood. Scans and draws that
step over the wall reach values where the model does not exist.

### The map

The total variance of the latent response is 1, so \\ \lambda_j^2 +
\sigma_j^2 = 1 . \\ The pair \\(\lambda_j, \sigma_j)\\ is a point on the
unit circle, and a point on a circle is an angle: \\ \lambda_j =
\sin\phi_j, \qquad \sigma_j = \cos\phi_j, \qquad -\tfrac{\pi}{2} \<
\phi_j \< \tfrac{\pi}{2} . \tag{3}\\

INLAvaan fits \\\phi_j\\. This is `loading_map = "sphere"`, the default.
The name is for the general case: an item with loadings on several
factors would be a point on a sphere. INLAvaan has one loading for each
item so far, hence a circle.

Three things follow.

- **The constraint holds by itself.** No angle gives a negative residual
  variance.
- **The wall becomes flat.** Near \\\phi_j = \pi/2\\ the sine levels
  off, so a small stretch of loadings next to 1 becomes a wide stretch
  of angles.
- **The prior does not change.** A prior on \\\lambda_j\\ turns into a
  prior on \\\phi_j\\ through the Jacobian \\d\lambda_j / d\phi_j =
  \cos\phi_j\\, which INLAvaan adds to the log-posterior. This factor is
  zero at the wall, so in the angle the posterior *does* fall to zero
  there.

``` r

phi <- seq(-pi / 2, pi / 2, length.out = 200)
rbind(
  data.frame(scale = "loading", x = seq(-1, 1, length.out = 200), density = 0.5),
  data.frame(scale = "angle", x = phi, density = cos(phi) / 2)
) |>
  transform(scale = factor(scale, c("loading", "angle"))) |>
  ggplot(aes(x, density)) +
  geom_area(alpha = 0.3) +
  geom_line() +
  facet_wrap(~scale, scales = "free_x") +
  labs(x = NULL, y = "Prior density") +
  theme_minimal()
```

![](binary_files/figure-html/fig-sphere-1.png)

Figure 2: The uniform prior on a loading, and the same prior in the
angle.

The marginal posterior of each angle is a skew normal cut to \\(-\pi/2,
\pi/2)\\. The loadings and the residual variances in
[`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md)
are then the sine and the squared cosine of that marginal. You never see
the angles unless you ask for them:

``` r

sampling(fit, type = "theta", nsamp = 4)[, 1:3]
#>      ability=~y1 ability=~y2 ability=~y3
#> [1,]   0.4517585   0.3412989   0.3662382
#> [2,]   0.3308178   0.3972497   0.6294889
#> [3,]   0.5360255   0.4039969   0.4780669
#> [4,]   0.3625555   0.4094203   0.3294942
```

(`type = "theta"` means the internal coordinates of the fit. It is not
the theta parameterisation.)

### The other two maps

The other maps fit the same posterior in other coordinates. They are
there for comparison.

| `loading_map` | Coordinates of the fit | Range |
|:---|:---|:---|
| `"sphere"` | \\\phi_j = \arcsin \lambda_j\\, and \\\tau_j\\ | \\(-\pi/2, \pi/2)\\ |
| `"delta"` | \\\lambda_j\\, and \\\tau_j\\ | \\(-1, 1)\\ |
| `"theta"` | \\\lambda_j / \sigma_j\\, and \\\tau_j / \sigma_j\\ | no limits |

The theta map has no wall, which sounds ideal. But it sends the wall to
infinity, so a strong loading gets a long upper tail, which a skew
normal follows poorly.

On `lsat6` the choice hardly matters, as the loadings are far from 1. So
we simulate 250 subjects with one loading of 0.95, and pick a data set
whose posterior leans against the wall.

``` r

set.seed(5)
eta <- rnorm(250)
lambda_true <- c(0.95, 0.6, 0.6, 0.6)
tau_true <- c(0, -0.4, 0.4, 0)
e <- matrix(rnorm(1000), 250)
strong <- sapply(1:4, function(j) {
  1 * (lambda_true[j] * eta + sqrt(1 - lambda_true[j]^2) * e[, j] > tau_true[j])
})
colnames(strong) <- paste0("u", 1:4)
strong <- as.data.frame(strong)
```

As a reference we run a plain random-walk sampler on the exact
posterior, reusing `loglik_grid()` from above:

``` r

y_s <- as.matrix(strong)
pat_s <- unique(y_s)
n_s <- as.numeric(table(match(
  apply(y_s, 1, paste, collapse = ""), apply(pat_s, 1, paste, collapse = "")
)))
log_post <- function(par) {
  phi <- par[1:4]
  if (any(abs(phi) >= pi / 2)) {
    return(-Inf)
  }
  sum(n_s * loglik_grid(sin(phi), par[5:8], pat_s)) +
    sum(log(cos(phi))) + sum(dnorm(par[5:8], 0, 1.5, log = TRUE))
}

n_iter <- 60000
draws <- matrix(NA, n_iter, 8)
par <- c(1.2, 0.6, 0.6, 0.6, 0, -0.4, 0.4, 0)
now <- log_post(par)
for (i in seq_len(n_iter)) {
  new <- par + rnorm(8, 0, rep(c(0.08, 0.06), each = 4))
  val <- log_post(new)
  if (log(runif(1)) < val - now) {
    par <- new
    now <- val
  }
  draws[i, ] <- par
}
lambda_mcmc <- sin(draws[-(1:5000), 1:4])
```

``` r

fit_map <- function(map) {
  acfa(
    "f =~ u1 + u2 + u3 + u4", strong, ordered = TRUE,
    control = list(loading_map = map)
  )
}
maps <- lapply(c(sphere = "sphere", delta = "delta", theta = "theta"), fit_map)
first <- sapply(maps, function(f) {
  unlist(get_inlavaan_internal(f)$summary[1, c("Mean", "2.5%", "97.5%")])
})
mcmc <- c(mean(lambda_mcmc[, 1]), quantile(lambda_mcmc[, 1], c(0.025, 0.975)))
round(cbind(mcmc, first), 3)
#>        mcmc sphere delta theta
#>       0.944  0.946     1 0.934
#> 2.5%  0.829  0.830     1 0.830
#> 97.5% 0.998  0.998     1 0.986
```

The sphere map follows the sampler. The delta map breaks down: it puts
the first loading at 1 with no uncertainty. (The fit gives many
warnings, hidden here.) The theta map finds the bulk of the posterior,
but its upper limit is too low.

If you only want to *read* the estimates on the theta scale, leave
`loading_map` alone and use `parameterization = "theta"`, described
next.

## Reading the same fit on other scales

Write \\\sigma_j = \sqrt{1 - \lambda_j^2}\\, and let item 1 be the first
item of its factor. Every scale is a function of the fitted
\\\lambda_j\\ and \\\tau_j\\, with \\c = 1\\ under the probit link and
\\c = \pi/\sqrt3\\ under the logit link:

| Report | Loading of item \\j\\ | Threshold | Residual variance | Factor variance |
|:---|:---|:---|:---|:---|
| delta, `std.lv = TRUE` | \\\lambda_j\\ | \\\tau_j\\ | \\1 - \lambda_j^2\\ | 1 |
| delta, `std.lv = FALSE` | \\\lambda_j / \lambda_1\\ | \\\tau_j\\ | \\1 - \lambda_j^2\\ | \\\lambda_1^2\\ |
| theta, `std.lv = TRUE` | \\c\\ \lambda_j / \sigma_j\\ | \\c\\ \tau_j / \sigma_j\\ | \\c^2\\ | 1 |
| theta, `std.lv = FALSE` | \\\dfrac{\lambda_j / \sigma_j}{\lambda_1 / \sigma_1}\\ | \\c\\ \tau_j / \sigma_j\\ | \\c^2\\ | \\(c\\ \lambda_1 / \sigma_1)^2\\ |
| [`irt_parameters()`](https://inlavaan.haziqj.ml/reference/irt_parameters.md) | \\a_j = c\\ \lambda_j / \sigma_j\\ | \\b_j = \tau_j / \lambda_j\\ |  | 1 |

``` r

fit_first <- acfa(mod, lsat6, ordered = TRUE, std.lv = FALSE)
fit_theta <- acfa(
  mod, lsat6, ordered = TRUE, parameterization = "theta"
)
sapply(
  list(default = fit, std.lv_FALSE = fit_first, theta = fit_theta),
  function(f) as.numeric(logLik(f))
)
#>      default std.lv_FALSE        theta 
#>    -2495.917    -2495.917    -2495.917
```

The marginal log-likelihood is the same three times, because it is the
same fit three times. We can check the conversions by transforming draws
of the first fit ourselves:

``` r

x <- sampling(fit, nsamp = 50000)
l1 <- x[, "ability=~y1"]
l2 <- x[, "ability=~y2"]
med <- function(f, par) get_inlavaan_internal(f)$summary[par, "50%"]
rbind(
  `std.lv = FALSE, loading of y2` = c(
    draws = median(l2 / l1), reported = med(fit_first, "ability=~y2")
  ),
  `theta, loading of y2` = c(
    median(l2 / sqrt(1 - l2^2)), med(fit_theta, "ability=~y2")
  ),
  `theta, threshold of y2` = c(
    median(x[, "y2|t1"] / sqrt(1 - l2^2)), med(fit_theta, "y2|t1")
  )
) |>
  round(3)
#>                                draws reported
#> std.lv = FALSE, loading of y2  1.040    1.040
#> theta, loading of y2           0.420    0.419
#> theta, threshold of y2        -0.599   -0.599
```

INLAvaan does not need draws for these numbers. It converts the fitted
marginals directly, by a change of variables. Only the covariances
between factors,
[`vcov()`](https://inlavaan.haziqj.ml/reference/vcov.md), and `:=`
parameters come from draws.

### Delta or theta?

The two scales fix a different variance. Delta fixes the *total*
variance of \\y^\*\_{sj}\\ at 1, so a loading is a correlation. Theta
fixes the *residual* variance, so a loading is a slope: how steeply the
probability rises with the factor. The residual has the standard
distribution of the link, with variance 1 under the probit link and
\\\pi^2/3 \approx 3.29\\ under the logit link. So the loadings are
ordinary probit or logit slopes. With `std.lv = TRUE` they are the
discriminations \\a_j\\ of item response theory.

A slope has no upper limit. When a standardised loading can be close to
1, its slope can be enormous, and the fit warns that the theta estimate
is not reliable.

### `std.lv = FALSE`

With `std.lv = FALSE` the first loading of each factor is 1 and the
factor variance is free. INLAvaan still fits the model with factor
variances of 1, and then divides by the first loading. If your syntax
sets the scale itself, as in `ability =~ 1*y1 + y2 + y3`, you get this
report without asking.

``` r

summary(fit_first, header = FALSE)
#> 
#> Information Criteria:
#> 
#>    Deviance (DIC)                             4953.329 
#>    Effective parameters (pD)                     9.943 
#> 
#> Parameter Estimates:
#> 
#>    Parameterization                              DELTA
#>    Link function                                PROBIT
#>    Factors integrated out by                QUADRATURE
#>    Marginalisation method                     SKEWNORM
#>    Marginal scan                                LINEAR
#>    VB correction                               ONESTEP
#> 
#> Latent Variables:
#>                    Estimate       SD     2.5%    97.5%         Prior
#>   ability =~                                                        
#>     y1                1.000                                         
#>     y2                1.040    0.381    0.506    2.599              
#>     y3                1.237    0.424    0.652    2.991              
#>     y4                0.981    0.383    0.443    2.549              
#>     y5                0.885    0.383    0.326    2.382              
#> 
#> Thresholds:
#>                    Estimate       SD     2.5%    97.5%         Prior
#>     y1|t1            -1.430    0.058   -1.547   -1.317 normal(0,1.5)
#>     y2|t1            -0.550    0.042   -0.632   -0.468 normal(0,1.5)
#>     y3|t1            -0.133    0.040   -0.211   -0.055 normal(0,1.5)
#>     y4|t1            -0.715    0.044   -0.801   -0.630 normal(0,1.5)
#>     y5|t1            -1.125    0.050   -1.224   -1.027 normal(0,1.5)
#> 
#> Variances:
#>                    Estimate       SD     2.5%    97.5%         Prior
#>    .y1                0.861    0.079    0.664    0.974              
#>    .y2                0.851    0.065    0.689    0.949              
#>    .y3                0.790    0.084    0.576    0.916              
#>    .y4                0.867    0.062    0.711    0.960              
#>    .y5                0.891    0.062    0.731    0.980              
#>     ability           0.139    0.079    0.026    0.336              
#> 
#> 
#>   Estimates are posterior medians, and SDs are scaled MADs
```

The fit warns when the first loading can be close to zero (more than
0.1% of its posterior is below a tenth of its median). Keep the default
`std.lv = TRUE` then, or put another item first.

### Why medians?

The default report gives posterior means, like every other INLAvaan fit.
The converted reports give posterior medians, and say so in a note under
the table.

The reason is that a converted loading is a ratio, such as \\\lambda_2 /
\lambda_1\\, and the posterior of \\\lambda_1\\ has a little mass near
zero. Here are the standard deviation and the median of the converted
draws of `y2`, in five batches of 10,000:

``` r

batch <- rep(1:5, each = 10000)
rbind(
  sd = tapply(l2 / l1, batch, sd),
  median = tapply(l2 / l1, batch, median)
) |>
  round(2)
#>            1    2    3    4     5
#> sd     27.37 1.53 1.44 1.75 10.44
#> median  1.05 1.03 1.04 1.04  1.04
```

The standard deviation never settles, while the median does. This is not
a fault of the draws. A ratio whose denominator can be zero has no
posterior mean or standard deviation at all, as for a Cauchy
distribution.

Only some parameters of a converted report are ratios, but all of them
are given as medians, `:=` parameters included, so that one table has
one kind of estimate. The SD column holds the median absolute deviation,
scaled to match the standard deviation of a normal distribution, as in
`summary(fit, robust = TRUE)` of brms.

### Item response theory

[`irt_parameters()`](https://inlavaan.haziqj.ml/reference/irt_parameters.md)
rewrites [Equation 1](#eq-item) as \\ \Pr(y\_{sj} = 1 \mid \eta\_{sk}) =
F\\ a_j (\eta\_{sk} - b_j) \\, \qquad a_j = \frac{c\\
\lambda_j}{\sqrt{1 - \lambda_j^2}}, \qquad b_j =
\frac{\tau_j}{\lambda_j} . \\ The **discrimination** \\a_j\\ is the
slope, and the **difficulty** \\b_j\\ is the ability at which a subject
has an even chance of a 1. With `link = "logit"` this is the
two-parameter logistic (2PL) model, and with the probit link the
two-parameter normal ogive model.

``` r

irt_parameters(fit_logit)
#>  item  factor     a a.lower a.upper      b b.lower b.upper
#>    y1 ability 0.790   0.313   1.374 -3.485  -8.130  -2.285
#>    y2 ability 0.697   0.378   1.134 -1.408  -2.430  -0.934
#>    y3 ability 0.869   0.502   1.492 -0.286  -0.547  -0.118
#>    y4 ability 0.672   0.345   1.082 -1.897  -3.484  -1.271
#>    y5 ability 0.636   0.269   1.100 -3.212  -7.145  -2.060
#> # ℹ Posterior medians, with 95% credible intervals
```

The estimates are posterior medians [here too](#sec-medians), since
\\b_j\\ divides by \\\lambda_j\\ and \\a_j\\ by \\\sigma_j\\. Two
arguments control the output: `level` for the credible intervals, and
`nsamp` for the number of posterior draws behind them.

The difficulties and discriminations are always for factors with
variance 1, whatever `std.lv` is.

``` r

irt <- irt_parameters(fit_logit)
ability <- seq(-6, 4, length.out = 200)
do.call(rbind, lapply(seq_len(nrow(irt)), function(j) {
  data.frame(
    item = irt$item[j], ability, prob = plogis(irt$a[j] * (ability - irt$b[j]))
  )
})) |>
  ggplot(aes(ability, prob, colour = item)) +
  geom_hline(yintercept = 0.5, linetype = "dashed", colour = "grey60") +
  geom_line(linewidth = 0.8) +
  labs(x = "Ability", y = "Probability of a right answer", colour = NULL) +
  theme_minimal()
```

![](binary_files/figure-html/fig-icc-1.png)

Figure 3: Item characteristic curves of the 2PL model, at the posterior
medians. Each curve crosses one half at the difficulty of its item.

## Several factors

Nothing changes in the call. The correlations between the factors are
estimated too, each with a uniform prior on \\(-1, 1)\\.

``` r

set.seed(11)
eta <- matrix(rnorm(1000), 500) %*% chol(matrix(c(1, 0.5, 0.5, 1), 2))
two <- sapply(1:8, function(j) {
  1 * (0.7 * eta[, 1 + (j > 4)] + sqrt(1 - 0.7^2) * rnorm(500) > 0)
})
colnames(two) <- paste0("u", 1:8)
two <- as.data.frame(two)

fit_2f <- acfa(
  "f1 =~ u1 + u2 + u3 + u4
   f2 =~ u5 + u6 + u7 + u8",
  two, ordered = TRUE
)
fit_1f <- acfa(
  "f =~ u1 + u2 + u3 + u4 + u5 + u6 + u7 + u8",
  two, ordered = TRUE
)
coef(fit_2f)["f1~~f2"]
#>    f1~~f2 
#> 0.5224442
compare(fit_2f, fit_1f)
#> Bayesian Model Comparison (INLAvaan)
#> Models ordered by marginal log-likelihood
#> 
#>   Model npar Marg.Loglik   logBF      DIC     pD
#>  fit_2f   17   -2534.644   0.000 4999.983 16.892
#>  fit_1f   16   -2581.811 -47.167 5098.258 15.769
```

The default `cor_map = "tanh"` keeps each correlation in \\(-1, 1)\\ on
its own. With two factors that is all that is needed. With three or more
highly correlated factors, a set of valid correlations may not form a
valid correlation matrix. Use `control = list(cor_map = "xcpc")` there,
which maps the whole matrix at once (see the [article on the xcpc
map](https://inlavaan.haziqj.ml/articles/xcpc.md)).

## After the fit

The likelihood is the full-information one, so quantities built on it
have their usual meaning.

``` r

loo(fit)
#> ── Leave-one-subject-out ────────────────────────── 1000 subjects, second-order ──
#> 
#>          Estimate   SE
#> elpd_loo  -2476.8 39.0
#> p_loo        10.2  0.4
#> looic      4953.5 77.9
#> 
#> ── Curvature check ───────────────────────────────────────────────────────────────
#> 
#>   first-to-second-order gap         5.0
#>   pD/2 (trace)                      4.9
#>   excess over pD/2 (trace)        +2.1%
#> 
#> ℹ The gap approaches pD/2 (trace) from above. A large excess says the
#>   second-order expansion has not settled over the sample.
head(summary(predict(fit))$Mean)
#>        ability
#> [1,] -1.770019
#> [2,] -1.759730
#> [3,] -1.829540
#> [4,] -1.352066
#> [5,] -1.407127
#> [6,] -1.374450
```

| Function | Binary fits |
|:---|:---|
| [`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md), [`coef()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md), [`vcov()`](https://inlavaan.haziqj.ml/reference/vcov.md), [`plot()`](https://inlavaan.haziqj.ml/reference/plot.md), [`standardisedsolution()`](https://inlavaan.haziqj.ml/reference/standardisedsolution.md) | yes |
| [`logLik()`](https://inlavaan.haziqj.ml/reference/logLik.md), [`compare()`](https://inlavaan.haziqj.ml/reference/compare.md) | yes, but not between a binary and a continuous fit |
| [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md), [`waic()`](https://inlavaan.haziqj.ml/reference/waic.md) | up to three factors, always by the grid |
| `predict(type = "lv")` | factor scores, up to three factors, also for `newdata` |
| [`simulate()`](https://inlavaan.haziqj.ml/reference/simulate.md) | data sets in the original categories |
| [`sampling()`](https://inlavaan.haziqj.ml/reference/sampling.md) | types `"lavaan"`, `"theta"`, `"latent"`, and `"implied"` |
| [`fitted()`](https://inlavaan.haziqj.ml/reference/fitted.md) | moments of the latent responses |
| [`residuals()`](https://inlavaan.haziqj.ml/reference/residuals.md) | probit link only, against polychoric correlations |
| [`diagnostics()`](https://inlavaan.haziqj.ml/reference/diagnostics.md) | yes, always about factors with variance 1 |
| PPP | any number of factors, with M2 on the margins and the pairs of items as the discrepancy |
| DIC, [`deviance()`](https://inlavaan.haziqj.ml/reference/deviance.md), `logLik(type = "plugin")` | up to three factors, with the factors integrated out |
| [`bfit_indices()`](https://inlavaan.haziqj.ml/reference/bfit_indices.md) | not available |

[`predict()`](https://inlavaan.haziqj.ml/reference/predict.md) follows
the scale of the report. To compare the ability of a subject with the
difficulty of an item, keep the default `std.lv = TRUE`, so that both
refer to a factor with variance 1.

## Warnings and what to do

| The fit says | What happened | What to do |
|:---|:---|:---|
| The grid over the factors is too coarse | A loading or a correlation is near 1 | Refit with the `inner_nodes` it suggests |
| The fit has no VB correction | A loading is so close to 1, often in a small sample, that the correction cannot be computed | Marginals are unaffected. Treat the marginal log-likelihood and [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) with a little care |
| The loading of the marker item can be close to zero | With `std.lv = FALSE` the estimates divide by it | `std.lv = TRUE`, or another item first |
| The standardised loading can be close to 1 | Theta-scale estimates divide by \\\sigma_j\\ | Report on the delta scale |
| The grid over the factors is too narrow | A covariate moves some persons very far | Look for outliers in the covariates |
| The prior of the thresholds has a large effect on the regression coefficients of a covariate | The fit has `threshold_prior = "zero"` and the mean of the covariate is far from 0, so the thresholds at covariates of 0 must be large, and their prior does not expect that | Leave `threshold_prior` at its default `"mean"`, centre the covariate, or set a wider prior of the thresholds in `dp` |
| [`predict()`](https://inlavaan.haziqj.ml/reference/predict.md) gives `NA` scores for some persons | Their covariates are too far from those of the fit for the grid | Check their covariates |
| `inner_int = "laplace"` is for comparison only | See [above](#sec-inner) | `"quadrature"` |
| The posterior draws had a factor correlation matrix that is not positive definite | Three or more highly correlated factors | `control = list(cor_map = "xcpc")` |

With `silent = TRUE` none of these warnings are shown, so leave it off
while you build a model.

## Covariates of the factors

A covariate can predict a factor, for one to three factors:

``` r

fit <- acfa("f =~ u1 + u2 + u3 + u4\n f ~ age + female", data,
            ordered = c("u1", "u2", "u3", "u4"))
```

The residual variance of the factor is 1, so a coefficient is in
residual SDs of the factor, and the loadings are standardised given the
covariates. The thresholds are those of a person whose covariates are
all 0.

The prior of a threshold is somewhere else. It is on the threshold at
the means of the covariates, \\t_j = \tau_j - \lambda_j \sum_h \gamma_h
\bar{x}\_h\\, as brms does with the intercept of a regression. This
holds for the default prior, and for one that you set in `dp` or with
`prior()`. So you need not centre a covariate: its origin changes the
thresholds, and nothing else.

`control = list(threshold_prior = "zero")` puts the prior on \\\tau_j\\
itself, as in blavaan. With a covariate that is not centred, that prior
is about a person far from the data. It then moves the coefficients and
makes their posterior SDs smaller: a little for an age in years, and a
lot for a calendar year, whose coefficient it takes almost to 0. The
move can also be away from 0. With items that nearly all persons answer
in the same way, an age in years can show an effect that is not in the
data. The fit warns when this matters.

Standardise covariates in the data, because `std.ov = TRUE` is refused
with them. A prior on a coefficient in the model syntax needs the
default `std.lv = TRUE` and no loading fixed by the syntax. The PPP is
not available for these models. Use
[`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) and
[`compare()`](https://inlavaan.haziqj.ml/reference/compare.md).

## What is not supported yet

INLAvaan fits models where every item is binary and loads on exactly one
factor, in one group and at one level. Anything else stops with a
message that says why.

|  | Not supported yet | Example |
|:---|:---|:---|
| **Items** | More than two categories | a 5-point Likert item |
|  | Binary and continuous items together | `f =~ u1 + u2 + x1`, with only `u1` and `u2` in `ordered` |
| **Loadings** | Cross-loadings | `f1 =~ u1 + u2 + u3` and `f2 =~ u3 + u4 + u5` |
|  | Bifactor models | a general factor `g` on top of `f1` and `f2` |
|  | Equality constraints, and so the one-parameter (1PL) model | `f =~ a*u1 + a*u2 + a*u3` |
| **Residuals** | Residual covariances | `u1 ~~ u2` |
| **Structure** | Direct effects of a covariate on an item | `u1 ~ age` |
|  | Covariates with more than three factors | `f4 ~ age` |
|  | Regressions among factors | `f2 ~ f1` |
| **Data** | Several groups | `group = "school"` |
|  | Several levels | `cluster = "school"` |
|  | Sampling weights | `sampling.weights = "w"` |

For these models, use lavaan (for example with `estimator = "WLSMV"`) or
blavaan, where they support them.

## In short

``` r

# Factor analysis
fit <- acfa(mod, data, ordered = TRUE)

# Item response theory (2PL)
fit <- acfa(mod, data, ordered = TRUE, link = "logit")
irt_parameters(fit)

# Missing answers
fit <- acfa(mod, data, ordered = TRUE, missing = "ml")
```

The remaining options are for comparing methods (`inner_int`,
`loading_map`), for difficult cases (`inner_nodes`, `cor_map`), and for
matching the output of other software (`parameterization`, `std.lv`).
