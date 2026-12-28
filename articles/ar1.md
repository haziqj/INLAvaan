# Discrete-time autoregressive models for longitudinal data

Consider a study in which 50 people rate their mood once a day for 50
consecutive days. We use the simulated data from the [`mlts` AR(1)
example](https://cran.r-project.org/web/packages/mlts/vignettes/manifest_ar.html)
and interpret `Y1` as a mood score.

``` r

dat <- mlts::ar1_data
dat <- dat[order(dat$ID, dat$time), ]
head(dat)
#>   ID time    Y1
#> 1  1    1  1.16
#> 2  1    2 -0.29
#> 3  1    3  0.40
#> 4  1    4 -0.18
#> 5  1    5 -0.66
#> 6  1    6  0.42
```

Each row records the score for one person (`ID`) on one day (`time`). We
assume independence across people and allow observations within a person
to be dependent. We can therefore write this as a [multilevel
model](https://inlavaan.haziqj.ml/articles/multilevel.md) with occasions
at level 1 nested within people (clusters) at level 2 ([Rabe-Hesketh &
Skrondal, 2022, Section 5.8](#ref-rabehesketh2022multilevel)).

We assume equally spaced observations and take one day as the unit of
time. A first-order autoregressive model, or AR(1), uses yesterday’s
score to predict today’s score. This can be specified effortlessly with
the new parser in lavaan 0.7-4.

## One model, two parameterisations

Let \\y\_{it}\\ denote person \\i\\’s score on day \\t\\ and \\\mu_i
\sim N(\mu,\tau^2)\\ their usual level. With a **fixed effect slope**
\\\phi\\, deviations from each person’s usual level follow the same
AR(1) model, \\ y\_{it} - \mu_i = \phi(y\_{i,t-1} - \mu_i) +
\epsilon\_{it}, \qquad \epsilon\_{it} \overset{\mathrm{iid}}{\sim}
N(0,\sigma^2). \\ We assume the innovations \\\epsilon\_{it}\\ are
independent of the person effects. The slope \\\phi\\ measures
persistence, the expected deviation tomorrow for a one-unit deviation
today. We call this **latent centring** because we estimate \\\mu_i\\
jointly with the other parameters instead of subtracting the person’s
sample mean ([Asparouhov & Muthén, 2019](#ref-asparouhov2019latent)).
Centring the lag on the sample mean can bias the estimated
autoregressive slope downwards ([Hamaker & Grasman,
2015](#ref-hamaker2015center)).

Now consider an alternative parameterisation without centring. We
regress today’s score on yesterday’s score with a separate intercept
\\\alpha_i\\ for each person, \\ \begin{aligned} \text{Level 1} &&
y\_{it} &= \alpha_i + \phi\\y\_{i,t-1} + \epsilon\_{it}, \\ \text{Level
2} && \alpha_i &= a + u_i, \quad u_i \sim N(0,b\_\alpha). \end{aligned}
\\ Here \\\alpha_i\\ is the expected score for person \\i\\ when
yesterday’s score was zero.

To relate the two parameterisations, we expand the brackets in the
centred model and add \\\mu_i\\ to both sides. \\ \begin{aligned}
y\_{it} - \mu_i &= \phi\\y\_{i,t-1} - \phi\mu_i + \epsilon\_{it}, \\
y\_{it} &= \mu_i - \phi\mu_i + \phi\\y\_{i,t-1} + \epsilon\_{it} \\ &=
(1-\phi)\mu_i + \phi\\y\_{i,t-1} + \epsilon\_{it}. \end{aligned} \\
Matching the intercepts in the last line and the level-1 equation gives
\\\alpha_i = (1-\phi)\mu_i\\. At level 2, \\a = \mathrm{E}(\alpha_i)\\,
\\u_i = \alpha_i - a\\ and \\b\_\alpha = \operatorname{Var}(\alpha_i)\\,
so \\ a = (1-\phi)\mu, \qquad u_i = (1-\phi)(\mu_i-\mu), \qquad
b\_\alpha = (1-\phi)^2\tau^2. \\

For \\\phi \ne 1\\, the two parameterisations give the same conditional
likelihood. With `latent_centring = FALSE` (the default), the level-2
intercept and variance are \\a\\ and \\b\_\alpha\\. We can define the
transformed parameters directly in the model syntax, and `INLAvaan` will
transform posterior draws automatically.

## Random slopes

To allow persistence to vary across people, we replace \\\phi\\ with a
[**random
slope**](https://inlavaan.haziqj.ml/articles/multilevel.html#random-slopes)
\\\phi_i\\. This gives the dynamic SEM of Asparouhov et al.
([2018](#ref-asparouhov2018dynamic), eq. 27), \\ y\_{it} - \mu_i =
\phi_i(y\_{i,t-1} - \mu_i) + \epsilon\_{it}, \\ where the person effects
follow a bivariate normal distribution, \\ \begin{pmatrix}\mu_i \\
\phi_i\end{pmatrix} \sim N_2\\\left( \begin{pmatrix}\mu \\
\phi\end{pmatrix}, \begin{pmatrix} \tau^2 & \rho\tau\omega \\
\rho\tau\omega & \omega^2 \end{pmatrix} \right). \\ Here \\\phi\\ and
\\\omega\\ are the population mean and standard deviation of
persistence. The correlation \\\rho\\ tells us whether people with
higher usual mood tend to show greater persistence. For
\\\|\phi_i\|\<1\\, a one-unit deviation decays to \\\phi_i^k\\ in
expectation after \\k\\ days. Neither package imposes this stationarity
bound in the models below.

The intercept in the uncentred regression is now \\\alpha_i =
(1-\phi_i)\mu_i\\. This product is generally non-Gaussian even when
\\\mu_i\\ and \\\phi_i\\ are jointly Gaussian. Assuming joint normality
for \\(\alpha_i,\phi_i)\\ therefore gives a different model, and a
definition with `:=` cannot make the two models equivalent.

## Fit with mlts

We fit both models with a common innovation variance \\\sigma^2\\ across
people. In `mlts` 2.0.1, `fix_dynamics` selects a fixed effect slope
(`TRUE`) or a random slope (`FALSE`).

``` r

fit_stan <- function(fixed, ...) {
  model <- mlts::mlts_model(q = 1, fix_dynamics = fixed, fix_inno_vars = TRUE)
  fit <- mlts::mlts_fit(
    model = model, data = dat, id = "ID", ts = "Y1", time = "time",
    chains = 4, cores = 4, iter = 4000, seed = 2026, refresh = 0, ...
  )
  fit$pop.pars.summary
}
stan_fits <- list(
  random = fit_stan(FALSE, control = list(adapt_delta = 0.999, max_treedepth = 14)),
  fixed = fit_stan(TRUE)
)
```

The four Stan chains give 8,000 draws after warmup per model. Across the
population parameters the largest \\\widehat R\\ is 1.001 and the
smallest bulk effective sample size is 1,659.

## Fit with INLAvaan

With lavaan 0.7-4 or later, `panel` identifies the person and the time
of each observation. The expression `Y1[t-1]` refers to the same
person’s score exactly one day earlier. With the default listwise
deletion, a missed day also removes the following day’s transition. Here
we condition on each person’s first score, leaving
\\50\times49=2{,}450\\ transitions. We skip the usual SEM fit tests
because consecutive transitions share an observation.

The likelihood treats the first score, and the first score after a gap,
as unrelated to the person’s usual level. In short or interrupted series
this makes the estimate of \\\phi\\ too large, the more so when
persistence is high, and INLAvaan then gives a warning. With 49 unbroken
transitions for each person and a moderate \\\phi\\, the effect is
negligible here.

Each person contributes one term \\L_i\\ to the likelihood
\\L=\prod\_{i=1}^{50}L_i\\. Writing \\f\\ for the Gaussian transition
density, the random slope model gives \\ L_i = \iint
\left\[\prod\_{t=2}^{50} f(y\_{it}\mid y\_{i,t-1},\mu_i,\phi_i)\right\]
dP(\mu_i\mid\phi_i)\\dP(\phi_i). \\ Stan samples both person effects.
INLAvaan integrates out \\\mu_i\\ analytically and uses one-dimensional
adaptive Gauss–Hermite quadrature over \\\phi_i\\ for each person. With
a fixed effect slope, \\\phi_i=\phi\\ and no quadrature is needed.

We use `latent_centring = TRUE` in both fits, so `Y1 ~ 1` and `Y1 ~~ Y1`
at level 2 describe the mean \\\mu\\ and variance \\\tau^2\\ of the
person means. In the random slope model, `rv('phi_i')` names the
person-specific slope, `phi_i ~ 1` estimates \\\phi\\ and `phi_i ~~ Y1`
estimates \\\operatorname{Cov}(\phi_i,\mu_i)\\.

``` r

library(INLAvaan)
set.seed(2026)
mod_random <- "
  level: 1
    Y1 ~ rv('phi_i')*Y1[t-1]
    Y1 ~~ v*Y1
  level: 2
    Y1 ~ mu*prior('normal(0,10)')*1
    phi_i ~ phi*prior('normal(0,2)')*1
    Y1 ~~ b*Y1
    phi_i ~~ h*phi_i
    phi_i ~~ u*Y1

  sigma := sqrt(v)
  tau := sqrt(b)
  omega := sqrt(h)
  rho := u / sqrt(b*h)
"
fit_random <- asem(
  mod_random, dat, panel = c(id = "ID", time = "time"),
  latent_centring = TRUE, test = "none"
)
```

For a fixed effect slope, \\\phi\\ goes directly on the lag.

``` r

mod_fixed <- "
  level: 1
    Y1 ~ phi*prior('normal(0,2)')*Y1[t-1]
    Y1 ~~ v*Y1
  level: 2
    Y1 ~ mu*prior('normal(0,10)')*1
    Y1 ~~ b*Y1

  sigma := sqrt(v)
  tau := sqrt(b)
"
fit_fixed <- update(fit_random, model = mod_fixed)
```

Both packages use \\\mu\sim N(0,10^2)\\ and \\\phi\sim N(0,2^2)\\, with
a uniform prior on \\\rho\in(-1,1)\\ in the random slope model. For the
standard deviations, INLAvaan uses exponential priors with rate 0.5 and
`mlts` uses half-Cauchy priors with scale 2.5.

## Compare the posteriors

The table gives posterior medians and equal-tailed 95% credible
intervals.

| Slope | Parameter | INLAvaan | mlts |
|:---|:---|---:|---:|
| Random | Mean persistence \\\phi\\ | 0.277 \[0.221, 0.331\] | 0.276 \[0.219, 0.330\] |
| Random | Population mean \\\mu\\ | 0.731 \[0.564, 0.898\] | 0.731 \[0.558, 0.908\] |
| Random | Innovation SD \\\sigma\\ | 0.869 \[0.846, 0.895\] | 0.869 \[0.845, 0.895\] |
| Random | SD of person means \\\tau\\ | 0.587 \[0.480, 0.749\] | 0.590 \[0.480, 0.742\] |
| Random | SD of persistence \\\omega\\ | 0.136 \[0.084, 0.197\] | 0.135 \[0.080, 0.197\] |
| Random | Correlation \\\rho\\ | 0.015 \[-0.389, 0.420\] | 0.008 \[-0.392, 0.409\] |
| Fixed effect | Mean persistence \\\phi\\ | 0.289 \[0.249, 0.328\] | 0.289 \[0.250, 0.327\] |
| Fixed effect | Population mean \\\mu\\ | 0.730 \[0.562, 0.897\] | 0.730 \[0.555, 0.903\] |
| Fixed effect | Innovation SD \\\sigma\\ | 0.877 \[0.854, 0.903\] | 0.877 \[0.852, 0.902\] |
| Fixed effect | SD of person means \\\tau\\ | 0.585 \[0.484, 0.744\] | 0.589 \[0.476, 0.746\] |

Both packages estimate the fixed effect slope \\\phi\\ at about 0.29 and
the population mean at about 0.73. On the uncentred scale, these values
imply an intercept of \\(1-0.29)\times 0.73 \approx 0.52\\.

In the random slope model, INLAvaan estimates \\\phi=0.277\\ and
\\\omega=0.136\\. For people one standard deviation below and above the
mean persistence, a one-unit deviation today leaves about 0.14 and 0.41
units tomorrow, respectively. The interval for \\\rho\\ spans zero, so
the direction of the association between usual mood and persistence
remains uncertain.

Which of the two models would predict a new person better?
[`compare()`](https://inlavaan.haziqj.ml/reference/compare.md) with
`loo = TRUE` leaves out one person at a time. It leaves out whole people
because each score is also the lag of the next one.

``` r

comparison <- compare(fit_fixed, fit_random, loo = TRUE)
comparison
#> Bayesian Model Comparison (INLAvaan)
#> Models ordered by ELPD (Taylor LOO, second-order)
#> elpd_diff/se_diff are paired differences vs the best model
#> 
#>       Model npar Marg.Loglik  logBF      ELPD     SE p_loo elpd_diff se_diff
#>  fit_random    6   -3229.423  0.000 -3214.766 55.260 6.779      0.00   0.000
#>   fit_fixed    4   -3232.244 -2.822 -3220.595 55.376 6.027     -5.83   4.687
```

The random slope model has the higher expected log predictive density,
by 5.8 with a standard error of 4.7. This is little more than one
standard error, so the data favour it only weakly.

## Person-specific predictions

What do the 50 scores tell us about each person’s usual mood and
persistence? Although we integrated out \\\mu_i\\ and \\\phi_i\\ when
fitting the model, we can still draw from their joint posterior. For
each draw of the population parameters,
[`predict()`](https://inlavaan.haziqj.ml/reference/predict.md) samples
\\\phi_i\\ from the quadrature nodes using person \\i\\’s posterior
weights. It then draws \\\mu_i\\ from its conditional normal posterior
given \\\phi_i\\ and that person’s observed transitions.

The default is level 2, with one row per person. The columns `Y1` and
`phi_i` below give the posterior means of \\\mu_i\\ and \\\phi_i\\.

``` r

set.seed(2026)
scores <- predict(fit_random, summary = TRUE)
head(round(scores$Mean, 3))
#>       Y1 phi_i
#> 1 -0.151 0.121
#> 2  0.715 0.480
#> 3  0.242 0.333
#> 4  0.556 0.243
#> 5  0.215 0.299
#> 6  0.567 0.277
```

With `level = 1` we get deviations \\y\_{it} - \mu_i\\ for each retained
transition.

What scores would we predict for person 1 over the next week? Their
score on day 50 was 0.90, so the expected score on day 51 given their
person effects is \\ \mathrm{E}(y\_{1,51}\mid
y\_{1,50}=0.90,\mu_1,\phi_1) = \mu_1 + \phi_1(0.90-\mu_1). \\ At each
subsequent step we use the previous prediction as the lag, keeping the
same person effects throughout the week. For a forecast \\h\\ days
ahead, substituting the AR(1) equation repeatedly gives \\
y\_{i,t+h}=\mu_i+\phi_i^h(y\_{it}-\mu_i)
+\sum\_{j=0}^{h-1}\phi_i^j\epsilon\_{i,t+h-j}. \\ Use `type = "yhat"`
for the conditional mean or `type = "ypred"` to draw the innovations as
well. Supplying `horizon` defaults to `"ypred"`.

``` r

person <- subset(dat, ID == 1)
pred <- predict(fit_random, newdata = person, horizon = 7, summary = TRUE)
week <- sapply(pred[c("2.5%", "50%", "97.5%")], function(x) x[, "Y1"])
round(week, 2)
#>        2.5%   50% 97.5%
#> 1[51] -1.72  0.02  1.73
#> 1[52] -1.84 -0.11  1.65
#> 1[53] -1.93 -0.09  1.69
#> 1[54] -1.90 -0.09  1.62
#> 1[55] -1.78 -0.12  1.64
#> 1[56] -1.85 -0.14  1.64
#> 1[57] -1.92 -0.20  1.57
```

The row `1[51]` gives the forecast for person 1 on day 51. Their
estimated persistence is only 0.12, so we expect little of the day-50
deviation to carry over.

## Conclusion

With a fixed effect slope, a mood score one unit above a person’s usual
level today predicts a score about 0.29 units above it tomorrow. A
random slope lets this persistence vary from person to person.

Suppose we also measured stress (`Y2`) each day. A bivariate vector
autoregression, or VAR(1), uses yesterday’s mood and stress to predict
both scores today. With `latent_centring = TRUE`, we model deviations
from each person’s usual mood and stress using four fixed effect slopes.

``` r

mod_var <- "
  level: 1
    Y1 ~ phi11*Y1[t-1] + phi12*Y2[t-1]
    Y2 ~ phi21*Y1[t-1] + phi22*Y2[t-1]
    Y1 ~~ Y1 + Y2
    Y2 ~~ Y2
  level: 2
    Y1 ~ 1
    Y2 ~ 1
    Y1 ~~ Y1 + Y2
    Y2 ~~ Y2
"
```

For example, `phi12` tells us how much today’s expected mood changes for
each extra unit of stress yesterday, holding yesterday’s mood constant.
We use the same `panel` specification and
[`predict()`](https://inlavaan.haziqj.ml/reference/predict.md) calls as
before.

The table lists what INLAvaan can do with a lagged outcome in long data.
The first column is the regression on the observed lag
(`latent_centring = FALSE`, the default).

| Feature | Observed lag | Latent centring |
|:---|:--:|:--:|
| **Models** |  |  |
| AR(1) with a fixed effect slope | ✓ | ✓ |
| AR(1) with a random slope | ✓ | ✓ |
| Correlation of the random slope with the person’s usual level | ✗ | ✓ |
| VAR(1) for two variables with fixed effect slopes | ✓ | ✓ |
| VAR(1) for two variables with random slopes | ✓ | ✗ |
| Three or more variables | ✓ | ✗ |
| Two or more lags | ✓ | ✗ |
| Covariates at either level | ✓ | ✗ |
| Priors, shared labels and parameters defined with `:=` | ✓ | ✓ |
| **Model comparison** |  |  |
| Marginal likelihood, Bayes factor and DIC | ✓ | ✓ |
| [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md), [`waic()`](https://inlavaan.haziqj.ml/reference/waic.md) and [`compare()`](https://inlavaan.haziqj.ml/reference/compare.md) by person | ✓ | ✓ |
| **Predictions** |  |  |
| Usual level of each person | ✗ | ✓ |
| Random slope of each person | ✓ | ✓ |
| Next-day predictions for the observed days | ✓ | ✓ |
| Forecasts with `horizon` | ✗ | ✓ |
| New people or new days from raw data in `newdata` | ✗ | ✓ |
| **Summaries** |  |  |
| Standardised estimates, [`fitted()`](https://inlavaan.haziqj.ml/reference/fitted.md) and [`residuals()`](https://inlavaan.haziqj.ml/reference/residuals.md) | ✓ | ✗ |

Standardised slopes on an observed lag use its total standard deviation,
which includes the differences between people.

The following are not available with either parameterisation:

- lags that are missing, integrated out or filled in, instead of
  dropping the transitions that need them
- a distribution for the first score (with the observed lag, the first
  scores as level-2 predictors remove the bias in short series, see
  [`?inlavaan`](https://inlavaan.haziqj.ml/reference/inlavaan.md))
- leave-future-out scores, which check forecasts made from the earlier
  days alone
- a check of absolute fit made for time series (the PPP, BRMSEA and
  similar indices do not apply)
- data sets drawn from the fitted model with
  [`simulate()`](https://inlavaan.haziqj.ml/reference/simulate.md)
- innovation variances that differ between people
- lags of latent factors, and binary or ordinal outcomes
- several groups
- constraints written with `==`, for which a shared label is the
  alternative.

The rows with a cross under latent centring are open too: random slopes
in a VAR(1), covariates, and models with more variables or lags.

## References

Asparouhov, T., Hamaker, E. L., & Muthén, B. (2018). Dynamic structural
equation models. *Structural Equation Modeling: A Multidisciplinary
Journal*, *25*(3), 359–388.
<https://doi.org/10.1080/10705511.2017.1406803>

Asparouhov, T., & Muthén, B. (2019). Latent variable centering of
predictors and mediators in multilevel and time-series models.
*Structural Equation Modeling: A Multidisciplinary Journal*, *26*(1),
119–142. <https://doi.org/10.1080/10705511.2018.1511375>

Hamaker, E. L., & Grasman, R. P. P. P. (2015). To center or not to
center? Investigating inertia with a multilevel autoregressive model.
*Frontiers in Psychology*, *5*, 1492.
<https://doi.org/10.3389/fpsyg.2014.01492>

Rabe-Hesketh, S., & Skrondal, A. (2022). *Multilevel and longitudinal
modeling using Stata: Continuous responses* (4th ed., Vol. 1). Stata
Press.
<https://www.stata-press.com/books/multilevel-longitudinal-modeling-stata/>
