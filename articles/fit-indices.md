# Bayesian Fit Indices

## Introduction

Classical SEM fit indices (RMSEA, CFI, TLI, etc.) are computed from a
single maximum-likelihood chi-square statistic. In Bayesian SEM, the
parameters are random, so **each posterior draw** yields a different
chi-square value and, therefore, a different set of fit indices.
INLAvaan provides Bayesian analogues of the most common indices,
following the framework of Garnier-Villarreal and Jorgensen
([2020](#ref-garnier2020adapting)), as implemented in
[blavaan](https://blavaan.org). Two more measures describe the fit of
the model as a whole: the posterior predictive p-value (PPP) and the
deviance information criterion (DIC).

This vignette covers:

1.  Mathematical definitions of the Bayesian fit indices and of the two
    rescaling methods (`"devM"` and `"MCMC"`).
2.  A worked example with the Holzinger–Swineford data.
3.  The posterior predictive p-value and the DIC.
4.  The baseline model of the incremental indices.
5.  The two rescaling methods in practice.
6.  Differences between INLAvaan and blavaan.

## Mathematical background

### Deviance and chi-square

Let \\\boldsymbol\theta^{(s)}\\ denote the \\s\\-th posterior draw of
the model parameters (\\s = 1, \dots, M\\). The draws come from
INLAvaan’s approximation to the posterior: the fitted marginals
(skew-normal by default), coupled by a Gaussian copula (see the
[sampling article](https://inlavaan.haziqj.ml/articles/sampling.md)). A
fit has \\M\\ = `nsamp` draws (1000 by default). By default, the fit
computes the log-likelihood of each draw for its deviance information
criterion (DIC, see [the PPP and the DIC](#sec-ppp-dic)), and keeps
them. The fit indices reuse these log-likelihoods. The per-sample
deviance chi-square is \\ \chi^2_s = 2 \bigl\[\ell\_{\text{sat}} -
\ell(\boldsymbol\theta^{(s)})\bigr\], \\ where \\\ell\_{\text{sat}}\\ is
the log-likelihood of the saturated model (sample moments equal model
moments) and \\\ell(\boldsymbol\theta^{(s)})\\ is the log-likelihood
evaluated at the \\s\\-th draw. This equals \\N \\
F\_{\text{ML}}(\boldsymbol\theta^{(s)})\\, where \\F\_{\text{ML}}\\ is
the ML discrepancy function. A draw whose log-likelihood cannot be
computed, usually because its implied covariance matrix is not positive
definite, has no chi-square. Its fit indices are missing (`NA`), the
summaries leave it out, and
[`bfit_indices()`](https://inlavaan.haziqj.ml/reference/bfit_indices.md)
warns how many draws it left out.

### Rescaling

Let \\p\\ be the number of sample moments (the sample variances and
covariances, and the sample means when the model has a mean structure,
counted over all groups as lavaan counts them for the degrees of
freedom), \\q\\ the number of free parameters, \\N\\ the number of
observations and \\G\\ the number of groups. INLAvaan supports two
rescaling methods, controlled by the `rescale` argument:

**`"devM"` (default).** Uses the effective number of parameters \\p_D\\
of the DIC (see [the PPP and the DIC](#sec-ppp-dic)). \\ d_s =
\chi^2_s - p_D, \qquad \mathrm{df} = p - p_D, \qquad N\_{\mathrm{adj}} =
N. \\ If \\p_D\\ is unreasonable (\\p_D \leq 0\\ or \\p_D \geq p\\),
INLAvaan falls back to using \\p_D = q\\.

**`"MCMC"`.** Uses the classical chi-square with \\N - 1\\ scaling. \\
d_s = \frac{N - 1}{N} \chi^2_s, \qquad \mathrm{df} = p - q, \qquad
N\_{\mathrm{adj}} = N - G. \\

In both cases the per-sample noncentrality parameter is \\\hat\lambda_s
= \max(d_s - \mathrm{df},\\ 0)\\.

When \\\mathrm{df} \leq 0\\, the effective number of parameters is not
smaller than \\p\\, as for a just-identified model with
`rescale = "MCMC"` (with `"devM"`, \\p_D\\ can still be below \\p\\), or
for a model with many approximate equalities (`wiggle`). Then some
indices are not defined, and
[`bfit_indices()`](https://inlavaan.haziqj.ml/reference/bfit_indices.md)
gives a warning that names them. The absolute indices below are left
out, and BTLI, which divides by \\\mathrm{df}\\, is `NA`. When
\\\mathrm{df} \< 0\\, BCFI is `NA` too, since each \\\hat\lambda_s\\
then grows by \\-\mathrm{df}\\. BNFI does not use \\\mathrm{df}\\ and is
kept.

### Absolute fit indices

The following indices are computed at **each** posterior draw \\s\\,
generating a posterior distribution.

**BRMSEA (Bayesian RMSEA).** \\ \text{BRMSEA}\_s =
\sqrt{\frac{\hat\lambda_s}{\mathrm{df} \cdot N\_\text{adj}}} \cdot
\sqrt{G}. \\

**BGammaHat.** \\ \text{BGammaHat}\_s = \frac{v}{v + 2\hat\lambda_s /
N\_\text{adj}}, \\ where \\v\\ is the number of observed variables,
summed over the groups (and over the levels of a two-level model).

**Adjusted BGammaHat.** \\ \text{adjBGammaHat}\_s = 1 -
\frac{p}{\mathrm{df}} \bigl(1 - \text{BGammaHat}\_s\bigr). \\

**BMc (McDonald’s centrality index).** \\ \text{BMc}\_s =
\exp\\\bigl(-\tfrac{1}{2}\hat\lambda_s / N\_\text{adj}\bigr). \\

### Incremental fit indices

Incremental indices compare the target model against a **baseline**
(null) model. Let \\d_s^{(0)}\\, \\\mathrm{df}^{(0)}\\, and
\\\hat\lambda_s^{(0)}\\ denote the corresponding quantities for the
baseline model.

**BCFI (Bayesian CFI).** \\ \text{BCFI}\_s = 1 -
\frac{\hat\lambda_s}{\hat\lambda_s^{(0)}}. \\

**BTLI (Bayesian TLI).** \\ \text{BTLI}\_s = \frac{d_s^{(0)} /
\mathrm{df}^{(0)} - d_s / \mathrm{df}}{d_s^{(0)} / \mathrm{df}^{(0)} -
1}. \\

**BNFI (Bayesian NFI).** \\ \text{BNFI}\_s = \frac{d_s^{(0)} -
d_s}{d_s^{(0)}}. \\

Draw \\s\\ of the model is paired with draw \\s\\ of the baseline model,
and each model uses its own \\p_D\\ and its own \\p\\. When the baseline
has no noncentrality in a draw (\\\hat\lambda^{(0)}\_s = 0\\), BCFI is 1
if the model has none either, and 0 otherwise, as lavaan does for the
CFI. BTLI is missing (`NA`) in a draw where \\d^{(0)}\_s /
\mathrm{df}^{(0)} = 1\\, and the summaries leave such draws out.

For an object made by
[`bfit_indices()`](https://inlavaan.haziqj.ml/reference/bfit_indices.md)
(see the example below),
[`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md)
reports the posterior expectations (EAP), standard deviations,
quantile-based credible intervals, and modes of these distributions.

## Example: three-factor CFA

We fit a three-factor CFA on the Holzinger–Swineford (1939) data.

``` r

HS.model <- "
  visual  =~ x1 + x2 + x3
  textual =~ x4 + x5 + x6
  speed   =~ x7 + x8 + x9
"

fit <- acfa(HS.model, HolzingerSwineford1939, silent = TRUE)
```

### Scalar fit measures

`fitMeasures()` returns the number of free parameters (`npar`), the
marginal log-likelihood (`margloglik`), the PPP (`ppp`), the DIC and its
effective number of parameters (`dic`, `p_dic`), and the posterior mean
(EAP) of each Bayesian fit index. For the incremental indices (BCFI,
BTLI and BNFI), INLAvaan fits the independence baseline model by itself
(see [Comparison with a baseline model](#sec-baseline)). The LOO and
WAIC measures join them when they are stored with the fit (see the [LOO
article](https://inlavaan.haziqj.ml/articles/loo.md)). Gradient and
other checks of the approximation are in
[`diagnostics()`](https://inlavaan.haziqj.ml/reference/diagnostics.md).

``` r

fitMeasures(fit)
#>         npar   margloglik          ppp          dic        p_dic       BRMSEA 
#>           21    -3830.485        0.000     7552.675       20.661        0.091 
#>    BGammaHat adjBGammaHat          BMc         BCFI         BTLI         BNFI 
#>        0.957        0.920        0.903        0.930        0.896        0.907
```

### Posterior distributions of fit indices

To inspect the full posterior distribution of each index, use
[`bfit_indices()`](https://inlavaan.haziqj.ml/reference/bfit_indices.md).
This returns an S3 object of class `"bfit_indices"`. By default it uses
the draws of the fit. A smaller `nsamp` takes the first `nsamp` of them,
and a larger one draws new samples.

``` r

bfi <- bfit_indices(fit)
bfi
#> Posterior summary of devM-based Bayesian fit indices (nsamp = 1000): 
#> 
#>       BRMSEA    BGammaHat adjBGammaHat          BMc         BCFI         BTLI 
#>        0.091        0.957        0.920        0.903        0.930        0.896 
#>         BNFI 
#>        0.907
```

Calling
[`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md)
gives a table of posterior summaries for each index: the mean, the SD,
the 2.5%, 25%, 50%, 75% and 97.5% quantiles, and the mode.

``` r

summary(bfi)
#> 
#> Posterior summary of devM-based Bayesian fit indices (nsamp = 1000):
#> 
#>               Mean    SD  2.5%   25%   50%   75% 97.5%  Mode
#> BRMSEA       0.091 0.005 0.083 0.088 0.091 0.095 0.102 0.090
#> BGammaHat    0.957 0.004 0.947 0.954 0.957 0.960 0.964 0.958
#> adjBGammaHat 0.920 0.008 0.902 0.915 0.921 0.926 0.934 0.923
#> BMc          0.903 0.010 0.882 0.897 0.904 0.910 0.920 0.906
#> BCFI         0.930 0.008 0.914 0.926 0.931 0.936 0.943 0.933
#> BTLI         0.896 0.011 0.871 0.889 0.898 0.904 0.915 0.900
#> BNFI         0.907 0.007 0.891 0.902 0.908 0.912 0.919 0.909
```

You can also access the raw per-sample vectors for custom analysis:

``` r

hist(bfi$indices$BRMSEA, breaks = 30, main = "BRMSEA", xlab = "BRMSEA",
     col = "steelblue", border = "white")
```

![](fit-indices_files/figure-html/bfi-hist-1.png)

Posterior distribution of BRMSEA

## The PPP and the DIC

Two more measures come from the posterior draws: the posterior
predictive p-value (PPP) and the deviance information criterion (DIC).
INLAvaan computes them once, when the model is fitted, and stores them
with the fit. The `test` argument of the fit chooses them: the default
`test = "standard"` computes both, `test = "dic"` only the DIC, and
`test = "none"` neither. `summary(fit)` shows them above the parameter
estimates. `get_inlavaan_internal(fit, "test")` lists what was asked
for, what was computed, and the reason for anything that was skipped.
Both depend on the random draws, so call
[`set.seed()`](https://rdrr.io/r/base/Random.html) before the fit to
reproduce them.

``` r

fitMeasures(fit, c("ppp", "dic", "p_dic"))
#>      ppp      dic    p_dic 
#>    0.000 7552.675   20.661
```

### Posterior predictive p-value

The PPP ([Gelman et al. 1996](#ref-gelman1996posterior)) asks how often
data from the fitted model fit worse than the observed data. For a
single-level model, INLAvaan answers this with covariance matrices. At
each draw \\\boldsymbol\theta^{(s)}\\ it takes the model-implied
covariance matrix \\\boldsymbol\Sigma_s\\ and draws a replicate sample
covariance matrix from its distribution under the model, a scaled
Wishart distribution: \\ \mathbf{S}^{\text{rep}}\_s \sim \mathcal{W}(n -
1, \boldsymbol\Sigma_s) / (n - 1), \\ where \\n\\ is the number of
observations (of the group, when there are several groups). The
discrepancy between a covariance matrix \\\mathbf{S}\\ and
\\\boldsymbol\Sigma\\ is the maximum likelihood fit function \\
F(\mathbf{S}, \boldsymbol\Sigma) = \log\|\boldsymbol\Sigma\| +
\operatorname{tr}(\boldsymbol\Sigma^{-1}\mathbf{S}) -
\log\|\mathbf{S}\| - k, \\ where \\k\\ is the number of observed
variables. The PPP is the share of draws in which the replicate is at
least as far from the model as the data: \\ \text{PPP} = \frac{1}{M}
\sum\_{s=1}^{M} \mathbb{I}\bigl\\F(\mathbf{S}^{\text{rep}}\_s,
\boldsymbol\Sigma_s) \geq F(\mathbf{S}, \boldsymbol\Sigma_s)\bigr\\. \\

Some details:

- \\\mathbf{S}\\ is the sample covariance matrix with divisor \\n - 1\\.
  With missing data (`missing = "ml"`) it is the saturated (EM)
  estimate.
- With several groups, the discrepancies of the groups are added.
- With fixed covariates (`fixed.x = TRUE`), the discrepancy is that of
  the outcomes given the covariates.
- The discrepancy has no term for the means. With a mean structure, the
  PPP sees the means only through their effect on the covariance
  parameters. To compare models that differ in their means, use the DIC
  or [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md).
- A draw whose implied covariance matrix is not positive definite cannot
  be scored. The PPP leaves such a draw out and warns how many it left
  out. The DIC and the fit indices leave it out too.
- For a two-level model, the PPP follows blavaan: each of the first
  `ppp_nsamp` draws (250 by default) generates a replicate data set, and
  the observed and the replicate data are scored against the saturated
  two-level model (see `ppp_method` in
  [`?inlavaan`](https://inlavaan.haziqj.ml/reference/inlavaan.md)). This
  PPP is experimental. A random-slope model has no PPP (see the
  [multilevel
  article](https://inlavaan.haziqj.ml/articles/multilevel.md)).

**How to read it.** A PPP near 0.5 means that the observed data look
like data from the model. A PPP near 0 means that the observed data fit
worse than nearly all replicates, so the model misfits. The PPP is not a
classical p-value. For a correct model it is not uniform between 0 and
1, as a classical p-value would be, but tends towards the middle. So a
PPP near 0 is strong evidence against the model. But, like the
chi-square test, it detects small misfit in large samples: it says
whether the model misfits, not by how much. The fit indices measure how
much. Here the PPP is 0.000: the three-factor model does not reproduce
the covariances of these data, and lavaan’s chi-square test rejects it
too.

### Deviance information criterion

The DIC ([Spiegelhalter et al. 2002](#ref-spiegelhalter2002bayesian))
weighs the fit of a model against its complexity. With the deviance
\\D(\boldsymbol\theta) = -2 \log p(\mathbf{y} \mid \boldsymbol\theta)\\,
\\ \bar{D} = \frac{1}{M} \sum\_{s=1}^{M} D(\boldsymbol\theta^{(s)}),
\qquad \hat{D} = D(\tilde{\boldsymbol\theta}), \qquad p_D = \bar{D} -
\hat{D}, \qquad \text{DIC} = \bar{D} + p_D = \hat{D} + 2 p_D. \\
\\\bar{D}\\ is the mean deviance over the draws of the fit. A draw whose
log-likelihood cannot be computed is left out.
\\\tilde{\boldsymbol\theta}\\ is the centre of INLAvaan’s approximation
to the posterior, mapped back to the model parameters. INLAvaan
approximates the posterior on a transformed scale (variances on the log
scale, for example). The centre is the posterior mean on that scale,
which the variational Bayes (VB) correction finds by a shift from the
mode. With `vb_correction = "none"` the centre is the mode itself. It is
close to the posterior means that `summary(fit)` reports, but it is not
the same point, so \\\hat{D}\\ is not the deviance at `coef(fit)`.
Without a mean structure, \\p(\mathbf{y} \mid \boldsymbol\theta)\\ is
the likelihood with the saturated means integrated out (see the [mean
structures
article](https://inlavaan.haziqj.ml/articles/meanstructure.md)).
`deviance(fit)` returns \\\bar{D}\\ and `deviance(fit, type = "plugin")`
returns \\\hat{D}\\, each with \\p_D\\ and the DIC.

``` r

deviance(fit)
#> Deviance: 7532.014
#> # ℹ pD = 20.661, DIC = 7552.675
```

**How to read it.** A lower DIC is better. It estimates how well the
model would predict new data of the same kind, with a penalty for
complexity. Only differences in the DIC matter, and only between models
of the same data, with the same outcome variables and the same treatment
of the means.
[`compare()`](https://inlavaan.haziqj.ml/reference/compare.md) warns
when the outcome variables or the treatment of the means differ, but it
does not check that the data are the same. \\p_D\\ is the effective
number of parameters. With weak priors and a posterior close to normal,
it is close to the number of free parameters (here 20.7 against 21).
Informative priors make it smaller. A negative \\p_D\\ means that
\\\hat{D}\\ is above \\\bar{D}\\, which can happen when the posterior is
far from normal. The DIC then needs care, and so does the DIC of a fit
that warns that its VB correction failed its check. The default
rescaling `"devM"` of the fit indices uses this \\p_D\\.

[`compare()`](https://inlavaan.haziqj.ml/reference/compare.md) reports
the DIC next to the marginal log-likelihood. Here the three-factor model
is compared with a model with one factor for all nine items:

``` r

one.factor <- "g =~ x1 + x2 + x3 + x4 + x5 + x6 + x7 + x8 + x9"
fit_1f <- acfa(one.factor, HolzingerSwineford1939, std.lv = TRUE,
               silent = TRUE)
compare(fit, fit_1f)
#> Bayesian Model Comparison (INLAvaan)
#> Models ordered by marginal log-likelihood
#> 
#>   Model npar Marg.Loglik    logBF      DIC     pD
#>     fit   21   -3830.485    0.000 7552.675 20.661
#>  fit_1f   18   -3945.340 -114.855 7772.577 17.578
```

The three-factor model has the lower DIC, by 220, and the higher
marginal log-likelihood.

## Comparison with a baseline model

The incremental indices (BCFI, BTLI and BNFI) compare the model with a
**baseline model**. By default, INLAvaan uses the independence model, as
lavaan does: each observed variable has its own variance (and its own
intercept, with a mean structure), and no two variables correlate. Fixed
covariates (`fixed.x = TRUE`) keep their sample variances and
covariances, as in lavaan. `fitMeasures()` and
[`bfit_indices()`](https://inlavaan.haziqj.ml/reference/bfit_indices.md)
fit this model by themselves, on the same data and with the same
likelihood settings as the model (such as `missing`, `meanstructure` and
`fixed.x`). They fit it at the first call that needs it and keep it with
the fit, so later calls reuse it and give the same incremental indices.
The baseline’s draws are random too, so the incremental indices also
depend on the random state at that first call. The baseline fit uses the
default priors. Its own estimates are never shown, so it uses the
fastest settings: Gaussian marginals and no VB correction. This keeps
the extra fit small: about a tenth of the time of the model’s own fit,
or less. In this example, the default settings would give the same
incremental indices, up to the noise of the random draws. The BCFI, BTLI
and BNFI in the output of `fitMeasures(fit)` and `summary(bfi)` above
come from this baseline, with no extra code.

### A baseline of your own

To use another baseline, fit it yourself on the same data, with the same
options (such as `missing` and `meanstructure`), and pass it as
`baseline.model`. There are two reasons to use a baseline of your own.
One is a baseline that already holds what is known about the data, so
that the incremental indices measure the gain over it. The other is an
independence model with priors of your own. Here the one-factor model
from above is the baseline:

``` r

bfi_1f <- bfit_indices(fit, baseline.model = fit_1f)
summary(bfi_1f)[c("BCFI", "BTLI", "BNFI"), ]
#> 
#> Posterior summary of devM-based Bayesian fit indices (nsamp = 1000):
#> 
#>       Mean    SD  2.5%   25%   50%   75% 97.5%  Mode
#> BCFI 0.784 0.024 0.731 0.770 0.788 0.801 0.823 0.794
#> BTLI 0.757 0.027 0.697 0.741 0.761 0.776 0.801 0.768
#> BNFI 0.725 0.022 0.676 0.712 0.728 0.741 0.762 0.735
```

The BCFI is the share of the baseline’s noncentrality that the model
removes. Against one factor, the three-factor model removes about 78% of
it. `fitMeasures(fit, baseline.model = fit_1f)` gives the same indices
as posterior means. A baseline with the same free parameters as the
model gives a warning, because its incremental indices are then zero by
construction. INLAvaan does not check that the baseline uses the same
data.

### No incremental indices

`baseline.model = FALSE` leaves the incremental indices out, and no
baseline is fitted:

``` r

fitMeasures(fit, baseline.model = FALSE)
#>         npar   margloglik          ppp          dic        p_dic       BRMSEA 
#>           21    -3830.485        0.000     7552.675       20.661        0.091 
#>    BGammaHat adjBGammaHat          BMc 
#>        0.957        0.920        0.903
```

A call that asks only for measures that need no baseline, such as
`fitMeasures(fit, c("ppp", "dic", "BRMSEA"))`, does not fit one either.

## Rescaling: `"devM"` vs `"MCMC"`

The `rescale` argument controls how the chi-square and degrees of
freedom are computed. The default is `"devM"`, which subtracts the
DIC-based \\p_D\\ from the deviance. To use the classical \\N - 1\\
scaling instead, set `rescale = "MCMC"`:

``` r

bfi_mcmc <- bfit_indices(fit, rescale = "MCMC")
summary(bfi_mcmc)
#> 
#> Posterior summary of MCMC-based Bayesian fit indices (nsamp = 1000):
#> 
#>               Mean    SD  2.5%   25%   50%   75% 97.5%  Mode
#> BRMSEA       0.107 0.004 0.099 0.104 0.106 0.109 0.116 0.105
#> BGammaHat    0.943 0.004 0.934 0.940 0.943 0.946 0.950 0.944
#> adjBGammaHat 0.893 0.008 0.875 0.888 0.894 0.898 0.906 0.895
#> BMc          0.872 0.010 0.852 0.866 0.873 0.879 0.888 0.875
#> BCFI         0.908 0.007 0.891 0.903 0.909 0.913 0.920 0.910
#> BTLI         0.861 0.011 0.837 0.855 0.863 0.869 0.880 0.865
#> BNFI         0.885 0.007 0.870 0.881 0.886 0.890 0.897 0.888
```

The two methods differ even here, where \\p_D\\ is close to \\q\\. A
posterior draw fits a little worse than the centre of the posterior, so
on average \\\chi^2_s\\ is \\p_D\\ above the chi-square at the centre
(this is what \\p_D = \bar{D} - \hat{D}\\ measures). `"devM"` takes this
off: \\d_s - \mathrm{df} = \chi^2_s - p\\. `"MCMC"` keeps it: \\d_s -
\mathrm{df}\\ is about \\\chi^2_s - p + q\\, so the noncentrality is
larger by about \\q\\ = 21 in every draw. So `"MCMC"` shows a worse fit,
here a BRMSEA of 0.107 against 0.091. With informative priors, \\p_D\\
is smaller than \\q\\, and the degrees of freedom of the two methods
differ too. `fitMeasures()` takes the same argument, as in
`fitMeasures(fit, rescale = "MCMC")`. `"devM"` needs the \\p_D\\ of the
DIC, so it needs a fit whose `test` includes `"dic"` (the default does).
For a fit without the DIC,
[`bfit_indices()`](https://inlavaan.haziqj.ml/reference/bfit_indices.md)
stops with an error that says so, and `fitMeasures()` leaves the fit
indices out. Use `rescale = "MCMC"` there.

## Differences from blavaan

INLAvaan’s Bayesian fit indices follow the same mathematical framework
as [blavaan](https://blavaan.org) ([Merkle et al.
2021](#ref-merkle2021efficient)), with a few implementation differences:

| Feature | INLAvaan | blavaan |
|:---|:---|:---|
| Posterior samples | The fitted marginals (skew-normal by default), coupled by a Gaussian copula | MCMC draws from Stan or JAGS |
| Rescaling methods | `"devM"`, `"MCMC"` | `"devM"`, `"ppmc"`, `"mcmc"` |
| Effective parameters[^1] | \\p_D\\ of the DIC only | \\p\_{\text{loo}}\\ (the default), \\p\_{\text{waic}}\\ or \\p_D\\ of the DIC |
| Baseline of BCFI, BTLI, BNFI | The independence model, fitted automatically, or a fit passed as `baseline.model` | A fit passed as `baseline.model`. Without one, no incremental indices[^2] |
| Indices at \\\mathrm{df} \leq 0\\ | The absolute indices left out, BTLI `NA`, and BCFI `NA` at \\\mathrm{df} \< 0\\, with a warning | Every index computed, with a warning at \\\mathrm{df} \< 0\\ |
| Single-level PPP | Replicate covariance matrices from a Wishart distribution, scored by the ML fit function of the covariances | Replicate data sets, scored by the likelihood ratio statistic against the saturated model |
| HPD intervals | Not computed | Computed via `{coda}` (90% by default) |
| Summary statistics | Mean, SD, 2.5%, 25%, 50%, 75% and 97.5% quantiles, Mode | EAP, Median, MAP, SD, HPD |
| Return class | S3 `"bfit_indices"` | S4 `"blavFitIndices"` |

The fit indices of INLAvaan use only the \\p_D\\ of the DIC (`p_dic`).
INLAvaan does compute \\p\_{\text{loo}}\\ and \\p\_{\text{waic}}\\ (see
[`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) and
[`waic()`](https://inlavaan.haziqj.ml/reference/waic.md)), but the fit
indices do not use them. INLAvaan’s `"MCMC"` is not blavaan’s `"mcmc"`.
It rescales each draw in the classical way, with \\\mathrm{df} = p -
q\\, and pairs it with a draw of the Bayesian baseline. blavaan’s
`"mcmc"` reports lavaan’s own fit measures at each draw. INLAvaan
accepts only the spelling `"MCMC"`. The `"ppmc"` rescaling method (which
computes replicated data under the posterior predictive) is not yet
available.

## References

Garnier-Villarreal, Mauricio, and Terrence D. Jorgensen. 2020. “Adapting
Fit Indices for Bayesian Structural Equation Modeling: Comparison to
Maximum Likelihood.” *Psychological Methods* 25 (1): 46–70.
<https://doi.org/10.1037/met0000224>.

Gelman, Andrew, Xiao-Li Meng, and Hal Stern. 1996. “Posterior Predictive
Assessment of Model Fitness Via Realized Discrepancies.” *Statistica
Sinica* 6 (4): 733–60. <https://www.jstor.org/stable/24306036>.

Merkle, Edgar C., Ellen Fitzsimmons, James Uanhoro, and Ben Goodrich.
2021. “Efficient Bayesian Structural Equation Modeling in Stan.”
*Journal of Statistical Software* 100 (November): 1–22.
<https://doi.org/10.18637/jss.v100.i06>.

Spiegelhalter, David J, Nicola G Best, Bradley P Carlin, and Angelika
Van Der Linde. 2002. “Bayesian Measures of Model Complexity and Fit.”
*Journal of the Royal Statistical Society Series B: Statistical
Methodology* 64 (4): 583–639.

[^1]: The three are not interchangeable. Each is an effective number of
    parameters, but they count it from two different forms of the
    information. \\p_D\\ uses how sharply the log-likelihood curves near
    its peak (the second-derivative form). \\p\_{\text{loo}}\\ and
    \\p\_{\text{waic}}\\ use how much the log-likelihood of each
    observation varies over the posterior (the cross-product form). For
    a correct model the two forms are close, and so are the three
    numbers. When the model misfits, they differ. See
    [`?loo`](https://inlavaan.haziqj.ml/reference/loo.md).

[^2]: This holds for `rescale = "devM"` and `"ppmc"` in blavaan 0.6-1.
    With `rescale = "mcmc"`, blavaan instead reports lavaan’s own CFI,
    TLI and NFI at each draw, against lavaan’s independence model, and
    does not use `baseline.model`.
