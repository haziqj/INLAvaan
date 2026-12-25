# Draw Samples from the Generative Model

Sample model parameters, latent variables, or observed variables from
the generative model underlying a fitted INLAvaan model. By default,
parameters are drawn from the **posterior** distribution; set
`prior = TRUE` to draw from the **prior** instead (useful for prior
predictive checks).

## Usage

``` r
sampling(object, ...)

# S4 method for class 'INLAvaan'
sampling(
  object,
  type = c("lavaan", "theta", "latent", "observed", "implied", "all"),
  nsamp = 1000L,
  samp_copula = NULL,
  prior = FALSE,
  silent = FALSE,
  ...
)
```

## Arguments

- object:

  An object of class
  [INLAvaan](https://inlavaan.haziqj.ml/reference/INLAvaan-package.md)
  (or `inlavaan_internal`).

- ...:

  Additional arguments (currently unused).

- type:

  Character string specifying what to sample:

  `"lavaan"`

  :   (Default) The lavaan-side (constrained) model parameters. Returns
      an `nsamp` by `npar` matrix.

  `"theta"`

  :   The INLAvaan-side unconstrained parameters. Returns an `nsamp` by
      `npar` matrix. An intercept that the fit centres appears in its
      centred coordinate (see `centring` in
      [`inlavaan_control()`](https://inlavaan.haziqj.ml/reference/inlavaan_control.md)).

  `"latent"`

  :   Latent variables from the model-implied distribution. Returns an
      `nsamp` by `nlv` matrix (one draw per posterior sample, not tied
      to any individual). For two-level models the matrix holds the
      within- *and* between-level latent variables, the level-2 columns
      carrying the `.l2` suffix when the same latent variable also
      exists at level 1.

  `"observed"`

  :   Observed variables generated from the full model. Returns an
      `nsamp` by `nobs_vars` matrix. For two-level models each row is a
      draw from the two-level generative model, \\\mathbf{y} =
      \mathbf{y}^B + \mathbf{y}^W\\: variables that live at both levels
      sum their between- and within-level draws, and within-only or
      between-only variables take the single level available to them.

  `"implied"`

  :   Model-implied moments. Returns a length-`nsamp` list, each element
      a list with `cov` (model-implied covariance matrix) and, when
      `meanstructure = TRUE`, `mean` (model-implied mean vector). For
      multi-group models each element is itself a list of groups. For
      two-level models each element is a list with a `within` and a
      `cluster` block, each holding a `cov` and a `mean`, as
      [`lavaan::lavInspect()`](https://rdrr.io/pkg/lavaan/man/lavInspect.html)
      reports them.

  `"all"`

  :   A named list with elements `lavaan`, `theta`, `latent`,
      `observed`, and `implied`.

- nsamp:

  Number of samples to draw.

- samp_copula:

  **\[deprecated\]** Has no effect. The draws always couple the fitted
  marginals by a Gaussian copula, as the draws of the fit do. For a fit
  with `marginal_method = "gaussian"` they are the draws of the Laplace
  approximation.

- prior:

  Logical. When `TRUE`, parameters are drawn from the prior distribution
  and then propagated through the generative model. When `FALSE`
  (default), parameters come from the posterior.

- silent:

  Logical. When `TRUE`, suppresses the informational message about
  rejected non-PD draws during prior rejection sampling. Default
  `FALSE`.

## Value

A matrix or named list, depending on `type`.

## Details

Each row of the output corresponds to a **fresh parameter draw**: a new
\\\boldsymbol\theta^{(s)}\\ is sampled and then propagated through the
generative chain to produce one latent vector and one observed vector.
This makes `sampling()` ideal for **prior and posterior predictive
checks** (e.g., density overlays, test statistic distributions).

The generative chain is: \$\$\boldsymbol\theta^{(s)} \sim
\pi(\boldsymbol\theta \mid \mathbf{y})\$\$ \$\$\boldsymbol\eta^{(s)}
\sim N((\mathbf{I} -
\mathbf{B})^{-1}\boldsymbol\alpha,\\\boldsymbol\Phi)\$\$
\$\$\mathbf{y}^{\*(s)} \sim N(\boldsymbol\Lambda\boldsymbol\eta^{(s)} +
\boldsymbol\nu,\\\boldsymbol\Theta)\$\$

If you need **complete replicate datasets** (many observations from a
single parameter draw) — for example, for simulation-based calibration
(SBC) — use
[`simulate()`](https://inlavaan.haziqj.ml/reference/simulate.md)
instead.

This is distinct from
[`predict()`](https://inlavaan.haziqj.ml/reference/predict.md), which
computes individual-specific factor scores \\\boldsymbol\eta \mid
\mathbf{y},\boldsymbol\theta\\ conditional on observed data.

For a random-slope model, each draw takes the level-2 variables, slopes
included, first and puts the drawn slopes into their level-1 paths, and
`type = "implied"` gives the moments averaged over the covariates (see
[`fitted()`](https://inlavaan.haziqj.ml/reference/fitted.md)). As for
other models, the covariates of a latent or observed draw come from
their fitted moments, whereas
[`simulate()`](https://inlavaan.haziqj.ml/reference/simulate.md) keeps
the observed covariates of a random-slope model.

## See also

[`simulate()`](https://inlavaan.haziqj.ml/reference/simulate.md) for
generating complete replicate datasets (e.g., for SBC);
[`predict()`](https://inlavaan.haziqj.ml/reference/predict.md) for
individual-specific factor scores;
[`bfit_indices()`](https://inlavaan.haziqj.ml/reference/bfit_indices.md)
for Bayesian fit indices.

## Examples

``` r
utils::data("HolzingerSwineford1939", package = "lavaan")
fit <- acfa("visual =~ x1 + x2 + x3", HolzingerSwineford1939)
#> ✔ Found the posterior mode in 25 iterations    [36ms]
#> ✔ Applied VB mean correction; max |δ| = 0.47σ  [16ms]
#> ✔ Fitted 6 skew-normal posterior marginals     [70ms]
#> ⠙ Drawing from the posterior and summarising.
#> ⠹ Computing fit indices (PPP/DIC).
#> ✔ Summarised 1,000 draws from the posterior    [237ms]
#> ℹ Computed posterior fit measures: PPP, DIC.

# Posterior samples of lavaan-side parameters
samps <- sampling(fit, nsamp = 500)
head(samps)
#>      visual=~x2 visual=~x3    x1~~x1    x2~~x2    x3~~x3 visual~~visual
#> [1,]  0.5954553  1.3513923 0.9218178 1.1786727 0.5350200      0.4941962
#> [2,]  0.5081576  0.7847784 0.8106335 1.2990611 0.8418922      0.9116477
#> [3,]  0.6692096  1.1010457 0.8543536 0.9876769 0.5975860      0.6292816
#> [4,]  0.7178221  1.2926264 1.0633150 1.0961806 0.5585282      0.3847925
#> [5,]  0.8076891  1.3008453 0.9281195 1.1981791 0.6525076      0.4030938
#> [6,]  0.7105276  1.4730333 0.9032133 1.1441757 0.4981743      0.4453956

# Prior predictive samples
y_prior <- sampling(fit, type = "observed", nsamp = 500, prior = TRUE)
```
