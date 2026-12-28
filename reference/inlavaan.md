# Fit an Approximate Bayesian Latent Variable Model

This function fits a Bayesian latent variable model by approximating the
posterior distributions of the model parameters: it finds the posterior
mode, takes the Laplace approximation there, corrects its mean by
variational Bayes, and fits a skew-normal or a Gaussian marginal to each
parameter. It leverages the lavaan package for model specification and
estimation.

## Usage

``` r
inlavaan(
  model,
  data = NULL,
  model.type = "sem",
  dp = priors_for(),
  test = "standard",
  vb_correction = c("onestep", "full", "none"),
  marginal_method = c("skewnorm", "gaussian"),
  marginal_scan = c("linear", "exact", "laplace", "plain"),
  marginal_laplace_fallback = FALSE,
  nsamp = 1000,
  cov_as_cor = FALSE,
  sn_fit_sample = TRUE,
  control = list(),
  verbose = FALSE,
  silent = FALSE,
  inner_int = NULL,
  inner_nodes = NULL,
  start = NULL,
  cores = NULL,
  ppp_method = c("onestep", "em"),
  ppp_nsamp = 250L,
  wiggle = NULL,
  wiggle.sd = 0.1,
  latent_centring = FALSE,
  n_qmc = NULL,
  vb_method = NULL,
  marginal_correction = NULL,
  samp_copula = NULL,
  samp_norta = NULL,
  sn_fit_ngrid = NULL,
  sn_fit_logthresh = NULL,
  sn_fit_temp = NULL,
  debug = NULL,
  add_priors = NULL,
  optim_method = NULL,
  numerical_grad = NULL,
  hessian_method = NULL,
  ...
)
```

## Arguments

- model:

  A description of the user-specified model. Typically, the model is
  described using the lavaan model syntax. See
  [`model.syntax`](https://rdrr.io/pkg/lavaan/man/model.syntax.html) for
  more information. Alternatively, a parameter table (e.g., the output
  of the `lavParTable()` function) is also accepted.

- data:

  An optional data frame containing the observed variables used in the
  model. The variables must be continuous, or the items of a factor
  model must all be binary (see the section "Ordinal and binary data" of
  `inlavaan()`).

- model.type:

  The lavaan entry point used to fit `model`: `"cfa"`, `"sem"`, or
  `"growth"` (matching lavaan's model-specific wrapper functions), or
  `"lavaan"` for the general-purpose interface. Other values give an
  error. Set automatically by
  [`acfa()`](https://inlavaan.haziqj.ml/reference/acfa.md),
  [`asem()`](https://inlavaan.haziqj.ml/reference/asem.md), and
  [`agrowth()`](https://inlavaan.haziqj.ml/reference/agrowth.md);
  documented explicitly here because lavaan \>= 0.7-1 renamed the
  corresponding `simulateData()` argument to `model_type`, so it can no
  longer be inherited from there.

- dp:

  Default prior distributions for the different types of model
  parameters; a named character vector as returned by
  [`priors_for()`](https://inlavaan.haziqj.ml/reference/priors_for.md).
  Types left out take their default priors. A name that is not a type,
  such as a misspelt one, gives a warning. `dp = blavaan::dpriors()`
  works too.

- test:

  Character vector naming the post-estimation quantities to compute and
  store with the fit. The atoms are `"ppp"` (posterior predictive
  p-value), `"dic"` (deviance information criterion and its `pD`),
  `"loo"` (leave-one-out cross-validation, see
  [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md)) and `"waic"`
  (see [`waic()`](https://inlavaan.haziqj.ml/reference/waic.md)). Three
  aliases stand for sets of atoms: `"standard"` (the default) and its
  synonym `"default"` give `c("ppp", "dic")`; `"full"` gives all four;
  `"none"` gives nothing. Aliases and atoms may be mixed and are
  unioned, so `test = c("standard", "loo")` adds the LOO to the default
  set. The LOO and the WAIC come from one Taylor pass, so asking for
  either stores both. They run only when asked for, with no time budget.
  On a model the casewise machinery does not support (a fit with
  sampling weights, or a two-level fit with composites) they are skipped
  with a warning and the rest of the fit proceeds. For a two-level model
  the PPP follows blavaan: each of `ppp_nsamp` posterior draws generates
  replicate data, which are scored against the saturated model (see
  `ppp_method`). The two-level PPP is experimental. The fit records what
  was requested and what was computed
  (`get_inlavaan_internal(fit, "test")`);
  [`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md),
  [`fitmeasures()`](https://inlavaan.haziqj.ml/reference/fitmeasures.md),
  [`deviance()`](https://inlavaan.haziqj.ml/reference/deviance.md),
  [`logLik()`](https://inlavaan.haziqj.ml/reference/logLik.md) and
  [`timing()`](https://inlavaan.haziqj.ml/reference/timing.md) report
  only what was computed.
  [`add_loo()`](https://inlavaan.haziqj.ml/reference/loo.md) stores the
  LOO and WAIC post hoc.
  [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) and
  [`waic()`](https://inlavaan.haziqj.ml/reference/waic.md) compute on
  demand. For random slopes or lagged outcomes, `"ppp"` is dropped, with
  a warning when it was asked for explicitly and a message otherwise.
  `"dic"`, `"loo"` and `"waic"` are unaffected.

- vb_correction:

  The variational Bayes (VB) correction of the posterior mean of the
  Laplace approximation. `"onestep"` (default) takes one step from the
  mode and checks it. Where the check fails, the posterior is far from
  Gaussian along the step: the fit then solves the VB equation instead,
  and warns (see
  [`diagnostics()`](https://inlavaan.haziqj.ml/reference/diagnostics.md)).
  `"full"` iterates the correction to its fixed point, and `"none"`
  leaves it out. The correction moves the marginal log-likelihood, the
  point at which the DIC is computed, the centre of the LOO and the
  WAIC, and the Gaussian marginals of `marginal_method = "gaussian"` and
  their draws. It does not move the skew-normal marginals or their
  draws, which are scanned from the mode. The intercepts of a saturated
  mean structure are the exception: a single-level model of one group
  with complete data and `meanstructure = TRUE`, in which every observed
  variable has a free intercept of its own with a normal prior, and
  which has no free latent mean, no observed variable in a regression,
  no equality constraint and no composite. They are not scanned (their
  `nmad` in
  [`diagnostics()`](https://inlavaan.haziqj.ml/reference/diagnostics.md)
  is `NA`, which is the way to tell): with either `marginal_method`
  their marginals are Gaussian and centred at the VB mean. So the
  correction also moves these marginals, their draws and what is
  computed from them.

- marginal_method:

  How the marginal posterior of each parameter is approximated.
  `"skewnorm"` (default) fits a skew-normal distribution to a scan of
  the log-posterior along the parameter (see `marginal_scan`).
  `"gaussian"` takes the Gaussian marginal of the Laplace approximation,
  centred at the VB mean, which is faster. **\[deprecated\]** The old
  values warn: `"marggaus"` is the old name of `"gaussian"`, and
  `"asymgaus"` now runs `"skewnorm"`. `"sampling"` is kept for a sampler
  that is under development, and gives an error.

- marginal_scan:

  How the scan behind each skew-normal marginal is taken. `"linear"`
  (default) scans along a straight line through the mode, and adds a
  linear correction for the changing volume of the other parameters.
  `"exact"` computes that volume term exactly at each point of the scan.
  `"laplace"` maximises the log-posterior over the other parameters at
  each point of the scan, and takes the height and the volume there.
  `"plain"` adds no volume correction. On the Holzinger and Swineford
  and the Political Democracy models, `"exact"` and `"laplace"` take 10
  to 25 times as long as `"linear"`. Ignored with
  `marginal_method = "gaussian"`, which has no scan.

- marginal_laplace_fallback:

  Logical. Rescan with `marginal_scan = "laplace"` only the parameters
  whose ridge bend is above 0.25 (see
  [`diagnostics()`](https://inlavaan.haziqj.ml/reference/diagnostics.md))?
  Default `FALSE`, so that a fit costs what `marginal_scan` says. With
  `TRUE`, the parameters where the default scan is likely to give too
  small a posterior SD get the slower scan, and the others keep the fast
  one. The column `ridge_bend` of `diagnostics(fit, "param")` shows
  which parameters these are. Ignored with
  `marginal_method = "gaussian"` and with `marginal_scan = "laplace"`.

- nsamp:

  The number of samples to draw for all sampling-based approaches
  (including posterior sampling for model fit indices). A fit that
  summarises some parameters from the draws needs at least 2: the free
  covariances, the `:=` and `~*~` parameters, and the correlations of
  the xcpc map that are not exact (see `cor_marginals` in
  [`inlavaan_control()`](https://inlavaan.haziqj.ml/reference/inlavaan_control.md)).
  The intercepts that the fit centres have a draw of their own (see
  `centring` in
  [`inlavaan_control()`](https://inlavaan.haziqj.ml/reference/inlavaan_control.md)).

- cov_as_cor:

  Logical. Residual and latent-disturbance covariance parameters (`~~`
  between two observed or two latent variables) are always estimated on
  the correlation scale internally (an `atanh` link, the same as for
  `std.ov`/`std.lv`-standardised parameters); by default their reported
  marginal is then re-derived on the covariance scale \\\sigma_i
  \sigma_j \rho\\ from a posterior sample (see `nsamp`), because that is
  the scale lavaan/blavaan report by default. When `TRUE`, that
  re-derivation is skipped and each such parameter's own directly
  profiled correlation-scale marginal \\\rho \in (-1, 1)\\ is reported
  instead – useful for comparing the profiling machinery (skew-normal
  fit, VB, ...) against a correlation-scale reference without the
  sampling/copula step in between. Model estimation is identical either
  way; only what is reported for these parameters changes. The returned
  parameter table keeps their covariance classes, so
  [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) and
  [`waic()`](https://inlavaan.haziqj.ml/reference/waic.md) after the fit
  score the same model, and the setting is stored as
  `get_inlavaan_internal(fit)$cov_as_cor`. The point estimates of these
  parameters are correlations, so methods that use the point estimates
  as model parameters (such as
  [`fitted()`](https://inlavaan.haziqj.ml/reference/fitted.md) and
  [`residuals()`](https://inlavaan.haziqj.ml/reference/residuals.md))
  are not meaningful when `TRUE`. Not the same as lavaan's
  `std.ov`/`std.lv`, which re-parameterises the whole model on a
  standardised scale. Defaults to `FALSE`.

- sn_fit_sample:

  Logical. When `TRUE` (default), a parametric skew-normal is fitted to
  the posterior samples for covariance and defined parameters. When
  `FALSE`, these are summarised using kernel density estimation instead.

- control:

  A list of tuning settings, made by
  [`inlavaan_control()`](https://inlavaan.haziqj.ml/reference/inlavaan_control.md),
  or a plain list with some of its names: the limits of the search for
  the posterior mode, of the VB correction and of the skew-normal scans,
  and the settings `hessian`, `debug`, `add_priors`, `centring`,
  `cor_map`, `cor_order`, `cor_marginals`, and for binary items
  `loading_map` and `threshold_prior`. The defaults suit most fits. An
  unknown name gives an error. The controls of
  [`stats::nlminb()`](https://rdrr.io/r/stats/nlminb.html) that
  `control` took up to INLAvaan 0.3.5, such as `iter.max`, still work,
  with a deprecation warning. See
  [`inlavaan_control()`](https://inlavaan.haziqj.ml/reference/inlavaan_control.md).

- verbose:

  Logical. With `FALSE` (default) the fit prints one line per stage.
  With `TRUE` it also prints the details of each stage of the fit on the
  internal scale: the start, the mode search, the VB correction and the
  marginals, with their checks. Use `silent = TRUE` to print nothing.

- silent:

  Logical. Print nothing at all, and muffle the warnings and messages
  raised during the fit? Default `FALSE`. `verbose` and `silent` cannot
  both be `TRUE`. Errors are still raised. Whether or not `silent` is
  `TRUE`, the texts of the warnings raised during the fit are recorded
  in the field `warnings` of
  [`get_inlavaan_internal()`](https://inlavaan.haziqj.ml/reference/get_inlavaan_internal.md).

- inner_int:

  For a model of binary items, how the factors of a person are
  integrated out of the likelihood. `"quadrature"`, the default for one
  to three factors, is exact up to the size of its grid. `"esn"`, the
  default for four factors or more, is a variational lower bound with
  extended skew-normal marginals. It is experimental, and takes minutes.
  `"sn"` is the same with skew-normal marginals, and is less accurate.
  `"mvc"` is the same with Gaussian marginals: the mean and the variance
  of the Laplace Gaussian of each pattern are corrected by VB. It is
  faster than `"sn"` and less accurate. `"laplace"` is for comparison
  only: with few items for each factor it is far off, and its error does
  not fall as the sample grows. See the section "Ordinal and binary
  data".

- inner_nodes:

  A whole number, or `NULL` for the default. For `"quadrature"`, the
  points of the grid on each factor: 121 for one or two factors and 41
  for three. With covariates the grid is wider, and the default is as
  many more points. The fit warns when the grid is too coarse, which can
  happen when a loading or a factor correlation is close to 1. The time
  of a fit grows with the square of this number for two factors, and
  with its cube for three. For `"mvc"`, `"sn"` and `"esn"`, the nodes of
  their sums (81).

- start:

  Optional numeric vector of starting values for the optimiser, given as
  a full vector of free parameters in the internal (unconstrained)
  parameterisation. Mainly for internal use by
  [`update()`](https://inlavaan.haziqj.ml/reference/update.md), which
  warm-starts mode-finding from a previous fit's posterior mode when the
  free parameters keep their names; supplying a hand-built vector
  requires knowledge of the internal parameter ordering. Its length must
  equal the number of free parameters or an error is raised. An
  intercept that the fit centres (see `centring` in
  [`inlavaan_control()`](https://inlavaan.haziqj.ml/reference/inlavaan_control.md))
  takes its start in its centred coordinate.

- cores:

  A positive whole number or `NULL`. The number of cores. Other values,
  such as `0`, `2.5` or `NA`, give an error. With `NULL` (default), the
  scans of the skew-normal marginals follow
  [`future::plan()`](https://future.futureverse.org/reference/plan.html),
  which is serial unless a plan is set, and the LOO and the WAIC asked
  for in `test` run serially. With `cores > 1`, the scans run in
  parallel when the packages future and parallelly are installed, and
  serially otherwise. The LOO and the WAIC are then forked via
  [`parallel::mclapply()`](https://rdrr.io/r/parallel/mclapply.html)
  where that is safe, or run over a PSOCK cluster (separate R processes)
  inside IDE R sessions (RStudio, Positron) and on Windows. `1` is
  serial.

- ppp_method:

  How the PPP of a two-level model scores the observed and the replicate
  data against the saturated model. `"onestep"` (default) takes one
  Fisher-scoring step from the moments of each posterior draw towards
  the saturated fit, and fits by EM where the step would leave the valid
  covariance matrices (with few clusters or a small between variance).
  With `missing = "ml"`, `"onestep"` instead finds the saturated fit of
  each replicate by quasi-Newton steps from the moments of the posterior
  draw, which reach the maximum that the EM finds, and fits by EM where
  they do not converge. `"em"` always fits the saturated model by EM, as
  blavaan does. Ignored for single-level models.

- ppp_nsamp:

  The number of posterior draws, each with one replicate data set, that
  the PPP of a two-level model uses. Defaults to `250`, and is capped at
  `nsamp`. Draws that cannot be scored are left out, with a warning.
  Ignored for single-level models.

- wiggle:

  Equality constraints to relax into approximate ones, as in blavaan.
  `NULL` (the default) keeps every equality exact. A character vector.
  Each entry is a label that the model gives to two or more free
  parameters (such as `a` in `c(a, a)*x2`), or one of the types
  `"loadings"`, `"intercepts"` (of observed variables), `"means"` (of
  latent variables) and `"regressions"`. A type takes every set of
  parameters of that type that `group.equal` or a shared label holds
  equal. A label that is also a type name is read as the label. In each
  set, the first parameter in the parameter table (with `group.equal`,
  the one of the first group) keeps its prior. Each other parameter
  becomes a free parameter of its own, with a normal prior centred on
  the first parameter and with standard deviation `wiggle.sd`, in place
  of the equality and of its own prior. Parameters that `wiggle` does
  not select stay exactly equal. Variances, covariances, thresholds, a
  label on parameters of two types (such as a loading and an intercept)
  and models with composites are not supported. See the section
  "Approximate equality constraints" of `inlavaan()`.

- wiggle.sd:

  The standard deviation of the normal priors that `wiggle` sets, on the
  scale of the parameters. One positive number for all entries of
  `wiggle`, or one for each entry, in the same order. The default is
  `0.1`, as in blavaan, and `NULL` also gives it. `wiggle_sd` is the
  same argument. A small value keeps the parameters of a set close
  together, and a large value lets them differ.

- latent_centring:

  Logical. For a two-level model with `panel` and lagged outcomes such
  as `y[t-1]`, `TRUE` centres each outcome and its lag on the latent
  mean of the person. The default `FALSE` uses the observed lags. See
  the Lagged predictors section of `inlavaan()`.

- n_qmc:

  **\[deprecated\]** Has no effect. The VB correction now takes a
  deterministic step, with no quasi-Monte Carlo nodes.

- vb_method:

  **\[deprecated\]** Has no effect. The VB correction now has one rule,
  and `vb_correction = "full"` iterates it.

- marginal_correction:

  **\[deprecated\]** Use `marginal_scan`. `"none"` and `FALSE` are
  `marginal_scan = "plain"`, which gives the same fit. `"shortcut"`,
  `"shortcut_fd"` and `"hessian"` run `marginal_scan = "linear"`.

- samp_copula:

  **\[deprecated\]** Has no effect. The draws always couple the fitted
  marginals by a Gaussian copula. With `marginal_method = "gaussian"`
  they are the draws of the Laplace approximation.

- samp_norta:

  **\[deprecated\]** Has no effect. The draws no longer adjust the
  correlations of the copula.

- sn_fit_ngrid:

  **\[deprecated\]** Use `control = inlavaan_control(n_grid = )`, which
  gives the same fit.

- sn_fit_logthresh:

  **\[deprecated\]** Use `control = inlavaan_control(log_threshold = )`,
  which gives the same fit.

- sn_fit_temp:

  **\[deprecated\]** Has no effect. The skew-normal marginals are fitted
  with temperature 1.

- debug:

  **\[deprecated\]** Use `control = inlavaan_control(debug = TRUE)`,
  which gives the same fit.

- add_priors:

  **\[deprecated\]** Use
  `control = inlavaan_control(add_priors = FALSE)`, which gives the same
  fit.

- optim_method:

  **\[deprecated\]** Has no effect. The posterior mode is always found
  by [`stats::nlminb()`](https://rdrr.io/r/stats/nlminb.html).

- numerical_grad:

  **\[deprecated\]** Has no effect. The fit always uses the analytic
  gradient.

- hessian_method:

  **\[deprecated\]** Use `control = inlavaan_control(hessian = )`, which
  gives the same fit.

- ...:

  Additional arguments to be passed to the
  [lavaan](https://rdrr.io/pkg/lavaan/man/lavaan.html) model fitting
  function.

## Value

An S4 object of class `INLAvaan` which is a subclass of the
[lavaan](https://rdrr.io/pkg/lavaan/man/lavaan-class.html) class.

## Deprecated arguments

The arguments marked deprecated still work in INLAvaan 0.4.0, and stop
from 0.5.0. Each warns once per session, with a warning of class
`inlavaan_deprecated` that names what to use instead. With
`options(inlavaan.deprecation = "error")` they stop now, so that tests
can find old calls. Those that moved into `control` give the same fit.
The others have no effect. INLAvaan 0.3.5 has the old methods.

## Ordinal and binary data

INLAvaan fits factor models whose items are all binary. Name the items
in the lavaan argument `ordered` (or use `ordered = TRUE`, or ordered
factors in `data`): `acfa(model, data, ordered = TRUE)`. Each item is on
one factor, and there is one group. Covariates can predict the factors
(see below). Cross-loadings, bifactor models, residual covariances,
equality constraints, regressions among the factors, direct effects of a
covariate on an item, several groups or levels, sampling weights and
items with more than two categories are not supported yet.

The link is the probit, or the logit with `link = "logit"`. The
parameters are those of lavaan's delta parameterisation: standardised
loadings, thresholds and factor correlations. Under the logit link the
latent response has a logistic error in place of a normal one, with the
same variance, so a loading means the same under both links.
[`irt_parameters()`](https://inlavaan.haziqj.ml/reference/irt_parameters.md)
gives the discriminations and difficulties of item response theory.

The likelihood is the full-information one, with the factors integrated
out as `inner_int` says. A loading is a correlation, so its default
prior is `beta(1,1)`, uniform on (-1, 1). Any other prior given for
`lambda` in
[`priors_for()`](https://inlavaan.haziqj.ml/reference/priors_for.md) is
used as it is, with a normal prior cut to (-1, 1). With `missing = "ml"`
(quadrature only), a person with missing items stays in the fit, by the
items that were answered. The default, as in lavaan, is to leave out
every person with a missing item. With three or more factors that are
highly correlated, use `control = list(cor_map = "xcpc")`, which keeps
the factor correlation matrix positive definite (see
[`inlavaan_control()`](https://inlavaan.haziqj.ml/reference/inlavaan_control.md)).
[`loo()`](https://inlavaan.haziqj.ml/reference/loo.md),
[`waic()`](https://inlavaan.haziqj.ml/reference/waic.md),
[`compare()`](https://inlavaan.haziqj.ml/reference/compare.md) and
`predict(type = "lv")`, which gives the factor scores, work for these
fits. [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md),
[`waic()`](https://inlavaan.haziqj.ml/reference/waic.md) and the factor
scores use the grid whatever `inner_int` is, and so need at most three
factors. So does the DIC, whose deviance has the factors integrated out.
[`bfit_indices()`](https://inlavaan.haziqj.ml/reference/bfit_indices.md)
is not available.

The PPP uses the M2 statistic of Maydeu-Olivares and Joe (2005, 2006) as
its discrepancy: a quadratic form in the residuals of the margins of the
items and of the (1, 1) cells of all pairs, weighted so that the
directions the parameters fit carry no weight. The weight is computed
exactly at the posterior mode, and the statistic is computed for the
data and for one replicate data set at each posterior draw. It works for
any number of factors. It is not the PPP of blavaan, which sums
Pearson's chi-square over the two-way tables and finds misfit less
often. A small value (below 0.05, say) is a sign of misfit. A model with
as many parameters as margins and pairs, such as three items on one
factor, has no PPP. `get_inlavaan_internal(fit, "ppp_pairs")` has the
PPP of each pair alone, from its residual covariance. With missing
items, each draw first completes the data from the model, so the check
holds for data missing at random, with less power.

Covariates of the factors are written as regressions, such as
`f =~ y1 + y2 + y3` with `f ~ age + sex`, for one to three factors with
`inner_int = "quadrature"`. The model is for the items given the
covariates, so everything that is standardised is standardised given the
covariates, as in lavaan with `conditional.x = TRUE`: the residual
variance of each factor is 1, a loading is the correlation of a latent
response with its factor among persons with the same covariates, and a
regression coefficient is in residual SDs of the factor. A threshold,
and so the difficulty that
[`irt_parameters()`](https://inlavaan.haziqj.ml/reference/irt_parameters.md)
gives, is for a person whose covariates are all 0. Its prior is not: it
is on the threshold at the means of the covariates, as brms does with
the intercept of a regression. This holds for the default prior and for
a prior that you set in `dp` or in the model syntax. So the origin of a
covariate, such as a year, changes the thresholds and nothing else, and
you need not centre it. `control = list(threshold_prior = "zero")` puts
the prior at covariates of 0, where blavaan has it (see
[`inlavaan_control()`](https://inlavaan.haziqj.ml/reference/inlavaan_control.md)).
A person whose covariates are all 0 can be far from the data. That prior
then moves the regression coefficients, towards 0 or away from it, and
makes their posterior SDs smaller, and the fit warns when this matters.
Standardise covariates in the data, because `std.ov = TRUE` is refused
with them.
[`standardisedsolution()`](https://inlavaan.haziqj.ml/reference/standardisedsolution.md)
is different, because its column `est.std` is standardised over the
covariates too. A covariate must be numeric or logical. A person with a
missing covariate is left out, also with `missing = "ml"`.
[`predict()`](https://inlavaan.haziqj.ml/reference/predict.md) with
`newdata` needs the covariates, on the scale of the fit, and gives `NA`
for a person whose covariates are too far from those of the fit.
[`simulate()`](https://inlavaan.haziqj.ml/reference/simulate.md) keeps
those of the data. There is no PPP, whose statistic assumes one
distribution of the items for all persons. A factor with covariates and
one without are uncorrelated given the covariates, as in lavaan, unless
the model has their covariance (`f1 ~~ f2`). With many distinct rows of
covariates, three factors take minutes.

For these models `std.lv = TRUE` is the default, unlike in lavaan. The
exception is model syntax that sets the scale of a factor itself, such
as `f =~ 1*y1 + y2 + y3`. With `std.lv = FALSE` the first loading of
each factor is 1 and its variance is free. The fit is the same: the
model is fitted with factor variances of 1, with the priors on the
standardised loadings (also a prior given in the model syntax), and the
posterior is then converted. A prior of a regression coefficient in the
model syntax needs `std.lv = TRUE`. The marginal log-likelihood and
[`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) do not depend on
`std.lv`. The fit warns when the first loading can be close to zero.
[`diagnostics()`](https://inlavaan.haziqj.ml/reference/diagnostics.md)
and
[`irt_parameters()`](https://inlavaan.haziqj.ml/reference/irt_parameters.md)
are always about factors with variance 1.

`parameterization = "theta"` reports the same fit on the scale of
lavaan's theta parameterisation, where the residual variance of each
item is fixed: at 1 under the probit link, and at \\\pi^2 / 3\\, the
variance of the standard logistic distribution, under the logit link. A
loading is then a probit or a logit slope. With `std.lv = TRUE` it is
the discrimination of the item. `sampling(type = "theta")` is something
else: it gives the internal values of the fit.

The default report gives posterior means and SDs, as for continuous
data. With `std.lv = FALSE` or `parameterization = "theta"`, every
estimate is a posterior median, and its SD is the median absolute
deviation, scaled to be the SD of a normal distribution
([`stats::mad()`](https://rdrr.io/r/stats/mad.html)). The converted
loadings are ratios whose denominator can be zero, and these need not
have a posterior mean or SD.

Any other model with an ordinal or binary variable stops with an error
of class `inlavaan_ordinal`, which says why. An estimator that lavaan
uses for ordinal data, such as `"WLSMV"` or `"PML"`, stops the fit too.
When it is the only sign of ordinal data, its error also has the class
`inlavaan_estimator`, the class of the error for any other `estimator`
than `"ML"` (or lavaan's `"default"`). A variable coded as numbers, such
as 0 and 1, is read as continuous unless `ordered` names it, as lavaan
reads it. To use an ordered covariate by its codes, convert it with
[`as.numeric()`](https://rdrr.io/r/base/numeric.html) before the fit.

Earlier versions fitted ordinal data by a pairwise likelihood, whose fit
indices and marginal likelihood do not have their usual meaning. For a
fit of ordinal data saved by such a version,
[`parameterestimates()`](https://inlavaan.haziqj.ml/reference/parameterestimates.md),
[`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md),
[`predict()`](https://inlavaan.haziqj.ml/reference/predict.md) with
`newdata`, [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md),
[`waic()`](https://inlavaan.haziqj.ml/reference/waic.md) and
[`bfit_indices()`](https://inlavaan.haziqj.ml/reference/bfit_indices.md)
stop with an error of class `inlavaan_ordinal`.

## Approximate equality constraints

`wiggle` turns sets of parameters that are held equal into sets of
parameters that are held close. In a set of \\K\\ parameters \\x_1,
\dots, x_K\\, the first one in the parameter table keeps its own prior
\\p_0\\, and each other one gets a normal prior centred on it: \$\$x_1
\sim p_0, \qquad x_k \mid x_1 \sim N(x_1, \sigma_w^2), \quad k = 2,
\dots, K,\$\$ where \\\sigma_w\\ is `wiggle.sd`. With three groups or
more, every other parameter is centred on the one of the first group,
not on that of the group before. These priors replace the equality and
the own priors of \\x_2, \dots, x_K\\, and their normalising constants
are kept, so the marginal log-likelihood of
[`compare()`](https://inlavaan.haziqj.ml/reference/compare.md) is that
of this model. This is the posterior that blavaan 0.6-1 means to sample
with `target = "stan"`, and in the usual call with `group.equal`,
`acfa(..., wiggle = )` and `blavaan::bcfa(..., wiggle = )` fit the same
model. In two cases blavaan 0.6-1 gives some of these parameters another
prior, and so samples another posterior: when the model also sets priors
with `prior()`, and when the rows of a set come in the model syntax in
another order than in blavaan's model matrices (for example
`speed ~ a*textual` written before `textual ~ a*visual`). INLAvaan
always gives each relaxed parameter the prior above, whatever the order
of the rows.

Each relaxed parameter counts as a free parameter: in `npar` of
[`fitmeasures()`](https://inlavaan.haziqj.ml/reference/fitmeasures.md)
and in the number of model parameters in the header of
[`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md).
blavaan 0.6-1 counts the parameters of the exact equalities instead, so
the fit indices of
[`fitmeasures()`](https://inlavaan.haziqj.ml/reference/fitmeasures.md)
with `rescale = "MCMC"`, which use `npar`, differ from those of blavaan.
The default `rescale = "devM"` uses the effective number of parameters,
pD.

A relaxed parameter keeps its row of the parameter table but loses the
shared label, so it is named by its row, for example `x1~1.g2` in
[`coef()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md), and
the label (such as `.p16.` or `a`) names the first parameter only. A
definition with `:=` that uses the label uses the first parameter. The
prior of a relaxed parameter shows in
[`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md) as
`normal(<first parameter>,<wiggle.sd>)`, for example
`normal(.p16.,0.05)`, and the header gives the number of approximate
equalities. As in lavaan,
[`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md)
shortens long labels in its label column, so `.p16.` shows there as
`.16.`. The columns `wiggle_anchor` (the row of the first parameter) and
`wiggle_sd` of
[`lavaan::parTable()`](https://rdrr.io/pkg/lavaan/man/parTable.html)
hold the same information.

A set can span the groups of a multigroup model and the levels of a
two-level model. The parameters on the identity scale can be relaxed:
loadings, regressions, intercepts and latent means. Thresholds are not
supported: blavaan relaxes them on the scale of the gaps between
thresholds, and INLAvaan puts their prior on the thresholds, so the same
`wiggle.sd` would give another model. Each set holds parameters of one
type: a label on a loading and an intercept, say, stops with an error,
as blavaan refuses an equality across its model matrices. An entry of
`wiggle` that selects no parameters held equal stops with an error.
blavaan 0.6-1 ignores some such entries without a word.

A small `wiggle.sd` gives nearly the fit with the exact equalities, and
a large one nearly the fit without them. Far below the posterior
standard deviations, `wiggle.sd` makes the posterior very narrow along
the differences, and the fit can warn of a near-singular Hessian: use
the exact equality then. With `group.equal = "intercepts"`, the latent
means of the later groups are free, and only the equal intercepts
identify them. A large `wiggle.sd` on the intercepts then leaves these
latent means weakly identified, and their posteriors wide, as in
blavaan.

## Lagged predictors

In a two-level model of long data, `panel = c(id = "id", time = "day")`
names the person and the integer occasion of each row, and `y[t-1]` is
the score of the same person one time unit earlier. An AR(1) with a
random slope is

    level: 1
      y ~ rv('phi')*y[t-1]
    level: 2
      y ~~ y
      phi ~ prior('normal(0,2)')*1
      phi ~~ y

For a shared slope, write `y ~ prior('normal(0,2)')*y[t-1]` and leave
out the lines of `phi`.

By default, the model is a regression on the observed lag, with a random
intercept. It takes several outcomes, higher lags and covariates. With
`latent_centring = TRUE`, each score and its lag are deviations from the
person's own mean \\\mu_i\\, \$\$y\_{it} - \mu_i = \phi_i (y\_{i,t-1} -
\mu_i) + \epsilon\_{it},\$\$ and `y` at level 2 is \\\mu_i\\. This is
available for an AR(1) with a shared or random slope, and for a VAR(1)
of two outcomes with shared slopes. The lagged outcomes are the only
predictors, and the innovation covariance is the same for all people.
See [`predict()`](https://inlavaan.haziqj.ml/reference/predict.md) for
forecasts.

The first score of a person, and the first after a gap, enter only as
predictors, and are taken as unrelated to the person's mean. In short or
interrupted series this biases the lagged slopes upwards, the more so
with high persistence, and the fit warns by a rule of thumb. By default,
transitions next to a missing score are dropped.

With the observed lag, a person's first score as a level-2 predictor of
the outcome (such as `y ~ y1`, with `y1` a column of the data) removes
the bias in series without gaps. With higher lags or several outcomes,
use one first score for each lag and outcome. The warning stays.

[`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) and
[`waic()`](https://inlavaan.haziqj.ml/reference/waic.md) score whole
people. The PPP, the other indices of absolute fit,
[`simulate()`](https://inlavaan.haziqj.ml/reference/simulate.md),
constraints with `==` (use a shared label), `wiggle` and `std.ov = TRUE`
are not available when an outcome is lagged. Latent centring has no
standardised estimates, fitted values or residuals. With the observed
lag, standardised slopes use the total standard deviation of the lag, as
in lavaan, which includes the differences between people.

## Random slopes

Wrapping a level-1 regression coefficient in lavaan's `rv()` modifier
turns it into a level-2 latent variable – a random slope – which can
then be given a mean, a variance and cross-level regressions like any
other level-2 latent variable:

    level: 1
      fw =~ y1 + y2 + y3
      fw ~ rv('s1')*x1
    level: 2
      fb =~ y1 + y2 + y3
      s1 ~ w1
      s1 ~~ s1
      s1 ~ 1

The slope's variance and intercept are added automatically, so in
practice only the cross-level regression `s1 ~ w1` need be written out.
[`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md)
marks the level-1 carrier row as `x1 (s1)`: that row is fixed at zero,
the slope itself being reported under Level 2.

The likelihood takes one of two routes. When the covariate carrying the
slope is observed and purely within-cluster, the slope integrates out in
closed form. When it is latent, or split across both levels (the same
variable entering at level 1 and at level 2), the integral is done by
Gauss-Hermite quadrature instead; that route warns at fit time and is
governed by `integration.ngh`, passed through to lavaan. The node count
is an accuracy setting as much as a cost setting, so give every fit that
is to be compared with another the same `integration.ngh`.

With `fixed.x = TRUE` (the default) the likelihood is the density of the
outcomes *given* the observed exogenous covariates. With
`fixed.x = FALSE` the covariates are modelled too: their two-level
normal density, with their means, variances and covariances as
parameters, is added to the likelihood, which lavaan itself does not do.
The other parameters then have the same posterior as under
`fixed.x = TRUE`. This needs a slope on an observed within-cluster
covariate, every covariate without a slope observed at one level only,
and complete covariates; other `fixed.x = FALSE` fits are refused. A
model whose covariates are all latent has nothing to hold fixed, and
lavaan reports `fixed.x = FALSE` for it of its own accord; such a fit is
accepted as it stands.

Equality constraints work as for other models, except that covariances
cannot be held equal. Composites (`<~`) cannot be combined with random
slopes yet.

A random-slope model implies no single within-cluster covariance matrix:
the covariance of the outcomes depends on the covariate values.
[`fitted()`](https://inlavaan.haziqj.ml/reference/fitted.md) and
[`residuals()`](https://inlavaan.haziqj.ml/reference/residuals.md)
therefore use the implied moments averaged over the covariates, which
include the mean and the variance of each slope, or with
`per_cluster = TRUE` the moments of each cluster at its own covariate
values (closed-form route only).
[`standardisedsolution()`](https://inlavaan.haziqj.ml/reference/standardisedsolution.md)
and the standardised columns and R-square of
[`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md)
are scaled by the averaged variances. The carrier row `x1 (s1)` then
gives the standardised mean slope, and the slope's own rows are on the
same standardised scale. An outcome observed at level 1 only, whose
slope covariate has a non-zero mean, has no place in lavaan's two-level
layout, and these outputs abort for it.

[`simulate()`](https://inlavaan.haziqj.ml/reference/simulate.md) draws
each cluster's slopes and other level-2 effects and then its outcomes,
at the cluster's own covariates (closed-form route only).
[`sampling()`](https://inlavaan.haziqj.ml/reference/sampling.md) gives
latent, observed and implied draws.
[`predict()`](https://inlavaan.haziqj.ml/reference/predict.md) gives
`type = "lv"` and, on the closed-form route, the cluster-specific
`"yhat"` and `"ypred"` from the empirical Bayes random effects, while
`fitted(type = "casewise")` gives the outcomes' means given the
covariates.
[`bfit_indices()`](https://inlavaan.haziqj.ml/reference/bfit_indices.md)
scales the Bayesian fit indices against the unrestricted
random-coefficient model with the same random-effects design, because a
saturated model does not exist here. This reference is INLAvaan's own
construction (closed-form route only).

The posterior predictive p-value (`test = "ppp"`) is dropped, because a
random-slope model has no saturated model to score replicate data
against. What aborts with an explanation: the residual types scaled by
standard errors, `predict(type = "ymis")`, and `loo(type = "loso")`,
which would need a cluster's sufficient statistics downdated by one row.

The model-comparison side works throughout.
[`compare()`](https://inlavaan.haziqj.ml/reference/compare.md) reports
the marginal likelihood, Bayes factors, the DIC and its \\p_D\\, and
[`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) and
[`waic()`](https://inlavaan.haziqj.ml/reference/waic.md) score the fit
leave-one-cluster-out on the conditional likelihood.

To ask whether there is a random slope at all, compare the fit with the
fixed-slope model (`fw ~ x1` at level 1) using
[`compare()`](https://inlavaan.haziqj.ml/reference/compare.md). On the
closed-form route, fixing the slope variance at zero (`s1 ~~ 0*s1`) and
dropping any cross-level regression on the slope gives the same model.
Keeping `s1 ~ w1` gives a cross-level interaction model instead. The
quadrature route refuses a slope variance fixed at zero.

## See also

Typically, users will interact with the specific latent variable model
functions instead, including
[`acfa()`](https://inlavaan.haziqj.ml/reference/acfa.md),
[`asem()`](https://inlavaan.haziqj.ml/reference/asem.md), and
[`agrowth()`](https://inlavaan.haziqj.ml/reference/agrowth.md).

## Examples

``` r
# The Holzinger and Swineford (1939) example
HS.model <- "
  visual  =~ x1 + x2 + x3
  textual =~ x4 + x5 + x6
  speed   =~ x7 + x8 + x9
"
utils::data("HolzingerSwineford1939", package = "lavaan")

fit <- inlavaan(
  HS.model,
  data = HolzingerSwineford1939,
  auto.var = TRUE,
  auto.fix.first = TRUE,
  auto.cov.lv.x = TRUE
)
#> ✔ Found the posterior mode in 65 iterations    [126ms]
#> ✔ Applied VB mean correction; max |δ| = 0.54σ  [93ms]
#> ✔ Fitted 21 skew-normal posterior marginals    [275ms]
#> ⠙ Drawing from the posterior and summarising.
#> ✔ Summarised 1,000 draws from the posterior    [300ms]
#> ℹ Computed posterior fit measures: PPP, DIC.
summary(fit)
#> INLAvaan 0.4.2.9020 ended normally after 65 iterations
#> 
#>   Estimator                                      BAYES
#>   Optimization method                           NLMINB
#>   Number of model parameters                        21
#> 
#>   Number of observations                           301
#> 
#> Model Test (User Model):
#> 
#>    Marginal log-likelihood                   -3830.485 
#>    PPP (Chi-square)                              0.000 
#> 
#> Information Criteria:
#> 
#>    Deviance (DIC)                             7552.403 
#>    Effective parameters (pD)                    20.525 
#> 
#> Parameter Estimates:
#> 
#>    Marginalisation method                     SKEWNORM
#>    Marginal scan                                LINEAR
#>    VB correction                               ONESTEP
#> 
#> Latent Variables:
#>                    Estimate       SD     2.5%    97.5%     NMAD           Prior
#>   visual =~                                                                    
#>     x1                1.000                                                    
#>     x2                0.571    0.108    0.370    0.794    0.021    normal(0,10)
#>     x3                0.751    0.114    0.540    0.987    0.029    normal(0,10)
#>   textual =~                                                                   
#>     x4                1.000                                                    
#>     x5                1.120    0.066    0.996    1.256    0.003    normal(0,10)
#>     x6                0.932    0.057    0.825    1.049    0.003    normal(0,10)
#>   speed =~                                                                     
#>     x7                1.000                                                    
#>     x8                1.228    0.163    0.947    1.585    0.012    normal(0,10)
#>     x9                1.165    0.219    0.812    1.663    0.013    normal(0,10)
#> 
#> Covariances:
#>                    Estimate       SD     2.5%    97.5%     NMAD           Prior
#>   visual ~~                                                                    
#>     textual           0.391    0.074    0.253    0.544    0.001       beta(1,1)
#>     speed             0.248    0.052    0.151    0.355    0.011       beta(1,1)
#>   textual ~~                                                                   
#>     speed             0.164    0.047    0.076    0.262    0.003       beta(1,1)
#> 
#> Variances:
#>                    Estimate       SD     2.5%    97.5%     NMAD           Prior
#>    .x1                0.584    0.113    0.370    0.812    0.006 gamma(1,.5)[sd]
#>    .x2                1.146    0.106    0.952    1.368    0.001 gamma(1,.5)[sd]
#>    .x3                0.848    0.096    0.667    1.045    0.003 gamma(1,.5)[sd]
#>    .x4                0.381    0.049    0.289    0.483    0.003 gamma(1,.5)[sd]
#>    .x5                0.454    0.059    0.344    0.576    0.003 gamma(1,.5)[sd]
#>    .x6                0.363    0.045    0.281    0.455    0.002 gamma(1,.5)[sd]
#>    .x7                0.833    0.091    0.670    1.025    0.004 gamma(1,.5)[sd]
#>    .x8                0.510    0.087    0.351    0.692    0.018 gamma(1,.5)[sd]
#>    .x9                0.562    0.089    0.387    0.733    0.008 gamma(1,.5)[sd]
#>     visual            0.798    0.140    0.550    1.100    0.026 gamma(1,.5)[sd]
#>     textual           0.986    0.113    0.780    1.223    0.002 gamma(1,.5)[sd]
#>     speed             0.363    0.087    0.210    0.549    0.024 gamma(1,.5)[sd]
#> 
```
