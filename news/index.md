# Changelog

## INLAvaan (development version)

### New features

- Factor models of binary items are back, with a new method. Fit them
  with `acfa(model, data, ordered = TRUE)`. The likelihood is the
  full-information likelihood, with the factors integrated out, in place
  of the pairwise likelihood of INLAvaan 0.4.0 and earlier. So the
  marginal log-likelihood,
  [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md),
  [`waic()`](https://inlavaan.haziqj.ml/reference/waic.md) and
  [`compare()`](https://inlavaan.haziqj.ml/reference/compare.md) have
  their usual meaning, and
  [`predict()`](https://inlavaan.haziqj.ml/reference/predict.md) gives
  factor scores. The PPP uses the M2 statistic of Maydeu-Olivares and
  Joe (2005) on the margins and pairs of items as its discrepancy, and
  the DIC (up to three factors) has the factors integrated out. Each
  item is on one factor, and there is one group. The link is the probit,
  or the logit with `link = "logit"`, and the new
  [`irt_parameters()`](https://inlavaan.haziqj.ml/reference/irt_parameters.md)
  gives discriminations and difficulties. With `missing = "ml"`, persons
  with missing items stay in the fit. The new argument `inner_int`
  chooses how the factors are integrated out: `"quadrature"` (default
  for one to three factors), `"esn"` (default for more, experimental),
  `"sn"`, `"mvc"` or `"laplace"`, and `inner_nodes` sets its size. See
  the section “Ordinal and binary data” of
  [`?inlavaan`](https://inlavaan.haziqj.ml/reference/inlavaan.md).
  `std.lv = TRUE` is the default for these models. With `std.lv = FALSE`
  the same fit is reported with the first loading of each factor at 1.
  [`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md)
  gives the posterior of the residual variances of the items.
  `parameterization = "theta"` reports the fit on lavaan’s theta scale,
  where a loading is the probit or the logit slope of the item. These
  two reports give posterior medians and scaled MADs, in place of means
  and SDs. The `control` entry `loading_map` fits the loadings in other
  coordinates, for comparison.

- Factor models of binary items can have covariates of the factors, such
  as `f ~ age + sex`, for one to three factors. The likelihood is that
  of the items given the covariates, with the factors integrated out by
  quadrature, and the residual variance of each factor is 1.
  [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md),
  [`compare()`](https://inlavaan.haziqj.ml/reference/compare.md), the
  DIC, [`predict()`](https://inlavaan.haziqj.ml/reference/predict.md)
  (also with `newdata`),
  [`simulate()`](https://inlavaan.haziqj.ml/reference/simulate.md) and
  [`irt_parameters()`](https://inlavaan.haziqj.ml/reference/irt_parameters.md)
  work for these fits. The PPP does not. Regressions among the factors
  and direct effects of a covariate on an item are not supported yet.
  The fit holds the thresholds at the means of the covariates, so a
  covariate with a mean far from 0, such as age, does not make the
  posterior SDs too small. `inlavaan_control(centring = FALSE)` turns
  this off. The prior of a threshold is also at the means of the
  covariates, as in brms. This holds for the default prior and for one
  set in `dp` or with `prior()`. So the origin of a covariate, such as a
  year, changes only the thresholds, which are reported at covariates
  of 0. `inlavaan_control(threshold_prior = "zero")` puts the prior at
  covariates of 0, as in blavaan. The fit then warns when the prior
  moves a regression coefficient, or makes its posterior SD much
  smaller.

- [`compare()`](https://inlavaan.haziqj.ml/reference/compare.md) warns
  when fits with the same number of observations have different data of
  the outcomes, for example because a missing covariate removed other
  rows from each fit. This applies to all models.

- The new data set `lsat6` has five binary items of the Law School
  Admission Test, and `demo(binary)` and `demo(irt)` fit them.

- A new option keeps every block of free correlations positive definite:
  `control = list(cor_map = "xcpc")`. The default stays `"tanh"`, the
  map of INLAvaan 0.4.2, and `"xcpc"` is planned to become the default
  in a later version. A block is a set of variables of one matrix (the
  residual covariances, or those of the latent variables and of the
  observed outcomes next to them) in one group or level that free
  covariances connect. Each block of two or more correlations goes
  through the extended CPC map, a one-to-one map from unconstrained
  numbers onto the positive definite correlation matrices that keeps the
  covariances that the model does not name at exactly zero, for any
  pattern of them (such as the 4-cycle of residual covariances in the
  political democracy model). So the mode and every posterior draw are
  positive definite, where the tanh map can leave half of the draws
  outside (for example 51% on a five-factor CFA with factor correlations
  of 0.6 to 0.8 and n = 100). The prior of a block is the product of the
  priors of its correlations, restricted to the positive definite
  matrices. The new `control` entry `cor_map` chooses the map: `"tanh"`
  (default) or `"xcpc"`. The map takes the variables of a dense block in
  the order of the model syntax, and its approximation depends a little
  on that order near the positive definite boundary. A block that is not
  dense takes the order with the fewest solved entries (none when its
  pattern is chordal), then the most correlations that are the
  hyperbolic tangent of one coordinate, which the fit finds before it
  starts. The new `control` entry `cor_order` changes this rule:
  `"fill"` (default), `"exact"`, which puts the most such correlations
  first, or `"syntax"`, which keeps the syntax order for every block.
  See
  [`?inlavaan_control`](https://inlavaan.haziqj.ml/reference/inlavaan_control.md).

  Under `"xcpc"` the marginal log-likelihood normalises the prior of
  each block on its positive definite matrices, so Bayes factors between
  models with different correlation blocks are those of proper priors.
  On four models with bridge-sampling references it was within 0.1 to
  0.5 of the reference, against 0.6 to 3.2 under `"tanh"`. The constant
  is a closed form for most blocks with the default priors, and other
  small and medium blocks use a fixed lattice of points, so simulation
  is left for large blocks with informative priors. A block that keeps
  the tanh map, because of an equality constraint or a fixed covariance
  for example, is not normalised, and the fit warns about it. When a fit
  has a normalised block,
  [`compare()`](https://inlavaan.haziqj.ml/reference/compare.md) warns
  if another fit used the tanh map on a block, or if the fits do not
  leave the same blocks unnormalised.

  Some correlations of a block (those of its first variable when the
  block is dense) are each the hyperbolic tangent of one coordinate, so
  their marginals come from the scans of those coordinates. The other
  correlations depend on several coordinates and are summarised from the
  posterior draws. The new `control` entry `cor_marginals` chooses this:
  `"hybrid"` (default), `"scan"`, which reorders a block so that each
  other correlation gets a scan of its own and none comes from the draws
  (closer to MCMC on average at the positive definite boundary, at about
  a quarter more time on a five-factor CFA), or `"draws"`. `"scan"` is
  experimental: its method and results may change in a later version.
  Far from the positive definite boundary the two maps give the same
  posterior. Next to it the new map is closer to MCMC: on the
  five-factor CFA above (five data sets), the largest Kolmogorov-Smirnov
  distance between a marginal of a correlation and MCMC was 0.042 on
  average against 0.131. A fit costs 1% to 4% more on the models
  checked.

### Minor improvements and fixes

- A bound on a parameter given with lavaan’s `lower()` or `upper()`
  modifier, or in the columns `lower` and `upper` of a parameter table,
  stops the fit with an error, as the constraint `a < 0.1` does. It was
  ignored with no message. Bounds that always hold are still accepted,
  such as `lower(0)` on a variance or `upper(1)` on a correlation. For
  continuous items, the constraint `a < 1` on a correlation is now
  accepted too. Models of binary items still refuse every constraint
  written with `<` or `>`. A bound that a fixed parameter breaks is
  refused too, such as `visual ~~ upper(0.2)*visual` with
  `std.lv = TRUE`. The automatic bounds of lavaan’s `bounds` argument
  have no effect, as before. If a parameter table holds bounds that look
  automatic, but do not follow from the data and options of the call, a
  warning names them
  ([\#44](https://github.com/haziqj/INLAvaan/issues/44)). Thanks to Mark
  Colley ([@M-Colley](https://github.com/M-Colley)) for an independent
  fix and additional regression tests
  ([\#46](https://github.com/haziqj/INLAvaan/issues/46)).

- The ridge-bend check is taken at exactly -2 and +2 posterior SDs for
  any `n_grid`. Binary fits scan 11 points, and the check read -2.4 and
  +1.6, so recoding an item changed the check and could change its
  warning. The engine is synced to inlavanilla v26.12.09 for this. Fits
  with 21 scan points do not change.

- For binary items, the warning on a ridge bend above 1 no longer
  advises `marginal_scan = "laplace"`, which at small sample sizes moves
  the posterior means further from MCMC. It advises comparing with MCMC
  instead.

- For binary items, the posterior mean and SD of a loading are integrals
  over the cut marginal of its angle, between that marginal’s own
  quantiles. When the marginal still rose at the edge of the angle’s
  range, the ends of the sum were reversed, and a loading could get a
  mean of the wrong sign outside its own credible interval (for example
  -0.71 with quantiles from 0.97 to 1). Other means change only in the
  sixth digit.

- Under the default `cor_map = "tanh"`, the fit warns first when the
  posterior mode lies at the edge of the positive definite correlation
  matrices, and advises `control = list(cor_map = "xcpc")`. The search
  for the mode could stop there, for example with three factors of two
  binary items each, and the warning then blamed a correct gradient,
  advised a Laplace scan and a finer grid, and did not name the cause.
  Those bullets, and the warning of the grid, are left out when the mode
  is at the edge.

- For binary items with `inner_int = "esn"`, `"sn"` or `"mvc"`, the fit
  warns when fits of a response pattern did not converge, and
  [`diagnostics()`](https://inlavaan.haziqj.ml/reference/diagnostics.md)
  gives their number (`inner_not_conv`) and the largest gradient they
  left (`inner_grad_max`). The count was kept but not shown. A failed
  check of the gradient or the Hessian in such a fit now names this
  cause, in place of a possible bug in INLAvaan.

- A covariance fixed through a labelled constraint
  (`visual ~~ a*textual` with `a == 0.3`) now gives the fit of
  `visual ~~ 0.3*textual`. The fit stopped at the starting values, or
  could end in a wrong mode, as in a bifactor model, because the
  starting variances were chosen while the covariance was still free and
  could be too small for the fixed value
  ([\#45](https://github.com/haziqj/INLAvaan/issues/45)).

- `compare(loo = TRUE)` stops when the fits hold the same data in
  another row order. The SE of a LOO difference pairs the cases of the
  fits by their row, so a reordered data set gave a wrong SE with no
  warning.

- [`compare()`](https://inlavaan.haziqj.ml/reference/compare.md) warns
  when the fits have different numbers of observations. Their marginal
  log-likelihoods, Bayes factors and DIC are not comparable.

- [`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md)
  of [`predict()`](https://inlavaan.haziqj.ml/reference/predict.md)
  works for one new case of a one-factor model. It stopped with an
  error.

- [`sampling()`](https://inlavaan.haziqj.ml/reference/sampling.md) and
  [`simulate()`](https://inlavaan.haziqj.ml/reference/simulate.md) with
  `prior = TRUE` draw a correlation with a normal or gamma prior inside
  (-1, 1), as the fit does. The draws outside were `NaN`, and
  [`simulate()`](https://inlavaan.haziqj.ml/reference/simulate.md) could
  stop with an error.

- The progress lines of
  [`predict()`](https://inlavaan.haziqj.ml/reference/predict.md) on a
  two-level model no longer end in “(multilevel)”, and the line of
  `type = "ymis"` counts draws, not imputations. Their times now start
  in the same column as those of the other lines.

- A test of
  [`residuals()`](https://inlavaan.haziqj.ml/reference/residuals.md)
  checked that the residual covariance matrix is symmetric to 100
  machine epsilons, which rounding broke on CRAN’s r-oldrel-macos-arm64.
  It now allows a tolerance of 1e-10. A review of the whole suite found
  more checks of this kind: the checks that run on CRAN now compare
  numbers only to a tolerance that rounding on any platform cannot
  break, the precise checks run only off CRAN, the tests that use
  numDeriv skip without it, and the tests print no progress lines on
  CRAN.

## INLAvaan 0.4.2

CRAN release: 2026-12-05

### New features

- A fit now warns separately when the problem lies in the model itself
  rather than in the approximation, so that a refit with other settings
  is not expected to help. The warning covers three cases:
  - the data do not identify the model, and the warning names the
    parameters involved;
  - a variance is estimated at zero (a Heywood case), where an
    informative prior on that variance is the usual remedy;
  - the effective number of parameters of the DIC, `pD`, is negative.

  See
  [`?diagnostics`](https://inlavaan.haziqj.ml/reference/diagnostics.md)
  for details.
- New argument `marginal_laplace_fallback`. With `TRUE`, the parameters
  whose ridge bend is above 0.25 are rescanned with
  `marginal_scan = "laplace"`, and the others keep the default scan. On
  the Holzinger and Swineford three-factor CFA it rescans 6 of 21
  parameters, whose posterior SDs grow by 5% to 12%. The warning on a
  large ridge bend now suggests it too.

### Improvements

- The arguments of
  [`inlavaan()`](https://inlavaan.haziqj.ml/reference/inlavaan.md),
  [`acfa()`](https://inlavaan.haziqj.ml/reference/acfa.md),
  [`asem()`](https://inlavaan.haziqj.ml/reference/asem.md) and
  [`agrowth()`](https://inlavaan.haziqj.ml/reference/agrowth.md) are
  reordered. The three `marginal_*` arguments come together, `silent`
  follows `verbose`, and the deprecated arguments come last, just before
  `...`. A call that names its arguments is unaffected.

- [`predict()`](https://inlavaan.haziqj.ml/reference/predict.md) on
  two-level fits is faster
  ([\#38](https://github.com/haziqj/INLAvaan/issues/38)). The parts of
  each cluster that depend only on the data are now prepared once for
  all draws. A draw takes 2.2 ms instead of 19 ms on 200 clusters, and
  with the same seed the results are identical.

- Warnings, messages and errors are reworded for first-time users. The
  diagnostics warning at the end of a fit describes each check in plain
  terms and gives a next step for each. Errors no longer name internal
  functions, and when the diagnostics flagged issues the header of
  [`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md)
  says “ended after N iterations; K issues flagged” in place of “ended
  normally”.

- The progress line of
  [`predict()`](https://inlavaan.haziqj.ml/reference/predict.md) now
  reads like those of a fit, such as “Obtained 100 draws of the latent
  variables” instead of “Sampled latent variables at 100 draws”.

- A misspelt argument, such as `std.lvv = TRUE`, now stops with “Did you
  mean `std.lv`?” instead of lavaan’s less helpful error.

- The note on random slopes integrated by quadrature is now a message,
  not a warning, because the model is valid. The progress output no
  longer has the two lines on the experimental two-level PPP, which
  [`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md)
  still marks as experimental.

- The progress lines of a fit are reworded so that they read alike, for
  example “Applied VB mean correction; max \|δ\| = 0.33σ”, “Summarised
  1000 draws from the posterior” and “Computed posterior fit measures:
  PPP, DIC.” The engine is synced to inlavanilla v26.12.04 for the lines
  of its stages. When the one-step check of the VB correction fails, the
  reason is on a line of its own under the stage line. Every progress
  line is printed the same way: bold text, numbers in amber and the time
  in grey, written where cli writes its messages (stdout in an
  interactive session, stderr otherwise), and silenced by
  [`suppressMessages()`](https://rdrr.io/r/base/message.html). The
  colours come from a theme that the option `INLAvaan.theme` can change,
  such as `options(INLAvaan.theme = c(accent = "steelblue"))`, for the
  roles `accent` (numbers), `muted` (times), `ok`, `warn`, `fail` and
  `stage` (the bold text, `"none"` for plain). The times of the lines
  start in one column.

- INLAvaan’s other messages, notes and progress output follow the same
  theme and stream: its messages (such as the note on `gamma` priors)
  have the amber i, the progress of
  [`predict()`](https://inlavaan.haziqj.ml/reference/predict.md) ends
  with a line like those of a fit instead of a progress bar, and the
  rules and notes of
  [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) and
  [`waic()`](https://inlavaan.haziqj.ml/reference/waic.md) take the
  theme’s colours. Errors and warnings keep cli’s own look.

- The header of the
  [`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md)
  estimates names the marginal scan (`marginal_scan`, such as LINEAR)
  under the marginalisation method, and a column header wider than its 8
  characters, such as Prior, is right-aligned over its values.

- A failed prior sampling or simulation with no valid draw now gives one
  error with a next step, instead of a warning followed by an error. A
  prior that cannot be read is reported once, not once per parameter.

### Tests

- The test suite is rewritten as a lean set of tests of the public
  interface. Checks of the accuracy of the method now live outside the
  package, and the tests run on CRAN no longer rely on lavaan internals.
- Adds the backend-independent tests of
  [\#21](https://github.com/haziqj/INLAvaan/issues/21) by Alexandre B.
  Simas, who is now listed as a contributor.

## INLAvaan 0.4.1

### Breaking changes

- INLAvaan no longer fits ordinal or binary data. Such a model stops
  before the fit with an error that names the variables and suggests
  lavaan or blavaan for now. Up to 0.4.0 these models were refitted with
  lavaan’s pairwise likelihood, which gave a PPP close to 0 for correct
  models with binary items, and a DIC, marginal likelihood and Bayes
  factors that depended on an arbitrary scaling. Ordinal and binary data
  will return in a later release with a new method. Methods called on an
  ordinal fit saved by 0.4.0 stop with the same error, and the article
  “Binary CFA” is removed.
- Estimators other than `"ML"` stop with an error. `estimator = "ml"`
  and `estimator = "default"` now work.
- [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) and
  [`waic()`](https://inlavaan.haziqj.ml/reference/waic.md) refuse fits
  with `sampling.weights`. They used to score such a fit without its
  weights, that is, a different model from the one fitted.
  [`add_loo()`](https://inlavaan.haziqj.ml/reference/loo.md),
  `compare(loo = TRUE)` and
  [`fitMeasures()`](https://rdrr.io/pkg/lavaan/man/fitMeasures.html)
  leave out these measures for weighted fits.

### New features

- New
  [`parameterestimates()`](https://inlavaan.haziqj.ml/reference/parameterestimates.md)
  (alias
  [`parameterEstimates()`](https://inlavaan.haziqj.ml/reference/parameterestimates.md))
  returns the posterior summary of every parameter as a data frame with
  the rows and columns of
  [`lavaan::parameterEstimates()`](https://rdrr.io/pkg/lavaan/man/parameterEstimates.html),
  ready for tables and simulations
  ([\#17](https://github.com/haziqj/INLAvaan/issues/17)). `est` is the
  posterior mean, `se` the posterior SD, and `ci.lower` and `ci.upper`
  an equal-tailed credible interval at `level` (default 0.95).
  [`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md)
  now takes its numbers from it, so the two always agree, and gains the
  argument `level`.
- Approximate equality constraints, with blavaan’s arguments `wiggle`
  and `wiggle.sd`
  ([\#12](https://github.com/haziqj/INLAvaan/issues/12)). `wiggle` names
  labels, or types such as `"loadings"` and `"intercepts"` that are held
  equal by `group.equal` or shared labels. In each set, the other
  parameters get a normal prior centred on the first one with SD
  `wiggle.sd` (default 0.1), as in blavaan. The multigroup article has a
  new section on approximate invariance.
- [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) and
  [`waic()`](https://inlavaan.haziqj.ml/reference/waic.md) support
  single-level fits with `conditional.x = TRUE`, scoring each row by the
  density of its outcomes given its covariates
  ([\#34](https://github.com/haziqj/INLAvaan/issues/34)).

### Accuracy

- Models with a mean structure where a mean far from zero reaches a free
  intercept through regressions now get accurate posteriors. This covers
  observed covariates, observed mediators and latent variables with a
  free mean, such as the intercept factor of a growth model that
  predicts an outcome. Before, the posterior SDs of these intercepts and
  of the paths leading to them could be too small (down to 0.6 of the
  MCMC value), and the DIC, LOO and marginal likelihood were off with
  them. The model, priors and reported values are unchanged in scale.
  `inlavaan_control(centring = FALSE)` restores the old behaviour.
- The VB correction is more reliable for models with a saturated mean
  structure, or fitted with `hessian = "forward"`. Such fits could stop
  short of the VB mean when its one-step check failed, and now agree
  with the same fit using central differences.
- Random-slope models no longer climb to spurious peaks of the
  likelihood where the random-effect covariance is not positive
  semidefinite. The likelihood is now undefined at the same points as in
  lavaan. Fits whose random-effect covariance stays positive
  semidefinite do not change.

### Improvements

- Missing-data fits on large planned-missingness data, where each case
  answers only some of the variables, need far less memory: one gradient
  of a 50-item model on 23,000 cases went from about 1.1 GB to 160 MB.

### Bug fixes

- [`bfit_indices()`](https://inlavaan.haziqj.ml/reference/bfit_indices.md)
  and [`fitMeasures()`](https://rdrr.io/pkg/lavaan/man/fitMeasures.html)
  leave out posterior draws whose log-likelihood cannot be computed,
  with a warning, as the PPP and DIC already did. Before, a single such
  draw could give a BRMSEA of 9e15.
- Models whose free parameters are only variances and intercepts, such
  as growth models with uncorrelated growth factors, now get their BCFI,
  BTLI and BNFI. They were taken for an independence model.
- When the degrees of freedom of the fit indices are not positive, BTLI
  (and BCFI when they are negative) is `NA` with a warning. Before, BTLI
  could be `-Inf`, `NaN` or above 1. This affects just-identified models
  and fits with `wiggle`.
- The summary of
  [`bfit_indices()`](https://inlavaan.haziqj.ml/reference/bfit_indices.md)
  labels its quantile columns `2.5%` to `97.5%`, and `print(..., nd = )`
  sets its decimals.
- A parameter table of an INLAvaan fit can be given back as the model,
  as in `acfa(lavaan::parTable(fit), data)`.
- Multigroup models written with labelled `group:` blocks, such as
  `group: P`, now fit and agree with the same model fitted with
  `group =`.
- Two-level fits with `conditional.x = TRUE` work with any `mimic`, and
  with the spelling `conditional_x`.
- Single-level fits with covariates, `conditional.x = TRUE` and
  `meanstructure = FALSE` warn that a mean structure is added, which
  lavaan does silently.

### Documentation

- The article “Bayesian Fit Indices” explains the PPP and the DIC,
  starts its baseline section from the independence model that INLAvaan
  fits itself, and cites the correct paper of Garnier-Villarreal and
  Jorgensen (2020).
- [`?loo`](https://inlavaan.haziqj.ml/reference/loo.md) notes that the
  elpd of INLAvaan was 0.5 to 2 above MCMC in checks, so a difference of
  about 2 or less between two models may come from the approximation
  alone. [`?deviance`](https://inlavaan.haziqj.ml/reference/deviance.md)
  and [`?logLik`](https://inlavaan.haziqj.ml/reference/logLik.md) say
  where the plug-in point lies.

## INLAvaan 0.4.0

### Breaking changes

- Fitting now runs on the inlavanilla engine, whose files INLAvaan
  includes (the installed `inlavanilla.lock` names the release). The
  engine finds the posterior mode, takes the Laplace approximation,
  applies the VB correction and fits the skew-normal marginals, while
  INLAvaan builds the model and does everything after the marginals. The
  posterior mode is unchanged. What changes:
  - The VB correction takes one deterministic step instead of averaging
    over Sobol nodes, so posterior means, the marginal log-likelihood,
    DIC and LOO move slightly (shifts of up to about 0.16 posterior
    SDs).
  - The one step is checked. A fit that fails the check solves the VB
    equation in full, and the warning at the end of the fit says so.
    Small samples fail the check more often.
  - The mode search allows 5000 iterations and evaluations instead of
    1000 and 2000.
  - A fit stops with an error when the log-posterior cannot be evaluated
    at the starting values.
- Many arguments are reorganised. Old calls still run, with a
  deprecation warning once per session, and will stop from 0.5.0.
  `options(inlavaan.deprecation = "error")` makes them stop now, which
  helps find old code. In detail:
  - `sn_fit_ngrid`, `sn_fit_logthresh`, `hessian_method`, `debug` and
    `add_priors` move to `control = inlavaan_control()`, with the same
    results.
  - `vb_correction` takes `"onestep"` (default), `"full"` or `"none"`.
    `TRUE` and `FALSE` still work.
  - `marginal_method = "marggaus"` becomes `"gaussian"` with the same
    results, and `"asymgaus"` is deprecated and runs `"skewnorm"`.
  - `marginal_correction` is replaced by the new `marginal_scan`.
  - `n_qmc`, `vb_method`, `samp_copula`, `samp_norta`, `sn_fit_temp`,
    `optim_method` and `numerical_grad` no longer have any effect.
  - `control` as a list of
    [`nlminb()`](https://rdrr.io/r/stats/nlminb.html) options, as up to
    0.3.5, still works.
- `verbose` has a new meaning. `verbose = FALSE`, now the default,
  prints one line per stage of the fit, and `verbose = TRUE` adds the
  details of each stage. Use the new `silent = TRUE` to print nothing.
- Fits made with INLAvaan 0.3.5 or earlier must be refitted with this
  version, for example with `fit <- update(fit)`. Most methods stop on
  such a fit with an error that says how.
  [`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md)
  and [`show()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md)
  still work.
- Priors on variances follow stricter rules, and fits that use them can
  change:
  - a `normal` prior with `[sd]` is now a (half-normal) prior on the SD.
    Before, it was read as a prior on the variance;
  - a `normal` prior on a variance is truncated at zero, which raises
    the marginal log-likelihood by a constant but leaves the posterior
    unchanged;
  - a `beta` prior on a variance, or a qualifier (`[var]`, `[sd]`,
    `[prec]`) on a parameter that is not a variance, now stops with an
    error.

  Prior draws (`sampling(prior = TRUE)`) follow the same rules.
- Random-slope models keep the model of lavaan 0.7-3 and earlier under
  newer versions of lavaan, which correlate a random slope with the
  other random effects by default. Set `auto.cov.rv = TRUE` in the call
  for that model.
- `cores = NULL` follows
  [`future::plan()`](https://future.futureverse.org/reference/plan.html),
  which is serial unless a plan is set. Before, models with more than
  120 parameters ran in parallel. `cores` must now be `NULL` or a
  positive whole number.
- [`diagnostics()`](https://inlavaan.haziqj.ml/reference/diagnostics.md)
  now lists the engine’s diagnostics, then INLAvaan’s own.
  `scan_end_mass` is renamed `unscanned_mass`, several checks are new,
  and
  [`?diagnostics`](https://inlavaan.haziqj.ml/reference/diagnostics.md)
  explains each one. Code that reads them by position may break.
- In
  [`get_inlavaan_internal()`](https://inlavaan.haziqj.ml/reference/get_inlavaan_internal.md),
  `Sigma_theta` is renamed `Omega`, and `approx_data` no longer has the
  columns `k` and `rmse`.
- [`fit_skew_normal()`](https://inlavaan.haziqj.ml/reference/fit_skew_normal.md)
  is now the engine’s version. `temp` defaults to 1, it no longer
  rescales `y` (give it `y - max(y)`), and it returns `xi`, `omega`,
  `alpha`, `logC` and `nmad`.
- [`acfa()`](https://inlavaan.haziqj.ml/reference/acfa.md),
  [`asem()`](https://inlavaan.haziqj.ml/reference/asem.md) and
  [`agrowth()`](https://inlavaan.haziqj.ml/reference/agrowth.md) stop
  with an error when given `model.type`, which they used to ignore.
- INLAvaan now requires R \>= 4.1.0 and cli \>= 3.6.0, and no longer
  suggests spacefillr or ucminf.

### New features

- New
  [`inlavaan_control()`](https://inlavaan.haziqj.ml/reference/inlavaan_control.md)
  makes the `control` list, with settings for the mode search
  (`mode_maxit`, `mode_maxeval`, `mode_tol`), the VB correction
  (`vb_maxit`, `vb_tol`, `vb_budget`) and the skew-normal scans
  (`n_grid`, `log_threshold`). Unknown entries and bad values give an
  error that names them.
- New argument `marginal_scan` sets how each skew-normal marginal is
  scanned: `"linear"` (default), `"exact"`, `"laplace"` or `"plain"`.
  `"laplace"` follows a curved ridge of the posterior, at a higher cost.
- New argument `silent = TRUE` prints nothing and muffles warnings and
  messages during the fit, for simulations and repeated fits. The fit
  still records its warnings, and errors are still raised.
- Two-level models now support:
  - `conditional.x = TRUE`, fitted as the equivalent joint model;
  - multiple groups, with complete or missing data;
  - random slopes with `fixed.x = FALSE`, where the covariates are
    modelled (lavaan accepts these models but leaves the covariates
    out);
  - `predict(newdata = )`, with or without random slopes, groups or
    missing values.
- `data` now defaults to `NULL`, so a model can be fitted from
  `sample.cov` and `sample.nobs` alone.
- New [`psnorm()`](https://inlavaan.haziqj.ml/reference/dsnorm.md) and
  [`qsnorm()`](https://inlavaan.haziqj.ml/reference/dsnorm.md) for the
  skew-normal distribution and quantile functions, alongside
  [`dsnorm()`](https://inlavaan.haziqj.ml/reference/dsnorm.md).
- The warning at the end of a fit has new checks, each with a
  suggestion: a curved ridge of the posterior that the default scan
  misses (try `marginal_scan = "laplace"`), a VB correction that failed
  its check or did not settle, heavy tails (with a hint to try
  `std.lv = TRUE` when a weak marker is the cause), a gradient that does
  not match the log-posterior, and a mode search that hit its limit.

### Improvements

- Fits are faster, with the same results up to rounding. Single-level
  models with complete data take 19% to 57% less time, and with missing
  data 42% to 78% less (from 18.9 to 4.1 seconds on a model with 169
  parameters). Two-level computations are now INLAvaan’s own code:
  random-slope fits take 91% to 93% less time, and random-intercept fits
  about 30% less.
- [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) and
  [`waic()`](https://inlavaan.haziqj.ml/reference/waic.md) are 2.6 to 6
  times faster, with the same results up to rounding. Calling one after
  the other reuses the work of the first.
- The PPP, DIC and
  [`fitMeasures()`](https://rdrr.io/pkg/lavaan/man/fitMeasures.html) are
  faster, as each posterior draw is scored once and kept with the fit.
  The independence baseline is fitted at the first call of
  [`fitMeasures()`](https://rdrr.io/pkg/lavaan/man/fitMeasures.html) or
  [`bfit_indices()`](https://inlavaan.haziqj.ml/reference/bfit_indices.md)
  and kept, so later calls are instant and no longer depend on the seed.
  The PPP of two-level models with missing data is several times faster.
- [`update()`](https://inlavaan.haziqj.ml/reference/update.md) is more
  robust:
  - it starts from the previous mode only when the free parameters and
    data are unchanged, so `update(fit, meanstructure = TRUE)` now
    works, and new data give the same fit as a fresh call;
  - `update(fit, start = NULL)` starts from the usual values;
  - it replaces an argument given in another spelling (`std_ov` for
    `std.ov`), and `update(fit, arg = NULL)` drops `arg`;
  - it gives clear errors for abbreviated argument names and for data or
    model objects that no longer exist.
- Clearer errors for an invalid `model.type` and for missing data, and a
  warning for unknown names in
  [`priors_for()`](https://inlavaan.haziqj.ml/reference/priors_for.md),
  which were dropped silently.

### Accuracy

- The posterior mean and SD of strongly skewed marginals are now exact.
  Before, they could be off by a few percent for a skew-normal shape
  above about 5 in absolute value.
- In models with a saturated mean structure, the VB correction now moves
  the intercepts as it moves the other parameters. Before, they stayed
  at the mode, which is only right when they do not depend on other
  parameters. Fits with informative priors on the intercepts, or with
  data far from zero under the default priors, can change noticeably,
  including their marginal log-likelihood, DIC, LOO and WAIC.
- [`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md)
  and the posterior draws use the exact skew-normal quantile instead of
  an approximation. Covariances and defined parameters, which are
  summarised from draws, are now fitted from several starts, so their
  summaries no longer jump when the draws change a little.
- The PPP leaves out draws whose implied covariance matrix is not
  positive definite, as the DIC does, with a warning. Before, such draws
  pushed the PPP up.

### Bug fixes

- [`qsnorm_fast()`](https://inlavaan.haziqj.ml/reference/qsnorm_fast.md)
  gave wrong values when one call mixed values of `alpha` or `p`. Fits
  were not affected.
- An invalid `vb_correction` or skew-normal threshold now gives an error
  instead of being silently ignored.

### Documentation

- The vignettes, articles and examples use the arguments of 0.4.0, and
  the introduction describes the VB correction, `marginal_scan` and
  [`inlavaan_control()`](https://inlavaan.haziqj.ml/reference/inlavaan_control.md).
- Thomas Luu is listed as a copyright holder, for the skew-normal
  quantile approximation in
  [`qsnorm_fast()`](https://inlavaan.haziqj.ml/reference/qsnorm_fast.md).

## INLAvaan 0.3.5

### New features

- Priors on variances accept the `[var]` qualifier, for example
  `prior("gamma(1,1)[var]")`, which puts the prior on the variance.
  blavaan reads `[var]` the same way, so one syntax now gives the same
  prior in both packages.

- A `gamma` prior with no qualifier on a variance gives a message, once
  per session. INLAvaan reads it as a prior on the variance, whereas
  blavaan reads it as a prior on the precision. The meaning in INLAvaan
  is unchanged.

- Fits with missing data (`missing = "ml"`) are faster, most of all
  under planned missingness: the log-likelihood and its gradient now
  factorise each missing-data pattern directly.

- The new `hessian_method = "forward"` builds the Hessian at the
  posterior mode with about half the gradient evaluations, for large
  models.

### Bug fixes

- The VB correction of models with more than 300 free parameters, or
  with `n_qmc` above 128, changed from run to run, even with
  [`set.seed()`](https://rdrr.io/r/base/Random.html). It is now the same
  on every run. These models need the spacefillr package, which INLAvaan
  now suggests in place of qrng.

- With `cov_as_cor = TRUE`,
  [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) and
  [`waic()`](https://inlavaan.haziqj.ml/reference/waic.md) called after
  the fit scored the wrong model. The returned parameter table
  relabelled the covariances as correlations, so they were not scaled by
  their standard deviations. On the Holzinger and Swineford three-factor
  model, LOOIC was 7664 instead of 7538. The classes now stay
  covariances, and the setting is stored in
  `get_inlavaan_internal(fit)$cov_as_cor`.

- Under `std.ov = TRUE`, residual covariances were treated as
  correlations although the residual variances are free. Under
  `std.lv = TRUE`, latent covariances were treated as correlations also
  when a latent variance was free (for example in a second group,
  `c(1, NA)*f`). The covariance was then held in (-1, 1), and the
  correlation prior acted on the covariance. These rows are now
  covariances, scaled by their standard deviations, with the prior on
  the correlation. Results change for such models. They now equal the
  fit of the same model written out without `std.ov` or `std.lv`.

- A prior string that does not parse, such as `gama(1,1)` or
  `normal(0)`, now stops with an error that names the parameter and the
  prior. Before, it gave NA hyperparameters and failed later with an
  error about the gradient.

- The README compared INLAvaan and blavaan under different priors on the
  latent variances, because the two packages read an unqualified `gamma`
  prior on different scales. The README now uses `[var]`.

- Models with exploratory blocks
  ([`efa()`](https://rdrr.io/pkg/lavaan/man/efa.html)) now stop with an
  error. INLAvaan has no rotation, so it used to fit them and report
  loadings that are not identified.

- Results no longer depend on the collation locale. The canonical
  parameter order, which sets the whitening of the posterior marginals,
  followed `LC_COLLATE`. Under a UTF-8 locale, models whose parameter
  names sort differently than in the C locale (mixed case, or the
  operators `~` and `~~`) gave slightly different results. The README
  model, for example, had a marginal log-likelihood of -1644.364 under
  UTF-8 and -1644.390 under C. All locales now give the C result.

### Internal

- The MCMC validation scripts in `inst/validation-tests/` moved out of
  the package, which no longer ships them. Their fast checks are now
  package tests: results do not depend on the order of the latent
  variables, and four smoke tests (equal covariances across groups,
  `std.lv` with a free second-group variance, a latent change score
  model, a cyclic model).

## INLAvaan 0.3.4

CRAN release: 2026-11-13

### New features

- The fit now checks that the latent and residual covariance matrices
  are positive definite, at the posterior estimates and in the posterior
  draws. Each correlation is kept in (-1, 1), but a block of several
  free correlations can still be indefinite.
  [`diagnostics()`](https://inlavaan.haziqj.ml/reference/diagnostics.md)
  reports the share of draws that are not positive definite
  (`psi_npd_share`, `theta_npd_share`), and the fit-time warning flags
  estimates that are not positive definite and shares above 0.01.

### Bug fixes

- [`compare()`](https://inlavaan.haziqj.ml/reference/compare.md) now
  warns when the models score different variables, for instance when
  they differ in `fixed.x`, since their marginal likelihoods and DICs
  are then not comparable.

- Models with a single free parameter now fit
  ([\#32](https://github.com/haziqj/INLAvaan/issues/32)).

## INLAvaan 0.3.3

CRAN release: 2026-10-26

### New features

- INLAvaan now fits two-level models with random slopes, which lavaan
  specifies with the `rv()` modifier. They work with
  [`compare()`](https://inlavaan.haziqj.ml/reference/compare.md),
  [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md),
  [`waic()`](https://inlavaan.haziqj.ml/reference/waic.md),
  [`logLik()`](https://inlavaan.haziqj.ml/reference/logLik.md),
  [`predict()`](https://inlavaan.haziqj.ml/reference/predict.md),
  [`simulate()`](https://inlavaan.haziqj.ml/reference/simulate.md) and
  [`sampling()`](https://inlavaan.haziqj.ml/reference/sampling.md), and
  [`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md)
  marks the rows that carry a random slope.
  [`fitted()`](https://inlavaan.haziqj.ml/reference/fitted.md),
  [`residuals()`](https://inlavaan.haziqj.ml/reference/residuals.md) and
  the standardised estimates use the implied moments averaged over the
  covariates, and `per_cluster = TRUE` gives those of each cluster. The
  Bayesian fit indices are scaled against an unrestricted
  random-coefficient model. The posterior predictive p-value is not
  available and is dropped from `test`. A random slope on a latent or
  split covariate uses lavaan’s quadrature, which is slower, and
  `integration.ngh` sets its number of nodes. Such fits have no
  [`simulate()`](https://inlavaan.haziqj.ml/reference/simulate.md),
  casewise values, `predict(type = "yhat")`, `per_cluster = TRUE` or
  Bayesian fit indices. Composites cannot be combined with random slopes
  yet. See the multilevel article.

- INLAvaan now fits composites, which lavaan specifies with the `<~`
  operator, with continuous data, in one or more groups or at either
  level of a two-level model. They work with the fit measures,
  [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md),
  [`compare()`](https://inlavaan.haziqj.ml/reference/compare.md),
  [`predict()`](https://inlavaan.haziqj.ml/reference/predict.md) and
  [`sampling()`](https://inlavaan.haziqj.ml/reference/sampling.md), and
  [`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md)
  gives posterior summaries for the variance and intercept of each
  composite. Free weights have the new default prior
  `wmat = "normal(0,10)"` in
  [`priors_for()`](https://inlavaan.haziqj.ml/reference/priors_for.md).
  Unlike lavaan, INLAvaan estimates the (co)variances of the indicators
  by default (`composites.cov = "free"`); `composites.cov = "fixed"`
  fixes them at their sample values. See the new article on composites.

- Composite models that INLAvaan cannot fit yet stop with an error:
  ordinal data, and `composites.cov = "fixed"` in two-level models. So
  do composite specifications that cannot be estimated as written, such
  as a free latent mean that only composites measure (as in
  [`agrowth()`](https://inlavaan.haziqj.ml/reference/agrowth.md) on
  composites).

### Bug fixes

- The posterior predictive p-value of two-level models was often close
  to 0 for models that fit. It now follows blavaan’s two-level PPP: each
  posterior draw generates replicate data, which are scored against the
  saturated model. The new arguments `ppp_method` and `ppp_nsamp` set
  how the data are scored (by default one Fisher-scoring step towards
  the saturated fit) and how many draws are used (250). The two-level
  PPP is experimental.

- [`simulate()`](https://inlavaan.haziqj.ml/reference/simulate.md) on a
  two-level fit now keeps the clusters of the data, with their labels
  and sizes, and no longer warns on every data set.

- `BCFI` was `-Inf` or `NaN` for posterior draws whose independence
  model fits within its degrees of freedom. Such draws now follow
  lavaan’s CFI convention.

- [`standardisedsolution()`](https://inlavaan.haziqj.ml/reference/standardisedsolution.md)
  ignored its `nsamp` argument and summarised as many posterior draws as
  the fit itself had used.

- Multigroup models with `missing = "ml"` gave wrong posteriors.

- [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) and
  [`waic()`](https://inlavaan.haziqj.ml/reference/waic.md) gave wrong
  values for complete-data two-level models in which the two levels list
  the variables in different orders, for example when a regression
  appears at one level only.

- [`compare()`](https://inlavaan.haziqj.ml/reference/compare.md) failed
  when a model was given as a long call.

- `sampling(prior = TRUE)` with `type = "observed"` or `type = "all"`
  rejected every draw in models with an observed outcome or covariate.

- The marginal log-likelihood was too low by about half the number of
  free parameters when `vb_correction = TRUE` (the default). As a
  result, Bayes factors from
  [`compare()`](https://inlavaan.haziqj.ml/reference/compare.md)
  favoured models with fewer parameters.

- A defined parameter (`:=`) can now use other defined parameters, in
  any order, as in lavaan. Previously the fit failed with an “object not
  found” error.

- Defined parameters that are constant, or that cannot be computed for
  some posterior draws (such as `log(b)` when `b` can be negative), no
  longer stop the fit. Their summaries use the draws where they can be
  computed, and a single warning gives the share left out, in place of
  R’s repeated “NaNs produced” warnings.

- [`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md)
  showed the wrong SD, credible interval and prior for defined
  parameters, and for some rows after them, when the model had equality
  constraints (shared labels or `group.equal`).

- Equality constraints written as `a == b` or `a == <number>` are now
  honoured. Previously they were ignored, along with shared labels and
  `group.equal` in the same model. Constraints INLAvaan cannot fit (such
  as `a == 2*b`, `a > 0`, `effect.coding`, or a loading held equal to a
  variance) now give an error.

- Covariances held equal (by shared labels or `group.equal`) now fit
  correctly. Previously their posterior was biased, or the fit failed.

- [`sampling()`](https://inlavaan.haziqj.ml/reference/sampling.md) and
  [`simulate()`](https://inlavaan.haziqj.ml/reference/simulate.md) now
  work for models with equality constraints, and
  [`simulate()`](https://inlavaan.haziqj.ml/reference/simulate.md) for
  multigroup models.

- Parameter names now match
  [`coef()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md).
  Previously `plot(fit, params = )` could not find multigroup `:=`
  parameters, and labels such as `lag1` were mangled. A `:=` parameter
  that reuses a parameter label, and multigroup two-level models, now
  give an error.

- Data with ordered-factor columns are now fitted as ordinal data, as
  with `ordered =`. Previously the fit failed. `ordered =` naming
  variables outside the model no longer widens the posterior, and a name
  that matches no model variable gives an error.

- `predict(newdata = )` for ordinal models now codes the categories as
  in the fit. Previously factor columns gave an error and 0/1 codes gave
  wrong factor scores.

- Chained modifiers in the model syntax are now all kept. Previously
  only one survived, so `prior("normal(0,1)")*a*x2` lost its prior,
  `0.5*a*x2` was left free and `NA*a*x1` stayed fixed.

- A `prior()` on any of several parameters held equal is now used.
  Previously only a prior on the first of them counted.

- Models where only one variance enters a covariance (for example, with
  the other variance fixed) no longer fail.

- [`predict()`](https://inlavaan.haziqj.ml/reference/predict.md) now
  works for models with observed covariates or observed outcomes,
  including with `conditional.x = TRUE`. Factor scores and fitted values
  for models with latent regressions now match lavaan.

- Two-level models with named levels (`level: within` /
  `level: between`) now fit, and their parameter names follow
  [`coef()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md).

- [`vcov()`](https://inlavaan.haziqj.ml/reference/vcov.md) now matches
  [`coef()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md) in
  length, order and names for models with equality constraints, and
  `lavInspect(fit, "vcov")` works on such fits.

- [`predict()`](https://inlavaan.haziqj.ml/reference/predict.md) no
  longer fails when a variance is zero, for example a residual variance
  fixed to zero, or a latent variable fully determined by such an
  indicator.

- [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) and
  [`waic()`](https://inlavaan.haziqj.ml/reference/waic.md) no longer
  fail on two-level models fitted with `missing = "ML"` that have
  between-level variables, such as cluster-level covariates.

- [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) and
  [`waic()`](https://inlavaan.haziqj.ml/reference/waic.md) now score
  two-level `fixed.x = TRUE` models correctly when they mix covariates
  at both levels with within-only ones.

- [`fit_skew_normal_samp()`](https://inlavaan.haziqj.ml/reference/fit_skew_normal_samp.md),
  and with it the summaries of covariances and defined parameters
  (`:=`), missed the skew of draws with a small SD (below about 0.2).
  Posterior modes are also more accurate for parameters on a small
  scale.

- [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) and
  [`waic()`](https://inlavaan.haziqj.ml/reference/waic.md) on FIML fits
  with `fixed.x` covariates now score the outcomes given the covariates,
  as for complete data. Previously two-level FIML scores included the
  covariates’ density, so they could not be compared with listwise fits
  or across covariate sets.

- [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) and
  [`waic()`](https://inlavaan.haziqj.ml/reference/waic.md) no longer
  fail on FIML fits with singleton or two-row clusters, or with clusters
  or rows that have no observed data. Units with nothing to predict are
  left out, with a message. In two-level `type = "loso"`, rows with no
  within-level data no longer each count the whole cluster.

- `predict(type = "ypred")` for two-level models now adds residual noise
  to observed outcomes, not only to factor indicators.

- [`predict()`](https://inlavaan.haziqj.ml/reference/predict.md) for
  two-level models now draws latent variables and missing values from
  their posterior given all of the cluster’s data, as for single-level
  models. Previously it returned factor scores without their
  uncertainty, and imputed each row without the rest of its cluster.

- With `fixed.x = TRUE` (the default), the marginal likelihood and DIC
  now condition on the covariates. Previously a covariate with no effect
  changed Bayes factors from
  [`compare()`](https://inlavaan.haziqj.ml/reference/compare.md), by a
  lot in two-level models where it varies at both levels.

- [`fitMeasures()`](https://rdrr.io/pkg/lavaan/man/fitMeasures.html)
  overstated the chi-square of models without a mean structure, and with
  it BRMSEA and the other Bayesian fit indices.

- The PPP no longer fails for `conditional.x = TRUE` fits.

- The PPP no longer overstates the fit of models with fixed covariates
  (`fixed.x = TRUE`, the default). Its replicates varied the covariates,
  which the model does not predict.

- [`simulate()`](https://inlavaan.haziqj.ml/reference/simulate.md) and
  `predict(type = "ymis")` now work for `conditional.x = TRUE` fits.
  Previously
  [`simulate()`](https://inlavaan.haziqj.ml/reference/simulate.md)
  rejected every draw and imputation failed.

- [`sampling()`](https://inlavaan.haziqj.ml/reference/sampling.md) for
  `conditional.x = TRUE` fits now draws the covariates too, as for other
  fits. Previously it left out their effects.

- Models with a free covariance above 1 at its starting value, such as
  covariances between covariates under `fixed.x = FALSE`, no longer
  fail.

### Minor improvements and fixes

- Models without a mean structure fit much faster. The gradient of their
  marginalised log-likelihood is now lavaan’s ML gradient for `n - 1`
  observations and the unbiased sample covariance, where INLAvaan used
  to rebuild lavaan’s Jacobian of the implied covariance at every call.
  The posterior is unchanged, and a 256-parameter factor model fits
  about ten times faster. Such a model with sampling weights now gives
  an error when a group’s weights sum to 1 or less, where the
  marginalised likelihood is unbounded.

- `likelihood = "wishart"`, also the default under `mimic = "EQS"` or
  `"LISREL"`, is now ignored with a message. lavaan then divides the
  sample covariance by `n - 1`, but INLAvaan’s likelihood assumes the
  divisor `n`, so such fits overstated the sample covariance by
  `n / (n - 1)`. Without a mean structure, integrating out the saturated
  means already gives the Wishart likelihood.

- Parameter types missing from `dp` take their default priors, and a
  `dp` without names gives an error.

- A Hessian that is not positive definite at the posterior mode gives a
  clear error.

- [`plot()`](https://inlavaan.haziqj.ml/reference/plot.md) explains that
  fixed and derived parameters have no posterior density.

- [`compare()`](https://inlavaan.haziqj.ml/reference/compare.md) warns
  when fits differ in `vb_correction`.

- `predict(newdata = )` warns about ordinal values not seen when
  fitting.

- [`fitted()`](https://inlavaan.haziqj.ml/reference/fitted.md),
  [`residuals()`](https://inlavaan.haziqj.ml/reference/residuals.md),
  the standardised estimates and the R-square of random-slope fits also
  work with lavaan versions after 0.7-3.

## INLAvaan 0.3.2

CRAN release: 2026-10-01

### Deprecations

- The `Sigma` argument of
  [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) is now `Omega`.
  The new name agrees with the notation for the posterior covariance in
  the documentation. You can still use `Sigma`, but you get a
  deprecation warning. If you supply the two names, you get an error.

### Bug fixes

- Single-level fits with `missing = "ml"` gave incorrect posterior
  summaries with the default skew-normal marginals. The loadings and
  variances were far from the FIML estimates, and the scan-endpoint
  check flagged almost all parameters. The cause was a shortcut that
  treats the free intercepts as separate from the covariance parameters.
  This is correct for complete data, but not under FIML. INLAvaan no
  longer uses the shortcut under FIML. These results were already
  correct:

  - The posterior mode and the Laplace covariance.
  - Fits with `marginal_method = "marggaus"`, or with
    `marginal_correction = "hessian"` or `"none"`.
  - Two-level FIML fits.

- The posterior predictive p-value (PPP) was incorrect for data with
  missing values. For example, a correct model with 20% missing cells
  got a PPP of 0.000. The cause was that the PPP used a sample
  covariance that is not correct when values are missing. The PPP now
  uses the saturated (h1) covariance from lavaan:

  - For single-level FIML fits, this is the EM covariance.
  - For two-level fits, these are the within-level and between-level h1
    covariances, with or without missing values.

  Single-level fits with complete data do not change. Two-level fits
  with complete data get slightly different PPP values.

- The Bayesian fit indices had two errors:

  - For two-level models, the saturated log-likelihood was much too low.
    The deviance chi-square became negative, and INLAvaan set it to
    zero. As a result, `BRMSEA` was 0, `BGammaHat` was 1 and `BTLI` was
    more than 1. Two-level fits with `missing = "ml"` gave `NA`.
  - The count of sample moments included the moments of fixed exogenous
    covariates, but lavaan does not count these. As a result, `BRMSEA`
    and `adjBGammaHat` used slightly incorrect degrees of freedom for
    models with an observed predictor and `fixed.x = TRUE`.

  INLAvaan now gets the two values from lavaan. Single-level fits
  without covariates do not change.

- The incremental fit indices `BCFI`, `BTLI` and `BNFI` used an
  incorrect baseline.
  [`compare()`](https://inlavaan.haziqj.ml/reference/compare.md) used
  its first model as the baseline, without a warning. Thus the first
  model got a score against itself, which is always zero, and the other
  models got a score against the first model, not against a null model.
  [`fitMeasures()`](https://rdrr.io/pkg/lavaan/man/fitMeasures.html),
  [`bfit_indices()`](https://inlavaan.haziqj.ml/reference/bfit_indices.md)
  and [`compare()`](https://inlavaan.haziqj.ml/reference/compare.md) now
  fit the independence model automatically, as lavaan does. In this
  model, each observed variable has its variance and intercept, and no
  variables correlate. The fit uses the same data and options as the
  model, and takes less than one second, also for 64 items.
  [`compare()`](https://inlavaan.haziqj.ml/reference/compare.md) fits it
  one time for all models. Other changes:

  - Use `baseline.model` to supply a different baseline, or
    `baseline.model = FALSE` to skip the incremental indices.
  - If `baseline.model` has the same free parameters as the model, you
    get a warning.
  - `BTLI` is now `NA`, not `-Inf`, when the ratio of the baseline is 1.

  The absolute indices (`BRMSEA`, `BGammaHat`, `adjBGammaHat`, `BMc`) do
  not change.

- For two-level models,
  [`sampling()`](https://inlavaan.haziqj.ml/reference/sampling.md) gave
  only the within-level part. All three types now draw from the full
  two-level model:

  - `type = "latent"` now includes the between-level latent variables.
  - `type = "observed"` now includes the between-level part and the
    between-only variables.
  - `type = "implied"` now gives the within-level and between-level
    covariances, not one covariance.

- With `marginal_method = "marggaus"`, the `Mean` and `SD` were
  incorrect for parameters on a transformed scale, such as variances and
  correlations. The `Mean` was the posterior median, and the `SD` came
  from the delta method. INLAvaan now calculates the two values as the
  moments of the transformed Gaussian marginal, with Gauss-Hermite
  quadrature. The quantiles, modes and densities do not change.

- [`predict()`](https://inlavaan.haziqj.ml/reference/predict.md) did not
  draw its parameter sample in the same way as the rest of the package.
  It did not use the NORTA correlation adjustment, and it ignored the
  `samp_copula` setting of the fit. Thus the factor scores and predicted
  values had a different dependence structure from the posterior draws
  of the fit.
  [`predict()`](https://inlavaan.haziqj.ml/reference/predict.md) now
  uses the stored correlation matrix and the `samp_copula` setting of
  the fit.

- [`timing()`](https://inlavaan.haziqj.ml/reference/timing.md) gave a
  total that was too large. It added the lavaan setup time two times,
  because this time is already part of `init`. The segments now do not
  overlap, and their sum agrees with
  [`system.time()`](https://rdrr.io/r/base/system.time.html).
  [`timing()`](https://inlavaan.haziqj.ml/reference/timing.md) no longer
  shows the `start_time` stamp as a duration. The documentation now
  includes the `loo` and `waic` segments.

- [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) removed the
  units without a second-order term from `elpd_loo`, `p_loo` and their
  standard errors. Thus the sum had fewer units, and the model looked
  better than it is.
  [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) now keeps all
  the units:

  - If the log CPO term of a unit does not exist at second order
    (`k_max >= 1`),
    [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) gives all
    estimates at first order, for all units. Thus each estimate uses one
    order only. [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md)
    and
    [`fitmeasures()`](https://inlavaan.haziqj.ml/reference/fitmeasures.md)
    give a warning that names these units.
  - If the `lpd` term of a unit does not exist at second order, the unit
    adds its first-order difference to `p_loo`. `elpd_loo` and `looic`
    do not change. This case is usual in SEM fits and the error is
    small, thus there is no warning. The printed result shows a note,
    and `n_lpd_ok` gives the count.

  This changes `elpd_loo` and `looic` for fits with a unit at
  `k_max >= 1`. Without such a unit, the other data and the prior cannot
  identify some combination of the parameters. Thus, examine such units.

- [`compare()`](https://inlavaan.haziqj.ml/reference/compare.md)
  calculated `se_diff` from per-unit values that did not agree with
  `elpd_diff`. The paired variance did not include the units without a
  second-order term, but the ELPD totals included them. The two values
  now use the same per-unit values.

- `compare(loo = TRUE)` now uses the same Taylor order for all models.
  This is the highest order that all the models can supply. Before, it
  could compare a model at second order with a model at first order.
  Thus part of `elpd_diff` came from the change of order, not from the
  models. The table shows the order.

- `test = "loo"` stored the LOO but not the WAIC, but the documentation
  said that it stores the two. A request for the LOO or the WAIC now
  stores the two (see the `test` entry under New features).

### New features

- New `vb_method` argument to
  [`inlavaan()`](https://inlavaan.haziqj.ml/reference/inlavaan.md),
  [`acfa()`](https://inlavaan.haziqj.ml/reference/acfa.md),
  [`asem()`](https://inlavaan.haziqj.ml/reference/asem.md) and
  [`agrowth()`](https://inlavaan.haziqj.ml/reference/agrowth.md) sets
  the integration rule for the VB mean correction:

  - `"sobol"` (the default) uses the scrambled Sobol rule with `n_qmc`
    nodes, as before.
  - `"gauss_hermite"` uses a deterministic three-point Gauss-Hermite
    rule along each principal axis of the Laplace covariance. This is
    `2m + 1` nodes for `m` free parameters.

  The Gauss-Hermite rule gives the same shift on each run. On the
  benchmark models, it was more accurate than the default 64-node rule.
  It is faster than the default for fewer than approximately 30 free
  parameters, and slower for more. It gives no quadrature error, thus
  `vb_mcse_sigma` is `NA`. This feature is experimental.

- [`diagnostics()`](https://inlavaan.haziqj.ml/reference/diagnostics.md)
  has new values:

  - Global: `vb_shift_max`, the largest VB mean correction in
    posterior-SD units, and `scan_end_mass_max`, the largest
    `scan_end_mass`.
  - For each parameter: `scan_end_mass` (see the next entry), and
    `alpha`, the shape of the fitted skew-normal.

- New diagnostic `scan_end_mass`. It is the probability that the fitted
  skew-normal marginal puts outside the scan window, which is four
  posterior SDs on each side of the mode. INLAvaan fits the marginal
  only inside this window, thus the mass outside it is an extrapolation.
  A large value shows that the credible limits of the parameter are not
  reliable.

  - A Gaussian marginal gives 6.3e-05. Good fits give values from 1e-03
    to 1e-02.
  - The fit gives a warning if a parameter has a value more than 0.05.
    The warning names a maximum of three parameters.
  - The value is `NA` unless `marginal_method = "skewnorm"`.
  - The calculation is closed-form, thus it adds no cost.

- New `samp_norta` argument to
  [`inlavaan()`](https://inlavaan.haziqj.ml/reference/inlavaan.md),
  [`acfa()`](https://inlavaan.haziqj.ml/reference/acfa.md),
  [`asem()`](https://inlavaan.haziqj.ml/reference/asem.md) and
  [`agrowth()`](https://inlavaan.haziqj.ml/reference/agrowth.md) enables
  or disables the NORTA correlation adjustment of the skew-normal
  copula. It is independent of `samp_copula`. The default is `FALSE`,
  because the adjustment does not change the marginals and has a very
  small effect: on the benchmark models, it changed no correlation by
  more than 0.01.
  [`predict()`](https://inlavaan.haziqj.ml/reference/predict.md) uses
  the same setting as the fit.

- The `test` argument of
  [`inlavaan()`](https://inlavaan.haziqj.ml/reference/inlavaan.md),
  [`acfa()`](https://inlavaan.haziqj.ml/reference/acfa.md),
  [`asem()`](https://inlavaan.haziqj.ml/reference/asem.md) and
  [`agrowth()`](https://inlavaan.haziqj.ml/reference/agrowth.md) now
  gives the set of post-estimation values to calculate:

  - The basic values are `"ppp"`, `"dic"`, `"loo"` and `"waic"`.
  - `"standard"` (or `"default"`) is `c("ppp", "dic")`. `"full"` is all
    four. `"none"` is nothing.
  - You can combine values, for example `test = c("standard", "loo")`.
  - An unknown value gives an error. This includes the test names of
    lavaan, for example `"satorra.bentler"`. Before, lavaan ignored
    these values without a warning.

  You can now request the PPP and the DIC separately. For example,
  `test = "dic"` gives the DIC without the PPP.

  **The default no longer calculates the LOO and the WAIC.** Before, the
  default calculated the LOO if its predicted time was less than 10
  seconds. Thus the fit time was difficult to predict. INLAvaan now
  calculates the LOO and the WAIC only on request (`"loo"`, `"waic"` or
  `"full"`). If the model does not support them (PML or ordinal data,
  `conditional.x = TRUE`, multigroup two-level models), you get a
  warning and the fit continues without them.

  To get `elpd_loo` in `fitmeasures(fit)` as before, use `test = "full"`
  or `add_loo(fit)`.
  [`add_loo()`](https://inlavaan.haziqj.ml/reference/loo.md) now stores
  the LOO and the WAIC (before, it stored only the LOO). `loo(fit)` and
  `waic(fit)` still calculate on request.

- `cores > 1` now works in all front ends. Before, the parallel stages
  of [`inlavaan()`](https://inlavaan.haziqj.ml/reference/inlavaan.md)
  and [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) used
  `mclapply()` to fork worker processes. Forks are not available on
  Windows. They are also not safe in threaded IDE sessions, such as
  RStudio and Positron, where the child processes can stop without a
  message. INLAvaan now uses a PSOCK cluster (separate R processes) when
  forks are not safe.

- New `cov_as_cor` argument to
  [`inlavaan()`](https://inlavaan.haziqj.ml/reference/inlavaan.md).
  INLAvaan always estimates the residual and latent covariances
  (`theta_cov`, `psi_cov`) on the correlation scale. By default, it then
  reports them on the covariance scale from a posterior sample, as
  lavaan and blavaan do. With `cov_as_cor = TRUE`, INLAvaan reports the
  correlation-scale marginals directly, as `theta_cor` and `psi_cor`.
  Use this option to compare the marginals with a reference on the
  correlation scale. The estimation does not change.

- [`waic()`](https://inlavaan.haziqj.ml/reference/waic.md) is now
  deterministic. It calculates the two WAIC terms in closed form from
  the Laplace summary, with the same per-unit Taylor values as
  [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md). It no longer
  uses posterior draws. **This changes the estimand**, thus `p_waic` and
  `waic` change for all existing fits. The change is largest at small
  `N`. Other changes:

  - The results are exactly reproducible, and do not depend on a seed.
  - The `nsamp` argument is removed. If you supply it, you get a
    warning.
  - The new `second_order` argument works as in
    [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md). At first
    order, the WAIC and the LOO are identical.
  - The `p_waic > 0.4` rule is removed. It was an empirical threshold
    for the variation of the old estimator, with no theory to support
    it.
  - The second-order WAIC exists only if the `lpd` term exists for all
    units (`k_min > -1`). If not,
    [`waic()`](https://inlavaan.haziqj.ml/reference/waic.md) gives all
    estimates at first order, with a warning.
  - At fit time, the WAIC comes from the same calculation as the LOO, at
    no extra cost.
  - The `per_unit` table of
    [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) has two new
    columns: `k_ssq`, which is part of the WAIC penalty, and `k_min`,
    the existence check for the `lpd` term.

- [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) now gives two
  curvature diagnostics for each unit, `k_max` and `k_sum`. It
  calculates them in closed form from the Laplace summary, not from
  posterior draws. `k_max` is the fraction of the posterior precision
  that the unit has along its worst direction. The second-order term of
  the unit exists only if `k_max < 1`. `k_sum` is the total leverage of
  the unit. [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md)
  applies no threshold to these values.

### Minor improvements and fixes

- [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) no longer uses
  the name “effective number of parameters” for two different values:

  - `p_loo` has the same definition as in the **loo** package. It stays
    in the `estimates` table.
  - The sum of the per-unit `k_sum` is now `pd_trace`, the trace form of
    the DIC `pD`.

  The printed result also shows a new curvature check. It compares the
  total gap between the first-order and second-order estimates
  (`elpd_gap`) with half of `pD`. A large excess shows that the
  second-order expansion is not stable. The documentation now also tells
  you to use `second_order = FALSE` only for diagnostics or to decrease
  cost. A first-order score is too high by approximately half of `pD`,
  thus it cannot compare models of different sizes.

- [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) and
  [`waic()`](https://inlavaan.haziqj.ml/reference/waic.md) results now
  print under a `cli` rule that shows the number of units, the number of
  groups and the Taylor order. This rule replaces the “Computed from …”
  line. The notes now fit the width of the console.
  [`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md)
  on these results is the same as
  [`print()`](https://rdrr.io/r/base/print.html).

- INLAvaan now requires lavaan \>= 0.7-2. Thus the compatibility layer
  for older lavaan versions is removed. The warning about the two-level
  FIML gradient for cases with all within-level values missing is also
  removed, because lavaan \>= 0.7-1.2707 corrects this problem.

- The default `"nlminb"` optimiser now uses `iter.max = 1000` and
  `eval.max = 2000`. The
  [`nlminb()`](https://rdrr.io/r/stats/nlminb.html) defaults (150
  and 200) were too small for some complex models. When the optimiser
  reached these limits, only
  [`diagnostics()`](https://inlavaan.haziqj.ml/reference/diagnostics.md)
  or a fit-time warning showed it. Values that you supply in `control`
  still have priority.

## INLAvaan 0.3.1

CRAN release: 2026-07-21

### Bug fixes

- The [`timing()`](https://inlavaan.haziqj.ml/reference/timing.md)
  function did not return the correct total time due to a breaking name
  change in lavaan.
- Fixed CRAN errors and notes on certain linux builds relating to .Rd
  usage and  
  convergence checks.

## INLAvaan 0.3.0

CRAN release: 2026-07-11

### New features

- [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) computes
  leave-one-out cross-validation from a single fit without refitting nor
  sampling, via a Taylor approximation of the case-deletion posterior:
  per-subject (LOSO) for single-level models, per-cluster (LOCO) for
  two-level models. Reports first- and second-order estimates and
  pointwise contributions, with opt-in parallelism (`cores`) and
  `theta`/`Sigma` overrides for scoring conditioned posterior summaries
  in user-built model-search workflows.
- [`waic()`](https://inlavaan.haziqj.ml/reference/waic.md) computes the
  widely applicable information criterion from posterior draws, with
  pointwise contributions and reliability warnings.
- Both criteria score fits with exogenous covariates on the likelihood
  they were fitted with: jointly with the covariates (`fixed.x = FALSE`)
  or conditionally on them (`fixed.x = TRUE`, the lavaan default; exact,
  no additional approximation), for any covariate placement, including
  cluster-level and within-level covariates in two-level models. The two
  flavours are never comparable, as conditional comparisons may differ
  in their covariate sets, which enables covariate selection.
- [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) and
  [`waic()`](https://inlavaan.haziqj.ml/reference/waic.md) support
  multigroup models. Groups are independent, so each unit is scored
  against its own group’s implied moments, under either mean treatment
  and either covariate flavour, with cross-group equality constraints
  (`group.equal`) flowing through automatically. Units are identified by
  case number and carry a `group` column, so results keep their identity
  across fits that stack groups differently. Multigroup two-level models
  are not supported yet.
- [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) and
  [`waic()`](https://inlavaan.haziqj.ml/reference/waic.md) support fits
  estimated by full-information maximum likelihood (`missing = "ml"`).
  Single-level units are scored on the entries they actually have – the
  observed-data predictive `log p(y_i,obs | D_-i)` – with casewise
  kernels evaluated per missing pattern, so a unit with fewer observed
  entries self-weights in the elpd. Two-level fits are scored per
  cluster (LOCO), each cluster on its observed-data marginal likelihood
  via lavaan’s raw-data cluster kernels (no per-cluster sufficient
  statistics, since LOCO deletes whole clusters). This shares the
  missing-at-random assumption of the FIML fit itself. Multigroup
  two-level models remain unsupported under missingness.
- On two-level models
  [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) and
  [`waic()`](https://inlavaan.haziqj.ml/reference/waic.md) gain
  `type = "loso"`, scoring the *conditional* predictive
  (leave-one-unit-out: a new observation within an observed cluster)
  instead of the default *marginal* predictive (`type = "loco"`,
  leave-one-cluster-out: a new cluster). These are the two estimands of
  Merkle, Furr & Rabe-Hesketh (2019); they answer different questions
  and are easily conflated, so the marginal is the default and the
  conditional warns.
  [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) uses the Taylor
  expansion and [`waic()`](https://inlavaan.haziqj.ml/reference/waic.md)
  the posterior draws, computing the same estimand two ways; both work
  with and without missing data.
  ([`waic()`](https://inlavaan.haziqj.ml/reference/waic.md) previously
  had no `type`.)
- [`fitmeasures()`](https://inlavaan.haziqj.ml/reference/fitmeasures.md)
  gains `elpd_loo`, `se_loo`, `p_loo`, `looic` and `elpd_waic`,
  `se_waic`, `p_waic`, `waic`: included in `"all"` when stored with the
  fit, computed on demand when requested by name.
- [`compare()`](https://inlavaan.haziqj.ml/reference/compare.md) gains
  `loo = TRUE`. Models sorted by descending ELPD, with `p_loo` and ELPD
  differences with paired standard errors (mixed-flavour comparisons are
  refused). Pairing matches units by id rather than row order, so a
  pooled fit can be compared against a multigroup fit of the same data,
  and the measurement-invariance ladder (configural, metric, scalar) is
  compared on a proper predictive scale.
- Both criteria can be computed at fit time and stored with the fit. The
  default `test = "standard"` does so automatically for supported models
  with a mean structure. The WAIC reuses the fit’s own posterior draws
  (when `nsamp >= 100`), and the LOO runs when its predicted serial cost
  is within a 10-second budget. `test = "loo"` forces the LOO regardless
  of the budget, `test = "none"` skips everything, and
  `fit <- add_loo(fit)` stores it post hoc. Stored results are reused by
  [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md),
  [`waic()`](https://inlavaan.haziqj.ml/reference/waic.md),
  [`fitmeasures()`](https://inlavaan.haziqj.ml/reference/fitmeasures.md),
  and [`compare()`](https://inlavaan.haziqj.ml/reference/compare.md).
- [`fitted()`](https://inlavaan.haziqj.ml/reference/fitted.md) (and
  [`fitted.values()`](https://rdrr.io/r/stats/fitted.values.html))
  return the model-implied moments of an `INLAvaan` fit, evaluated at
  the posterior means, matching the lavaan and blavaan output structure.
  `type = "ov"` gives casewise predicted values.
- [`predict()`](https://inlavaan.haziqj.ml/reference/predict.md) gains a
  `summary` argument; `summary = TRUE` collapses the posterior draws and
  returns point estimates directly, equivalent to
  `summary(predict(...))` in one call. Default `FALSE`, so existing code
  is unaffected.
- [`residuals()`](https://inlavaan.haziqj.ml/reference/residuals.md)
  (and [`resid()`](https://rdrr.io/r/stats/residuals.html)) return the
  observed-minus-fitted moments of an `INLAvaan` fit, matching the
  lavaan and blavaan output structure and supporting all lavaan residual
  `type`s (`raw`, `cor`, `cor.bentler`, `normalized`, `standardized`)
  plus `type = "casewise"`.
- [`anova()`](https://inlavaan.haziqj.ml/reference/compare.md) on an
  `INLAvaan` fit now errors, pointing to
  [`compare()`](https://inlavaan.haziqj.ml/reference/compare.md). Unlike
  [`fitted()`](https://inlavaan.haziqj.ml/reference/fitted.md)/[`residuals()`](https://inlavaan.haziqj.ml/reference/residuals.md)/[`predict()`](https://inlavaan.haziqj.ml/reference/predict.md),
  this is a deliberate departure from blavaan (which silently inherits
  lavaan’s frequentist likelihood-ratio test): there is no direct
  Bayesian analogue of that test, and
  [`compare()`](https://inlavaan.haziqj.ml/reference/compare.md) already
  provides the appropriate tools (Bayes factors, DIC/pD, LOO/WAIC).
- [`logLik()`](https://inlavaan.haziqj.ml/reference/logLik.md) returns
  the Laplace-approximated marginal log-likelihood (log evidence) by
  default, printed with a note that it is not comparable to a classical
  log-likelihood; `type = "plugin"` instead returns the classical
  log-likelihood at the posterior mean, with `df`/`nobs` attributes so
  it supports
  [`AIC()`](https://rdrr.io/r/stats/AIC.html)/[`BIC()`](https://rdrr.io/r/stats/AIC.html)
  at the point estimate.
- [`deviance()`](https://inlavaan.haziqj.ml/reference/deviance.md) is
  new for `INLAvaan` fits (lavaan has no
  [`deviance()`](https://inlavaan.haziqj.ml/reference/deviance.md) at
  all). Follows the BUGS/JAGS/Stan convention: `type = "mean"` (default)
  returns the posterior mean deviance with `pD`/`DIC` attached as
  attributes; `type = "plugin"` returns the deviance at the posterior
  mean (matching `-2 * logLik(type = "plugin")`). Both require
  `test != "none"`.
- [`AIC()`](https://rdrr.io/r/stats/AIC.html)/[`BIC()`](https://rdrr.io/r/stats/AIC.html)
  on an `INLAvaan` fit now error, documented alongside
  [`logLik()`](https://inlavaan.haziqj.ml/reference/logLik.md). Both are
  large-sample asymptotic approximations to quantities INLAvaan already
  computes directly – `AIC` approximates predictive accuracy
  ([`loo()`](https://inlavaan.haziqj.ml/reference/loo.md)/[`waic()`](https://inlavaan.haziqj.ml/reference/waic.md)),
  `BIC` approximates -2 \* log(marginal likelihood)
  ([`logLik()`](https://inlavaan.haziqj.ml/reference/logLik.md)) – so
  reporting them at the posterior mean would be a cruder proxy for
  numbers already available. The point estimate remains available for
  reporting-convention purposes via
  `AIC(logLik(object, type = "plugin"))` / `BIC(...)`.
- Fits now self-check their diagnostics:
  [`inlavaan()`](https://inlavaan.haziqj.ml/reference/inlavaan.md) warns
  once, at the end of the fit, if the optimiser did not converge, the
  gradient at the reported mode is materially non-zero (Newton step \>
  0.1 posterior SD), a skew-normal marginal fits poorly (NMAD \> 0.1),
  the VB correction shifted a posterior mean by more than 1 posterior
  SD, or the Hessian is near-singular – naming the offending parameters.
  A healthy fit stays silent; suppress via the
  `inlavaan_diagnostics_warning` condition class.
  [`diagnostics()`](https://inlavaan.haziqj.ml/reference/diagnostics.md)
  gains the scale-free `mode_shift_max` (global) and `mode_shift_sigma`
  (per-parameter) measures backing the gradient check.
  ([\#18](https://github.com/haziqj/INLAvaan/issues/18))

### Minor improvements and fixes

- Saturated-means fast path: when the mean structure is saturated (all
  intercepts free and unconstrained with normal priors, no nonzero
  latent means), the posterior is exactly block-diagonal between the
  intercepts and the covariance parameters at the mode. The Hessian
  intercept block is now computed analytically with an exact zero cross
  block (finite differences run over the covariance columns only), and
  the skew-normal marginal scans skip the intercept axes, emitting their
  exact Gaussian marginals directly. About 25% faster on typical CFA/SEM
  fits, with results identical to within finite-difference noise.
- Improved messaging for
  [`inlavaan()`](https://inlavaan.haziqj.ml/reference/inlavaan.md) fit
  calls.

### Bug fixes

- [`standardisedsolution()`](https://inlavaan.haziqj.ml/reference/standardisedsolution.md)
  and `summary(standardized = TRUE)` no longer silently drop their
  arguments under lavaan \>= 0.7-1, which renamed several exported
  arguments (e.g. `cov.std` to `cov_std`, `GLIST` to `glist`). INLAvaan
  now resolves the spelling the installed lavaan expects once per
  session at load, working across lavaan versions.
- Two-level FIML
  [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md)/[`waic()`](https://inlavaan.haziqj.ml/reference/waic.md)
  scores are now correct for clusters containing a case fully missing on
  the within-level variables. lavaan retains such cases but its analytic
  gradient kernel mishandles the zero-observed pattern; INLAvaan drops
  these rows before the cluster kernels (exact for the marginal
  likelihood). Two-level FIML fitting also inherits the upstream
  gradient issue (fixed in lavaan PR
  [\#581](https://github.com/haziqj/INLAvaan/issues/581)), so
  [`inlavaan()`](https://inlavaan.haziqj.ml/reference/inlavaan.md) warns
  when such cases are present on lavaan versions before the fix.
- Models fitted with `meanstructure = FALSE` now use a proper Bayesian
  likelihood. See “Mean structures” vignette for details, including when
  model comparisons across the two mean treatments are meaningful.
  - The saturated means are given flat priors and marginalised
    analytically (closed form), replacing lavaan’s profiled likelihood,
    which is not a valid Bayesian object.
  - Posterior modes recalibrate by the factor n/(n-1) on the covariance
    side.
  - [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) and
    [`waic()`](https://inlavaan.haziqj.ml/reference/waic.md) score such
    fits on the exact exchangeable case-deletion conditionals. The
    previous zero-mean fallback and its warning are gone, and absolute
    ELPD values are meaningful and comparable with
    `meanstructure = TRUE` fits.
  - Posterior predictive draws include the saturated means and their
    mean-uncertainty.
  - Requesting `meanstructure = FALSE` for a two-level model now warns
    and fits with `meanstructure = TRUE` (the mean structure is required
    there).
  - The conditional (`fixed.x = TRUE`) flavour — the default for SEM
    with exogenous covariates — is fully supported: the mean
    marginalisation factorises blockwise, so each unit is scored by the
    difference of two exchangeable conditionals, with the
    frozen-covariate term entering as an exact constant.
- [`predict()`](https://inlavaan.haziqj.ml/reference/predict.md) now
  centres the conditioning data on the model-implied means (or the
  saturated sample means when the model has no mean structure) when
  drawing factor scores and predicted observed variables. Previously the
  kernels conditioned on raw data, offsetting every factor score by a
  constant that grows with the variable means.
- [`sampling()`](https://inlavaan.haziqj.ml/reference/sampling.md) and
  [`simulate()`](https://inlavaan.haziqj.ml/reference/simulate.md) draws
  of observed variables from models without a mean structure now include
  the saturated (sample) means, so posterior predictive replicates live
  on the data scale instead of being centred at zero.
- [`sampling()`](https://inlavaan.haziqj.ml/reference/sampling.md) and
  [`simulate()`](https://inlavaan.haziqj.ml/reference/simulate.md) no
  longer error for models with a single latent variable, and their
  saturated-mean recovery is now robust to missing data (replicate
  columns were previously `NA` under `missing = "pairwise"`).
- The PPP’s observed discrepancy now uses the unbiased (divisor n-1)
  sample covariance, matching the scale of the Wishart-replicated
  covariances it is compared against; previously the divisor-n form made
  the PPP very slightly optimistic (an O(1/n) effect, all models).
- [`coef()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md)
  (and the merged parameter table, fitted values, and implied moments)
  now reports covariance parameters on the covariance scale. Previously
  these slots carried the posterior-mean *correlation*, while
  [`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md)
  showed the correct sample-based covariance; the discrepancy is visible
  whenever the relevant standard deviations are far from 1.

## INLAvaan 0.2.5

CRAN release: 2026-06-11

### Minor improvements and fixes

- INLAvaan now works with both the current lavaan 0.6 series and the
  upcoming lavaan 0.7, which renames many of its internal functions. The
  lavaan internals INLAvaan relies on are now resolved when the package
  loads, under whichever naming scheme is available. lavaan (\>= 0.6-19)
  is now declared explicitly, and the package is checked against the
  oldest supported, current CRAN, and development versions of lavaan on
  CI.
- Fixed the trapezoid rule used by `compare_mcmc()` for density
  normalisation, overlap, and KL divergence computations.
- `compare_mcmc()` and
  [`diagnostics()`](https://inlavaan.haziqj.ml/reference/diagnostics.md)
  are now robust to `NA` values in density and diagnostic computations.
- The `dp` argument of
  [`inlavaan()`](https://inlavaan.haziqj.ml/reference/inlavaan.md) and
  friends is now documented in terms of
  [`priors_for()`](https://inlavaan.haziqj.ml/reference/priors_for.md).

## INLAvaan 0.2.4

CRAN release: 2026-04-03

### New features

- [`bfit_indices()`](https://inlavaan.haziqj.ml/reference/bfit_indices.md)
  computes per-sample Bayesian fit index vectors (BRMSEA, BCFI, BTLI,
  BNFI), with
  [`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md)
  and [`print()`](https://rdrr.io/r/base/print.html) methods. Summary
  statistics are also available via
  [`fitmeasures()`](https://inlavaan.haziqj.ml/reference/fitmeasures.md).
- [`compare()`](https://inlavaan.haziqj.ml/reference/compare.md)
  compares two or more fitted models side by side, reporting marginal
  log-likelihood, Bayes factors, and DIC, with optional fit measures
  from
  [`fitmeasures()`](https://inlavaan.haziqj.ml/reference/fitmeasures.md).
- [`diagnostics()`](https://inlavaan.haziqj.ml/reference/diagnostics.md)
  computes global and per-parameter convergence and
  approximation-quality diagnostics for fitted models.
- [`get_inlavaan_internal()`](https://inlavaan.haziqj.ml/reference/get_inlavaan_internal.md)
  is now exported and documented, providing access to the internal list
  stored in a fitted `INLAvaan` object.
- [`predict()`](https://inlavaan.haziqj.ml/reference/predict.md)
  generates predictions for observed data and missing data imputation,
  respecting multilevel structure if present.
- [`sampling()`](https://inlavaan.haziqj.ml/reference/sampling.md) draws
  from the posterior (or prior) SEM generative model, returning
  parameter vectors, latent variables, or observed variables.
- [`simulate()`](https://inlavaan.haziqj.ml/reference/simulate.md)
  generates complete replicate datasets from a fitted model, useful for
  simulation-based calibration and posterior predictive checks.
- [`timing()`](https://inlavaan.haziqj.ml/reference/timing.md) extracts
  wall-clock timings for individual computation stages of a fitted
  model.

### Minor improvements and fixes

- Cholesky factorisation of the precision matrix replaces raw
  [`solve()`](https://rdrr.io/r/base/solve.html) for covariance and
  log-determinant calculations.
- Copula sampling with NORTA (NORmal To Anything) correlation adjustment
  is now the default (`samp_copula = TRUE`), ensuring posterior samples
  have correct skew-normal marginals and correct Pearson correlations.
- Pre-computed Owen-scrambled Sobol sequences are used by default, with
  fallback to `{qrng}` for larger sequences. QMC sample size now scales
  with model dimension.
- Skew-normal fitting now runs in parallel automatically when the number
  of marginals exceeds 120, using all available cores.
- Small optimisations to the skew-normal volume correction.
- [`acfa()`](https://inlavaan.haziqj.ml/reference/acfa.md),
  [`asem()`](https://inlavaan.haziqj.ml/reference/asem.md), and
  [`agrowth()`](https://inlavaan.haziqj.ml/reference/agrowth.md) gain a
  `vb_correction` argument.
- [ggplot2](https://ggplot2.tidyverse.org) is now optional; plots fall
  back to base R graphics when it is not installed.
- [`inlavaan()`](https://inlavaan.haziqj.ml/reference/inlavaan.md) gains
  an `sn_fit_ngrid` argument to control the number of grid points per
  dimension when fitting skew-normal marginals (default 21).
- [`inlavaan()`](https://inlavaan.haziqj.ml/reference/inlavaan.md) now
  supports `sn_fit_sample = TRUE` for defined parameters, fitting a
  skew-normal approximation to their posterior marginals based on drawn
  samples.
- [`plot()`](https://inlavaan.haziqj.ml/reference/plot.md) method gains
  improved visualisation options.
- [`priors_for()`](https://inlavaan.haziqj.ml/reference/priors_for.md)
  now supports the `[prec]` scale qualifier for variance parameters
  (`theta`, `psi`), placing the prior on the precision scale with
  automatic Jacobian adjustment.
- [`sampling()`](https://inlavaan.haziqj.ml/reference/sampling.md) and
  [`simulate()`](https://inlavaan.haziqj.ml/reference/simulate.md) gain
  a `silent` argument to suppress informational messages.
- [`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md)
  now includes 25th and 75th percentile columns.
- [`vcov()`](https://inlavaan.haziqj.ml/reference/vcov.md) now returns
  the covariance matrix of the lavaan-side parameters and supports a
  `type` argument for choosing between sample and Laplace covariance.

### Bug fixes

- `marginal_correction = "shortcut"` no longer produces incorrect volume
  corrections.
- [`qsnorm_fast()`](https://inlavaan.haziqj.ml/reference/qsnorm_fast.md)
  no longer incorrectly handles sign symmetries.

## INLAvaan 0.2.3

CRAN release: 2026-01-28

- Improved axis scanning, skewness correction, and VB mean correction
  routine.
- Bug fixes for CRAN.
- Updated README example.

## INLAvaan 0.2.2

CRAN release: 2026-01-27

- Under the hood, use lavaan’s MVN log-likelihood function to compute
  single- and multi-level log-likelihoods.
- Added support for multi-level SEM models.
- Added support for binary data using PML estimator from lavaan. NOTE:
  Ordinal is possible in theory, but the package still lacks proper
  prior support for the thresholds.
- Added support for `missing = "ML"` to handle FIML for missing data.

## INLAvaan 0.2.1

- Support for lavaan 0.6-21.
- Implemented variational Bayes mean correction for posterior marginals.
- Defined parameters are now available, e.g. mediation analysis.
- Prepare for CRAN release.

## INLAvaan 0.2

- INLAvaan has been rewritten from the ground up specifically for SEM
  models. The new version does not call R-INLA directly, but instead
  uses the core approximation ideas to fit SEM models more efficiently.
- Features are restricted to **normal likelihoods only** and continuous
  observations for now.
- Support for most models that lavaan/blavaan can fit, including CFA,
  SEM, and growth curve models.
- Support for multigroup analysis.
- Added PPP and DIC model fit indices.
- Added prior specification for all model parameters.
- Added support for fixed values and parameter constraints.
- Initial CRAN submission.

## INLAvaan 0.1

- Used `rgeneric` functionality of R-INLA to implement a basic SEM
  framework.
