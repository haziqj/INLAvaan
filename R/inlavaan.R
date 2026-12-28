#' Fit an Approximate Bayesian Latent Variable Model
#'
#' This function fits a Bayesian latent variable model by approximating the
#' posterior distributions of the model parameters: it finds the posterior
#' mode, takes the Laplace approximation there, corrects its mean by
#' variational Bayes, and fits a skew-normal or a Gaussian marginal to each
#' parameter. It leverages the lavaan package for model specification and
#' estimation.
#'
#' @inheritParams lavaan::lavaan
#' @inheritParams lavaan::simulateData
#' @inheritParams blavaan::blavaan
#' @param data An optional data frame containing the observed variables used
#'   in the model. The variables must be continuous, or the items of a factor
#'   model must all be binary (see the section "Ordinal and binary data" of
#'   [inlavaan()]).
#' @param model.type The lavaan entry point used to fit `model`: `"cfa"`,
#'   `"sem"`, or `"growth"` (matching lavaan's model-specific wrapper
#'   functions), or `"lavaan"` for the general-purpose interface. Other
#'   values give an error. Set automatically by [acfa()], [asem()], and
#'   [agrowth()]; documented
#'   explicitly here because lavaan >= 0.7-1 renamed the corresponding
#'   `simulateData()` argument to `model_type`, so it can no longer be
#'   inherited from there.
#'
#' @param latent_centring Logical. With a two-level `panel` model and
#'   `y[t-1]`, use `TRUE` to centre each outcome and its lag on its own
#'   latent person mean. The default `FALSE` uses the observed lags as is.
#'   See the section on lagged predictors in [inlavaan()].
#' @param dp Default prior distributions for the different types of model
#'   parameters; a named character vector as returned by [priors_for()]. Types
#'   left out take their default priors. A name that is not a type, such as a
#'   misspelt one, gives a warning. `dp = blavaan::dpriors()` works too.
#' @param test Character vector naming the post-estimation quantities to
#'   compute and store with the fit. The atoms are `"ppp"` (posterior
#'   predictive p-value), `"dic"` (deviance information criterion and its
#'   `pD`), `"loo"` (leave-one-out cross-validation, see [loo()]) and
#'   `"waic"` (see [waic()]). Three aliases stand for sets of atoms:
#'   `"standard"` (the default) and its synonym `"default"` give
#'   `c("ppp", "dic")`; `"full"` gives all four; `"none"` gives nothing.
#'   Aliases and atoms may be mixed and are unioned, so
#'   `test = c("standard", "loo")` adds the LOO to the default set. The LOO
#'   and the WAIC come from one Taylor pass, so asking for either stores
#'   both. They run only when asked for, with no time budget. On a model
#'   the casewise machinery does not support (a fit with sampling weights, or
#'   a two-level fit with composites) they are skipped with a warning and the
#'   rest of the fit proceeds. For a two-level model the PPP follows blavaan:
#'   each of `ppp_nsamp` posterior draws generates replicate data, which are
#'   scored against the saturated model (see `ppp_method`). The two-level PPP
#'   is experimental.
#'   The fit records what was requested and what was computed
#'   (`get_inlavaan_internal(fit, "test")`);
#'   [summary()], [fitmeasures()], [deviance()], [logLik()] and [timing()]
#'   report only what was computed. [add_loo()] stores the LOO and WAIC
#'   post hoc. [loo()] and [waic()] compute on demand. For random slopes
#'   or lagged panel predictors, `"ppp"` is dropped, with a warning when it
#'   was asked for explicitly and a message otherwise.
#'   `"dic"`, `"loo"` and `"waic"` are unaffected.
#' @param vb_correction The variational Bayes (VB) correction of the posterior
#'   mean of the Laplace approximation. `"onestep"` (default) takes one step
#'   from the mode and checks it. Where the check fails, the posterior is far
#'   from Gaussian along the step: the fit then solves the VB equation instead,
#'   and warns (see [diagnostics()]). `"full"` iterates the correction to its
#'   fixed point, and `"none"` leaves it out. The correction moves the marginal
#'   log-likelihood, the point at which the DIC is computed, the centre of the
#'   LOO and the WAIC, and the Gaussian marginals of
#'   `marginal_method = "gaussian"` and their draws. It does not move the
#'   skew-normal marginals or their draws, which are scanned from the mode.
#'   The intercepts of a saturated mean structure are the exception: a
#'   single-level model of one group with complete data and
#'   `meanstructure = TRUE`, in which every observed variable has a free
#'   intercept of its own with a normal prior, and which has no free latent
#'   mean, no observed variable in a regression, no equality constraint and
#'   no composite. They are not scanned (their `nmad` in [diagnostics()] is
#'   `NA`, which is the way to tell): with either `marginal_method` their
#'   marginals are Gaussian and centred at the VB mean. So the correction
#'   also moves these marginals, their draws and what is computed from them.
#' @param n_qmc `r badge_deprecated()` Has no effect. The VB correction now
#'   takes a deterministic step, with no quasi-Monte Carlo nodes.
#' @param vb_method `r badge_deprecated()` Has no effect. The VB correction now
#'   has one rule, and `vb_correction = "full"` iterates it.
#' @param marginal_method How the marginal posterior of each parameter is
#'   approximated. `"skewnorm"` (default) fits a skew-normal distribution to a
#'   scan of the log-posterior along the parameter (see `marginal_scan`).
#'   `"gaussian"` takes the Gaussian marginal of the Laplace approximation,
#'   centred at the VB mean, which is faster. `r badge_deprecated()` The old
#'   values warn: `"marggaus"` is the old name of `"gaussian"`, and
#'   `"asymgaus"` now runs `"skewnorm"`. `"sampling"` is kept for a sampler
#'   that is under development, and gives an error.
#' @param marginal_correction `r badge_deprecated()` Use `marginal_scan`.
#'   `"none"` and `FALSE` are `marginal_scan = "plain"`, which gives the same
#'   fit. `"shortcut"`, `"shortcut_fd"` and `"hessian"` run
#'   `marginal_scan = "linear"`.
#' @param nsamp The number of samples to draw for all sampling-based approaches
#'   (including posterior sampling for model fit indices). A fit that
#'   summarises some parameters from the draws needs at least 2: the free
#'   covariances, the `:=` and `~*~` parameters, and the correlations of the
#'   xcpc map that are not exact (see `cor_marginals` in
#'   [inlavaan_control()]). The intercepts that the
#'   fit centres have a draw of their own (see `centring` in
#'   [inlavaan_control()]).
#' @param samp_copula `r badge_deprecated()` Has no effect. The draws always
#'   couple the fitted marginals by a Gaussian copula. With
#'   `marginal_method = "gaussian"` they are the draws of the Laplace
#'   approximation.
#' @param samp_norta `r badge_deprecated()` Has no effect. The draws no longer
#'   adjust the correlations of the copula.
#' @param cov_as_cor Logical. Residual and latent-disturbance covariance
#'   parameters (`~~` between two observed or two latent variables) are
#'   always estimated on the correlation scale internally (an `atanh` link,
#'   the same as for `std.ov`/`std.lv`-standardised parameters); by default
#'   their reported marginal is then re-derived on the covariance scale
#'   \eqn{\sigma_i \sigma_j \rho} from a posterior sample (see
#'   `nsamp`), because that is the scale lavaan/blavaan report by
#'   default. When `TRUE`, that re-derivation is skipped and each such
#'   parameter's own directly profiled correlation-scale marginal
#'   \eqn{\rho \in (-1, 1)} is reported instead -- useful for comparing the
#'   profiling machinery (skew-normal fit, VB, ...) against a
#'   correlation-scale reference without the sampling/copula step in
#'   between. Model estimation is identical either way; only what is
#'   reported for these parameters changes. The returned parameter table keeps
#'   their covariance classes, so [loo()] and [waic()] after the fit score the
#'   same model, and the setting is stored as
#'   `get_inlavaan_internal(fit)$cov_as_cor`. The point estimates of these
#'   parameters are correlations, so methods that use the point estimates as
#'   model parameters (such as [fitted()] and [residuals()]) are not
#'   meaningful when `TRUE`. Not the same as lavaan's
#'   `std.ov`/`std.lv`, which re-parameterises the whole model on a
#'   standardised scale. Defaults to `FALSE`.
#' @param sn_fit_ngrid `r badge_deprecated()` Use
#'   `control = inlavaan_control(n_grid = )`, which gives the same fit.
#' @param sn_fit_logthresh `r badge_deprecated()` Use
#'   `control = inlavaan_control(log_threshold = )`, which gives the same fit.
#' @param sn_fit_temp `r badge_deprecated()` Has no effect. The skew-normal
#'   marginals are fitted with temperature 1.
#' @param sn_fit_sample Logical. When `TRUE` (default), a parametric skew-normal
#'   is fitted to the posterior samples for covariance and defined parameters.
#'   When `FALSE`, these are summarised using kernel density estimation instead.
#' @param control A list of tuning settings, made by [inlavaan_control()], or a
#'   plain list with some of its names: the limits of the search for the
#'   posterior mode, of the VB correction and of the skew-normal scans, and
#'   the settings `hessian`, `debug`, `add_priors`, `centring`, `cor_map`,
#'   `cor_order`, `cor_marginals`, and for binary items `loading_map` and
#'   `threshold_prior`. The defaults suit most fits. An unknown name gives an
#'   error. The controls of [stats::nlminb()] that `control` took up to INLAvaan
#'   0.3.5, such as `iter.max`, still work, with a deprecation warning. See
#'   [inlavaan_control()].
#' @param verbose Logical. With `FALSE` (default) the fit prints one line per
#'   stage. With `TRUE` it also prints the details of each stage of the fit on
#'   the internal scale: the start, the mode search, the VB correction and the
#'   marginals, with their checks. Use `silent = TRUE` to print nothing.
#' @param debug `r badge_deprecated()` Use
#'   `control = inlavaan_control(debug = TRUE)`, which gives the same fit.
#' @param add_priors `r badge_deprecated()` Use
#'   `control = inlavaan_control(add_priors = FALSE)`, which gives the same
#'   fit.
#' @param optim_method `r badge_deprecated()` Has no effect. The posterior mode
#'   is always found by [stats::nlminb()].
#' @param numerical_grad `r badge_deprecated()` Has no effect. The fit always
#'   uses the analytic gradient.
#' @param hessian_method `r badge_deprecated()` Use
#'   `control = inlavaan_control(hessian = )`, which gives the same fit.
#' @param start Optional numeric vector of starting values for the optimiser,
#'   given as a full vector of free parameters in the internal (unconstrained)
#'   parameterisation. Mainly for internal use by [update()], which warm-starts
#'   mode-finding from a previous fit's posterior mode when the free
#'   parameters keep their names; supplying a hand-built vector requires
#'   knowledge of the internal parameter ordering. Its length must equal the
#'   number of free parameters or an error is raised. An intercept that the fit
#'   centres (see `centring` in [inlavaan_control()]) takes its start in its
#'   centred coordinate.
#' @param cores A positive whole number or `NULL`. The number of cores. Other
#'   values, such as `0`, `2.5` or `NA`, give an error. With `NULL` (default),
#'   the scans of the skew-normal marginals follow `future::plan()`, which is
#'   serial unless a plan is set, and the LOO and the WAIC asked for in `test`
#'   run serially. With `cores > 1`, the scans run in parallel when the
#'   packages \pkg{future} and \pkg{parallelly} are installed, and serially
#'   otherwise. The LOO and the WAIC are then forked via
#'   [parallel::mclapply()] where that is safe, or run over a PSOCK cluster
#'   (separate R processes) inside IDE R sessions (RStudio, Positron) and on
#'   Windows. `1` is serial.
#' @param ppp_method How the PPP of a two-level model scores the observed and
#'   the replicate data against the saturated model. `"onestep"` (default)
#'   takes one Fisher-scoring step from the moments of each posterior draw
#'   towards the saturated fit, and fits by EM where the step would leave the
#'   valid covariance matrices (with few clusters or a small between
#'   variance). With `missing = "ml"`, `"onestep"` instead finds the saturated
#'   fit of each replicate by quasi-Newton steps from the moments of the
#'   posterior draw, which reach the maximum that the EM finds, and fits by EM
#'   where they do not converge. `"em"` always fits the saturated model by EM,
#'   as blavaan does. Ignored for single-level models.
#' @param ppp_nsamp The number of posterior draws, each with one replicate data
#'   set, that the PPP of a two-level model uses. Defaults to `250`, and is
#'   capped at `nsamp`. Draws that cannot be scored are left out, with a
#'   warning. Ignored for single-level models.
#' @param marginal_scan How the scan behind each skew-normal marginal is taken.
#'   `"linear"` (default) scans along a straight line through the mode, and
#'   adds a linear correction for the changing volume of the other parameters.
#'   `"exact"` computes that volume term exactly at each point of the scan.
#'   `"laplace"` maximises the log-posterior over the other parameters at each
#'   point of the scan, and takes the height and the volume there. `"plain"`
#'   adds no volume correction. On the Holzinger and Swineford and the
#'   Political Democracy models, `"exact"` and `"laplace"` take 10 to 25 times
#'   as long as `"linear"`. Ignored with `marginal_method = "gaussian"`, which
#'   has no scan.
#' @param marginal_laplace_fallback Logical. Rescan with
#'   `marginal_scan = "laplace"` only the parameters whose ridge bend is above
#'   0.25 (see [diagnostics()])? Default `FALSE`, so that a fit costs what
#'   `marginal_scan` says. With `TRUE`, the parameters where the default scan
#'   is likely to give too small a posterior SD get the slower scan, and the
#'   others keep the fast one. The column `ridge_bend` of
#'   `diagnostics(fit, "param")` shows which parameters these are. Ignored with
#'   `marginal_method = "gaussian"` and with `marginal_scan = "laplace"`.
#' @param silent Logical. Print nothing at all, and muffle the warnings and
#'   messages raised during the fit? Default `FALSE`. `verbose` and `silent`
#'   cannot both be `TRUE`. Errors are still raised. Whether or not `silent` is
#'   `TRUE`, the texts of the warnings raised during the fit are recorded in
#'   the field `warnings` of [get_inlavaan_internal()].
#' @param wiggle Equality constraints to relax into approximate ones, as in
#'   blavaan. `NULL` (the default) keeps every equality exact. A character
#'   vector. Each entry is a label that the model gives to two or more free
#'   parameters (such as `a` in `c(a, a)*x2`), or one of the types
#'   `"loadings"`, `"intercepts"` (of observed variables), `"means"` (of
#'   latent variables) and `"regressions"`. A type takes every set of
#'   parameters of that type that `group.equal` or a shared label holds equal.
#'   A label that is also a type name is read as the label. In each set, the
#'   first parameter in the parameter table (with `group.equal`, the one of the
#'   first group) keeps its prior. Each other parameter becomes a free
#'   parameter of its own, with a normal prior centred on the first parameter
#'   and with standard deviation `wiggle.sd`, in place of the equality and of
#'   its own prior. Parameters that `wiggle` does not select stay exactly
#'   equal. Variances, covariances, thresholds, a label on parameters of two
#'   types (such as a loading and an intercept) and models with composites are
#'   not supported. See the section "Approximate equality constraints" of
#'   [inlavaan()].
#' @param wiggle.sd The standard deviation of the normal priors that `wiggle`
#'   sets, on the scale of the parameters. One positive number for all entries
#'   of `wiggle`, or one for each entry, in the same order. The default is
#'   `0.1`, as in blavaan, and `NULL` also gives it. `wiggle_sd` is the same
#'   argument. A small value keeps the parameters of a set close together, and
#'   a large value lets them differ.
#' @param inner_int For a model of binary items, how the factors of a person
#'   are integrated out of the likelihood. `"quadrature"`, the default for one
#'   to three factors, is exact up to the size of its grid. `"esn"`, the
#'   default for four factors or more, is a variational lower bound with
#'   extended skew-normal marginals. It is experimental, and takes minutes.
#'   `"sn"` is the same with skew-normal marginals, and is less accurate.
#'   `"mvc"` is the same with Gaussian marginals: the mean and the variance of
#'   the Laplace Gaussian of each pattern are corrected by VB. It is faster
#'   than `"sn"` and less accurate. `"laplace"` is for comparison only: with few items for each factor it is
#'   far off, and its error does not fall as the sample grows. See the section
#'   "Ordinal and binary data".
#' @param inner_nodes A whole number, or `NULL` for the default. For
#'   `"quadrature"`, the points of the grid on each factor: 121 for one or two
#'   factors and 41 for three. With covariates the grid is wider, and the default
#'   is as many more points. The fit warns when the grid is too coarse, which
#'   can happen when a loading or a factor correlation is close to 1. The time
#'   of a fit grows with the square of this number for two factors, and with
#'   its cube for three. For `"mvc"`, `"sn"` and `"esn"`, the nodes of their
#'   sums (81).
#' @param ... Additional arguments to be passed to the [lavaan] model fitting
#'   function.
#'
#' @section Deprecated arguments:
#' The arguments marked deprecated still work in INLAvaan 0.4.0, and stop
#' from 0.5.0. Each warns once per session, with a warning of class
#' `inlavaan_deprecated` that names what to use instead. With
#' `options(inlavaan.deprecation = "error")` they stop now, so that tests can
#' find old calls. Those that moved into `control` give the same fit. The
#' others have no effect. INLAvaan 0.3.5 has the old methods.
#'
#' @section Ordinal and binary data:
#' INLAvaan fits factor models whose items are all binary.
#' Name the items in the lavaan argument `ordered` (or use `ordered = TRUE`, or
#' ordered factors in `data`):
#' `acfa(model, data, ordered = TRUE)`. Each item is on one
#' factor, and there is one group. Covariates can predict the factors (see
#' below). Cross-loadings,
#' bifactor models, residual covariances, equality constraints,
#' regressions among the factors, direct effects of a covariate on an item,
#' several groups or levels, sampling weights
#' and items with more than two categories are not supported yet.
#'
#' The link is the probit, or the logit with `link = "logit"`. The parameters
#' are those of lavaan's delta parameterisation: standardised loadings,
#' thresholds and factor correlations. Under the logit link the latent
#' response has a logistic error in place of a normal one, with the same
#' variance, so a loading means the same under both links.
#' [irt_parameters()] gives the discriminations and difficulties of item
#' response theory.
#'
#' The likelihood is the full-information one, with the factors integrated out
#' as `inner_int` says. A loading is a correlation, so its default prior is
#' `beta(1,1)`, uniform on (-1, 1). Any other prior given for `lambda` in
#' [priors_for()] is used as it is, with a normal prior cut to (-1, 1). With
#' `missing = "ml"` (quadrature only), a person with missing items stays in the
#' fit, by the items that were answered. The default, as in lavaan, is to leave
#' out every person with a missing item. With three or
#' more factors that are highly correlated, use
#' `control = list(cor_map = "xcpc")`, which keeps the factor correlation
#' matrix positive definite (see [inlavaan_control()]). [loo()], [waic()], [compare()] and
#' `predict(type = "lv")`, which gives the factor scores, work for these fits.
#' [loo()], [waic()] and the factor scores use the grid whatever `inner_int`
#' is, and so need at most three factors. So does the DIC, whose deviance has
#' the factors integrated out. [bfit_indices()] is not available.
#'
#' The PPP uses the M2 statistic of Maydeu-Olivares and Joe (2005, 2006) as its
#' discrepancy: a quadratic form in the residuals of the margins of the items
#' and of the (1, 1) cells of all pairs, weighted so that the directions the
#' parameters fit carry no weight. The weight is computed exactly at the
#' posterior mode, and the statistic is computed for the data and for one
#' replicate data set at each posterior draw. It works for any number of factors.
#' It is not the PPP of blavaan, which sums Pearson's chi-square over the
#' two-way tables and finds misfit less often. A small value (below 0.05, say)
#' is a sign of misfit. A model with as many parameters as margins and pairs,
#' such as three items on one factor, has no PPP. `get_inlavaan_internal(fit, "ppp_pairs")`
#' has the PPP of each pair alone, from its residual covariance. With missing
#' items, each draw first completes the data from the model, so the check holds
#' for data missing at random, with less power.
#'
#' Covariates of the factors are written as regressions, such as
#' `f =~ y1 + y2 + y3` with `f ~ age + sex`, for one to three factors with
#' `inner_int = "quadrature"`. The model is for the items given the covariates,
#' so everything that is standardised is standardised given the covariates, as
#' in lavaan with `conditional.x = TRUE`: the residual variance of each factor
#' is 1, a loading is the correlation of a latent response with its factor among
#' persons with the same covariates, and a regression coefficient is in residual
#' SDs of the factor. A threshold, and so the difficulty that [irt_parameters()]
#' gives, is for a person whose covariates are all 0. Its prior is not: it is on
#' the threshold at the means of the covariates, as brms does with the intercept
#' of a regression. This holds for the default prior and for a prior that you
#' set in `dp` or in the model syntax. So the origin of a covariate, such as a
#' year, changes the thresholds and nothing else, and you need not centre it.
#' `control = list(threshold_prior = "zero")` puts the prior at covariates of 0,
#' where blavaan has it (see [inlavaan_control()]). A person whose covariates
#' are all 0 can be far from the data. That prior then moves the regression
#' coefficients, towards 0 or away from it, and makes their posterior SDs
#' smaller, and the fit warns when this matters. Standardise covariates in the
#' data, because `std.ov = TRUE` is refused with them. [standardisedsolution()]
#' is different, because its column `est.std` is standardised over the
#' covariates too. A covariate must be numeric or logical. A person with a
#' missing covariate is left out, also with `missing = "ml"`. `predict()` with
#' `newdata` needs the covariates, on the scale of the fit, and gives `NA` for a
#' person whose covariates are too far from those of the fit. `simulate()` keeps
#' those of the data. There is no PPP, whose statistic assumes one distribution
#' of the items for all persons. A factor with covariates and one without are
#' uncorrelated given the covariates, as in lavaan, unless the model has their
#' covariance (`f1 ~~ f2`). With many distinct rows of covariates, three factors
#' take minutes.
#'
#' For these models `std.lv = TRUE` is the default, unlike in lavaan. The
#' exception is model syntax that sets the scale of a factor itself, such as
#' `f =~ 1*y1 + y2 + y3`. With `std.lv = FALSE` the first loading of each factor
#' is 1 and its variance is free. The fit is the same: the model is fitted with
#' factor variances of 1, with the priors on the standardised loadings (also a
#' prior given in the model syntax), and the posterior is then converted. A
#' prior of a regression coefficient in the model syntax needs `std.lv = TRUE`.
#' The marginal log-likelihood and [loo()] do not depend on `std.lv`. The fit warns
#' when the first loading can be close to zero. `diagnostics()` and
#' [irt_parameters()] are always about factors with variance 1.
#'
#' `parameterization = "theta"` reports the same fit on the scale of lavaan's
#' theta parameterisation, where the residual variance of each item is fixed: at
#' 1 under the probit link, and at \eqn{\pi^2 / 3}, the variance of the standard
#' logistic distribution, under the logit link. A loading is then a probit or a
#' logit slope. With `std.lv = TRUE` it is the discrimination of the item.
#' `sampling(type = "theta")` is something else: it gives the internal values of
#' the fit.
#'
#' The default report gives posterior means and SDs, as for continuous data. With
#' `std.lv = FALSE` or `parameterization = "theta"`, every estimate is a
#' posterior median, and its SD is the median absolute deviation, scaled to be
#' the SD of a normal distribution ([stats::mad()]). The converted loadings are
#' ratios whose denominator can be zero, and these need not have a posterior mean
#' or SD.
#'
#' Any other model with an ordinal or binary variable stops with an error of
#' class `inlavaan_ordinal`, which says why. An estimator that lavaan uses for
#' ordinal data, such as `"WLSMV"` or `"PML"`, stops the fit too. When it is
#' the only sign of ordinal data, its error also has the class
#' `inlavaan_estimator`, the class of the error for any other `estimator` than
#' `"ML"` (or lavaan's `"default"`). A variable coded as numbers, such as 0 and
#' 1, is read as continuous unless `ordered` names it, as lavaan reads it. To
#' use an ordered covariate by its codes, convert it with `as.numeric()` before
#' the fit.
#'
#' Earlier versions fitted ordinal data by a pairwise likelihood, whose fit
#' indices and marginal likelihood do not have their usual meaning. For a fit
#' of ordinal data saved by such a version, [parameterestimates()],
#' `summary()`, `predict()` with `newdata`, [loo()], [waic()] and
#' [bfit_indices()] stop with an error of class `inlavaan_ordinal`.
#'
#' @section Approximate equality constraints:
#' `wiggle` turns sets of parameters that are held equal into sets of
#' parameters that are held close. In a set of \eqn{K} parameters
#' \eqn{x_1, \dots, x_K}, the first one in the parameter table keeps its own
#' prior \eqn{p_0}, and each other one gets a normal prior centred on it:
#' \deqn{x_1 \sim p_0, \qquad x_k \mid x_1 \sim N(x_1, \sigma_w^2), \quad
#'   k = 2, \dots, K,}{x_1 ~ p_0,  x_k | x_1 ~ N(x_1, sigma_w^2),  k = 2, ...,
#'   K,}
#' where \eqn{\sigma_w} is `wiggle.sd`. With three groups or more, every other
#' parameter is centred on the one of the first group, not on that of the
#' group before. These priors replace the equality and the own priors of
#' \eqn{x_2, \dots, x_K}, and their normalising constants are kept, so the
#' marginal log-likelihood of [compare()] is that of this model. This is the
#' posterior that blavaan 0.6-1 means to sample with `target = "stan"`, and in
#' the usual call with `group.equal`, `acfa(..., wiggle = )` and
#' `blavaan::bcfa(..., wiggle = )` fit the same model. In two cases blavaan
#' 0.6-1 gives some of these parameters another prior, and so samples another
#' posterior: when the model also sets priors with `prior()`, and when the
#' rows of a set come in the model syntax in another order than in blavaan's
#' model matrices (for example `speed ~ a*textual` written before
#' `textual ~ a*visual`). INLAvaan always gives each relaxed parameter the
#' prior above, whatever the order of the rows.
#'
#' Each relaxed parameter counts as a free parameter: in `npar` of
#' [fitmeasures()] and in the number of model parameters in the header of
#' [summary()]. blavaan 0.6-1 counts the parameters of the exact equalities
#' instead, so the fit indices of [fitmeasures()] with `rescale = "MCMC"`,
#' which use `npar`, differ from those of blavaan. The default
#' `rescale = "devM"` uses the effective number of parameters, pD.
#'
#' A relaxed parameter keeps its row of the parameter table but loses the
#' shared label, so it is named by its row, for example `x1~1.g2` in
#' [coef()], and the label (such as `.p16.` or `a`) names the first parameter
#' only. A definition with `:=` that uses the label uses the first parameter.
#' The prior of a relaxed parameter shows in [summary()] as
#' `normal(<first parameter>,<wiggle.sd>)`, for example `normal(.p16.,0.05)`,
#' and the header gives the number of approximate equalities. As in lavaan,
#' [summary()] shortens long labels in its label column, so `.p16.` shows
#' there as `.16.`. The columns `wiggle_anchor` (the row of the first
#' parameter) and `wiggle_sd` of `lavaan::parTable()` hold the same
#' information.
#'
#' A set can span the groups of a multigroup model and the levels of a
#' two-level model. The parameters on the identity scale can be relaxed:
#' loadings, regressions, intercepts and latent means. Thresholds are not
#' supported: blavaan relaxes them on the scale of the gaps between
#' thresholds, and INLAvaan puts their prior on the thresholds, so the same
#' `wiggle.sd` would give another model. Each set holds parameters of one
#' type: a label on a loading and an intercept, say, stops with an error, as
#' blavaan refuses an equality across its model matrices. An entry of `wiggle`
#' that selects no parameters held equal stops with an error. blavaan 0.6-1
#' ignores some such entries without a word.
#'
#' A small `wiggle.sd` gives nearly the fit with the exact equalities, and a
#' large one nearly the fit without them. Far below the posterior standard
#' deviations, `wiggle.sd` makes the posterior very narrow along the
#' differences, and the fit can warn of a near-singular Hessian: use the exact
#' equality then. With `group.equal = "intercepts"`, the latent means of the
#' later groups are free, and only the equal intercepts identify them. A large
#' `wiggle.sd` on the intercepts then leaves these latent means weakly
#' identified, and their posteriors wide, as in blavaan.
#'
#' @section Lagged predictors:
#' In two-level models, `panel = c(id = "id", time = "day")` identifies
#' people and integer occasions. For example, `y[t-1]` is the observation
#' one time unit earlier for the same person. The first observation of
#' each series and the first after a gap supply no response density. They
#' can serve as predictors of the next observation. Missing transitions
#' are not interpolated.
#'
#' With `latent_centring = TRUE`, [asem()] fits a Gaussian AR(1) or
#' bivariate VAR(1) with `fixed.x = TRUE`. The innovation covariance is
#' common to all people. In the univariate model the transition mean is
#' \eqn{\mu_i + \phi_i (y_{i,t-1} - \mu_i)}. The level-2 mean and variance
#' of `y` describe the distribution of \eqn{\mu_i}. This changes the
#' likelihood, independently of the numerical `centring` setting of
#' [inlavaan_control()].
#'
#' ```
#' level: 1
#'   y ~ rv('phi')*y[t-1]
#' level: 2
#'   y ~~ y
#'   phi ~ prior('normal(0,2)')*1
#'   phi ~~ y
#' ```
#'
#' Here the person mean and the slope are jointly Gaussian. `phi ~~ y`
#' estimates their covariance. For a shared slope, write
#' `y ~ p*prior('normal(0,2)')*y[t-1]` and omit both lines containing
#' `phi` at level 2. The model integrates out the person mean analytically.
#' A random slope requires one-dimensional Gauss-Hermite quadrature
#' (`integration.ngh`, default 21 nodes). Slopes are unconstrained.
#'
#' For a bivariate VAR(1) the lag coefficients are shared across people.
#' Each lag is centred on the latent person mean of its own variable.
#'
#' ```
#' level: 1
#'   y ~ y[t-1] + x[t-1]
#'   x ~ x[t-1] + y[t-1]
#'   y ~~ x
#' level: 2
#'   y ~~ y + x
#'   x ~~ x
#' ```
#'
#' Here `y ~~ x` estimates the covariance of the innovations at level 1
#' and of the usual levels at level 2. Both person means integrate out
#' analytically. Each retained transition requires both outcomes and
#' both lags. Use `missing = "listwise"` for complete transitions.
#' Extra predictors, measurement models and higher lags are unsupported
#' with latent centring.
#'
#' [loo()] and [waic()] score whole people. The DIC and marginal likelihood
#' condition on the initial observations. The PPP, standardised estimates,
#' R-squared, moment-based fit indices, fitted values, residuals, prediction
#' and simulation are unavailable for a model with latent centring.
#' [sampling()] supports parameter draws.
#'
#' @section Random slopes:
#' Wrapping a level-1 regression coefficient in lavaan's `rv()` modifier
#' turns it into a level-2 latent variable -- a random slope -- which can
#' then be given a mean, a variance and cross-level regressions like any
#' other level-2 latent variable:
#'
#' ```
#' level: 1
#'   fw =~ y1 + y2 + y3
#'   fw ~ rv('s1')*x1
#' level: 2
#'   fb =~ y1 + y2 + y3
#'   s1 ~ w1
#'   s1 ~~ s1
#'   s1 ~ 1
#' ```
#'
#' The slope's variance and intercept are added automatically, so in
#' practice only the cross-level regression `s1 ~ w1` need be written out.
#' [summary()] marks the level-1 carrier row as `x1 (s1)`: that row is
#' fixed at zero, the slope itself being reported under Level 2.
#'
#' The likelihood takes one of two routes. When the covariate carrying the
#' slope is observed and purely within-cluster, the slope integrates out in
#' closed form. When it is latent, or split across both levels (the same
#' variable entering at level 1 and at level 2), the integral is done by
#' Gauss-Hermite quadrature instead; that route warns at fit time and is
#' governed by `integration.ngh`, passed through to lavaan. The node count
#' is an accuracy setting as much as a cost setting, so give every fit that
#' is to be compared with another the same `integration.ngh`.
#'
#' With `fixed.x = TRUE` (the default) the likelihood is the density of the
#' outcomes *given* the observed exogenous covariates. With
#' `fixed.x = FALSE` the covariates are modelled too: their two-level normal
#' density, with their means, variances and covariances as parameters, is
#' added to the likelihood, which lavaan itself does not do. The other
#' parameters then have the same posterior as under `fixed.x = TRUE`. This
#' needs a slope on an observed within-cluster covariate, every covariate
#' without a slope observed at one level only, and complete covariates;
#' other `fixed.x = FALSE` fits are refused. A model whose covariates are
#' all latent has nothing to hold fixed, and lavaan reports
#' `fixed.x = FALSE` for it of its own accord; such a fit is accepted as it
#' stands.
#'
#' Equality constraints work as for other models, except that covariances
#' cannot be held equal. Composites (`<~`) cannot be combined with random
#' slopes yet.
#'
#' A random-slope model implies no single within-cluster covariance matrix:
#' the covariance of the outcomes depends on the covariate values.
#' [fitted()] and [residuals()] therefore use the implied moments averaged
#' over the covariates, which include the mean and the variance of each
#' slope, or with `per_cluster = TRUE` the moments of each cluster at its
#' own covariate values (closed-form route only). [standardisedsolution()]
#' and the standardised columns and R-square of [summary()] are scaled by
#' the averaged variances. The carrier row `x1 (s1)` then gives the
#' standardised mean slope, and the slope's own rows are on the same
#' standardised scale. An outcome observed at level 1 only, whose slope
#' covariate has a non-zero mean, has no place in lavaan's two-level layout,
#' and these outputs abort for it.
#'
#' [simulate()] draws each cluster's slopes and other level-2 effects and
#' then its outcomes, at the cluster's own covariates (closed-form route
#' only). [sampling()] gives latent, observed and implied draws. [predict()]
#' gives `type = "lv"` and, on the closed-form route, the cluster-specific
#' `"yhat"` and `"ypred"` from the empirical Bayes random effects, while
#' `fitted(type = "casewise")` gives the outcomes' means given the
#' covariates. [bfit_indices()] scales the Bayesian fit indices against the
#' unrestricted random-coefficient model with the same random-effects design,
#' because a saturated model does not exist here. This reference is
#' INLAvaan's own construction (closed-form route only).
#'
#' The posterior predictive p-value (`test = "ppp"`) is dropped, because a
#' random-slope model has no saturated model to score replicate data against.
#' What aborts with an explanation: the residual types scaled by standard
#' errors, `predict(type = "ymis")`, and `loo(type = "loso")`, which would
#' need a cluster's sufficient statistics downdated by one row.
#'
#' The model-comparison side works throughout. [compare()] reports the
#' marginal likelihood, Bayes factors, the DIC and its \eqn{p_D}, and [loo()]
#' and [waic()] score the fit leave-one-cluster-out on the conditional
#' likelihood.
#'
#' To ask whether there is a random slope at all, compare the fit with the
#' fixed-slope model (`fw ~ x1` at level 1) using [compare()]. On the
#' closed-form route, fixing the slope variance at zero (`s1 ~~ 0*s1`) and
#' dropping any cross-level regression on the slope gives the same model.
#' Keeping `s1 ~ w1` gives a cross-level interaction model instead. The
#' quadrature route refuses a slope variance fixed at zero.
#'
#' @seealso Typically, users will interact with the specific latent variable
#'   model functions instead, including [acfa()], [asem()], and [agrowth()].
#'
#' @example inst/examples/ex-inlavaan.R
#'
#' @return An S4 object of class `INLAvaan` which is a subclass of the
#'   [lavaan-class] class.
#' @export
inlavaan <- function(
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
) {
  mc <- match.call()
  mc$start <- NULL # warm start is transient; keep it out of the recorded call
  scan_given <- !missing(marginal_scan)
  wiggle_sd_given <- !missing(wiggle.sd)
  start_time0 <- proc.time()[3]
  timing <- list(start_time = start_time0)
  check_flag(verbose, "verbose")
  check_flag(silent, "silent")
  check_flag(marginal_laplace_fallback, "marginal_laplace_fallback")
  if (verbose && silent) {
    cli_abort("{.arg verbose} and {.arg silent} cannot both be {.code TRUE}.")
  }

  # Every warning raised during the fit, by INLAvaan or by lavaan, is recorded
  # once in the field `warnings` of the fit. With silent = TRUE it is then
  # muffled, and so is every message. Errors pass through either way. The fit
  # is the braced expression, the last argument of withCallingHandlers().
  fit_warnings <- character()
  on_fit_warning <- function(w) {
    msg <- warning_text(w)
    if (!msg %in% fit_warnings) {
      fit_warnings <<- c(fit_warnings, msg)
    }
    if (silent) {
      tryInvokeRestart("muffleWarning")
    }
  }
  on_fit_message <- function(m) {
    if (silent) {
      tryInvokeRestart("muffleMessage")
    }
  }
  withCallingHandlers(warning = on_fit_warning, message = on_fit_message, {
    ## ----- Check arguments ---------------------------------------------------
    check_model_type(model.type)
    # The settings of the fit, with the deprecated arguments mapped to them
    # (see R/inlavaan-args.R). The entries of `control` that are the engine's
    # go to the engine, and INLAvaan reads the others.
    settings <- resolve_inlavaan_args(
      old = list(
        n_qmc = n_qmc,
        vb_method = vb_method,
        marginal_correction = marginal_correction,
        samp_copula = samp_copula,
        samp_norta = samp_norta,
        sn_fit_ngrid = sn_fit_ngrid,
        sn_fit_logthresh = sn_fit_logthresh,
        sn_fit_temp = sn_fit_temp,
        debug = debug,
        add_priors = add_priors,
        optim_method = optim_method,
        numerical_grad = numerical_grad,
        hessian_method = hessian_method
      ),
      vb_correction = vb_correction,
      marginal_method = marginal_method,
      marginal_scan = marginal_scan,
      scan_given = scan_given,
      control = control,
      silent = silent
    )
    ctrl <- settings$control
    engine_entries <- intersect(names(ctrl), names(formals(vanilla_control)))
    engine_control <- ctrl[engine_entries]
    hessian_method <- ctrl$hessian %||% "central"
    debug <- isTRUE(ctrl$debug)
    add_priors <- ctrl$add_priors %||% TRUE
    centring_on <- ctrl$centring %||% TRUE
    threshold_prior <- ctrl$threshold_prior %||% "mean"
    cor_map <- ctrl$cor_map %||% "tanh"
    cor_marginals <- ctrl$cor_marginals %||% "hybrid"
    cor_order <- ctrl$cor_order %||% "fill"
    unused <- intersect(c("cor_order", "cor_marginals"), names(ctrl))
    if (cor_map == "tanh" && length(unused) > 0L) {
      cli_warn(
        c(
          "{.code {unused}} {?has/have} no effect under
           {.code cor_map = \"tanh\"}.",
          "i" = "Add {.code cor_map = \"xcpc\"} to {.arg control}."
        ),
        class = "inlavaan_cor_map_unused"
      )
    }
    vb_correction <- settings$vb_correction
    marginal_method <- settings$marginal_method
    marginal_scan <- settings$marginal_scan
    # The engine's check: a single positive whole number, or NULL
    cores <- check_cores(cores)
    ppp_method <- match.arg(ppp_method)
    if (
      !is.numeric(ppp_nsamp) ||
        length(ppp_nsamp) != 1L ||
        is.na(ppp_nsamp) ||
        ppp_nsamp < 1
    ) {
      cli_abort("{.arg ppp_nsamp} must be a number of at least 1.")
    }
    # `test` is an INLAvaan-only selection of post-estimation quantities (see
    # resolve_test() in R/utils.R); it never reaches lavaan as typed
    test_req <- resolve_test(test)
    # Parameter types missing from dp (in a vector saved before a type existed,
    # say) take their default prior.
    if (length(dp) > 0L && (is.null(names(dp)) || !all(nzchar(names(dp))))) {
      cli_abort(
        "{.arg dp} must be a named vector, as returned by {.fn priors_for}."
      )
    }
    dp_default <- priors_for()
    warn_dp_unused(dp, names(dp_default))
    dp <- c(dp, dp_default[setdiff(names(dp_default), names(dp))])
    # What the user asked for, kept for the `test` record below: `test_req`
    # itself loses any atom that does not exist for this model class (see the
    # random-slope checks further down).
    test_requested <- test_req

    lavargs <- list(...)
    check_arg_names(names(lavargs))
    check_data_given(data, lavargs)
    check_flag(latent_centring, "latent_centring")
    if (latent_centring && is.null(lavargs$panel)) {
      cli_abort(
        "{.code latent_centring = TRUE} requires {.arg panel}, for example
         {.code panel = c(id = 'ID', time = 'time')}.",
        class = "inlavaan_latent_centring_panel"
      )
    }
    # Ordinal and binary data, and estimators other than ML (see R/ordinal.R)
    # A factor model of binary items goes on (see R/binary-model.R)
    binary_items <- check_ordinal_args(model, data, lavargs)
    if (!binary_items) {
      check_binary_only_args(
        lavargs,
        inner_int,
        inner_nodes,
        ctrl$loading_map,
        ctrl$threshold_prior
      )
    }
    check_centring_arg(lavargs)
    # The approximate equalities (see R/wiggle.R). lavaan reads `wiggle_sd` as
    # `wiggle.sd`, so it is taken out of `...` here.
    wiggle_args <- resolve_wiggle_args(
      wiggle,
      wiggle.sd,
      wiggle_sd_given,
      lavargs,
      add_priors
    )
    wig <- wiggle_args$wig
    lavargs <- wiggle_args$lavargs
    lavargs$model <- model
    lavargs$data <- data
    lavargs$ceq.simple <- TRUE # FIXME: Force ceq.simple rather than eq.constraints
    lavargs$verbose <- FALSE # FIXME: Need some quiet mode maybe
    lavargs$do.fit <- FALSE
    lavargs$parser <- "open"
    # lavaan's Wishart likelihood (likelihood = "wishart", the default under
    # mimic = "EQS" or "LISREL") divides the sample covariance by n - 1. The
    # likelihood here assumes lavaan's divisor-n covariance, and without a mean
    # structure the saturated means are integrated out, which already gives the
    # Wishart form. So the normal likelihood is always used.
    likelihood_req <- tolower(lavargs$likelihood %||% "default")
    mimic_req <- tolower(lavargs$mimic %||% "default")
    if (
      likelihood_req == "wishart" ||
        (likelihood_req == "default" && mimic_req %in% c("eqs", "lisrel"))
    ) {
      inform_msg(c(
        "i" = if (likelihood_req == "wishart") {
          "INLAvaan always uses the normal likelihood, so
           {.code likelihood = \"wishart\"} is ignored."
        } else {
          "INLAvaan always uses the normal likelihood, so the Wishart
           likelihood that {.code mimic = \"{lavargs$mimic}\"} implies is
           ignored."
        },
        " " = "Without a mean structure, integrating out the saturated means
             already gives the Wishart likelihood."
      ))
    }
    lavargs$likelihood <- "normal"
    # The (co)variances of a composite's indicators are parameters with priors,
    # unless the user fixes them at their sample values (composites.cov =
    # "fixed", lavaan's default).
    if (
      !any(c("composites.cov", "composites_cov") %in% names(lavargs)) &&
        has_composite_syntax(lavargs$model)
    ) {
      lavargs$composites.cov <- "free"
    }
    cov_rv_given <- any(c("auto.cov.rv", "auto_cov_rv") %in% names(lavargs))
    lavargs <- hold_auto_cov_rv(lavargs)
    # lavaan only ever sees "standard" or "none": its own test statistics are
    # never computed under do.fit = FALSE, and INLAvaan's atoms ("loo", ...)
    # are not lavaan-legal values
    lavargs$test <- if (length(test_req) > 0L) "standard" else "none"
    binary_skipped <- character(0)
    binary_opts <- NULL
    if (binary_items) {
      binary_opts <- binary_options(lavargs, inner_int, inner_nodes)
      lavargs <- binary_lavaan_args(lavargs)
      lavargs <- binary_default_std_lv(lavargs, model, model.type)
      # 11 points of a scan give the marginals of 21 to 0.01 posterior SDs on
      # the models tried
      engine_control$n_grid <- engine_control$n_grid %||% 11L
    }

    # Two-level models cannot drop the mean structure: the between-level
    # statistics are the cluster means, and the marginalised treatment of
    # covariance-only analyses is single-level (and multigroup) only. lavaan
    # force-enables meanstructure for multilevel data anyway; if the user
    # *explicitly* asked for FALSE, say so rather than silently complying.
    if (isFALSE(lavargs$meanstructure) && !is.null(lavargs$cluster)) {
      cli_warn(c(
        "Two-level models require a mean structure; fitting with
       {.code meanstructure = TRUE}.",
        "i" = "For how INLAvaan treats mean structures, see
       {.url https://inlavaan.haziqj.ml/articles/meanstructure.html}."
      ))
      lavargs$meanstructure <- TRUE
    }

    ## ----- Initialise lavaan object ------------------------------------------
    # lavaan evaluates the := parameters at the start values, where they may be
    # undefined. Any draws where they are undefined are reported later.
    fit0 <- muffle_nan_warnings(muffle_rs_test_warning(
      lavaan_build(model.type, lavargs)
    ))
    rs_left_out <- if (
      !silent &&
        !cov_rv_given &&
        !is.null(lavargs$auto.cov.rv) &&
        has_random_slopes(fit0@Model)
    ) {
      rs_left_out_covs(fit0, model.type, lavargs)
    }
    check_bounds(
      fit0,
      model.type,
      lavargs,
      unit_loadings = binary_items && binary_opts$scale == "delta",
      binary = binary_items
    )
    # A model with marker items is fitted with factor variances of 1, and
    # reported on the scale of the markers (see R/binary-marker.R)
    binary_marker <- NULL
    if (binary_items) {
      fit0_report <- fit0
      if (binary_opts$scale == "theta") {
        lavargs_theta <- lavargs
        lavargs_theta$parameterization <- "theta"
        fit0_report <- muffle_nan_warnings(
          lavaan_build(model.type, lavargs_theta)
        )
        check_binary_theta(fit0_report@ParTable)
        fit0_report <- binary_theta_residuals(fit0_report, binary_opts$link)
      }
      binary_marker <- binary_std_table(fit0@ParTable)
      if (!is.null(binary_marker)) {
        lavargs$model <- binary_marker$table
        fit0 <- muffle_nan_warnings(lavaan_build(model.type, lavargs))
      }
      binary_opts <- check_binary_model(
        fit0,
        binary_opts,
        shared = isTRUE(binary_marker$shared)
      )
      binary_skipped <- binary_skip_tests(
        test_req,
        test,
        ncol(fit0@Model@GLIST$lambda),
        has_x = !is.null(fit0@Model@GLIST$gamma)
      )
      test_req <- setdiff(test_req, names(binary_skipped))
      if (is.null(binary_marker) && binary_opts$scale == "theta") {
        binary_marker <- list(
          factors = character(0),
          items = character(0),
          values = numeric(0)
        )
      }
    } else {
      check_ordinal_fit(fit0)
    }
    check_efa_blocks(fit0@ParTable)
    check_composite_scope(fit0)
    # lavaan fits a model that keeps conditional.x = TRUE (a single-level model
    # with exogenous covariates) with a mean structure, also when the call says
    # meanstructure = FALSE, and does not say so. Say so here. A model with no
    # exogenous covariate drops conditional.x and keeps meanstructure = FALSE,
    # so it gets no warning.
    if (
      !binary_items &&
        isFALSE(lavargs$meanstructure) &&
        fit0@Data@nlevels == 1L &&
        isTRUE(fit0@Model@conditional.x) &&
        isTRUE(fit0@Model@meanstructure)
    ) {
      cli_warn(
        c(
          "Models with {.code conditional.x = TRUE} require a mean structure;
         fitting with {.code meanstructure = TRUE}.",
          "i" = "For how INLAvaan treats mean structures, see
         {.url https://inlavaan.haziqj.ml/articles/meanstructure.html}."
        ),
        class = "inlavaan_meanstructure"
      )
    }
    # A two-level fit with conditional.x = TRUE is fitted as the joint model
    # with fixed.x = TRUE. The two have the same free parameters, and
    # log p(y | x) = log p(y, x) - log p(x), where p(x) holds no free
    # parameter, so the posterior is the same. The joint form runs INLAvaan's
    # own two-level kernels, as the single-level conditional and joint fits
    # agree. lavaan has already refused this model with missing data.
    if (fit0@Data@nlevels > 1L && isTRUE(fit0@Model@conditional.x)) {
      # lavaan set fixed.x = TRUE for this fit, and the joint model keeps it.
      # Left at its default, fixed.x becomes FALSE under mimic = "EQS" or
      # "LISREL", and the covariates would be modelled too. lavaan stops on an
      # option that is given twice, such as conditional_x and conditional.x,
      # so the spellings of the user are dropped first.
      keys <- arg_key(names(lavargs))
      lavargs <- lavargs[!keys %in% c("conditional.x", "fixed.x")]
      lavargs$conditional.x <- FALSE
      lavargs$fixed.x <- TRUE
      fit0 <- muffle_nan_warnings(muffle_rs_test_warning(
        lavaan_build(model.type, lavargs)
      ))
    }
    check_composite_derived(fit0@ParTable)
    check_composite_labels(fit0@ParTable)
    dynamic_panel <- is_dynamic_panel(fit0@ParTable, fit0@Data)
    if (dynamic_panel) {
      check_panel_std_ov(fit0)
    }
    # Rebuild from a table where explicit constraints are shared free indices or
    # fixed values (see pack_constraints()), and where the followers of the
    # wiggle sets are free parameters of their own (see wiggle_unpack()).
    pt_packed <- pack_constraints(fit0@ParTable, fit0@Options$effect.coding)
    wig_sets <- list()
    if (!is.null(wig)) {
      if (any(fit0@ParTable$op == "<~")) {
        abort_wiggle_composites()
      }
      pt_base <- pt_packed %||% fit0@ParTable
      wig_sets <- wiggle_sets(pt_base, wig$wiggle, wig$sd)
      pt_packed <- wiggle_unpack(pt_base, wig_sets)
    }
    if (!is.null(pt_packed)) {
      if (!is.null(lavargs$panel) && fit0@Data@nlevels > 1L) {
        abort_panel_table()
      }
      lavargs$model <- pt_packed
      fit0 <- muffle_nan_warnings(muffle_rs_test_warning(
        lavaan_build(model.type, lavargs)
      ))
      # lavaan takes the estimates of a table as the start values. Without them
      # it makes its own, with variances that can hold the fixed covariances. A
      # vector given in `start` replaces these values, unless it is the warm
      # start of update(), which may still be left out below.
      uses_table_start <- is.null(start) ||
        inherits(start, "inlavaan_warm_start")
      if (uses_table_start && fixed_cov_exceeds_start(fit0@ParTable)) {
        lavargs$model$est <- NULL
        fit0 <- muffle_nan_warnings(muffle_rs_test_warning(
          lavaan_build(model.type, lavargs)
        ))
      }
      if (length(wig_sets) > 0L) {
        check_wiggle_rebuild(fit0@ParTable, pt_packed)
      }
    }
    check_composite_weights(fit0@ParTable)
    check_composite_covariances(fit0@ParTable)
    lavmodel <- fit0@Model
    lavsamplestats <- fit0@SampleStats
    lavdata <- fit0@Data
    lavoptions <- fit0@Options
    lavpartable <- fit0@ParTable
    lavcache <- fit0@Cache
    if (dynamic_panel) {
      warn_short_series(lavpartable, data, lavargs$panel)
    }
    if (latent_centring) {
      ar <- latent_ar_plan(fit0, data, lavargs$panel)
      attr(lavcache, "latent_centring") <- ar
      fit0@Cache <- lavcache
    }
    n <- fit0@SampleStats@ntotal
    ceq.simple <- lavmodel@ceq.simple.only
    ceq.K <- lavmodel@ceq.simple.K # used to pack params/grads

    # Partable. Built here rather than with the rest of the optimisation
    # bookkeeping below because the random-slope checks read the
    # transformation each free parameter carries.
    pt <- inlavaanify_partable(lavpartable, dp, lavdata, lavoptions)
    pt <- wiggle_mark(pt, wig_sets)
    if (binary_items) {
      pt <- binary_partable(pt)
      attr(pt, "loading_map") <- binary_loading_map(
        pt,
        ctrl$loading_map %||% "sphere"
      )
    }
    binary_half <- NULL
    if (binary_items && !is.null(lavmodel@GLIST$gamma)) {
      pt <- binary_covariate_start(pt, lavmodel, lavsamplestats, lavdata)
      binary_half <- binary_start_half(pt, lavmodel, lavdata)
      pt <- binary_covariate_means(pt, lavdata)
    }
    check_packed_kinds(pt)
    check_composite_means(pt, lavoptions)
    pt$parstart <- composite_start_weights(pt, lavsamplestats, lavdata)
    # Free intercepts that a mean far from zero reaches are held at the implied
    # means of their variables, and the thresholds of binary items at the means
    # of the covariates (see R/centring.R). pt$parstart keeps the raw start
    # values.
    prior_at_mean <- binary_items && threshold_prior == "mean"
    shift_spec <- if (centring_on || prior_at_mean) {
      centring_spec(pt, lavmodel, lavdata, binary = binary_items)
    }
    if (centring_on) {
      attr(pt, "centring") <- shift_spec
    }
    # The priors of the thresholds are at the means of the covariates, or at 0
    if (prior_at_mean) {
      attr(pt, "threshold_prior") <- shift_spec
    }
    prior_spec <- centring_prior_spec(pt)
    # The blocks of free correlations that the xcpc map holds (see
    # R/cor-map.R). Their start values move to the coordinates of the map.
    if (identical(cor_map, "xcpc")) {
      warn_cor_map_kept_tanh(pt, has_random_slopes(lavmodel))
      cor_spec <- cor_map_spec(
        pt,
        random_slopes = has_random_slopes(lavmodel),
        order = cor_order
      )
      if (!is.null(cor_spec)) {
        pt$parstart <- cor_map_start(pt$parstart, cor_spec)
        cor_spec$marginals <- cor_marginals
        # The scale of the skew-normals fitted to the draws of correlations
        # (see summarise_cor_draws_sn()), which summary_quantiles() reads
        cor_spec$draws_scale <- "atanh"
        attr(pt, "cor_map") <- cor_spec
      }
    }

    ## ----- Random-slope checks -----------------------------------------------
    # The saturated model used for the PPP does not apply to lagged
    # outcomes or random slopes.
    rs_skipped <- character(0)
    if (dynamic_panel && "ppp" %in% test_req) {
      test_req <- setdiff(test_req, "ppp")
      msg <- "The PPP would treat an outcome and its lag as separate variables."
      rs_skipped <- c(ppp = msg)
      if (any(test %in% c("full", "ppp"))) {
        cli_warn(c("Dropping {.val ppp} from {.arg test}.", "i" = msg))
      } else if (!silent) {
        inform_msg("No PPP for a model with lagged outcomes.")
      }
    }
    if (has_random_slopes(lavmodel)) {
      # With fixed.x = FALSE the observed covariates are modelled, through
      # their own density added to the kernel (R/random-slope-covariates.R),
      # in the cases where that is exact
      check_rs_fixedx(lavmodel, lavdata, lavcache)
      if ("ppp" %in% test_req) {
        test_req <- setdiff(test_req, "ppp")
        # Collapsed to one line because the reason is handed back to the
        # user through `test$skipped`, where the source indentation of a
        # wrapped string would show through
        rs_skipped <- c(
          ppp = gsub(
            "\\s+",
            " ",
            "A posterior predictive p-value scores replicate data against a
           saturated model, and a random-slope model has none. Each cluster
           has its own covariance, which depends on its covariate values."
          )
        )
        if (any(c("ppp", "full") %in% test)) {
          cli_warn(
            c(
              "Dropping {.val ppp} from {.arg test}: a posterior predictive
             p-value does not exist for a random-slope model.",
              "x" = "Its discrepancy scores replicate data against a saturated
                   model, and a random-slope model has none. Each cluster has
                   its own covariance, which depends on its covariate
                   values.",
              "i" = "Use {.fn compare} (marginal likelihood, Bayes factors,
                   DIC) or {.fn loo} instead."
            ),
            class = "inlavaan_rs_ppp"
          )
        } else if (!silent) {
          inform_msg(c(
            "i" = "No PPP: a random-slope model has no saturated model."
          ))
        }
      }
      if (!is.null(rs_left_out)) {
        inform_rs_left_out(rs_left_out)
      }
      # A slope on a latent or split covariate replaces the closed-form
      # cluster kernel with Gauss-Hermite quadrature, which is worth saying
      # whatever `verbose` asks for.
      if (isTRUE(lavcache[[1L]]$rs$info$nl.flag)) {
        check_rs_zero_var(lavpartable, lavmodel)
        warn_rs_route_b(list(ngh = lavcache[[1L]]$rs$info$ngh))
      }
      # Equality constraints lavaan's packed random-slope gradient cannot be
      # redistributed over exactly (see rs_unpack_grad())
      check_rs_ceq(pt, lavmodel)
    }

    # Free parameters, always in the reduced space under equality constraints
    PTFREEIDX <- which(pt$free > 0L)
    if (isTRUE(ceq.simple)) {
      # Note: Always work in the reduced space
      PTFREEIDX <- which(pt$free > 0L & !duplicated(pt$free))
    }
    m <- length(PTFREEIDX)
    parnames <- pt$names[PTFREEIDX]
    if (anyDuplicated(parnames) > 0) {
      # nocov start
      cli_abort(
        "Parameter names must be unique, but {.code
       {unique(parnames[duplicated(parnames)])}} appear{?s/} more than once."
      )
    } # nocov end

    # Draw-based summaries: covariances, defined (:=) parameters, and the
    # correlations of the xcpc map that are not exact (also under
    # cor_marginals = "scan", where a failed scan falls back on the draws). The
    # raw values of the centred intercepts have a draw of their own.
    needs_draw_summaries <-
      sum(pt$free > 0 & grepl("cov", pt$mat)) > 0 ||
      any(pt$op == ":=") ||
      length(cor_map_summary_rows(pt, cov_as_cor)) > 0L
    if (needs_draw_summaries && !isTRUE(nsamp >= 2)) {
      abort_few_draws()
    }

    # Cache partable for prior logdens and grad, and the parameter map of
    # pars_to_x() and of the chain rule of the gradient
    prior_cache <- prepare_priors_for_optim(pt)
    x_map <- pars_to_x_map(pt)
    fiml <- fiml_setup(lavmodel, lavsamplestats, lavdata)
    multilevel <- multilevel_setup(
      lavmodel,
      lavsamplestats,
      lavdata,
      lavcache
    )
    binary <- if (binary_items) {
      binary_setup(
        lavmodel,
        lavdata,
        binary_opts$nodes,
        binary_opts$link,
        binary_opts$inner,
        cores,
        binary_half
      )
    }
    inform_gamma_variance_scale(pt)

    # Saturated-means fast path (see saturated_mean_idx()): along each free
    # intercept axis the log-posterior is exactly quadratic with the other
    # parameters fixed, so the intercept block of the Hessian is analytic and
    # the intercepts are not scanned. Each gets the Gaussian marginal at its VB
    # mean, with the Laplace SD. The block between the intercepts and the other
    # parameters is not zero at the mode, because the prior of the intercepts
    # ties them to the other parameters, and engine_hess_mode() differences it.
    fastpath <- saturated_mean_idx(
      pt,
      lavmodel,
      lavsamplestats,
      lavdata,
      ceq.simple
    )
    fp_idx <- if (is.null(fastpath)) integer(0) else fastpath$idx

    ## ----- Prep work for approximation ---------------------------------------
    # joint_lp() keeps the last pars and its x. The engine mostly asks for the
    # gradient at the point whose log-posterior it has just taken (nlminb(),
    # and the check for a failed point in engine_fns()), and joint_lp_grad()
    # then reuses x in place of a second call of pars_to_x().
    x_memo <- new.env(parent = emptyenv())
    x_memo$pars <- NULL
    joint_lp <- function(pars) {
      if (isTRUE(ceq.simple)) {
        pars_unpacked <- as.numeric(ceq.K %*% pars)
        x <- pars_to_x(pars_unpacked, pt, x_map)
      } else {
        x <- pars_to_x(pars, pt, x_map)
      }
      x_memo$pars <- pars
      x_memo$x <- x
      ll <- inlav_model_loglik(
        x,
        lavmodel,
        lavsamplestats,
        lavdata,
        lavoptions,
        lavcache,
        fiml = fiml,
        multilevel = multilevel,
        binary = binary
      )
      pld <- 0
      if (isTRUE(add_priors)) {
        # Always take in packed version. The priors of the centred intercepts
        # read their raw values in x (for thresholds, see
        # centring_prior_spec()), and those of the correlations of the xcpc map
        # their values in x, with the log Jacobian of the map.
        ldj <- loading_ldj(pars, x_map$loading)
        if (ldj == -1e40) {
          return(-1e40)
        }
        base <- loading_to_base(pars, x_map$loading)
        pld <- prior_logdens_vectorized(
          cor_prior_pars(centring_prior_pars(base, x, prior_spec), x, x_map),
          prior_cache,
          debug = FALSE
        ) +
          cor_prior_ldj(x) +
          ldj
      }
      as.numeric(ll + pld)
    }

    joint_lp_grad <- function(pars) {
      # First, the likelihood gradient
      pars_unpacked <- if (isTRUE(ceq.simple)) {
        as.numeric(ceq.K %*% pars)
      } else {
        pars
      }
      x <- if (identical(pars, x_memo$pars)) {
        x_memo$x
      } else {
        pars_to_x(pars_unpacked, pt, x_map)
      }
      gll <- inlav_model_grad(
        x,
        lavmodel,
        lavsamplestats,
        lavdata,
        lavcache,
        fiml = fiml,
        multilevel = multilevel,
        binary = binary
      )

      # Jacobian adjustment: d/dθ log p(y|x(θ)) = d/dx log p(y|x) * dx/dθ (see
      # pars_chain_rule())
      # With priors, the rows of the xcpc map stay with respect to the
      # correlations until the prior is added, and are pulled back once.
      pull_once <- isTRUE(add_priors) && !is.null(x_map$xcpc)
      gll_th <- pars_chain_rule(
        gll,
        pars_unpacked,
        x,
        pt,
        x_map,
        pull = !pull_once
      )
      if (isTRUE(ceq.simple)) {
        gll_th <- as.numeric(gll_th %*% ceq.K)
      } # Repack

      # Next, the prior gradient
      glp_th <- 0
      if (isTRUE(add_priors)) {
        # Always take in packed version. The priors of the centred intercepts
        # read their raw values in x, and their gradient moves with the shift.
        base <- loading_to_base(pars, x_map$loading)
        glp_th <- centring_prior_grad(
          prior_grad_vectorized(
            cor_prior_pars(centring_prior_pars(base, x, prior_spec), x, x_map),
            prior_cache
          ),
          x,
          prior_spec,
          if (isTRUE(ceq.simple)) ceq.K
        )
        if (!is.null(x_map$loading)) {
          glp_th <- loading_pull(glp_th, pars, x_map$loading) +
            loading_ldj_grad(pars, x_map$loading)
        }
      }

      out <- gll_th + glp_th
      if (pull_once) {
        out <- cor_map_pull(out, attr(x, "xcpc"), x_map$xcpc, "idx_pk", w = 1)
      }
      as.numeric(out)
    }

    timing <- add_timing(timing, "init")

    ## ----- Start values ------------------------------------------------------
    parstart <- centre_packed(
      pt$parstart[PTFREEIDX],
      pt,
      if (isTRUE(ceq.simple)) ceq.K
    )
    parstart <- loading_from_base(parstart, x_map$loading)

    # Warm start: `start` is a full vector of free parameters in the internal
    # (unconstrained) parameterisation, e.g. the posterior mode of an earlier
    # fit reused by `update()`. Only valid when the parameter structure matches.
    # The warm start of update() carries the names of the parameters of the
    # earlier fit. It is used only when they are the names of this model, in
    # the same order, and otherwise left out. A change such as std.lv = TRUE
    # keeps the number of parameters but not their names. The start must also
    # hold the same intercepts in centred coordinates (see R/centring.R). A fit
    # made before INLAvaan 0.4.1 held every intercept raw.
    if (inherits(start, "inlavaan_warm_start")) {
      same_coordinates <- identical(
        attr(start, "centred") %||% character(0),
        centring_stamp(pt)
      ) &&
        identical(
          attr(start, "cor_mapped") %||% character(0),
          cor_map_stamp(pt)
        )
      start <- if (identical(names(start), parnames) && same_coordinates) {
        unname(unclass(start))
      } else {
        NULL
      }
    }
    if (!is.null(start)) {
      if (length(start) != length(parstart)) {
        cli_abort(c(
          "{.arg start} has length {length(start)}, but the model has
         {length(parstart)} free parameter{?s}.",
          "i" = "{.arg start} must be a full vector of free parameters on
               INLAvaan's internal (unconstrained) scale.",
          "i" = "To set starting values on the scale of the model, put them in
               the model syntax, for example {.code start(1)*x1}."
        ))
      }
      parstart <- as.numeric(start)
    }

    ## ----- Engine stages -----------------------------------------------------
    # The mode, the Laplace approximation, the VB correction and the
    # marginals on the theta scale come from the engine (see
    # R/engine-adapter.R). On the saturated-means fast path the intercepts
    # take the VB shift as every parameter does, and get the Gaussian marginal
    # at the VB mean in place of a scan.
    init <- stats::setNames(parstart, parnames)
    engine_check_start(joint_lp, init)
    fns <- engine_fns(joint_lp, joint_lp_grad)
    hess_mode <- engine_hess_mode(
      joint_lp_grad,
      method = hessian_method,
      fastpath = fastpath,
      n = n,
      implied_cov = function(theta) {
        lavaan::lav_model_implied(
          lavaan::lav_model_set_parameters(
            lavmodel,
            pars_to_x(theta, pt, x_map)
          )
        )$cov[[1L]]
      },
      add_priors = add_priors
    )
    # The variational bounds start their pattern fits at the fits of the
    # posterior mode from the Hessian on (binary_freeze()). The engine asks for
    # the Hessian once, right after the search for the mode.
    if (binary_items && binary_opts$inner %in% c("mvc", "sn", "esn")) {
      hess_mode <- function(theta) {
        theta <- as.numeric(theta)
        binary_freeze(pars_to_x(theta, pt, x_map), binary$alt)
        fast_jacobian(joint_lp_grad, theta, method = hessian_method)
      }
    }
    run_engine <- engine_call
    if (binary_items) {
      # A pattern fit that did not converge makes the log-posterior inexact,
      # which explains a failed check of the gradient or the Hessian
      run_engine <- function(...) {
        binary_engine_call(
          ...,
          map = loading_map_name(pt),
          inexact = function() (binary$alt$not_conv %||% 0L) > 0L
        )
      }
    }
    run_engine_from <- function(init) {
      run_engine(
        lp = fns$lp,
        gr = fns$gr,
        init = init,
        hess_mode = hess_mode,
        gaussian_marginals = fp_idx,
        vb_correction = vb_correction,
        marginals = marginal_method,
        marginal_scan = marginal_scan,
        tk_fallback = marginal_laplace_fallback,
        cores = cores,
        control = engine_control,
        verbose = verbose,
        silent = silent
      )
    }
    core <- run_engine_from(init)
    # The covariates can move the factors further at the mode than at the start
    # values that the width of the grid came from. The fit then runs again from
    # its mode on a wider grid, which joint_lp() and joint_lp_grad() read.
    if (!is.null(binary_half)) {
      wider <- binary_wider_half(pars_to_x(core$mode, pt, x_map), binary)
      if (!is.null(wider)) {
        binary <- binary_setup(
          lavmodel,
          lavdata,
          binary_opts$nodes,
          binary_opts$link,
          half = wider
        )
        x_memo$pars <- NULL
        core <- run_engine_from(stats::setNames(
          as.numeric(core$mode),
          names(init)
        ))
      }
    }
    timing <- engine_timing(timing, core$timing)

    # Two-level fits under fixed.x get a theta-free shift that makes the
    # evidence (and the DIC below) conditional on the covariates.
    theta_mode <- if (isTRUE(ceq.simple)) {
      as.numeric(ceq.K %*% core$mode)
    } else {
      as.numeric(core$mode)
    }
    # Only the adaptive random-slope integral already conditions on the lags.
    loglik_x_adj <- if (!is.null(attr(lavcache, "latent_centring")$gh)) {
      0
    } else {
      twolevel_fixedx_loglik_adj(
        lavmodel,
        pars_to_x(theta_mode, pt, x_map),
        lavdata,
        lavsamplestats
      )
    }
    eng <- engine_fields(core, loglik_x_adj)
    # The locals that the rest of the fit reads: theta_star is the mode, and
    # theta_star_vbc the VB mean
    theta_star <- eng$theta_star_novbc
    theta_star_vbc <- eng$theta_star
    Omega <- eng$Omega
    opt <- eng$opt
    vb <- eng$vb
    mloglik <- eng$mloglik
    # Under the xcpc map the prior of a correlation block is the product of the
    # priors of its correlations on its PD set, and the log posterior uses it
    # unnormalised. The mass of the product on that set (cor_map_log_mass())
    # is taken off, so that mloglik is the evidence under the prior normalised
    # on the PD set. A block with no mass (NA) stays unnormalised. Without
    # priors there is nothing to normalise.
    cor_log_mass <- NULL
    if (isTRUE(add_priors) && identical(cor_map, "xcpc")) {
      cor_log_mass <- cor_map_log_mass(pt, has_random_slopes(lavmodel))
      failed <- is.na(cor_log_mass$log_mass) & cor_log_mass$method != "none"
      if (any(failed)) {
        failed_blocks <- cor_log_mass$block[failed]
        cli_warn(
          c(
            "{.code mloglik} leaves out the prior mass of
             {cli::qty(failed_blocks)}{?a correlation block/correlation blocks}
             on {?its/their} positive definite matrices, which could not be
             estimated.",
            "x" = "Block{?s}: {.val {failed_blocks}}.",
            "i" = "{.code mloglik} then uses the priors of these correlations
                   unnormalised, as under {.code cor_map = \"tanh\"}."
          ),
          class = "inlavaan_cor_mass_na"
        )
      }
      mloglik <- mloglik - sum(cor_log_mass$log_mass, na.rm = TRUE)
    }
    approx_data <- eng$approx_data
    visual_debug <- eng$visual_debug
    if (ceq.simple) {
      theta_star_trans <- pars_to_x(
        as.numeric(ceq.K %*% theta_star_vbc),
        pt,
        x_map
      )
    } else {
      theta_star_trans <- pars_to_x(theta_star_vbc, pt, x_map)
    }
    timing <- add_timing(timing, "loglik")

    # A mode at the edge of the positive definite correlation matrices (tanh
    # map only) makes the checks of the grid, the gradient and the ridge bend
    # misleading. warn_fit_diagnostics() names the edge in their place.
    cor_edge <- NULL
    if (cor_map == "tanh" && !isTRUE(cov_as_cor)) {
      theta_full <- if (ceq.simple) {
        as.numeric(ceq.K %*% theta_star)
      } else {
        theta_star
      }
      eig_min <- cor_edge_min_eigen(pars_to_x(theta_full, pt, x_map), lavmodel)
      cor_edge <- list(
        min_eigen = eig_min,
        at_edge = isTRUE(eig_min < cor_edge_level)
      )
    }
    if (
      binary_items &&
        binary_opts$inner == "quadrature" &&
        !isTRUE(cor_edge$at_edge)
    ) {
      warn_binary_grid(pars_to_x(theta_star, pt, x_map), binary)
    }
    if (
      !is.null(binary_half) && isTRUE(add_priors) && threshold_prior == "zero"
    ) {
      warn_binary_centre(as.numeric(theta_star), Omega, pt, lavdata)
    }

    post_marg <- function(j, g, g_prime, ginv, ginv_prime, transform) {
      if (transform == "asin") {
        sn <- sample_params_marginals(
          theta_star_vbc,
          Omega,
          marginal_method,
          approx_data
        )[j, ]
        post_marg_angle(
          sn[["xi"]],
          sn[["omega"]],
          sn[["alpha"]],
          map = loading_map_name(pt)
        )
      } else if (marginal_method == "skewnorm") {
        post_marg_skewnorm(
          j = j,
          g = g,
          g_prime = g_prime,
          ginv = ginv,
          ginv_prime = ginv_prime,
          transform = transform,
          theta_star = theta_star_vbc,
          Omega = Omega,
          sn_params = approx_data
        )
      } else {
        post_marg_marggaus(
          j = j,
          g = g,
          g_prime = g_prime,
          ginv = ginv,
          ginv_prime = ginv_prime,
          transform = transform,
          theta_star = theta_star_vbc,
          Omega = Omega
        )
      }
    }
    postmargres <- Map(
      f = post_marg,
      j = seq_len(m),
      g = pt$g[PTFREEIDX],
      g_prime = pt$g_prime[PTFREEIDX],
      ginv = pt$ginv[PTFREEIDX],
      ginv_prime = pt$ginv_prime[PTFREEIDX],
      transform = partable_transform_type(pt$mat[PTFREEIDX])
    )
    # With cor_marginals = "scan", each correlation of a block of the xcpc map
    # that is reported as a correlation and is not exact in the order of the
    # fit takes the marginal of its own coordinate in a reordered block (see
    # cor_map_scans()), in place of the summary from the draws. Its time counts
    # with the marginals.
    # With Gaussian marginals "scan" acts as "hybrid": the Gaussian of the
    # reordered Laplace approximation has no skew, and it was no closer to
    # MCMC than the draws, and further for skewed correlations.
    cor_scans <- NULL
    if (
      identical(cor_marginals, "scan") &&
        identical(marginal_method, "skewnorm") &&
        !is.null(attr(pt, "cor_map"))
    ) {
      scan_rows <- cor_map_summary_rows(pt, cov_as_cor)
      if (length(scan_rows) > 0L) {
        cor_scans <- cor_map_scans(
          scan_rows,
          pt,
          lp = fns$lp,
          gr = fns$gr,
          mode = stats::setNames(as.numeric(theta_star), parnames),
          mean_vb = as.numeric(theta_star_vbc),
          Sigma = Omega,
          ctrl = check_control(engine_control),
          method = marginal_method,
          marginal_scan = marginal_scan,
          tk_fallback = marginal_laplace_fallback
        )
        for (nm in rownames(cor_scans)) {
          r <- match(nm, pt$names)
          postmargres[[pt$free[r]]] <- cor_scan_marginal(
            cor_scans[nm, ],
            pt,
            r,
            marginal_method
          )
        }
      }
    }
    timing <- add_timing(timing, "marginals")
    timing$marginals <- timing$marginals +
      core$timing[["marginals"]] +
      core$timing[["diagnostics"]]
    # The NORTA adjustment of the copula has ended, and its segment of the
    # timing is kept, at about zero, for the segments of earlier versions
    timing <- add_timing(timing, "norta")

    ## ----- Draw posterior samples (once) -------------------------------------
    has_extra_samp_work <- needs_draw_summaries ||
      any(c("ppp", "dic") %in% test_req)
    samp_env <- NULL
    if (!silent) {
      samp_stage <- if (has_extra_samp_work) {
        "Drawing from the posterior and summarising"
      } else {
        "Drawing from the posterior"
      }
      # The running line is cli's, and the line that ends it the engine's
      # (progress_done()), so that it looks like the lines of the engine's
      # stages: the same stream, symbols, colours of the theme and time.
      samp_start <- elapsed()
      samp_env <- environment()
      cli_progress_step("{samp_stage}.", spinner = TRUE, .envir = samp_env)
    }
    samp <- sample_params(
      theta_star = theta_star_vbc,
      Omega = Omega,
      method = marginal_method,
      approx_data = approx_data,
      pt = pt,
      lavmodel = lavmodel,
      nsamp = nsamp
    )
    theta_samp <- samp$theta_samp
    x_samp <- samp$x_samp
    vcov_x <- cov(x_samp)
    dimnames(vcov_x) <- list(parnames, parnames)
    timing <- add_timing(timing, "sampling")

    summ <- do.call(
      "rbind",
      Map(
        f = function(x, y) {
          out <- t(data.frame(x$summary))
          row.names(out) <- y
          out
        },
        x = postmargres,
        y = parnames
      )
    )
    summ <- cbind(
      summ,
      kld = vb$kld,
      vb_shift_sigma = vb$correction / sqrt(diag(Omega))
    )

    pdf_data <- lapply(postmargres, function(x) x$pdf_data)
    names(pdf_data) <- parnames

    coefs <- summ[, "Mean"]
    names(coefs) <- parnames

    summ <- as.data.frame(summ)
    summ$Prior <- pt$prior[PTFREEIDX]

    ## ----- Sampling for covariances and defined params -----------------------
    # cov_as_cor skips this re-derivation entirely: the per-axis marginal
    # already computed above (postmargres) is left as the final reported
    # value for these rows, which -- since g/ginv is atanh/tanh for
    # theta_cov/psi_cov exactly as for theta_cor/psi_cor -- is already the
    # correlation, not the covariance. Nothing upstream (pars_to_x(), priors,
    # gradients) reads cov_as_cor, so estimation is unaffected either way.
    # The rows of the xcpc map that are not exact (see cor_block_exact()) are
    # the exception: their marginal is that of a coordinate of the map, so they
    # are summarised from the draws below.
    # The draws behind each summary below are collected, so that the fit can
    # keep those that have no skew-normal fitted to them.
    derived_draws <- list()
    if (!isTRUE(cov_as_cor) && sum(pt$free > 0 & grepl("cov", pt$mat)) > 0) {
      if (marginal_method == "skewnorm" && isTRUE(sn_fit_sample)) {
        samp_cov <- sample_covariances_fit_sn(x_samp, pt)
        sn_rows <- approx_data_rows(lapply(samp_cov, `[[`, "sn_params"))
        approx_data <- rbind(approx_data, sn_rows)
      } else {
        samp_cov <- sample_covariances(x_samp, pt)
      }
      derived_draws$cov <- attr(samp_cov, "draws")

      for (cov_name in names(samp_cov)) {
        tmp_new_summ <- samp_cov[[cov_name]]$summary
        summ[cov_name, names(tmp_new_summ)] <- tmp_new_summ
        # keep the coefficient vector on the covariance scale too; the
        # per-parameter marginal mean is on the correlation (tanh) scale
        coefs[cov_name] <- tmp_new_summ[["Mean"]]
        pdf_data[[cov_name]] <- samp_cov[[cov_name]]$pdf_data
      }
    }

    # Under the xcpc map the coordinate of a correlation is not a function of
    # that correlation alone, so the correlations of its blocks (and with
    # cov_as_cor its covariances, as correlations) are summarised from the
    # draws (see R/cor-map.R), all but the exact ones and those with a
    # reordered scan above.
    cor_rows <- cor_map_summary_rows(pt, cov_as_cor, rownames(cor_scans))
    if (length(cor_rows) > 0L) {
      cor_draws <- cor_map_draws(theta_samp, pt, lavmodel, cor_rows, x_samp)
      derived_draws$cor <- cor_draws
      use_sn <- marginal_method == "skewnorm" && isTRUE(sn_fit_sample)
      summarise <- if (use_sn) summarise_cor_draws_sn else summarise_cor_draws
      cor_summ <- lapply(seq_len(ncol(cor_draws)), function(j) {
        summarise(cor_draws[, j])
      })
      names(cor_summ) <- colnames(cor_draws)
      if (use_sn) {
        sn_rows <- approx_data_rows(lapply(cor_summ, `[[`, "sn_params"))
        approx_data <- rbind(approx_data, sn_rows)
      }
      for (cor_name in names(cor_summ)) {
        tmp_new_summ <- cor_summ[[cor_name]]$summary
        summ[cor_name, names(tmp_new_summ)] <- tmp_new_summ
        coefs[cor_name] <- tmp_new_summ[["Mean"]]
        pdf_data[[cor_name]] <- cor_summ[[cor_name]]$pdf_data
      }
    }

    # The marginals of the centred intercepts are those of their centred
    # coordinates, so their raw values are summarised from a draw of their own,
    # larger than nsamp (see centring_nsamp). The summary of each is then moved
    # to the mean of a control variate, which takes out most of the Monte Carlo
    # error of the shift (see centring_draws()).
    int_rows <- centring_summary_rows(pt)
    if (length(int_rows) > 0L) {
      theta_own <- centring_own_draw(
        sample_params_marginals(
          theta_star_vbc,
          Omega,
          marginal_method,
          approx_data
        ),
        stats::cov2cor(Omega),
        pt,
        max(nsamp, centring_nsamp)
      )
      own <- centring_draws(
        theta_own,
        sample_params_means(theta_star_vbc, marginal_method, approx_data),
        pt
      )
      int_draws <- own$draws
      colnames(int_draws) <- pt$names[int_rows]
      int_means <- own$means
      use_sn <- marginal_method == "skewnorm" && isTRUE(sn_fit_sample)
      summarise <- if (use_sn) summarise_samples_sn else summarise_samples
      int_summ <- lapply(seq_len(ncol(int_draws)), function(j) {
        summarise(int_draws[, j])
      })
      delta <- int_means -
        vapply(int_summ, function(s) s$summary[["Mean"]], numeric(1))
      int_summ <- Map(shift_draw_summary, int_summ, delta)
      int_draws <- sweep(int_draws, 2L, delta, "+")
      names(int_summ) <- colnames(int_draws)
      if (use_sn) {
        sn_rows <- approx_data_rows(lapply(int_summ, `[[`, "sn_params"))
        approx_data <- rbind(approx_data, sn_rows)
      }
      derived_draws$centring <- int_draws
      for (int_name in names(int_summ)) {
        tmp_new_summ <- int_summ[[int_name]]$summary
        summ[int_name, names(tmp_new_summ)] <- tmp_new_summ
        coefs[int_name] <- tmp_new_summ[["Mean"]]
        pdf_data[[int_name]] <- int_summ[[int_name]]$pdf_data
      }
    }
    timing <- add_timing(timing, "covariances")

    # Defined parameters
    def_undefined <- NULL
    if (any(pt$op == ":=")) {
      if (marginal_method == "skewnorm" && isTRUE(sn_fit_sample)) {
        defpars <- get_defpars(x_samp, pt, lavmodel, summarise_samples_sn)
        sn_rows <- approx_data_rows(lapply(defpars, `[[`, "sn_params"))
        approx_data <- rbind(approx_data, sn_rows)
      } else {
        defpars <- get_defpars(x_samp, pt, lavmodel)
      }
      def_undefined <- attr(defpars, "undefined")
      derived_draws$def <- attr(defpars, "draws")

      for (def_name in names(defpars)) {
        tmp_new_summ <- defpars[[def_name]]$summary
        summ[def_name, names(tmp_new_summ)] <- tmp_new_summ
        pdf_data[[def_name]] <- defpars[[def_name]]$pdf_data
      }
    }

    # Composite variances and intercepts are functions of the weights, so their
    # posteriors come from the draws in the same way.
    if (length(composite_derived_rows(pt)) > 0L) {
      comp_draws <- composite_derived_draws(x_samp, pt, lavmodel)
      derived_draws$comp <- comp_draws
      use_sn <- marginal_method == "skewnorm" && isTRUE(sn_fit_sample)
      summarise <- if (use_sn) summarise_samples_sn else summarise_samples
      comp_summ <- lapply(seq_len(ncol(comp_draws)), function(j) {
        summarise(comp_draws[, j])
      })
      names(comp_summ) <- colnames(comp_draws)
      if (use_sn) {
        sn_rows <- approx_data_rows(lapply(comp_summ, `[[`, "sn_params"))
        approx_data <- rbind(approx_data, sn_rows)
      }
      for (comp_name in names(comp_summ)) {
        tmp_new_summ <- comp_summ[[comp_name]]$summary
        summ[comp_name, names(tmp_new_summ)] <- tmp_new_summ
        pdf_data[[comp_name]] <- comp_summ[[comp_name]]$pdf_data
      }
    }
    timing <- add_timing(timing, "definedpars")

    ## ----- Draws behind summaries with no fitted marginal --------------------
    summary_draws <- keep_unfitted_draws(
      derived_draws,
      approx_data,
      m,
      nrow(x_samp),
      rownames(summ)
    )

    ## ----- Compute ppp and dic -----------------------------------------------
    ppp <- ppp_pairs <- dic_list <- NULL
    skipped <- c(rs_skipped, binary_skipped)
    if (any(c("ppp", "dic") %in% test_req)) {
      if (!silent) {
        samp_stage <- paste0(
          "Computing fit indices (",
          paste(toupper(intersect(c("ppp", "dic"), test_req)), collapse = "/"),
          ")"
        )
        cli_progress_update(.envir = samp_env)
      }
      fixed_both <- if (lavdata@nlevels > 1L) ppp2l_fixed_both(lavdata)
      if ("ppp" %in% test_req && length(fixed_both) > 0L) {
        # nocov start -- lavaan models a covariate at both levels, so it does
        # not mark one as fixed at both today.
        msg <- paste0(
          "The two-level PPP draws its replicate data given the fixed ",
          "covariates of each level, and ",
          paste(fixed_both, collapse = ", "),
          " is fixed at both levels."
        )
        cli_warn(c(
          "Skipping the PPP requested through {.arg test}.",
          "x" = cli_escape(msg),
          "i" = "The rest of the fit is unaffected."
        ))
        skipped <- c(skipped, ppp = msg)
        # nocov end
      } else if ("ppp" %in% test_req && lavdata@nlevels > 1L) {
        n_ppp <- min(nrow(x_samp), floor(ppp_nsamp))
        ppp <- get_ppp_twolevel(
          x_samp = x_samp[seq_len(n_ppp), , drop = FALSE],
          lavmodel = lavmodel,
          lavsamplestats = lavsamplestats,
          lavdata = lavdata,
          method = ppp_method,
          cli_env = samp_env
        )
        if (is.na(ppp)) {
          skipped <- c(skipped, ppp = "No posterior draw could be scored.")
          ppp <- NULL
        }
      }
      # The single-level PPP and the DIC take one pass over the draws (see
      # score_draws()). The two-level PPP above has its own draws and fits.
      ppp_plan <- NULL
      if (binary_items) {
        scored <- binary_score_draws(
          bin = binary,
          lavmodel = lavmodel,
          lavdata = lavdata,
          x_samp = x_samp,
          theta_samp = theta_samp,
          x_hat = pars_to_x(theta_star_vbc, pt, x_map),
          mode = theta_star,
          Omega = Omega,
          ppp = "ppp" %in% test_req,
          dic = "dic" %in% test_req,
          cli_env = samp_env,
          x_mode = pars_to_x(theta_star, pt, x_map)
        )
        # [[ ]], because $ would match ppp_pairs when the PPP is skipped
        ppp <- scored[["ppp"]]
        ppp_pairs <- scored[["ppp_pairs"]]
        dic_list <- scored[["dic"]]
        skipped <- c(skipped, scored[["skipped"]])
      } else if ("ppp" %in% test_req && lavdata@nlevels == 1L) {
        ppp_plan <- ppp_setup(lavmodel, lavsamplestats, lavdata, lavpartable)
      }
      if (!binary_items && (!is.null(ppp_plan) || "dic" %in% test_req)) {
        scored <- score_draws(
          x_samp = x_samp,
          theta_star = theta_star_vbc,
          pt = pt,
          lavmodel = lavmodel,
          lavsamplestats = lavsamplestats,
          lavdata = lavdata,
          lavoptions = lavoptions,
          lavcache = lavcache,
          fiml = fiml,
          multilevel = multilevel,
          loglik_x_adj = loglik_x_adj,
          ppp_plan = ppp_plan,
          dic = "dic" %in% test_req,
          cli_env = samp_env
        )
        if (!is.null(ppp_plan)) {
          ppp <- scored$ppp
        }
        dic_list <- scored$dic
      }
    }
    timing <- add_timing(timing, "test")

    ## ----- Fit-time LOO and WAIC ---------------------------------------------
    # Minimal internal view of the fit for the casewise machinery
    fit_cache <- if (latent_centring || has_random_slopes(lavmodel)) lavcache
    int_fit <- list(
      partable = pt,
      lavmodel = lavmodel,
      lavdata = lavdata,
      lavcache = fit_cache,
      lavsamplestats = lavsamplestats,
      theta_star = as.numeric(theta_star_vbc),
      Omega = Omega,
      marginal_method = marginal_method,
      approx_data = approx_data,
      nsamp = nsamp,
      binary = if (binary_items) binary_record(binary)
    )
    # LOO and WAIC are one Taylor pass (waic_from_taylor() reads the per-unit
    # quantities inlav_loo() already computed), so asking for either atom
    # computes and stores both, with no time budget. A model the casewise
    # machinery rejects (check_loo_model(), called inside inlav_loo()) warns
    # and skips them rather than failing the whole fit; the reason is kept in
    # the `test` record below rather than only in the transient warning.
    loo_res <- waic_res <- NULL
    if (any(c("loo", "waic") %in% test_req)) {
      if (!silent) {
        samp_stage <- "Computing Taylor LOO and WAIC"
        cli_progress_update(.envir = samp_env)
      }
      loo_try <- tryCatch(
        inlav_loo(
          int = int_fit,
          eff_cores = resolve_loo_cores(cores),
          verbose = FALSE,
          warn_route_b = FALSE
        ),
        error = function(e) e
      )
      if (inherits(loo_try, "error")) {
        # The warning shows the reason as bullets, and the record keeps it as
        # one line.
        reason <- loo_refusal_bullets(loo_try)
        cli_warn(c(
          "Skipping the LOO and WAIC requested through {.arg test}.",
          reason,
          "i" = "The rest of the fit is unaffected."
        ))
        msg <- gsub("\\s+", " ", paste(reason, collapse = " "))
        skipped <- c(skipped, loo = msg, waic = msg)
      } else {
        loo_res <- loo_try
        timing <- add_timing(timing, "loo")
        waic_res <- waic_from_taylor(loo_res)
        timing <- add_timing(timing, "waic")
      }
    }

    computed <- test_atoms[c(
      !is.null(ppp),
      !is.null(dic_list),
      !is.null(loo_res),
      !is.null(waic_res)
    )]
    test_rec <- list(
      requested = test_requested,
      computed = computed,
      skipped = skipped
    )

    if (!silent) {
      # Close the sampling step with an overview; the specific fit measures
      # computed are listed on a separate info line below
      fit_measures <- toupper(computed)
      samp_done <- if (
        needs_draw_summaries || any(c("ppp", "dic") %in% computed)
      ) {
        paste0("Summarised ", hl_count(nsamp), " draws from the posterior")
      } else {
        paste0("Obtained ", hl_count(nsamp), " draws from the posterior")
      }
      cli_progress_done(.envir = samp_env, result = "clear")
      prog <- progress_new(show = TRUE)
      progress_done(prog, samp_done, elapsed() - samp_start)
      if (length(fit_measures)) {
        progress_note(
          prog,
          paste0(
            "Computed posterior fit measures: ",
            paste(fit_measures, collapse = ", "),
            "."
          )
        )
      }
    }

    ## ----- Output ------------------------------------------------------------
    # Latent and residual covariance matrices: positive definite at the
    # estimates and in the draws? Under cov_as_cor the estimates of the
    # covariance rows are correlations, so only the draws are checked.
    cov_pd <- cov_pd_check(
      x_est = if (isTRUE(cov_as_cor)) NULL else coefs,
      x_samp = x_samp,
      lavmodel = lavmodel
    )

    out <- list(
      coefficients = coefs,
      mloglik = mloglik,
      # log of the prior mass of each block of the xcpc map on its PD set,
      # taken off mloglik (see cor_map_log_mass()), or NULL
      cor_log_mass = cor_log_mass,
      DIC = dic_list,
      summary = summ,
      ppp = ppp,
      # The PPP of each pair of items of a binary model, or NULL
      ppp_pairs = ppp_pairs,
      loo = loo_res,
      waic = waic_res,
      # The last default LOO pass, shared by loo() and waic() (R/loo-cache.R)
      loo_cache = loo_cache_new(),
      test = test_rec,
      # The link and the inner integral of a model of binary items, or NULL
      binary = int_fit$binary,
      # Constants since 0.4.0, kept for code that reads them: the mode is
      # found by nlminb(), and the draws use the copula with no NORTA
      optim_method = "nlminb",
      marginal_method = marginal_method,
      cov_as_cor = isTRUE(cov_as_cor),
      samp_copula = TRUE,
      samp_norta = FALSE,
      theta_star_novbc = as.numeric(theta_star),
      theta_star = as.numeric(theta_star_vbc),
      Omega = Omega,
      R_star = NULL,
      vcov_x = vcov_x,
      theta_star_trans = theta_star_trans,
      approx_data = approx_data,
      nsamp = nsamp,
      pdf_data = pdf_data,
      def_undefined = def_undefined,
      summary_draws = summary_draws,
      # The marginals of the correlations from reordered scans, with
      # cor_marginals = "scan" (see cor_map_scans()), or NULL
      cor_scans = cor_scans,
      # The intercepts held in centred coordinates (see R/centring.R). Their
      # first rows of approx_data are the marginals of these coordinates.
      centred = centring_stamp(pt),
      partable = pt,
      lavmodel = lavmodel,
      lavsamplestats = lavsamplestats,
      lavdata = lavdata,
      lavcache = fit_cache,
      opt = opt,
      timing = timing[-1], # remove start.time
      visual_debug = visual_debug,
      vb = vb,
      cov_pd = cov_pd,
      cor_edge = cor_edge,
      call = mc,
      version = as.character(utils::packageVersion("INLAvaan")),
      # The engine's own record of the fit
      engine = eng$engine
    )
    class(out) <- "inlavaan_internal"
    if (binary_items) {
      out <- binary_add_residuals(out)
    }

    # Warn (once, consolidated) if the convergence/approximation diagnostics
    # look off; see warn_fit_diagnostics() for the checks and thresholds
    flagged <- warn_fit_diagnostics(out)
    # The number of issues the warning flagged, for the header of summary()
    out$n_flagged <- sum(names(flagged) == "x")
    # The checks of the model (identification, a variance at zero, a negative
    # pD) warn on their own; see model_checks() in R/model-checks.R
    out$model_checks <- model_checks(out)
    warn_model_checks(out$model_checks)
    if (!is.null(binary_marker)) {
      pt_marker <- inlavaanify_partable(
        fit0_report@ParTable,
        dp,
        fit0_report@Data,
        fit0_report@Options
      )
      out <- binary_marker_report(out, fit0_report, pt_marker, binary_marker)
      fit0 <- fit0_report
    }
    # Filled last, so that it holds the fit-time warning too
    out$warnings <- fit_warnings

    if (debug) {
      return(out)
    } else {
      out <- create_lav_from_inlavaan_internal(fit0, out)
      return(new("INLAvaan", out))
    }
  })
}

#' Fit an Approximate Bayesian Confirmatory Factor Analysis Model
#'
#' Fit an Approximate Bayesian Confirmatory Factor Analysis Model
#'
#' The [acfa()] function is a wrapper for the more general [inlavaan()]
#' function, using the following default arguments:
#'   - `int.ov.free = TRUE`
#'   - `int.lv.free = FALSE`
#'   - `auto.fix.first = TRUE` (unless `std.lv = TRUE`)
#'   - `auto.fix.single = TRUE`
#'   - `auto.var = TRUE`
#'   - `auto.cov.lv.x = TRUE`
#'   - `auto.efa = TRUE`
#'   - `auto.th = TRUE`
#'   - `auto.delta = TRUE`
#'   - `auto.cov.y = TRUE`
#'   - `auto.cov.rv = FALSE`, where lavaan knows the option: a random slope is
#'     not correlated with the other random effects of the between level, as
#'     in lavaan 0.7-3 and earlier
#'
#' For further information regarding these arguments, please refer to the
#' [lavaan::lavOptions()] documentation.
#'
#' @inherit inlavaan params return seealso
#' @example inst/examples/ex-cfa.R
#' @export
acfa <- function(
  model,
  data = NULL,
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
) {
  sc <- check_wrapper_call(sys.call(), "acfa")
  sc[["model.type"]] <- quote("cfa")
  sc[[1L]] <- quote(INLAvaan::inlavaan)
  eval(sc, parent.frame())
}

#' Fit an Approximate Bayesian Structural Equation Model
#'
#' Fit an Approximate Bayesian Structural Equation Model
#'
#' The [asem()] function is a wrapper for the more general [inlavaan()]
#' function, using the following default arguments:
#'   - `int.ov.free = TRUE`
#'   - `int.lv.free = FALSE`
#'   - `auto.fix.first = TRUE` (unless `std.lv = TRUE`)
#'   - `auto.fix.single = TRUE`
#'   - `auto.var = TRUE`
#'   - `auto.cov.lv.x = TRUE`
#'   - `auto.efa = TRUE`
#'   - `auto.th = TRUE`
#'   - `auto.delta = TRUE`
#'   - `auto.cov.y = TRUE`
#'   - `auto.cov.rv = FALSE`, where lavaan knows the option: a random slope is
#'     not correlated with the other random effects of the between level, as
#'     in lavaan 0.7-3 and earlier
#'
#' For further information regarding these arguments, please refer to the
#' [lavaan::lavOptions()] documentation.
#'
#' @inherit inlavaan params return seealso
#' @example inst/examples/ex-sem.R
#' @export
asem <- function(
  model,
  data = NULL,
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
) {
  sc <- check_wrapper_call(sys.call(), "asem")
  sc[["model.type"]] <- quote("sem")
  sc[[1L]] <- quote(INLAvaan::inlavaan)
  eval(sc, parent.frame())
}

#' Fit an Approximate Bayesian Growth Curve Model
#'
#' Fit an Approximate Bayesian Growth Curve Model
#'
#' The [agrowth()] function is a wrapper for the more general [inlavaan()]
#' function, using the following default arguments:
#'   - `meanstructure = TRUE`
#'   - `int.ov.free = FALSE`
#'   - `int.lv.free = TRUE`
#'   - `auto.fix.first = TRUE` (unless `std.lv = TRUE`)
#'   - `auto.fix.single = TRUE`
#'   - `auto.var = TRUE`
#'   - `auto.cov.lv.x = TRUE`
#'   - `auto.efa = TRUE`
#'   - `auto.th = TRUE`
#'   - `auto.delta = TRUE`
#'   - `auto.cov.y = TRUE`
#'   - `auto.cov.rv = FALSE`, where lavaan knows the option: a random slope is
#'     not correlated with the other random effects of the between level, as
#'     in lavaan 0.7-3 and earlier
#'
#' @inherit inlavaan params return seealso
#' @example inst/examples/ex-growth.R
#' @export
agrowth <- function(
  model,
  data = NULL,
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
) {
  sc <- check_wrapper_call(sys.call(), "agrowth")
  sc[["model.type"]] <- quote("growth")
  sc[[1L]] <- quote(INLAvaan::inlavaan)
  eval(sc, parent.frame())
}
