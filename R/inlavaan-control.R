#' Tuning of an INLAvaan fit
#'
#' @description
#' Builds the `control` list of [inlavaan()], [acfa()], [asem()] and
#' [agrowth()]: the limits of the search for the posterior mode, of the VB
#' correction and of the skew-normal scans, settings for checks and
#' development, and `threshold_prior`, which is part of the model. The defaults
#' suit most fits, so most users never need it. A plain list with some of these
#' names works too, and is checked by the same rules:
#' `control = list(n_grid = 31)` is the same as
#' `control = inlavaan_control(n_grid = 31)`.
#'
#' @param mode_maxit,mode_maxeval The largest number of iterations, and of
#'   evaluations of the log-posterior, of the search for the posterior mode by
#'   [stats::nlminb()] (its `iter.max` and `eval.max`). When the search stops
#'   short of the mode, it starts once more from where it stopped, with each
#'   parameter scaled by its curvature and the same limits.
#' @param mode_tol The relative tolerance of the search for the posterior mode
#'   (the `rel.tol` of [stats::nlminb()]).
#' @param vb_maxit,vb_tol The largest number of iterations, and the tolerance
#'   in posterior SDs, of the fixed-point iteration of the VB correction. They
#'   act with `vb_correction = "full"`, and on the solve that follows a failed
#'   check of the default one-step correction. A first step below `vb_tol` in
#'   every parameter is not checked.
#' @param vb_budget The cap on the solve that follows a failed check of the
#'   default one-step correction. The solve and the two passes of the check
#'   together take at most `vb_budget` times the evaluations of the
#'   log-posterior, of its gradient and of the Hessian that the search for the
#'   posterior mode and the Hessian made, in passes of the rule of 2m + 1
#'   gradients each, for m parameters. Default 2. `1` is the cap of
#'   earlier development versions, `Inf` lifts the cap, so that the solve
#'   stops only at `vb_tol` or after `vb_maxit` iterations, and `0` leaves a
#'   flagged fit at its mode. A single number of at least 0. A fit that passes
#'   the check does not depend on it. The cap scales with the cost of the
#'   search for the mode, so a search from a good start, as in a warm-started
#'   [update()], leaves less room for the solve. For a model with a saturated mean
#'   structure (see `vb_correction` in [inlavaan()]), or with
#'   `hessian = "forward"`, INLAvaan gives the engine the Hessian at the mode,
#'   and the cap counts it as the evaluations of the central differences that
#'   it replaces. So the cap, and a solve that reaches it, almost always do not
#'   depend on how that Hessian was taken.
#' @param n_grid The number of points of the scan of each skew-normal
#'   marginal, over 4 posterior SDs on each side of the mode. At least 7. The
#'   default is 21, and 11 for a model with binary items. It replaces the
#'   deprecated argument `sn_fit_ngrid` of [inlavaan()].
#' @param log_threshold Points of the scan whose log-posterior falls more than
#'   this below the maximum are left out of the skew-normal fit. The five
#'   highest points are always kept. A single negative number. It replaces the
#'   deprecated argument `sn_fit_logthresh` of [inlavaan()].
#' @param nlminb A named list of other controls of [stats::nlminb()] for the
#'   search for the posterior mode, such as `trace = 1`, which prints its
#'   iterations, or `abs.tol`. Its `iter.max`, `eval.max` and `rel.tol` stand
#'   in for `mode_maxit`, `mode_maxeval` and `mode_tol`, which must then not
#'   be set too. It does not reach the optimiser that the VB correction falls
#'   back to.
#' @param hessian How the Hessian at the posterior mode is differenced from the
#'   analytic gradient. `"central"` (default) costs two gradient evaluations
#'   per parameter. `"forward"` costs about half as much but is less accurate,
#'   and suits models with many parameters and large samples. It replaces the
#'   deprecated argument `hessian_method` of [inlavaan()].
#' @param debug Logical. With `TRUE`, the fit returns its internal list (see
#'   [get_inlavaan_internal()]) instead of an [INLAvaan] object, for
#'   development. Default `FALSE`. It replaces the deprecated argument `debug`
#'   of [inlavaan()].
#' @param add_priors Logical. With `FALSE`, the log-posterior leaves out the
#'   priors, so that the posterior mode is the maximum likelihood estimate.
#'   Only the mode is meaningful then. Default `TRUE`. It replaces the
#'   deprecated argument `add_priors` of [inlavaan()].
#' @param centring Logical. With `TRUE` (default), the approximation holds some
#'   free intercepts in other coordinates, and the model stays the same. An
#'   intercept moves when a mean that is not zero reaches its variable through
#'   the coefficients of the model: the mean of an exogenous observed
#'   covariate (with `fixed.x = TRUE` or `FALSE`, or `conditional.x = TRUE`),
#'   the intercept of an observed variable that predicts other variables, or
#'   the mean or intercept of a latent variable. A fixed mean, such as that of
#'   a covariate under `fixed.x = TRUE`, counts unless it is zero up to
#'   rounding (below about `1.5e-8`). So a covariate centred over other rows
#'   than those that the fit uses still moves the intercepts. The intercept is
#'   then held at the implied mean of its variable, or near it: an intercept
#'   held equal across groups takes the shift of its first group, and a
#'   variable on a feedback loop does not pass its mean on. Without this, such
#'   an intercept and the coefficients on the path are almost collinear, and
#'   their posterior SDs come out too small. The change of coordinates has
#'   Jacobian 1, so the exact posterior, its mode and the marginal likelihood
#'   do not change. Their approximations do, so the reported marginal
#'   log-likelihood can move a little. The data, the priors and every reported
#'   value stay on the raw scale: the summary, [parameterestimates()],
#'   `coef()`, [sampling()], [predict()], [loo()], [waic()] and [simulate()]
#'   use the raw intercepts. The summaries of these intercepts come from
#'   posterior draws of their own: 20000 draws from the same approximation, or
#'   `nsamp` when that is larger. This draw computes no likelihood, and it
#'   leaves the random numbers of the rest of the fit as they are, so `nsamp`
#'   sets only the other draws, and such a fit needs none of them. Their SDs,
#'   quantiles and fitted skew-normal marginals carry the Monte Carlo error of
#'   this draw. On the models checked, the error (one SD) of the 2.5% and
#'   97.5% points was at most 0.024 posterior SDs, where 1000 draws gave up to
#'   0.10, and a skew-normal fitted to 1000 nearly normal draws could take a
#'   skew that the posterior does not have. Most of the cost of the draw is
#'   that of the skew-normal fits to it, and on these models it took from 2%
#'   to 19% of the time of the fit.
#'   Their means come from a control variate. Their Monte Carlo error is 0 for
#'   an indicator whose loading is fixed, and small for the others: in a MIMIC
#'   model with a covariate mean near 13, 0.13% of the posterior SD of an
#'   intercept. The means implied at the estimates, as in `fitted()` and
#'   `residuals()`, carry this error too, and there it was about 1.6% of their
#'   own, much smaller, posterior SD. The internal values
#'   hold the centred value of such an intercept: the `start` of [inlavaan()],
#'   the `theta` of [loo()], `sampling(type = "theta")`,
#'   `vcov(type = "theta")`, the `"truth_theta"` of [simulate()],
#'   `diagnostics(type = "param")`, the column `par` of `lavaan::parTable()`,
#'   and the first rows of `approx_data` (see [get_inlavaan_internal()]). Only
#'   single-level ML fits with a mean structure and without composites or
#'   thresholds are centred, and models of binary items with covariates. In
#'   these, each threshold that a covariate reaches through its factor is held
#'   at the means of the covariates. Where its prior is does not depend on
#'   `centring`, but on `threshold_prior`. The mean of a threshold is the plain
#'   mean of the draws of its own, with a Monte Carlo error of 0.7% of its
#'   posterior SD. `FALSE` keeps every intercept as it is, as in INLAvaan 0.4.0,
#'   for comparisons and bug reports.
#' @param cor_map How the free correlations of a block are held. A block is a
#'   set of variables of one matrix (the residual covariances of indicators, or
#'   the covariances of the latent variables and of the observed variables next
#'   to them, such as observed outcomes) in one group or level that free
#'   covariances connect.
#'   With `"xcpc"`, each block of two or more free correlations goes
#'   through the extended CPC map, so that its correlation matrix at the mode
#'   and in every draw is positive definite (up to rounding: very close to the
#'   boundary a matrix can round to a singular one), with the
#'   covariances that the model does not name held at exactly zero, for any
#'   pattern of them. The prior of the block is the product of the priors of
#'   its correlations, restricted to the positive definite matrices, and the
#'   marginal log-likelihood normalises it there: it takes off the log of the
#'   mass of the product on those matrices. With `beta(1,1)` priors, the
#'   default, this is a closed form for a dense block (-0.48 for three
#'   variables, -3.82 for five), for every other block whose pattern is
#'   chordal, and for a 4-cycle. Otherwise it is computed on a fixed lattice of
#'   points, and for a large block with informative priors by simulation with
#'   fixed random numbers. A mass that
#'   cannot be found accurately is left out, with a warning. On four models
#'   with bridge-sampling references the marginal log-likelihood was then
#'   within 0.1 to 0.5 of the reference, against 0.6 to 3.2 under `"tanh"`,
#'   whose constant depends on the whole model and is left out. With
#'   `"tanh"` (default), each correlation is the hyperbolic tangent of its own
#'   coordinate, as up to INLAvaan 0.4.2, and a block can leave the positive
#'   definite matrices. `"xcpc"` is planned to become the default in a later
#'   version. A block of one pair has the same map under both, and under
#'   `"xcpc"` a normal or gamma prior on it is normalised on (-1, 1). A block
#'   keeps `"tanh"` when one of its covariances is held equal to another
#'   parameter, is named in a constraint or in a wiggle set, or when a
#'   covariance of one of its variables is fixed at a value other than
#'   zero, and so does every block of a model with composites or random
#'   slopes. The fit then warns. Such a block can leave the positive definite matrices, and the
#'   marginal log-likelihood does not normalise its prior. Under `"xcpc"`, the
#'   covariances of a block are summarised from the posterior draws, and its
#'   correlations as `cor_marginals` says. The internal values of
#'   their rows are the coordinates of the map, which are the inverse
#'   hyperbolic tangents of the correlations only for the exact correlations
#'   (see `cor_marginals`).
#'   The prior draws of [sampling()] and [simulate()] with `prior = TRUE`
#'   follow the restricted prior: by rejection while it accepts often, and
#'   otherwise by a Gibbs sampler on the restricted prior (with `beta(1,1)`
#'   priors, for a dense block of four or more variables).
#'   The map takes the variables of a block in an order. A dense block takes
#'   them in the order in which they first appear in the covariances of the
#'   model, which for latent variables is the order of their definitions when
#'   the syntax names none of their covariances. A
#'   block that is not dense takes the order with the fewest solved entries
#'   (entries of the map that are derived from the others, the fill-in of the
#'   pattern), then the most exact correlations (see `cor_marginals`), so that
#'   the fewest come from the draws. Ties go to the order closest to that of a
#'   maximum cardinality search, which follows the syntax order where it can.
#'   A block whose
#'   pattern is chordal has an order with no solved entry, and in it the
#'   coordinates are partial correlations. For example, the covariances 1-2,
#'   2-3 and 3-4 have no solved entry in either the order 1, 2, 3, 4 or the
#'   order 1, 4, 2, 3, and one exact correlation in the first against two in
#'   the second. The fit chooses this order before it starts, from every order
#'   up to six variables. Above six it takes the order of a maximum
#'   cardinality search, with ties to the syntax order, which has no solved
#'   entry when the pattern is chordal. A dense block has no solved entry and
#'   d - 1 exact correlations in any order. `cor_order` changes this rule. The
#'   exact posterior does not
#'   depend on the order, but its approximation does, a little. On
#'   five-factor CFAs with factor correlations of 0.6 to 0.8 and n = 100,
#'   other orders of a dense block moved the posterior means of the factor
#'   correlations by up to 0.12 posterior SDs, their 2.5% quantiles by up to
#'   0.4, and the marginal log-likelihood by up to 0.2.
#'   Far from the positive definite boundary the order made no measurable
#'   difference. To change the order of a dense block, write the model in
#'   another order.
#' @param cor_order The rule for the order of the variables of a block of the
#'   xcpc map (see `cor_map`). With `"fill"` (default), a block takes the order
#'   with the fewest solved entries, then the most exact correlations, with
#'   ties as `cor_map` says. With `"exact"`, the most exact correlations come
#'   first and
#'   the fewest solved entries second, so that fewer correlations come from the
#'   draws under `cor_marginals = "hybrid"`, at the cost of solved entries in
#'   some blocks. With `"syntax"`, every block takes the syntax order, with no
#'   reordering, even where another order has fewer solved entries. Under all
#'   three, a dense block takes the syntax order, and under `"fill"` and
#'   `"exact"` a block of more than six variables takes the order of a maximum
#'   cardinality search. The map is a bijection in every order, so every rule
#'   gives the same model and the same exact posterior. Only the coordinates of
#'   the approximation change. Without `cor_map = "xcpc"` this entry has no
#'   effect, and the fit warns.
#' @param cor_marginals How the marginals of the correlations of the blocks of
#'   the xcpc map are found (see `cor_map`). Without `cor_map = "xcpc"` this
#'   entry has no effect, and the fit warns. An exact correlation is the
#'   hyperbolic tangent of one coordinate of the map, so its marginal is the
#'   skew-normal fitted to the scan of that coordinate, mapped by the
#'   hyperbolic tangent, at no cost. In a dense block of d variables these are
#'   the d - 1 correlations of its first variable, of d(d - 1)/2. In a block
#'   that is not dense they depend on the pattern and on the order
#'   (see `cor_map` and `cor_order`). Each other correlation
#'   depends on several coordinates. With `"hybrid"` (default), those are
#'   summarised from the posterior draws, by a skew-normal fitted to their
#'   inverse hyperbolic tangents (or, with `marginal_method = "gaussian"` or
#'   `sn_fit_sample = FALSE`, by the draws themselves). `"scan"` is
#'   experimental: its method and results may change in a later version. With
#'   `"scan"`, the block is reordered so that each of them is the hyperbolic tangent of
#'   one coordinate, and that coordinate gets a scan and a skew-normal fit of
#'   its own, as the coordinates of the fit do, so that no correlation comes
#'   from the draws. The posterior of the block is the same in every order,
#'   and the Laplace approximation is carried to the reordered coordinates,
#'   not found again. A dense block of d variables takes d - 2 orders, and on
#'   a five-factor CFA the scans added about a quarter to the time of the fit.
#'   The summaries are then deterministic. On five-factor CFAs at the positive
#'   definite boundary they were closer to MCMC than those from the draws on
#'   average (Kolmogorov-Smirnov distance 0.016 against 0.028, and a mean
#'   error of the mean, the SD and the 95% limits of 0.09 against 0.13
#'   posterior SDs), but not for every correlation. With
#'   `marginal_method = "gaussian"`, `"scan"` acts as `"hybrid"`: the
#'   Gaussian of a reordered Laplace approximation carries no skew, and it
#'   was no closer to MCMC than the draws (a mean error of 0.15 against 0.14
#'   posterior SDs) and further for the most skewed correlations. A
#'   correlation that cannot be scanned, or whose scan has an NMAD above 0.1 or
#'   an unscanned mass above 0.05 (see [diagnostics()]), is summarised from the
#'   draws. The
#'   marginals are kept in the element `cor_scans` of
#'   [get_inlavaan_internal()]. Only [coef()], the summaries of [summary()] and
#'   [parameterestimates()], and the densities of [plot()] come from these
#'   marginals. The draws of
#'   [sampling()], and the quantities computed from them, such as
#'   [standardisedsolution()] and the `:=` parameters, keep the joint draws of
#'   the fit. Their marginal of a reordered correlation comes from the
#'   coordinates of the fit, which is another approximation, so it can differ
#'   from the scan systematically (by about a tenth of a posterior SD in the
#'   checks, Monte Carlo error included). Under `"hybrid"` there is no such
#'   difference. The draws couple the scanned marginals of the coordinates by
#'   a Gaussian copula, so the draws of an exact correlation have its scanned
#'   marginal, as the draws of every other scanned parameter do, and the
#'   summary and the draws differ only by Monte Carlo error, which falls as
#'   `nsamp` grows. The summary of each other correlation adds the small error
#'   of the skew-normal that is fitted to its draws.
#'   With `"draws"`, every correlation of a block is summarised from the draws,
#'   as in the first development versions of the xcpc map. A covariance (with
#'   `cov_as_cor = FALSE`) is always summarised from the draws, as under the
#'   tanh map.
#'
#' @details Give each setting in one place only: an entry and the deprecated
#'   argument of [inlavaan()] that it replaces (for example `n_grid` and
#'   `sn_fit_ngrid`) cannot both be set, and neither can an entry and its twin
#'   in `nlminb`.
#'
#'   Up to INLAvaan 0.3.5, `control` was a list of controls of
#'   [stats::nlminb()], such as `control = list(iter.max = 2000)`. These names
#'   still work in `control`, with a deprecation warning, and stop from
#'   INLAvaan 0.5.0: `iter.max`, `eval.max` and `rel.tol` set `mode_maxit`,
#'   `mode_maxeval` and `mode_tol`, and the others go to `nlminb`.
#'
#' @param loading_map For a model of binary items, the coordinates in which the
#'   loadings are fitted. `"sphere"` (default) uses the angle \eqn{\phi} with
#'   \eqn{\lambda = \sin\phi}. The two others are for comparison only.
#'   `"delta"` uses the standardised loading itself, and `"theta"` the slope
#'   \eqn{\lambda / \sqrt{1 - \lambda^2}} and the threshold on the same scale.
#'   The three have the same posterior and the same reports, and differ in how
#'   well the approximation works. Near a loading of 1, `"delta"` can give
#'   nonsense for the other loadings or lose its VB correction, and `"theta"`
#'   gives intervals that are too short. The fit usually warns.
#'   To see the estimates of the theta parameterisation,
#'   use `parameterization = "theta"` in [inlavaan()] and leave this at
#'   `"sphere"`.
#' @param threshold_prior For a model of binary items with covariates of the
#'   factors, the point at which the priors of the thresholds are. With `"mean"`
#'   (default), the prior is on the threshold at the means of the covariates
#'   (over the persons in the fit),
#'   \eqn{t_j = \tau_j - \lambda_j \sum_h \gamma_h \bar{x}_h}, where
#'   \eqn{\gamma_h} are the coefficients of the factor of item \eqn{j}. This is
#'   what brms does with the intercept of a regression. The posterior then does
#'   not depend on the origin of a covariate, except for the thresholds
#'   themselves. With `"zero"`, the prior is on \eqn{\tau_j}, the threshold of a
#'   person whose covariates are all 0, as in blavaan. The entry holds for the
#'   default prior, and for the priors that `dp` and `prior()` in the model
#'   syntax set. Every reported threshold is \eqn{\tau_j} under both. Unlike
#'   `centring`, this entry changes the model: its posterior, its marginal
#'   likelihood and its prior draws. The two entries are independent. It has no
#'   effect without covariates, and is refused for other models than those of
#'   binary items.
#'
#' @returns A list of the entries that were set, checked, for the `control`
#'   argument of [inlavaan()]. An entry left out takes its default. An
#'   `iter.max`, `eval.max` or `rel.tol` given in `nlminb` is returned as
#'   `mode_maxit`, `mode_maxeval` or `mode_tol`.
#'
#' @seealso [inlavaan()], [stats::nlminb()]
#'
#' @example inst/examples/ex-inlavaan-control.R
#'
#' @export
inlavaan_control <- function(
  mode_maxit = 5000L,
  mode_maxeval = 5000L,
  mode_tol = 1e-10,
  vb_maxit = 25L,
  vb_tol = 1e-3,
  vb_budget = 2,
  n_grid = 21L,
  log_threshold = -6,
  nlminb = list(),
  hessian = c("central", "forward"),
  debug = FALSE,
  add_priors = TRUE,
  centring = TRUE,
  cor_map = c("tanh", "xcpc"),
  cor_order = c("fill", "exact", "syntax"),
  cor_marginals = c("hybrid", "scan", "draws"),
  loading_map = c("sphere", "delta", "theta"),
  threshold_prior = c("mean", "zero")
) {
  given <- names(match.call())[-1L] %||% character()
  out <- list()

  # The engine's entries. Only the entries given go to the engine's
  # vanilla_control(), which tells an entry given from one left at its
  # default. Given all, it would stop on a twin in `nlminb`. A twin it moves
  # to its named entry is added to the result, or a later check of the
  # result would set that entry back to its default.
  engine_given <- intersect(names(formals(vanilla_control)), given)
  args <- mget(engine_given, envir = environment())
  ctrl <- do.call(vanilla_control, args)
  out[engine_given] <- ctrl[engine_given]
  if ("nlminb" %in% engine_given) {
    for (entry in names(nlminb_twins)) {
      if (!is.null(args$nlminb[[nlminb_twins[[entry]]]])) {
        out[[entry]] <- ctrl[[entry]]
      }
    }
  }

  # INLAvaan's own entries
  if ("hessian" %in% given) {
    out$hessian <- check_choice(hessian, c("central", "forward"), "hessian")
  }
  if ("debug" %in% given) {
    check_flag(debug, "debug")
    out$debug <- debug
  }
  if ("add_priors" %in% given) {
    check_flag(add_priors, "add_priors")
    out$add_priors <- add_priors
  }
  if ("centring" %in% given) {
    check_flag(centring, "centring")
    out$centring <- centring
  }
  if ("cor_map" %in% given) {
    out$cor_map <- check_choice(cor_map, c("tanh", "xcpc"), "cor_map")
  }
  if ("cor_order" %in% given) {
    out$cor_order <- check_choice(
      cor_order,
      c("fill", "exact", "syntax"),
      "cor_order"
    )
  }
  if ("cor_marginals" %in% given) {
    out$cor_marginals <- check_choice(
      cor_marginals,
      c("hybrid", "scan", "draws"),
      "cor_marginals"
    )
  }

  if ("loading_map" %in% given) {
    out$loading_map <- check_choice(
      loading_map,
      c("sphere", "delta", "theta"),
      "loading_map"
    )
  }
  if ("threshold_prior" %in% given) {
    out$threshold_prior <- check_choice(
      threshold_prior,
      c("mean", "zero"),
      "threshold_prior"
    )
  }

  if (length(out) == 0L) {
    return(list())
  }
  out[intersect(names(formals(inlavaan_control)), names(out))]
}

# The controls of stats::nlminb(), as its help lists them. Up to INLAvaan
# 0.3.5, `control` was a list of these.
nlminb_controls <- c(
  "eval.max",
  "iter.max",
  "trace",
  "abs.tol",
  "rel.tol",
  "x.tol",
  "xf.tol",
  "step.min",
  "step.max",
  "sing.tol",
  "scale.init",
  "diff.g"
)

# Other spellings of the entry `centring`, which get a hint
centring_spellings <- c("centering", "centre", "center")

# The switch `centring` is an entry of `control`. Given to inlavaan() as an
# argument, it would reach lavaan, whose error does not point to `control`.
check_centring_arg <- function(lavargs, call = sys.call(sys.parent())) {
  given <- intersect(names(lavargs), c("centring", centring_spellings))
  if (length(given) > 0L) {
    cli_abort(
      c(
        "{.arg {given[1L]}} is not an argument of {.fn inlavaan}.",
        "i" = "Use {.code control = list(centring = FALSE)} to turn the
               centring off. See {.fn inlavaan_control}."
      ),
      class = "inlavaan_control_arg",
      call = call
    )
  }
  invisible()
}

# The `control` of inlavaan(), from inlavaan_control() or a plain list, as the
# entries set, checked by inlavaan_control(). A control of nlminb() at the top
# level, as `control` took up to 0.3.5, moves into `nlminb` with a deprecation
# warning, so that iter.max, eval.max and rel.tol set mode_maxit, mode_maxeval
# and mode_tol. `silent` is that of the fit (see warn_deprecated()).
resolve_control <- function(control, silent = FALSE) {
  valid <- names(formals(inlavaan_control))
  nms <- names(control)
  if (!is.list(control)) {
    cli_abort(
      "{.arg control} must be a list, as {.fn inlavaan_control} makes."
    )
  }
  if (length(control) > 0L && (is.null(nms) || any(is.na(nms) | nms == ""))) {
    cli_abort(c(
      "Every {.arg control} entry must be named.",
      "i" = "Valid entries are {.val {valid}}."
    ))
  }
  old_names <- intersect(nms, nlminb_controls)
  if (length(old_names) > 0L && is.null(control$nlminb)) {
    control$nlminb <- list()
  }
  # The entries that the old names of the iterations, the evaluations and the
  # tolerance set, such as mode_maxit for iter.max
  twin_of <- stats::setNames(names(nlminb_twins), nlminb_twins)
  for (old in old_names) {
    if (is.list(control$nlminb) && !is.null(control$nlminb[[old]])) {
      cli_abort(c(
        "Set {.code control${old}} or {.code control$nlminb${old}}, not
         both.",
        "i" = "They are the same control of the search for the mode."
      ))
    }
    if (old %in% names(twin_of) && twin_of[[old]] %in% nms) {
      entry <- twin_of[[old]]
      cli_abort(c(
        "Set {.code control${old}} or {.code control${entry}}, not both.",
        "i" = "They are the same control of the search for the mode."
      ))
    }
    new <- if (old %in% names(twin_of)) {
      paste0(twin_of[[old]], " = <value>")
    } else {
      paste0("nlminb = list(", old, " = <value>)")
    }
    warn_deprecated(
      paste0("control$", old),
      c(
        "{.code control${old}} is deprecated and will be removed in INLAvaan 0.5.0.",
        "i" = "Use {.code control = inlavaan_control({new})}, which gives the
               same fit."
      ),
      silent = silent
    )
    # A `nlminb` that is not a list stops in inlavaan_control()
    if (is.list(control$nlminb)) {
      control$nlminb[[old]] <- control[[old]]
    }
    control[[old]] <- NULL
  }
  unknown <- setdiff(names(control), valid)
  if (length(unknown) > 0L) {
    hint <- if (any(unknown %in% centring_spellings)) {
      c("i" = "Did you mean {.code centring}?")
    }
    cli_abort(c(
      "Unknown {.arg control} entr{?y/ies}: {.val {unknown}}.",
      hint,
      "i" = "Valid entries are {.val {valid}}. See {.fn inlavaan_control}."
    ))
  }
  # A bad value of an old name is checked under the entry that it sets, so
  # the error says which old name that was
  moved <- intersect(old_names, names(twin_of))
  if (length(moved) == 0L) {
    return(do.call(inlavaan_control, control))
  }
  tryCatch(
    do.call(inlavaan_control, control),
    inlavanilla_error = function(e) {
      msg <- conditionMessage(e)
      hit <- moved[vapply(
        twin_of[moved],
        function(entry) grepl(entry, msg, fixed = TRUE),
        logical(1)
      )]
      if (length(hit) == 0L) {
        stop(e)
      }
      old <- hit[[1L]]
      entry <- twin_of[[old]]
      cli_abort(
        c("{msg}", "i" = "{.code control${old}} sets {.code {entry}}."),
        call = NULL
      )
    }
  )
}
