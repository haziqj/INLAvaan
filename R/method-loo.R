#' Approximate Leave-One-Out Cross-Validation for INLAvaan Models
#'
#' Computes leave-one-out (LOO) cross-validation for a fitted [INLAvaan]
#' model from a single fit, with no refitting and no sampling, via a Taylor
#' approximation of the case-deletion posterior around the Laplace summary.
#' Single-level models are scored per subject (leave-one-subject-out, LOSO);
#' two-level models are scored per cluster (leave-one-cluster-out, LOCO).
#'
#' @details
#' For a unit \eqn{u} (a subject for LOSO, a cluster for LOCO) with
#' log-likelihood contribution \eqn{\ell_u(\theta)}, score \eqn{s_u} and Hessian
#' \eqn{H_u} evaluated at the posterior summary \eqn{(\theta^*, \Omega)}, the
#' log conditional predictive ordinate is approximated to first and second order
#' by
#' \deqn{\log \mathrm{CPO}_u^{(1)} = \ell_u - \tfrac{1}{2} s_u' \Omega s_u,}
#' \deqn{\log \mathrm{CPO}_u^{(2)} = \ell_u
#'   - \tfrac{1}{2} s_u' (\Omega^{-1} + H_u)^{-1} s_u
#'   + \tfrac{1}{2} \log |I + \Omega H_u|.}
#' The reported `elpd_loo` is the sum of the second-order terms (first-order
#' when `second_order = FALSE`), with standard error
#' \eqn{\sqrt{n \, \mathrm{var}(\log \mathrm{CPO}_u)}} and `looic`
#' \eqn{= -2 \, \mathrm{elpd}}. `p_loo` is the **loo** package's effective
#' number of parameters,
#' \eqn{p_{\mathrm{loo}} = \sum_u (\mathrm{lpd}_u - \log \mathrm{CPO}_u)}, where
#' \eqn{\mathrm{lpd}_u} is the analogous Taylor approximation of the
#' full-posterior pointwise log predictive density -- the same definition
#' `loo::loo()` reports, and *not* the \eqn{p_D} of the DIC.
#'
#' \eqn{\log \mathrm{CPO}_u^{(2)}} exists exactly when \eqn{\Omega^{-1} + H_u}
#' is positive definite (recorded in `per_unit$ok`) and
#' \eqn{\mathrm{lpd}_u^{(2)}} exactly when \eqn{\Omega^{-1} - H_u} is. A unit
#' failing the former drops every estimate to first order over all units (with a
#' warning), while one failing only the latter contributes its first-order
#' difference to `p_loo`.
#'
#' The leverages `k_max`, `k_min`, and `k_sum` read these conditions off the
#' spectrum of \eqn{-\Omega H_u} (`k_max < 1`, `k_min > -1`), with `k_sum`
#' summing across units to the trace form of \eqn{p_D}. `p_loo` (cross-product
#' form) and \eqn{p_D} (second-derivative form) agree only in the
#' correct-specification limit, and printing a result reports the
#' first-to-second-order gap against its limit \eqn{p_D/2} as a free check on
#' the Taylor truncation. Because the first-order elpd overstates the truth by
#' \eqn{\tfrac12 p_D} in the limit, keep `second_order = TRUE` whenever models
#' of different dimension are compared.
#'
#' `type = "auto"` resolves to the marginal per-cluster `"loco"` for two-level
#' fits and per-subject `"loso"` otherwise. Forcing `"loso"` on a two-level
#' model scores the *conditional* predictive of Merkle, Furr & Rabe-Hesketh
#' (2019) instead, and warns. Multigroup units are scored against their own
#' group's implied moments and identified by case number, so [compare()] pairs
#' them across fits.
#'
#' The score follows the fitted likelihood's treatment of exogenous
#' covariates, i.e. joint under `fixed.x = FALSE`, conditional under
#' `fixed.x = TRUE` (recorded as `"joint"` or `"conditional"` in the result's
#' `flavour` field), and the two flavours are never comparable ([compare()]
#' refuses to mix them). A single-level fit with `conditional.x = TRUE` is
#' scored conditionally too: each row by the density of its outcomes given its
#' covariates, from the implied intercepts, slopes and residual covariance of
#' the outcomes. With missing outcomes (`missing = "ml"`) a row is scored on
#' the outcomes it has. These are the scores of the same model fitted with
#' `fixed.x = TRUE`, `conditional.x = FALSE` and `meanstructure = TRUE` (a
#' `conditional.x` fit always has a mean structure), at the same posterior, and
#' [compare()] accepts both kinds of fit together.
#'
#' For composites (`<~`), lavaan fixes the (co)variances of the indicators at
#' their sample values. Each unit is scored with them recomputed without it (to
#' first order under missing data), so `p_loo` counts them as parameters.
#'
#' A random-slope fit (lavaan's `rv()` modifier; see [inlavaan()]) is scored
#' leave-one-cluster-out only, conditional on the exogenous covariates
#' (`flavour` is `"conditional"`).
#'
#' Supplying `theta`/`Omega` evaluates the LOO at an arbitrary Gaussian
#' posterior summary (a singular `Omega` is restricted to its non-degenerate
#' block), the building block for refit-free submodel scoring. `Sigma` is
#' the deprecated former name of `Omega`, still accepted through `...` with
#' a warning.
#'
#' The LOO is stored with the fit when [inlavaan()]'s `test` includes
#' `"loo"` or `"waic"` (e.g. `test = "full"`), which also stores the WAIC
#' (see [waic()]) from the same Taylor pass, or afterwards with
#' [add_loo()]; `loo(fit)` with default arguments then returns the stored
#' result. Under the default `test = "standard"` nothing is stored and
#' `loo(fit)` computes it on demand. That pass is then kept with the fit, so
#' a later `loo(fit)` or [waic()] with default arguments reuses it, with the
#' same numbers and the same warnings.
#'
#' The Hessian \eqn{H_u} of a row of a single-level model, or of a cluster of
#' a two-level model with complete data, is computed in closed form in the
#' data, with only the second derivatives of the model-implied moments taken
#' by finite differences, once for all units. For the other units (random
#' slopes, two-level models with missing data, rows of a two-level model),
#' \eqn{H_u} is a central difference of the analytic unit scores. Setting
#' `options(inlavaan.loo_hessian = "differences")` uses the differences for
#' every unit.
#'
#' With `cores = NULL` (default), the finite-difference Hessian stage follows
#' `future::plan()`, which is serial unless a plan is set; `cores = 1` forces
#' serial execution and `cores > 1` sets a temporary local plan when
#' \pkg{future} and \pkg{parallelly} are installed. Supported models are continuous-indicator models fitted with
#' the `ML` estimator and without sampling weights, single-level or two-level
#' (two-level only without composites), single-group or multigroup, with or
#' without `conditional.x = TRUE`.
#'
#' **Refused fits.** `loo()` stops with an error for a fit with categorical
#' data or an estimator other than `ML`, and for a fit with sampling weights
#' (lavaan's `sampling.weights` argument; the error has class
#' `inlavaan_loo_weights`). A weighted fit multiplies the log-likelihood of
#' each case by its sampling weight, but the casewise scores have no weights,
#' so they would score another model. `loo()` also stops for a two-level fit
#' with composites (class `inlavaan_loo_composites`), whose casewise scores
#' leave out the composites. [waic()], [add_loo()] and `compare(loo = TRUE)`
#' refuse the same fits. For a fit refused for its sampling weights or its
#' composites, [`fitMeasures()`][fitmeasures] leaves out a LOO or WAIC measure
#' that is asked for by name, and warns. If no other measure is asked for, it
#' stops with the same error. In `fit.measures` of [compare()], such a measure
#' is `NA`, with a warning. When the `test` argument of [inlavaan()] asks for
#' `"loo"`, `"waic"` or `"full"`, such a fit warns, skips the LOO and the WAIC,
#' and keeps the reason in `get_inlavaan_internal(fit, "test")$skipped`. A LOO
#' or a WAIC that an earlier version of INLAvaan stored with such a fit is not
#' used.
#'
#' **Accuracy.** Against MCMC on four single-level models with 60 to 301 cases,
#' `elpd_loo` was about 0.5 to 2 above the MCMC value, and the gap per case was
#' larger in the smaller samples. So a difference of about 2 or less between two
#' models can come from the approximation alone. With a mean structure, centre a
#' covariate whose mean lies far from zero before the fit: such a covariate
#' biases the second-order terms, and `loo()` may not warn. The Accuracy
#' paragraph of [waic()] gives the details.
#'
#' @param x A fitted [INLAvaan] object (or its `inlavaan_internal` list).
#' @param type Unit type: `"auto"` (default) resolves to `"loso"`
#'   (per-subject) for single-level models and `"loco"` (per-cluster,
#'   marginal predictive) for two-level models. `"loco"` cannot be forced
#'   on a model without clusters; `"loso"` on a two-level model scores the
#'   conditional (leave-one-unit-out) predictive instead (with a warning;
#'   see Details).
#' @param units Optional integer vector of unit indices to score; defaults
#'   to all units. For LOSO these are case numbers (row numbers of the
#'   analysed dataset); for LOCO, cluster positions. A multigroup two-level
#'   fit numbers the clusters (or rows) of group 1 first, then those of group
#'   2, and so on. For a random-slope fit the per-cluster kernels return
#'   every cluster on each call, so this trims the reported table rather
#'   than the work.
#' @param second_order Logical; compute the second-order correction
#'   (default `TRUE`). `FALSE` skips the Hessian stage and reports
#'   first-order estimates, which cannot be compared across models of
#'   different dimension (see Details).
#' @param theta,Omega Optional posterior mean vector and covariance matrix
#'   (in the unconstrained parameter space, as stored in `theta_star` and
#'   `Omega`) at which to evaluate the LOO instead of the fit's own
#'   Laplace summary. See Details. They must be in the coordinates of the
#'   fit: an intercept that the fit centres is in its centred coordinate (see
#'   `centring` in [inlavaan_control()]). So do not pass the `theta_star` of
#'   a centred fit to a fit that is not centred, or the other way round.
#' @param cores Number of cores for the finite-difference Hessian stage. With
#'   `NULL` (default), follows `future::plan()` (serial unless a plan is set);
#'   `1` forces serial execution and `cores > 1` sets a temporary local plan
#'   when \pkg{future} and \pkg{parallelly} are installed.
#' @param verbose Logical; print progress (default `FALSE`).
#' @param ... Not used, beyond catching the deprecated argument name
#'   `Sigma` (see `Omega`).
#'
#' @returns An object of class `inlavaan_loo`: a list with elements
#'   \describe{
#'     \item{`per_unit`}{Data frame of pointwise results, one row per
#'       unit:
#'       \describe{
#'         \item{`unit`}{Case number for LOSO, cluster position for LOCO.}
#'         \item{`group`}{Group membership (multigroup fits only).}
#'         \item{`nobs`}{1 for LOSO, the cluster size for LOCO.}
#'         \item{`l_star`}{Unit log-likelihood at the summary.}
#'         \item{`score_norm`}{Norm of the unit score \eqn{s_u}.}
#'         \item{`lpd_1`, `lpd_2`}{Pointwise log predictive density, at
#'           first and second order.}
#'         \item{`log_cpo_1`, `log_cpo_2`}{Pointwise LOO contributions,
#'           at first and second order.}
#'         \item{`det_term`}{\eqn{\tfrac12 \log |I + \Omega H_u|}, the
#'           determinant term of the second-order score.}
#'         \item{`k_max`, `k_min`, `k_sum`}{Leverage diagnostics (see
#'           Details).}
#'         \item{`k_ssq`}{\eqn{\mathrm{tr}[(\Omega H_u)^2]}, consumed by
#'           the closed-form [waic()] penalty.}
#'         \item{`ok`}{Whether the second-order \eqn{\log \mathrm{CPO}}
#'           exists.}
#'         \item{`t_delta`}{Composite fits only: the drop in \eqn{\ell_u}
#'           when the fixed indicator (co)variances are recomputed without the
#'           unit, already subtracted from the log CPO terms.}
#'       }}
#'     \item{`estimates`}{Matrix with rows `elpd_loo`, `p_loo`, `looic` and
#'       columns `Estimate`, `SE`, at the highest order available to each.}
#'     \item{`elpd_1`, `elpd_2`, `se_1`, `se_2`, `p_loo_1`, `p_loo_2`}{
#'       First- and second-order aggregates; the second-order ones are `NA`
#'       when any \eqn{\log \mathrm{CPO}_u^{(2)}} does not exist.}
#'     \item{`elpd_gap`, `pd_trace`}{The two sides of the curvature check
#'       (see Details); both are `NA` at first order and partial totals
#'       under a `units` subset.}
#'     \item{`type`, `flavour`, `n_units`, `n_groups`, `n_ok`, `n_lpd_ok`,
#'       `second_order`, `use_second`, `theta_overridden`}{Metadata.}
#'   }
#'
#' @references
#' Alhyari, M., Jamil, H., Montcho, H., & Rue, H. (2026). *Deterministic
#' leave-one-cluster-out cross-validation for multilevel Bayesian structural
#' equation models*. arXiv:2609.00670. \doi{10.48550/arXiv.2609.00670}
#'
#' Merkle, E. C., Furr, D., & Rabe-Hesketh, S. (2019). Bayesian comparison of
#' latent variable models: Conditional versus marginal likelihoods.
#' *Psychometrika*, *84*(3), 802--829.
#' \doi{10.1007/s11336-019-09679-0}
#'
#' @seealso [fitmeasures()], [compare()], [inlavaan()]
#'
#' @example inst/examples/ex-loo.R
#'
#' @export
loo <- function(x, ...) {
  UseMethod("loo")
}

#' @rdname loo
#' @exportS3Method loo INLAvaan
loo.INLAvaan <- function(
  x,
  type = c("auto", "loso", "loco"),
  units = NULL,
  second_order = TRUE,
  theta = NULL,
  Omega = NULL,
  cores = NULL,
  verbose = FALSE,
  ...
) {
  loo.inlavaan_internal(
    x@external$inlavaan_internal,
    type = type,
    units = units,
    second_order = second_order,
    theta = theta,
    Omega = Omega,
    cores = cores,
    verbose = verbose,
    ...
  )
}

#' @rdname loo
#' @exportS3Method loo inlavaan_internal
loo.inlavaan_internal <- function(
  x,
  type = c("auto", "loso", "loco"),
  units = NULL,
  second_order = TRUE,
  theta = NULL,
  Omega = NULL,
  cores = NULL,
  verbose = FALSE,
  ...
) {
  type <- match.arg(type)
  check_fit_layout(x, "loo")
  Omega <- resolve_deprecated_Sigma(Omega, ...)

  # Reuse a stored result (computed at fit time via test = "loo", or with
  # add_loo()) when no argument deviates from the defaults
  all_defaults <- type == "auto" &&
    is.null(units) &&
    isTRUE(second_order) &&
    is.null(theta) &&
    is.null(Omega)
  stored <- loo_stored(x, "loo")
  if (all_defaults && !is.null(stored)) {
    if (isTRUE(verbose)) {
      inform_msg(c("i" = "Returning the LOO result stored with the fit."))
    }
    return(stored)
  }

  # The default pass is kept with the fit, for waic() and later calls
  if (all_defaults) {
    return(loo_default_pass(
      x,
      eff_cores = resolve_loo_cores(cores),
      verbose = verbose,
      caller = "loo"
    ))
  }
  inlav_loo(
    int = x,
    type = type,
    units = units,
    second_order = second_order,
    theta = theta,
    Sigma = Omega,
    eff_cores = resolve_loo_cores(cores),
    verbose = verbose
  )
}

# The covariance argument was renamed from Sigma to Omega, the notation of the
# accompanying manuscript. A legacy `Sigma =` no longer matches a formal and
# lands in ..., where it is honoured so existing scripts keep running, with a
# deprecation warning. Its class inlavaan_deprecated_sigma has the parent class
# inlavaan_deprecated of R/deprecate.R, and like the other deprecations it
# warns once per session (warn_deprecated()).
resolve_deprecated_Sigma <- function(Omega, ...) {
  dots <- list(...)
  if (!"Sigma" %in% names(dots)) {
    return(Omega)
  }
  if (!is.null(Omega)) {
    cli_abort(
      "Supply only {.arg Omega}; {.arg Sigma} is its deprecated former name."
    )
  }
  warn_deprecated(
    "loo_Sigma",
    c(
      "The {.arg Sigma} argument of {.fn loo} is deprecated and will be
       removed in INLAvaan 0.5.0.",
      "i" = "Use {.arg Omega} instead."
    ),
    class = "inlavaan_deprecated_sigma"
  )
  dots$Sigma
}

#' @rdname loo
#' @param object A fitted [INLAvaan] object, or an `inlavaan_loo` result for
#'   `summary()`.
#' @returns `summary()` is an alias for `print()`: it prints the same output
#'   and returns the result invisibly.
#' @returns `add_loo()` returns a copy of `object` with the LOO and WAIC
#'   results stored alongside the fit (the input object is unchanged);
#'   reassign it, e.g. `fit <- add_loo(fit)`. Only the default LOO is
#'   stored, so the stored results always match `loo(fit)` and `waic(fit)`.
#' @export
add_loo <- function(object, cores = NULL, verbose = FALSE) {
  if (!is_INLAvaan(object)) {
    cli_abort("{.arg object} must be a fitted {.cls INLAvaan} model.")
  }
  res <- loo(object, cores = cores, verbose = verbose)
  object@external$inlavaan_internal$loo <- res
  # LOO and WAIC come from the same Taylor pass, so storing one stores both
  object@external$inlavaan_internal$waic <- waic_from_taylor(res)
  int <- object@external$inlavaan_internal
  rec <- test_record(int)
  rec$computed <- test_atoms[
    test_atoms %in% union(rec$computed, c("loo", "waic"))
  ]
  rec$skipped <- rec$skipped[!names(rec$skipped) %in% c("loo", "waic")]
  object@external$inlavaan_internal$test <- rec
  object
}

#' @rdname loo
#' @exportS3Method print inlavaan_loo
print.inlavaan_loo <- function(x, ...) {
  label <- switch(
    x$type,
    loso = "Leave-one-subject-out",
    loco = "Leave-one-cluster-out"
  )
  unit_word <- switch(x$type, loso = "subject", loco = "cluster")
  loo_cat_rule(label, loo_rule_label(x, unit_word))
  cat("\n")
  print(round(x$estimates, 1))
  # A missing log CPO term already warned at computation time, and the rule
  # above records the order, so repeating it here would only duplicate. The
  # lpd substitution has no warning, so this is the only place it is said.
  if (isTRUE(x$use_second) && x$n_lpd_ok < x$n_units) {
    n <- x$n_units
    n_bad <- n - x$n_lpd_ok
    cat("\n")
    loo_cat_note(pluralize(
      "p_loo uses first-order contributions for {n_bad} of {n} units with no
       second-order lpd; elpd_loo and looic are unaffected."
    ))
  }
  if (isTRUE(x$theta_overridden)) {
    cat("\n")
    loo_cat_note("Evaluated at a user-supplied (theta, Sigma) summary.")
  }
  loo_print_curvature(x)
  invisible(x)
}

#' @rdname loo
#' @method summary inlavaan_loo
#' @exportS3Method summary inlavaan_loo
summary.inlavaan_loo <- function(object, ...) {
  print(object, ...)
}

# Rule header and grey note, on stdout. cli's cli_rule()/cli_alert_info()
# signal a condition that the default handler writes to stderr, which a print
# method must not do (and which capture.output()/expect_output() would miss),
# so the string-returning rule() and note_lines() are used and cat() picks
# the connection. note_lines() still reflows to the console width. The rule
# and the i take the accent colour of the theme, as the engine's do.
loo_cat_rule <- function(left, right) {
  cat(
    rule(left = left, right = right, line_col = theme_colour("accent")),
    "\n",
    sep = ""
  )
}

loo_cat_note <- function(text) {
  writeLines(note_lines(text))
}

# Right-hand label of a rule header: how many units the result covers, in how
# many groups, and at which Taylor order. Shared by the LOO and WAIC prints.
# qty(n) is needed because the length-1 unit_word would otherwise set the
# quantity that {?s} reads.
loo_rule_label <- function(x, unit_word) {
  n <- x$n_units
  paste0(
    pluralize("{n} {unit_word}{qty(n)}{?s}"),
    if (!is.null(x$n_groups) && x$n_groups > 1L) {
      paste0(" in ", x$n_groups, " groups")
    },
    ", ",
    if (isTRUE(x$use_second)) "second-order" else "first-order"
  )
}

# The curvature check: the summed first-to-second-order gap against pD/2, the
# limit it approaches from above. Both sides are read off the same Laplace
# summary, so they carry the same Laplace error and much of it cancels, leaving
# the truncation error the check is after -- which is why the trace route to
# p_D is used here rather than the sampled pD that summary() prints. Nothing is
# thresholded: as everywhere else in loo(), existence is the only condition the
# package acts on, so the excess is reported and the reading is left to the
# user.
loo_print_curvature <- function(x) {
  gap <- x$elpd_gap %||% NA_real_
  pd_trace <- x$pd_trace %||% NA_real_
  if (!isTRUE(x$use_second) || !is.finite(gap) || !is.finite(pd_trace)) {
    return(invisible(NULL))
  }
  cat("\n")
  loo_cat_rule("Curvature check", "")
  cat("\n")
  row <- function(lab, val) cat(sprintf("  %-27s %9s\n", lab, val))
  row("first-to-second-order gap", sprintf("%.1f", gap))
  row("pD/2 (trace)", sprintf("%.1f", pd_trace / 2))
  # A non-positive trace has no scale to take an excess against; the two totals
  # still say what they say.
  if (pd_trace > 0) {
    row(
      "excess over pD/2 (trace)",
      sprintf("%+.1f%%", 100 * (gap / (pd_trace / 2) - 1))
    )
    cat("\n")
    loo_cat_note(
      "The gap approaches pD/2 (trace) from above. A large excess says the
       second-order expansion has not settled over the sample."
    )
  }
  invisible(NULL)
}
