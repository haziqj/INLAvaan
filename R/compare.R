#' Compare Bayesian Models Fitted with INLAvaan
#'
#' Compare two or more Bayesian SEM fitted with INLAvaan, reporting model-fit
#' statistics and (optionally) fit indices side by side.
#'
#' @details
#' All models appear in the comparison table. When incremental fit indices
#' (BCFI, BTLI, BNFI) are requested via `fit.measures`, they are scaled
#' against the independence (null) model, fitted once on the data of the
#' first model and shared by every model in the table (see
#' [bfit_indices()]).
#'
#' The default table always includes:
#'
#'   - **npar**: Number of free parameters.
#'   - **Marg.Loglik**: Approximated marginal log-likelihood.
#'   - **logBF**: Natural-log Bayes factor relative to the best model.
#'   - **DIC** / **pD**: Deviance Information Criterion and effective number
#'     of parameters (when the fit computed the DIC, i.e. `test` included
#'     `"dic"` during fitting; the default `"standard"` does).
#'
#' Fit all models with the same `vb_correction` setting. `compare()` warns
#' when they differ.
#'
#' The marginal log-likelihood normalises each prior on its own range, and does
#' not divide by the prior probability that the model-implied covariance matrix
#' is positive definite. The estimates do not depend on this constant, but a
#' Bayes factor between models with different covariance structures leaves out
#' the difference of their constants. Merkle et al. (2023) call a prior that
#' the positive definite requirement changes in this way opaque, and show its
#' effect on a Bayes factor.
#'
#' With `control = list(cor_map = "xcpc")` (see [inlavaan_control()]), the
#' marginal log-likelihood divides the prior of each correlation block by its
#' mass on the positive definite matrices, so that a Bayes factor between
#' models with different correlation blocks is that of proper priors. With
#' `beta(1,1)` priors the mass is exact for most blocks (for example
#' `pi^2 / 16` for three variables that all correlate), and it is computed
#' numerically otherwise. A block that
#' keeps the tanh map, because of an equality constraint for example, is not
#' normalised. When a fit has a normalised block, `compare()` warns if another
#' fit used the tanh map on a block, or if the fits do not leave the same
#' blocks unnormalised.
#'
#' For binary items with covariates, the prior of a threshold is at the means of
#' the covariates of that model, or at covariates of 0 (see `threshold_prior` in
#' [inlavaan_control()]). Use the same setting in all models, because a Bayes
#' factor between two settings compares the priors too.
#'
#' Marginal likelihoods, Bayes factors and DIC of fits with composites (`<~`)
#' treat the indicator (co)variances that lavaan fixes at their sample values
#' as known, so `compare()` warns unless all models fix the same ones. The LOO
#' comparison (`loo = TRUE`) remains valid across such models.
#'
#' Set `fit.measures` to a character vector of measure names (anything
#' returned by [fitMeasures()][lavaan::fitMeasures]) to append extra columns.
#' Use `fit.measures = "all"` to include every available measure. For a fit
#' that [loo()] refuses because of its sampling weights or its composites, a
#' LOO or WAIC measure asked for in `fit.measures` is `NA`, with a warning.
#'
#' Set `loo = TRUE` to compare models by leave-one-out cross-validation
#' (see [loo()]). This appends **ELPD** / **SE** (the Taylor expected log
#' predictive density and its standard error), **p_loo**, and,
#' against the best-ELPD model, the difference **elpd_diff** with its
#' *paired* standard error **se_diff** computed from the pointwise
#' contributions (the appropriate uncertainty for nested or same-data
#' comparisons). Every model is scored at one common Taylor order, the
#' lowest any of them can supply: if some unit of some model has no
#' second-order term, all models are compared at first order, since
#' otherwise a change of estimator between models would read as a
#' difference between the models themselves. The order used is stated when
#' the table is printed. The table is then sorted by descending ELPD. All models
#' must be fitted to the same data with matching units; units are paired
#' by id rather than by row order, so fits that stack groups differently
#' -- a pooled fit against a multigroup fit, or multigroup fits with
#' different group orderings -- still pair up unit by unit. For
#' missing-data (FIML) fits, "the same data" also means the same observed
#' entries: each unit is scored on the entries it has, so comparisons
#' require identical missingness patterns across models. All models
#' must also share the
#' score flavour (see [loo()]): mixing fits with modelled covariates
#' (`fixed.x = FALSE`, joint scores) and fixed covariates
#' (`fixed.x = TRUE`, conditional scores) is refused. Joint scores
#' additionally require identical variable sets across models, while
#' conditional scores require only matching outcome variables -- covariate
#' sets may differ, which is the covariate-selection setting. Stored LOO
#' results (`test` including `"loo"` or `"full"`, or [add_loo()]) are
#' reused. A fit that [loo()] refuses, such as one with sampling weights or a
#' two-level one with composites, is refused here too.
#'
#' `compare()` warns when the models do not score the same variables, for
#' instance when a variable is a covariate in one model and an outcome in
#' another, or when the models differ in `fixed.x`. Their covariates may differ.
#' Without `loo = TRUE` it also warns when the fits do not have the same number
#' of observations, or have other data of the outcomes: other rows, because a
#' missing covariate removes its row, or another scale, because only some of the
#' fits have `std.ov = TRUE`. The order of the rows does not matter.
#'
#' When any of the models has random slopes (lavaan's `rv()` modifier; see
#' [inlavaan()]), `compare()` aborts unless all the models were fitted with
#' `fixed.x = TRUE`, score the same outcome variables, and share one
#' `integration.ngh` on the quadrature route. Their covariates may differ. The
#' fixed-slope model (the same path without `rv()`) is a valid comparator for
#' testing a random slope.
#'
#' `anova()` is disabled for `INLAvaan` fits -- there is no direct Bayesian
#' analogue of the classical likelihood-ratio test -- and points here instead.
#'
#' @param x,y,... Two or more [INLAvaan] (or `inlavaan_internal`) objects
#'   fitted to the same data.
#' @param fit.measures Character vector of additional fit-measure names to
#'   include (e.g. `"BRMSEA"`, `"BCFI"`). Use `"all"` to include every
#'   measure returned by [fitMeasures()][lavaan::fitMeasures]. The default
#'   (`NULL`) shows only the core comparison statistics.
#' @param loo Logical; if `TRUE`, compare models by leave-one-out
#'   cross-validation with paired standard errors (see Details). Defaults to
#'   `FALSE`.
#' @param object An [INLAvaan] object (the `anova()` method, which is disabled
#'   and redirects to `compare()`).
#'
#' @return A data frame of class `compare.inlavaan_internal` containing model
#'   fit statistics, sorted by descending marginal log-likelihood (or by
#'   descending ELPD when `loo = TRUE`).
#'
#' @references <https://lavaan.ugent.be/tutorial/groups.html>
#'
#' Merkle, E. C., Ariyo, O., Winter, S. D., & Garnier-Villarreal, M. (2023).
#' Opaque prior distributions in Bayesian latent variable models.
#' *Methodology*, *19*(3), 228--255. \doi{10.5964/meth.11167}
#'
#' @seealso [fitmeasures()], [bfit_indices()]
#'
#' @example inst/examples/ex-model_comparison.R
#' @export
setGeneric("compare", function(x, y, ..., fit.measures = NULL, loo = FALSE) {
  standardGeneric("compare")
})

#' @name compare
#' @rdname compare
#' @aliases compare,INLAvaan-method
#' @export
setMethod(
  "compare",
  "INLAvaan",
  function(x, y, ..., fit.measures = NULL, loo = FALSE) {
    mc <- match.call()
    dots <- list(...)

    # x = baseline, y + unnamed ... = models to compare
    model_objs <- c(list(x, y), dots)
    model_exprs <- c(
      list(mc$x, mc$y),
      as.list(mc)[-1][
        !names(as.list(mc)[-1]) %in%
          c("x", "y", "fit.measures", "loo")
      ]
    )

    modnames <- vapply(model_exprs, model_expr_name, character(1))

    compare_impl(
      models = model_objs,
      modnames = modnames,
      fit.measures = fit.measures,
      loo = loo
    )
  }
)

# A model's name in the comparison table: the expression that gave it, on one
# line even when it is a long call
model_expr_name <- function(expr) {
  paste(trimws(deparse(expr)), collapse = " ")
}

#' @exportS3Method compare inlavaan_internal
compare.inlavaan_internal <- function(
  x,
  y,
  ...,
  fit.measures = NULL,
  loo = FALSE
) {
  mc <- match.call()
  dots <- list(...)

  model_objs <- c(list(x, y), dots)
  model_exprs <- c(
    list(mc$x, mc$y),
    as.list(mc)[-1][
      !names(as.list(mc)[-1]) %in%
        c("x", "y", "fit.measures", "loo")
    ]
  )

  modnames <- vapply(model_exprs, model_expr_name, character(1))

  compare_impl(
    models = model_objs,
    modnames = modnames,
    fit.measures = fit.measures,
    loo = loo
  )
}

# ---- Internal workhorse ------------------------------------------------------

compare_impl <- function(
  models,
  modnames,
  fit.measures = NULL,
  loo = FALSE
) {
  # Normalise to internal objects, keeping originals for fitMeasures()
  originals <- models
  internals <- lapply(models, function(m) {
    if (inherits(m, "INLAvaan")) {
      m@external$inlavaan_internal
    } else if (inherits(m, "inlavaan_internal")) {
      m # nocov
    } else {
      cli_abort(
        "Each model must be a fitted {.cls INLAvaan} object."
      )
    }
  })

  # The PPP, DIC and marginal log-likelihood of a fit of ordinal data saved by
  # INLAvaan 0.4.0 or earlier came from a pairwise likelihood.
  for (m in internals) {
    check_saved_ordinal_fit(m, "compare")
  }
  # A model of binary items gives probabilities, and one of continuous data
  # gives densities, whose size depends on the coding of the items
  is_bin <- vapply(internals, is_binary_fit, logical(1))
  if (any(is_bin) && !all(is_bin)) {
    cli_abort(
      c(
        "Cannot compare a model of binary items with a model of continuous
         data.",
        "x" = "{.val {modnames[is_bin]}} {?has/have} binary items, and
               {.val {modnames[!is_bin]}} {?has/have} not.",
        "i" = "Use the same {.arg ordered} in every fit."
      ),
      class = "inlavaan_compare_binary"
    )
  }

  nmod <- length(internals)
  npar <- vapply(internals, function(m) length(m$theta_star), integer(1))
  marg_ll <- vapply(internals, function(m) m$mloglik, numeric(1))
  DIC_vec <- vapply(internals, function(m) m$DIC$dic %||% NA_real_, numeric(1))
  pD_vec <- vapply(internals, function(m) m$DIC$pD %||% NA_real_, numeric(1))

  check_rs_comparable(internals, modnames)

  warn_cor_map_mixed(internals, modnames)

  # Under fixed.x the marginal likelihood and the DIC are densities of the
  # outcomes given the covariates, so fits may differ in their covariates but
  # not in what they score. A fit that conditions on a variable and one that
  # models it report densities of different things. Random-slope fits have
  # already aborted on this in check_rs_comparable().
  resp <- lapply(internals, scored_vars)
  same_resp <- vapply(resp, identical, logical(1), y = resp[[1L]])
  if (!all(same_resp)) {
    k <- which(!same_resp)[1L]
    cli_warn(
      c(
        "Comparing fits that score different variables: marginal
         log-likelihoods, Bayes factors, and DIC are densities of different
         things.",
        "x" = "{.val {modnames[1L]}} scores {.val {resp[[1L]]}} but
               {.val {modnames[k]}} scores {.val {resp[[k]]}}.",
        "i" = "Keep the same outcome variables and the same {.code fixed.x}
               setting in every model. The covariates may differ."
      ),
      class = "inlavaan_compare_resp"
    )
  }

  # Marginal likelihoods, Bayes factors, and DIC are only comparable
  # between fits with the same mean treatment: without a mean structure
  # the saturated means carry an improper flat prior whose arbitrary
  # normalisation cancels within that flavour but is orphaned against a
  # fit with modelled (proper-prior) means. LOO comparisons are unaffected
  # (leave-one-out conditionals are proper under both treatments).
  ms_vec <- vapply(
    internals,
    function(m) isTRUE(m$lavmodel@meanstructure),
    logical(1)
  )
  if (length(unique(ms_vec)) > 1L) {
    hint <- if (isTRUE(loo)) {
      c(
        "i" = "Interpret only the ELPD columns; leave-one-out conditionals
         are proper under both treatments."
      )
    } else {
      c(
        "i" = "Use {.code compare(..., loo = TRUE)} for a comparison that
         is valid across mean treatments."
      )
    }
    cli_warn(c(
      "Comparing fits with and without a mean structure: marginal
       log-likelihoods, Bayes factors, and DIC are not comparable across
       the two mean treatments (the flat-prior normalisation of the
       saturated means does not cancel).",
      hint
    ))
  }

  # The VB correction adds its location term to the marginal log-likelihood
  # and moves the DIC plug-in point and the LOO expansion point to the
  # shifted centre. A fit with the correction and a fit without it differ
  # partly in the approximation, and that part would read as a difference
  # between the models.
  vb_vec <- vapply(
    internals,
    function(m) !is.null(m$vb$correction) && !anyNA(m$vb$correction),
    logical(1)
  )
  if (length(unique(vb_vec)) > 1L) {
    cli_warn(c(
      "Comparing fits with and without the VB correction: their marginal
       log-likelihoods, DIC, and LOO use different approximations, so the
       differences are not only differences between the models.",
      "i" = "Fit all models with the same {.arg vb_correction} setting."
    ))
  }

  # The composite indicator (co)variances that lavaan fixes at their sample
  # values are a plug-in of the data, not parameters, so the marginal likelihood
  # and the DIC of a fit with composites condition on them. That cancels only
  # between fits that fix the same ones. The LOO recomputes them without each
  # unit, so it compares across such fits.
  t_keys <- lapply(internals, composite_t_key)
  if (length(unique(t_keys)) > 1L) {
    hint <- if (isTRUE(loo)) {
      c(
        "i" = "Interpret only the ELPD columns, which recompute those
         (co)variances without each unit."
      )
    } else {
      c(
        "i" = "Use {.code compare(..., loo = TRUE)} for a comparison that does
         not depend on them."
      )
    }
    cli_warn(c(
      "Comparing fits that do not fix the same composite indicator
       (co)variances at their sample values: marginal log-likelihoods, Bayes
       factors, and DIC treat those as known, so they are comparable only
       between models with the same composites.",
      hint
    ))
  }

  # With loo = TRUE the check of the units below stops instead
  n_rows <- vapply(internals, function(m) sum(unlist(m$lavdata@nobs)), 0)
  if (!isTRUE(loo) && length(unique(n_rows)) > 1L) {
    cli_warn(
      c(
        "Comparing fits with different numbers of observations
         ({unique(n_rows)}): their marginal log-likelihoods, Bayes factors and
         DIC are not comparable.",
        "i" = "Fit every model to the same rows. Listwise deletion and
               {.code missing = \"ml\"} can keep different ones."
      ),
      class = "inlavaan_compare_data"
    )
  } else if (!isTRUE(loo) && all(same_resp)) {
    # The numbers can agree when each fit has left out other rows, or has the
    # outcomes on another scale
    first <- sorted_outcomes(internals[[1L]], resp[[1L]])
    same <- vapply(
      internals,
      function(m) {
        other <- sorted_outcomes(m, resp[[1L]])
        is.null(first) || is.null(other) || identical(other, first)
      },
      logical(1)
    )
    if (!all(same)) {
      cli_warn(
        c(
          "Comparing fits to different data of the outcomes: their marginal
           log-likelihoods, Bayes factors and DIC are not comparable.",
          "x" = "{.val {modnames[1L]}} and {.val {modnames[which(!same)[1L]]}}
                 have the same number of observations, but their outcomes
                 differ.",
          "i" = "Fit every model to the same rows. A missing covariate removes
                 its row from the fits that use it.",
          "i" = "Keep the outcomes on one scale. {.code std.ov = TRUE} in some
                 of the fits only changes it."
        ),
        class = "inlavaan_compare_data"
      )
    }
  }

  best_ll <- max(marg_ll)
  logBF <- marg_ll - best_ll

  out <- data.frame(
    Model = modnames,
    npar = npar,
    Marg.Loglik = marg_ll,
    logBF = round(logBF, 3),
    stringsAsFactors = FALSE
  )

  # Append DIC/pD if any model has them
  if (!all(is.na(DIC_vec))) {
    out$DIC <- round(DIC_vec, 3)
    out$pD <- round(pD_vec, 3)
  }

  # Append extra fit measures if requested
  if (!is.null(fit.measures)) {
    has_inlavaan <- vapply(originals, function(m) is(m, "INLAvaan"), logical(1))
    if (!all(has_inlavaan)) {
      # nocov start
      cli_warn(
        "Fit measures need fitted {.cls INLAvaan} objects, so they are left out."
      )
    } else {
      # nocov end
      # One independence baseline, of the first model's data, serves every
      # model's incremental indices: the record kept with the first model (see
      # independence_record()), so it is fitted only if no earlier call has.
      # FALSE skips it when no incremental index is requested.
      need_incr <- identical(fit.measures, "all") ||
        any(c("BCFI", "BTLI", "BNFI") %in% fit.measures)
      baseline_obj <- if (need_incr) {
        tryCatch(
          independence_record(
            originals[[1]],
            originals[[1]]@external$inlavaan_internal$nsamp
          ),
          error = function(e) NULL
        )
      } else {
        FALSE
      }

      # fitMeasures() warns when it leaves out a LOO or WAIC measure that
      # loo() refuses. When no other measure is asked for, it stops with the
      # refusal instead, and the warning is given here.
      fm_list <- lapply(originals, function(m) {
        tryCatch(
          fitMeasures(
            m,
            fit.measures = fit.measures,
            baseline.model = baseline_obj
          ),
          inlavaan_loo_refusal = function(e) {
            warn_loo_left_out(e, fit.measures)
            NULL
          },
          error = function(e) NULL
        )
      })
      # Union of all measure names
      all_names <- unique(unlist(lapply(fm_list, names)))
      for (nm in all_names) {
        out[[nm]] <- vapply(
          fm_list,
          function(fm) {
            if (is.null(fm) || is.na(fm[nm])) NA_real_ else round(fm[nm], 4)
          },
          numeric(1)
        )
      }
    }
  }

  # LOO comparison with paired standard errors
  if (isTRUE(loo)) {
    loo_list <- lapply(internals, function(m) {
      loo_stored(m, "loo") %||% loo.inlavaan_internal(m)
    })

    # Paired differences are only meaningful for matching units on the same
    # data. Units are matched by their identity, not by their position, so fits
    # with the groups or clusters in another order still pair up unit by unit.
    pu1 <- loo_list[[1L]]$per_unit
    ids <- Map(loo_unit_ids, internals, loo_list)
    align <- lapply(seq_along(loo_list), function(k) {
      l <- loo_list[[k]]
      if (
        !identical(l$type, loo_list[[1L]]$type) ||
          nrow(l$per_unit) != nrow(pu1)
      ) {
        return(NULL)
      }
      idx <- match(ids[[1L]], ids[[k]])
      if (anyNA(idx) || !identical(l$per_unit$nobs[idx], pu1$nobs)) {
        return(NULL)
      }
      idx
    })
    if (any(vapply(align, is.null, logical(1)))) {
      cli_abort(
        c(
          "LOO comparison requires models fitted to the same data, with
           matching units.",
          "i" = if (identical(loo_list[[1L]]$type, "loco")) {
            "Clusters are paired by ID, so use the same cluster variable in
             every fit."
          }
        )
      )
    }
    if (identical(loo_list[[1L]]$type, "loso")) {
      check_loo_rows_same(internals, pu1$unit, modnames)
    }

    # Joint and conditional scores live on different scales and must not
    # meet in one comparison
    flavs <- vapply(
      loo_list,
      function(l) l$flavour %||% "joint",
      character(1)
    )
    # A fit of binary items is of the items given any covariates, so it can be
    # compared with one that has no covariates
    if (all(is_bin)) {
      flavs[] <- "conditional"
    }
    if (length(unique(flavs)) > 1L) {
      # A composite fit without fixed covariates is joint whatever its fixed.x
      # setting, so the usual hint would not explain the mismatch.
      hint <- if (any(lengths(t_keys) > 0L & flavs == "joint")) {
        c(
          "i" = "A fit with composites is scored jointly: its composite
           indicators are data, not fixed covariates.",
          "i" = "Fit the models with fixed covariates with
           {.code fixed.x = FALSE}."
        )
      } else {
        c("i" = "Fit all models with the same {.code fixed.x} setting.")
      }
      # The user of a conditional.x fit may never have set fixed.x
      cond_x <- vapply(
        internals,
        function(m) isTRUE(m$lavmodel@conditional.x),
        logical(1)
      )
      if (any(cond_x)) {
        hint <- c(
          hint,
          "i" = "A fit with {.code conditional.x = TRUE} has
           {.code fixed.x = TRUE} and is scored conditionally."
        )
      }
      cli_abort(c(
        "LOO comparison cannot mix joint and conditional scores.",
        hint
      ))
    }

    # Joint scores are densities over all modelled variables, so the
    # variable sets must match; conditional scores are densities over the
    # outcomes only, so covariate sets may differ but the outcomes must match
    score_vars <- lapply(internals, function(m) {
      spec <- rs_spec(m)
      if (!is.null(spec)) {
        return(sort(unique(rs_scored_sets(m, spec)$resp)))
      }
      ov <- sort(unique(unlist(m$lavdata@ov.names)))
      if (flavs[1L] == "conditional") {
        setdiff(ov, unlist(m$lavdata@ov.names.x))
      } else {
        ov
      }
    })
    same_vars <- vapply(
      score_vars,
      identical,
      logical(1),
      y = score_vars[[1L]]
    )
    if (!all(same_vars)) {
      if (flavs[1L] == "conditional") {
        cli_abort(
          "Conditional LOO comparison requires models for the same set of
           outcome variables (the covariate sets may differ)."
        )
      }
      cli_abort(c(
        "Joint LOO comparison requires models for the same set of observed
         variables.",
        "i" = "To drop a covariate's effect, keep the variable in the model
         without the path (e.g. {.code fb ~ w1} plus {.code w2 ~~ w1}), or
         compare {.code fixed.x = TRUE} fits, which are scored
         conditionally."
      ))
    }

    # One approximation order across the whole comparison. A model whose
    # units all admit a second-order term would be scored at second order on
    # its own, but pitting that against a model forced to first order would
    # read the change of estimator as a difference between the models, so the
    # comparison drops to the lowest order any of them can supply.
    order_2 <- all(vapply(loo_list, function(l) isTRUE(l$use_second), TRUE))
    n_forced <- sum(!vapply(loo_list, function(l) isTRUE(l$use_second), TRUE))

    elpd <- vapply(
      loo_list,
      function(l) if (order_2) l$elpd_2 else l$elpd_1,
      numeric(1)
    )
    best <- which.max(elpd)
    # The same pointwise contributions the reported ELPDs are summed from,
    # aligned to the first model's unit order for pairing, so that se_diff is
    # the standard error of the elpd_diff actually reported
    pw <- lapply(seq_along(loo_list), function(k) {
      v <- loo_headline_pointwise(loo_list[[k]]$per_unit, order_2)
      v[align[[k]]]
    })
    n_units <- nrow(pu1)

    out$ELPD <- round(elpd, 3)
    out$SE <- round(
      vapply(
        loo_list,
        function(l) if (order_2) l$se_2 else l$se_1,
        numeric(1)
      ),
      3
    )
    out$p_loo <- round(
      vapply(
        loo_list,
        function(l) if (order_2) l$p_loo_2 else l$p_loo_1,
        numeric(1)
      ),
      3
    )
    out$elpd_diff <- round(elpd - elpd[best], 3)
    out$se_diff <- round(
      vapply(
        seq_along(loo_list),
        function(k) {
          if (k == best) {
            return(0)
          }
          sqrt(n_units * var(pw[[k]] - pw[[best]]))
        },
        numeric(1)
      ),
      3
    )
  }

  if (isTRUE(loo)) {
    out <- out[order(-out$ELPD), ]
  } else if (is.null(fit.measures)) {
    out <- out[order(-out$Marg.Loglik), ]
  }

  rownames(out) <- NULL
  attr(out, "fit_measures_used") <- !is.null(fit.measures)
  attr(out, "loo_used") <- isTRUE(loo)
  if (isTRUE(loo)) {
    attr(out, "loo_order") <- if (order_2) 2L else 1L
    attr(out, "loo_n_forced") <- n_forced
    attr(out, "loo_n_models") <- length(loo_list)
  }
  class(out) <- c("compare.inlavaan_internal", class(out))
  out
}

# The composite indicator (co)variances a fit fixes at their sample values, as
# sorted keys of group, variable pair and value. Empty for a fit without them.
composite_t_key <- function(int) {
  t_fixed <- composite_fixed_t(int$lavmodel, int$partable, int$lavdata)
  if (is.null(t_fixed)) {
    return(character(0L))
  }
  group_label <- int$lavdata@group.label
  keys <- lapply(seq_along(t_fixed), function(g) {
    e <- t_fixed[[g]]
    ov <- int$lavdata@ov.names[[g]]
    lhs <- ov[e$rc[, 1L]]
    rhs <- ov[e$rc[, 2L]]
    paste(
      if (length(group_label) >= g) group_label[g] else "",
      pmin(lhs, rhs),
      pmax(lhs, rhs),
      signif(int$lavmodel@GLIST[[e$mm]][e$pos], 8)
    )
  })
  sort(unique(unlist(keys)))
}

# The variables a fit's likelihood scores, as a sorted set: everything it does
# not condition on. A random-slope fit reads them off its kernel.
scored_vars <- function(int, spec = rs_spec(int)) {
  v <- if (is.null(spec)) {
    setdiff(unlist(int$lavdata@ov.names), unlist(int$lavdata@ov.names.x))
  } else {
    rs_scored_sets(int, spec)$resp
  }
  sort(unique(v[nzchar(v)]))
}

# The data of the outcomes `vars` of a fit, with the rows in an order that does
# not depend on their order in the data. NULL for a fit without raw data, or
# where a group lacks one of the variables.
sorted_outcomes <- function(int, vars) {
  d <- int$lavdata
  has_all <- vapply(d@ov.names, function(v) all(vars %in% v), logical(1))
  if (length(d@X) == 0L || is.null(d@X[[1L]]) || !all(has_all)) {
    return(NULL)
  }
  rows <- lapply(seq_along(d@X), function(g) {
    unname(d@X[[g]][, match(vars, d@ov.names[[g]]), drop = FALSE])
  })
  x <- do.call(rbind, rows)
  x[is.na(x)] <- NA_real_
  x <- x[do.call(order, lapply(seq_along(vars), function(j) x[, j])), ]
  as.numeric(x)
}

# The identity of each unit of a LOO result, to pair two fits unit by unit. LOSO
# units are case numbers. LOCO units index the clusters in order of appearance
# within each group, which can differ between fits, so they are identified by
# the IDs in the data. A pooled fit then pairs with a multigroup fit. If groups
# reuse IDs, the group label is part of the identity too.
loo_unit_ids <- function(int, res) {
  pu <- res$per_unit
  if (res$type == "loso") {
    return(pu$unit)
  }
  by_group <- lapply(int$lavdata@Lp, function(lp) lp$cluster.id[[2L]])
  id <- unlist(by_group, use.names = FALSE)
  if (anyDuplicated(id)) {
    return(Map(c, as.character(pu$group), id[pu$unit]))
  }
  id[pu$unit]
}

# ---- Random-slope comparability ----------------------------------------------

# A random-slope likelihood is the density of the outcomes *given* the
# exogenous covariates, as for any fixed.x fit (see rs_scored_sets()), so fits
# may differ in their covariates as they may without random slopes. The
# conditions below are what puts a table of such fits on one scale, and each
# of them aborts: a Bayes factor between quantities on different scales is not
# a weaker statement but a meaningless one. A comparison of ordinary fits is
# untouched.
# The SE of a LOO difference rests on the differences of the fits case by case,
# and the cases are paired by their row in the data. Fits of the same data in
# another row order pass the checks of the units, so this compares the data
# that the paired rows hold: the values of every variable two fits share, and
# where they are missing. Stops at the first fit whose rows differ from those
# of the first fit.
check_loo_rows_same <- function(internals, units, modnames) {
  case_data <- function(m) {
    d <- m$lavdata
    rows <- lapply(seq_along(d@X), function(g) {
      x <- d@X[[g]]
      dimnames(x) <- list(d@case.idx[[g]], d@ov.names[[g]])
      x
    })
    vars <- unique(unlist(lapply(rows, colnames)))
    out <- matrix(
      NA_real_,
      sum(vapply(rows, nrow, 0L)),
      length(vars),
      dimnames = list(unlist(lapply(rows, rownames)), vars)
    )
    for (x in rows) {
      out[rownames(x), colnames(x)] <- x
    }
    out[as.character(units), , drop = FALSE]
  }
  first <- case_data(internals[[1L]])
  for (k in seq_along(internals)[-1L]) {
    other <- case_data(internals[[k]])
    shared <- intersect(colnames(first), colnames(other))
    a <- first[, shared, drop = FALSE]
    b <- other[, shared, drop = FALSE]
    if (!identical(is.na(a), is.na(b)) || !all(a == b, na.rm = TRUE)) {
      cli_abort(
        c(
          "LOO comparison pairs the cases of the fits by their row in the
           data, but the rows of {.val {modnames[k]}} hold other data than
           those of {.val {modnames[1L]}}.",
          "i" = "Fit every model to the same data in the same row order."
        ),
        class = "inlavaan_compare_rows"
      )
    }
  }
  invisible(TRUE)
}

check_rs_comparable <- function(internals, modnames) {
  specs <- lapply(internals, rs_spec)
  if (all(vapply(specs, is.null, logical(1)))) {
    return(invisible(NULL))
  }

  # (a) Are the covariates conditioned on, or modelled? A fixed.x = FALSE fit
  # scores them as outcomes, so its log-likelihood covers more variables.
  # As at fit time, a model with no observed exogenous variables carries
  # `fixed.x = FALSE` without anyone having asked for it, so the syntax-level
  # set decides. The stored partable is lavaan's own with extra columns,
  # which lavNames() reads unchanged.
  fixed_x <- vapply(
    internals,
    function(m) {
      isTRUE(m$lavmodel@fixed.x) ||
        length(lavaan::lavNames(m$partable, "ov.x")) == 0L
    },
    logical(1)
  )
  if (!all(fixed_x)) {
    cli_abort(
      c(
        "Cannot compare a random-slope fit with a {.code fixed.x = FALSE}
         fit: {.val {modnames[!fixed_x]}}.",
        "x" = "The random-slope likelihood conditions on the exogenous
               covariates, while a {.code fixed.x = FALSE} fit scores them as
               outcomes, so the marginal log-likelihoods and DICs are not on
               one scale.",
        "i" = "Refit with {.code fixed.x = TRUE}."
      ),
      class = "inlavaan_rs_compare_fixedx"
    )
  }

  # (b) Which variables are scored? Everything a fit does not condition on:
  # the outcomes, and the between-only endogenous variables it models.
  resp <- Map(scored_vars, internals, specs)
  same <- vapply(resp, identical, logical(1), y = resp[[1L]])
  if (!all(same)) {
    k <- which(!same)[1L]
    cli_abort(
      c(
        "Cannot compare fits that score different variables.",
        "x" = "{.val {modnames[1L]}} scores {.val {resp[[1L]]}} but
               {.val {modnames[k]}} scores {.val {resp[[k]]}}, so the
               marginal log-likelihoods and DICs are densities of different
               things.",
        "i" = "Keep the same outcome variables in every model."
      ),
      class = "inlavaan_rs_compare_resp"
    )
  }

  # (c) How accurately is the slope integrated out? Route B replaces the
  # closed form with Gauss-Hermite quadrature, whose error moves the
  # log-likelihood by an amount comparable with the differences being read
  # off the table.
  ngh <- unlist(lapply(specs, function(s) {
    if (is.null(s) || s$route != "B") NULL else as.integer(s$ngh)
  }))
  if (length(unique(ngh)) > 1L) {
    cli_abort(
      c(
        "Cannot compare Gauss-Hermite random-slope fits integrated with
         different node counts: {.val {sort(unique(ngh))}}.",
        "x" = "The quadrature error moves the log-likelihood by an amount
               comparable with the differences being interpreted.",
        "i" = "Give every fit the same {.arg integration.ngh}."
      ),
      class = "inlavaan_rs_compare_ngh"
    )
  }
  invisible(NULL)
}

#' @exportS3Method print compare.inlavaan_internal
print.compare.inlavaan_internal <- function(x, ...) {
  cat("Bayesian Model Comparison (INLAvaan)\n")
  if (isTRUE(attr(x, "loo_used"))) {
    ord <- attr(x, "loo_order")
    cat(
      "Models ordered by ELPD (Taylor LOO, ",
      if (identical(ord, 2L)) "second" else "first",
      "-order)\n",
      sep = ""
    )
  } else {
    cat("Models ordered by marginal log-likelihood\n")
  }
  if (isTRUE(attr(x, "loo_used"))) {
    cat("elpd_diff/se_diff are paired differences vs the best model\n")
    n_forced <- attr(x, "loo_n_forced")
    if (!is.null(n_forced) && n_forced > 0L) {
      cat(
        "Scored at first order throughout: ",
        n_forced,
        " of ",
        attr(x, "loo_n_models"),
        " models have units with no second-order term\n",
        sep = ""
      )
    }
  }
  cat("\n")
  print.data.frame(x, row.names = FALSE)
  invisible(x)
}

# Under the xcpc map, mloglik uses the priors of the correlation blocks
# normalised on their PD sets (see cor_map_log_mass()). Under the tanh map, and
# for a block that keeps that map in an xcpc fit, the priors stay unnormalised.
# When some fit has a normalised block, a Bayes factor needs a warning if
# another fit used the tanh map on a block, or if the xcpc fits do not leave the
# same blocks unnormalised. When no fit has one, every fit has the convention of
# the tanh map.
warn_cor_map_mixed <- function(internals, modnames) {
  masses <- lapply(internals, `[[`, "cor_log_mass")
  is_norm <- vapply(
    masses,
    function(lm) any(is.finite(lm$log_mass)),
    logical(1)
  )
  if (!any(is_norm)) {
    return(invisible(FALSE))
  }
  open <- lapply(internals, function(m) {
    tryCatch(cor_open_blocks(m), error = function(e) character(0))
  })
  is_open <- lengths(open) > 0L
  # A fit with no masses and open blocks used the tanh map
  is_tanh <- is_open & vapply(masses, is.null, logical(1))
  same <- vapply(open, identical, logical(1), y = open[[1L]])
  if (!any(is_tanh) && all(same)) {
    return(invisible(FALSE))
  }
  methods <- unlist(lapply(masses[is_open], function(lm) {
    lm$method[is.na(lm$log_mass)]
  }))
  cli_warn(
    c(
      "Comparing fits whose marginal log-likelihoods normalise the priors of
       the correlations differently.",
      "x" = "{.val {modnames[is_norm]}} normalise{?s/} the prior of
             correlation blocks on their positive definite matrices
             ({.code cor_map = \"xcpc\"}).",
      "x" = "{.val {modnames[is_open]}} {?has/have} blocks whose prior is not
             normalised.",
      "i" = if (any(is_tanh)) {
        "Fit every model with the same {.code cor_map}."
      },
      "i" = if ("none" %in% methods) {
        "Under {.code \"xcpc\"}, a block with an equality constraint or next
         to a fixed covariance, and every block of a model with random slopes
         or composites, keeps the tanh map and is not normalised. The Bayes
         factor leaves out its constant."
      },
      "i" = if (any(methods != "none")) {
        "The prior mass of a block could not be estimated. The Bayes factor
         leaves it out."
      }
    ),
    class = "inlavaan_compare_cor_map"
  )
  invisible(TRUE)
}
