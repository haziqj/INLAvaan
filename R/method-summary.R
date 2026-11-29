#' @exportS3Method summary inlavaan_internal
summary.inlavaan_internal <- function(object, ...) {
  structure(
    list(summary = object$summary),
    class = "summary.inlavaan_internal"
  )
}

#' @exportS3Method print summary.inlavaan_internal
print.summary.inlavaan_internal <- function(x, digits = 3, ...) {
  summ <- x$summary
  which_numeric <- sapply(summ, is.numeric)
  summ[, which_numeric] <- round(summ[, which_numeric], digits)
  print(summ)
  invisible(x)
}

# Match rows of one parameter table (e.g. parameterEstimates() output) to
# rows of another (e.g. standardisedsolution() output) by lhs/op/rhs and
# group, because the two need not align row-for-row: parameterEstimates()
# keeps user equality constraints and r-square rows that
# standardizedSolution() drops, and the latter keeps system equality
# constraints the former drops. Duplicate keys (the same parameter in
# different blocks of a multilevel model, where lavaan omits the block
# column) are matched by order of occurrence, both tables being in partable
# order. Rows with no counterpart get NA.
match_partable_rows <- function(a, b) {
  key <- function(df) {
    k <- paste(df$lhs, df$op, df$rhs, if (is.null(df$group)) 1L else df$group)
    paste(k, stats::ave(seq_along(k), k, FUN = seq_along))
  }
  match(key(a), key(b))
}

# Format a numeric column for the estimates table: nd decimal places, blanks
# for missing entries.
format_pe_col <- function(x, nd) {
  out <- rep("", length(x))
  ok <- !is.na(x)
  out[ok] <- formatC(x[ok], digits = nd, format = "f")
  out
}

summary_inlavaan <- function(
  object,
  header = TRUE,
  fit.measures = TRUE,
  estimates = TRUE,
  ci = TRUE,
  standardized = FALSE,
  standardised = standardized,
  rsquare = FALSE,
  postmedian = FALSE,
  postmode = FALSE,
  nmad = TRUE,
  kld = FALSE,
  vb_shift = FALSE,
  priors = TRUE,
  nd = 3L,
  ...
) {
  vb <- object@external$inlavaan_internal$vb
  vb_correction <- all(!is.na(vb$correction))
  # The VB route that the fit used, "onestep" or "full", or "none". A fit made
  # before the engine stored its quadrature ("sobol" or "gauss_hermite") in
  # place of the route, and an older one nothing. Both print "yes", which
  # fits the column of 10 characters ("gauss_hermite" does not).
  vb_label <- if (vb_correction) vb$method %||% "yes" else "none"
  if (vb_label %in% c("sobol", "gauss_hermite")) {
    vb_label <- "yes"
  }
  # A one step that failed its check was followed by a solve of the VB
  # equation (`vb_solve` in ?diagnostics), and the header says what ran. This
  # label is wider than the column, so its line takes the extra width from the
  # field of the name, and the right edge stays where it is.
  vb_engine <- object@external$inlavaan_internal$engine$diagnostics$vb
  if (identical(vb_label, "onestep") && isTRUE(vb_engine$solve)) {
    vb_label <- "onestep+solve"
  }
  vb_name_width <- 38L - max(0L, nchar(vb_label) - 10L)

  ## ----- Header --------------------------------------------------------------
  if (isTRUE(header)) {
    show_inlavaan(object)
  }

  ## ----- Fit measures --------------------------------------------------------
  if (
    isTRUE(fit.measures) && has_test(object@external$inlavaan_internal, "dic")
  ) {
    # DIC
    dic_list <- object@external$inlavaan_internal$DIC
    cat(
      "\nInformation Criteria:\n\n",
      sprintf("  %-38s", "Deviance (DIC)"),
      sprintf("  %10.3f", dic_list$dic),
      "\n",
      sprintf("  %-38s", "Effective parameters (pD)"),
      sprintf("  %10.3f", dic_list$pD),
      "\n"
    )
  }

  # Everything below prints the parameter estimates table
  if (!isTRUE(estimates)) {
    return(invisible(NULL))
  }

  marg_method <- object@external$inlavaan_internal$marginal_method

  # The R-square of a random-slope fit is replaced below
  pe_object <- object
  if (has_random_slopes(object@Model)) {
    pe_object <- rs_without_flags(object)
  }
  # lavaan also standardises the := rows for the R-square, where they may be
  # undefined.
  PE <- muffle_nan_warnings(lavaan::parameterEstimates(
    pe_object,
    se = FALSE, # create our own
    zstat = FALSE,
    ci = TRUE,
    standardized = FALSE,
    rsquare = rsquare,
    remove_eq = FALSE,
    remove_system_eq = TRUE,
    remove_ineq = FALSE,
    remove_def = FALSE,
    header = TRUE,
    output = "text"
  ))
  if (is.null(PE$block)) {
    PE$block <- 1
    PE$block[PE$op == ":="] <- 0
  }
  # lavaan's R-square of a random-slope model leaves the slope out of the
  # outcome's variance, so take it from the averaged implied variances
  r2_idx <- which(PE$op == "r2")
  if (length(r2_idx) > 0L && has_random_slopes(object@Model)) {
    r2 <- tryCatch(
      rs_rsquare(object, rs_spec(get_inlavaan_internal(object))$rs$info),
      inlavaan_rs_within_only = function(cond) warn_rs_left_out("R-square")
    )
    if (is.null(r2)) {
      PE <- PE[-r2_idx, , drop = FALSE]
    } else {
      r2 <- r2[r2$resvar, ]
      PE$est[r2_idx] <- r2$r2[match(
        paste(PE$lhs[r2_idx], PE$block[r2_idx]),
        paste(r2$lhs, r2$block)
      )]
    }
  }

  # # If PML, remove intercepts when not estimated
  # if (object@Model@estimator == "PML") {
  #   browser()
  # }

  # Now need to put information into PE from pt and summary
  pt <- object@ParTable
  summ <- object@external$inlavaan_internal$summary

  # Random slopes: lavaan drops the `s1 =~ s1` marker row from the
  # estimates and leaves the level-1 carrier at zero with nothing to say
  # why. Labelling the carrier with the slope name renders it as
  # `x1 (s1)`, and a legend under the table says where to read it.
  rs_labels <- character(0)
  if (!is.null(pt$rv) && any(nzchar(pt$rv))) {
    rvidx <- which(nzchar(pt$rv) & pt$op == "~")
    pervidx <- match(
      paste0(pt$lhs[rvidx], pt$op[rvidx], pt$rhs[rvidx], pt$block[rvidx]),
      paste0(PE$lhs, PE$op, PE$rhs, PE$block)
    )
    keep <- !is.na(pervidx)
    if (any(keep)) {
      if (is.null(PE$label)) {
        PE$label <- ""
      }
      PE$label[pervidx[keep]] <- pt$rv[rvidx][keep]
      rs_labels <- unique(pt$rv[rvidx][keep])
    }
  }

  ptfreeidx <- which(pt$free > 0)
  ptdefidx <- which(pt$op == ":=")
  ptdeltaidx <- which(pt$op == "~*~")
  ptcompidx <- composite_derived_rows(pt)
  ptcompidx <- ptcompidx[pt$names[ptcompidx] %in% rownames(summ)]
  ptidx <- c(ptfreeidx, ptdefidx, ptdeltaidx, ptcompidx)
  peidx <- match(
    paste0(
      pt$lhs[ptidx],
      pt$op[ptidx],
      pt$rhs[ptidx],
      pt$block[ptidx]
    ),
    paste0(PE$lhs, PE$op, PE$rhs, PE$block)
  )
  # Free rows by their (packed) free index, so rows that share a label share a
  # summary row. Defined and delta rows by name.
  summidx <- c(
    pt$free[ptfreeidx],
    match(pt$names[c(ptdefidx, ptdeltaidx, ptcompidx)], rownames(summ))
  )
  # The parameter table keeps a composite's variance and intercept at the
  # posterior means of the weights, but the summary reports their posterior
  # means.
  compidx <- tail(seq_along(ptidx), length(ptcompidx))
  compidx <- compidx[!is.na(peidx[compidx])]
  PE$est[peidx[compidx]] <- summ$Mean[summidx[compidx]]

  char.format <- paste("%", max(8, nd + 5), "s", sep = "")
  PE$SD <- ""
  PE$SD[peidx] <- formatC(summ$SD[summidx], digits = nd, format = "f")

  if (isTRUE(ci)) {
    PE$`2.5%` <- ""
    PE$`2.5%`[peidx] <- formatC(summ$`2.5%`[summidx], digits = nd, format = "f")
  }

  if (isTRUE(postmedian)) {
    PE$`50%` <- ""
    PE$`50%`[peidx] <- formatC(summ$`50%`[summidx], digits = nd, format = "f")
  }

  if (isTRUE(ci)) {
    PE$`97.5%` <- ""
    PE$`97.5%`[peidx] <- formatC(
      summ$`97.5%`[summidx],
      digits = nd,
      format = "f"
    )
  }

  if (isTRUE(postmode)) {
    PE$Mode <- ""
    PE$Mode[peidx] <- formatC(summ$Mode[summidx], digits = nd, format = "f")
  }

  # Standardised solution?
  if (isTRUE(standardised)) {
    stdlv <- tryCatch(
      standardisedsolution(object, type = "std.lv", ...),
      inlavaan_rs_within_only = function(cond) {
        warn_rs_left_out("standardised estimates")
      }
    )
    standardised <- !is.null(stdlv)
  }
  if (isTRUE(standardised)) {
    stdall <- standardisedsolution(object, type = "std.all", ...)
    stdidx <- match_partable_rows(PE, stdlv)
    PE$std.lv <- format_pe_col(stdlv$est.std[stdidx], nd)
    PE$std.all <- format_pe_col(stdall$est.std[stdidx], nd)
  }

  # NMAD (skewnorm marginal fit quality)
  if (isTRUE(nmad)) {
    # nocov start
    int <- object@external$inlavaan_internal
    nmad_vals <- tryCatch(
      int$approx_data[seq_along(int$theta_star), "nmad"],
      error = function(e) NULL
    )
    if (!is.null(nmad_vals) && !all(is.na(nmad_vals))) {
      PE$NMAD <- ""
      PE$NMAD[peidx] <- formatC(nmad_vals[summidx], digits = nd, format = "f")
      PE$NMAD[peidx][grepl("NA", PE$NMAD[peidx])] <- ""
    }
  } # nocov end

  # KLD and VB shift in units of posterior SD (opt-in)
  if (isTRUE(vb_correction)) {
    # nocov start
    if (isTRUE(kld)) {
      PE$KLD <- ""
      PE$KLD[peidx] <- formatC(summ$kld[summidx], digits = nd, format = "f")
      PE$KLD[peidx][grepl("NA", PE$KLD[peidx])] <- ""
    }

    if (isTRUE(vb_shift)) {
      PE$VBshift <- ""
      PE$VBshift[peidx] <- formatC(
        summ$vb_shift_sigma[summidx],
        digits = nd,
        format = "f"
      )
      PE$VBshift[peidx][grepl("NA", PE$VBshift[peidx])] <- ""
    }
  } # nocov end

  if (isTRUE(priors)) {
    # nocov start
    PE$Prior <- ""
    PE$Prior[peidx] <- summ$Prior[summidx]
    PE$Prior[peidx][is.na(PE$Prior[peidx])] <- ""
  } # nocov end

  # If PML, intercepts shown regardless
  if (object@Model@estimator == "PML") {
    int_idx <- PE$est == 0 & pt$op == "~1"
    PE <- PE[!int_idx, ]
  }

  # Repair credible intervals labels
  garb <- capture.output(PE)
  garb <- gsub("X2.5.", " 2.5%", garb)
  garb <- gsub(" X50.", "  50%", garb)
  garb <- gsub("X97.5.", " 97.5%", garb)

  # Add Parameter Estimates section
  idxpehead <- grep("Parameter Estimates", garb)
  idxparameterization <- grep("Parameterization", garb)
  if (length(idxparameterization) > 0) {
    garb <- garb[-idxparameterization]
  }

  newgarb <- garb[1:(idxpehead + 1)]
  if (length(idxparameterization) > 0) {
    PARAMZ <- gsub(
      "^([a-z])",
      "\\U\\1",
      object@Options$parameterization,
      perl = TRUE
    )
    newgarb <- c(
      newgarb,
      capture.output(cat(
        "\n",
        sprintf("  %-38s", "Parameterization"),
        sprintf("  %10s", PARAMZ)
      ))[2]
    )
  }
  newgarb <- c(
    newgarb,
    capture.output(cat(
      "\n",
      sprintf("  %-38s", "Marginalisation method"),
      sprintf("  %10s", toupper(marg_method))
    ))[2],
    capture.output(cat(
      "\n",
      sprintf("  %-*s", vb_name_width, "VB correction"),
      sprintf("  %10s", toupper(vb_label))
    ))[2],
    garb[(idxpehead + 2):length(garb)]
  )

  if (length(rs_labels) > 0) {
    rs_names <- paste(rs_labels, collapse = ", ")
    newgarb <- c(
      newgarb,
      "",
      paste0(
        "  (",
        rs_names,
        ")  random slope",
        if (length(rs_labels) > 1L) "s" else "",
        ": mean, variance and regressions appear as ",
        rs_names,
        " at Level 2"
      )
    )
  }

  # Print
  cat(paste0(newgarb, collapse = "\n"))
  cat("\n")

  # Note := rows summarised over part of the posterior (see defined_draws())
  undef <- object@external$inlavaan_internal$def_undefined
  undef <- undef[undef > 0]
  if (length(undef) > 0) {
    cat(
      "\nDefined parameters summarised over the draws where they are defined:\n",
      paste0("  ", names(undef), ": undefined in ", format_share(undef), "\n"),
      sep = ""
    )
  }
}

#' @param header Logical; if TRUE, print model fit information header.
#' @param fit.measures Logical; if TRUE, print fit measures (DIC and pD;
#'   PPP is printed by the header regardless). Both require the fit to
#'   have computed them, see the `test` argument of [inlavaan()].
#' @param estimates Logical; if TRUE, print parameter estimates table.
#' @param ci Logical; if TRUE (default), include 95% credible intervals
#'   (2.5% and 97.5% posterior quantiles) in the estimates table.
#' @param standardized Logical; if TRUE, include standardized estimates.
#' @param standardised Alias of `standardized`; either spelling is accepted
#'   (the alias wins if both are supplied).
#' @param rsquare Logical; if TRUE, include R-square values for the observed
#'   dependent variables, computed at the posterior mean point estimates.
#' @param postmedian Logical; if TRUE, include posterior median in estimates.
#' @param postmode Logical; if TRUE, include posterior mode in estimates.
#' @param nmad Logical; if TRUE (default), include the NMAD column for
#'   skew-normal marginal fit quality.
#' @param kld Logical; if FALSE (default), omit the per-parameter KLD column.
#'   Set to TRUE to show it.
#' @param vb_shift Logical; if FALSE (default), omit the VB shift column
#'   (shift in units of posterior SD). Set to TRUE to show it.
#' @param priors Logical; if TRUE, include prior information in estimates.
#' @param nd Integer; number of decimal places to print for numeric values.
#'
#' @name summary
#' @rdname INLAvaan-class
#' @aliases summary,INLAvaan-method
#' @export
setMethod("summary", "INLAvaan", summary_inlavaan)
