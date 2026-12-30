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
  level = 0.95,
  ...
) {
  check_pe_level(level)
  check_saved_ordinal_fit(object@external$inlavaan_internal, "summary")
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
  # The scan behind the skew-normal marginals (`marginal_scan`). Gaussian
  # marginals have no scan, and a fit made before the engine stored its scan
  # has none to show: both leave the line out.
  scan_label <- object@external$inlavaan_internal$engine$marginal_scan
  scan_label <- if (length(scan_label) == 1L && !is.na(scan_label)) {
    toupper(scan_label)
  }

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

  int <- object@external$inlavaan_internal
  summ <- int$summary
  if (
    !is.null(latent_ar_spec(int)) && (isTRUE(rsquare) || isTRUE(standardised))
  ) {
    cli_warn(
      "R-square and standardised estimates are unavailable with latent
       centring. Showing the unstandardised estimates.",
      class = "inlavaan_latent_centring_method"
    )
    rsquare <- standardised <- FALSE
  }

  # The table of parameterestimates(), with the rows that summary() prints
  PE <- pe_table(
    object,
    level = level,
    ci = isTRUE(ci),
    output = "text",
    rsquare = rsquare,
    frame_args = list(
      remove_eq = FALSE,
      remove_system_eq = TRUE,
      remove_ineq = FALSE,
      remove_def = FALSE
    ),
    fn = "summary"
  )
  # The intercepts and scaling factors of binary items are fixed
  if (is_binary_fit(int)) {
    PE <- PE[!PE$op %in% c("~1", "~*~"), , drop = FALSE]
  }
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

  # Random slopes: lavaan drops the `s1 =~ s1` marker row from the
  # estimates and leaves the level-1 carrier at zero with nothing to say
  # why. Labelling the carrier with the slope name renders it as
  # `x1 (s1)`, and a legend under the table says where to read it.
  pt <- object@ParTable
  rs_labels <- character(0)
  if (!is.null(pt$rv) && any(nzchar(pt$rv))) {
    carrier <- !is.na(PE$pt_row) & PE$op == "~"
    carrier[carrier] <- nzchar(pt$rv[PE$pt_row[carrier]])
    if (any(carrier)) {
      if (is.null(PE$label)) {
        PE$label <- ""
      }
      PE$label[carrier] <- pt$rv[PE$pt_row[carrier]]
      rs_labels <- unique(PE$label[carrier])
    }
  }

  # The numbers of the rows with a posterior summary, as text with nd decimals.
  # The other rows are blank.
  srow <- PE$summary_row
  has <- !is.na(srow)
  pe_se <- PE$se
  pe_lower <- PE$ci.lower
  pe_upper <- PE$ci.upper
  PE$se <- PE$ci.lower <- PE$ci.upper <- PE$pt_row <- PE$summary_row <- NULL
  col <- function(x) {
    out <- rep("", length(has))
    out[has] <- formatC(x[has], digits = nd, format = "f")
    out
  }
  blank_na <- function(x) {
    x[grepl("NA", x)] <- ""
    x
  }
  summ_col <- function(name) {
    out <- rep(NA, length(has))
    out[has] <- summ[[name]][srow[has]]
    out
  }

  # The bounds of the interval are titled by their probabilities, such as 2.5%
  # and 97.5% at level 0.95. At a level so close to 0 that a title reads 50%,
  # the title of the median, they are titled ci.lower and ci.upper.
  a <- (1 - level) / 2
  ci_titles <- c(format_prob(a), format_prob(1 - a))
  if (any(ci_titles == "50%")) {
    ci_titles <- c("ci.lower", "ci.upper")
  }
  PE$SD <- col(pe_se)
  if (isTRUE(ci)) {
    PE[[ci_titles[1L]]] <- col(pe_lower)
  }
  if (isTRUE(postmedian)) {
    PE$`50%` <- col(summ_col("50%"))
  }
  if (isTRUE(ci)) {
    PE[[ci_titles[2L]]] <- col(pe_upper)
  }
  if (isTRUE(postmode)) {
    PE$Mode <- col(summ_col("Mode"))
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
    PE$Std.lv <- format_pe_col(stdlv$est.std[stdidx], nd)
    PE$Std.all <- format_pe_col(stdall$est.std[stdidx], nd)
  }

  # NMAD (skewnorm marginal fit quality)
  if (isTRUE(nmad)) {
    # nocov start
    nmad_vals <- tryCatch(
      int$approx_data[seq_along(int$theta_star), "nmad"],
      error = function(e) NULL
    )
    # On the scale of a marker item the estimates have no scan of their own
    if (!is.null(int$marker)) {
      nmad_vals <- NULL
    }
    # A correlation with a reordered scan of its own (see cor_map_scans())
    # reports the fit of that scan
    scans <- int$cor_scans
    if (!is.null(nmad_vals) && NROW(scans) > 0L) {
      at <- match(rownames(scans), names(int$coefficients))
      nmad_vals[at[!is.na(at)]] <- scans$nmad[!is.na(at)]
    }
    if (!is.null(nmad_vals) && !all(is.na(nmad_vals))) {
      PE$NMAD <- blank_na(col(nmad_vals[srow]))
    }
  } # nocov end

  # KLD and VB shift in units of posterior SD (opt-in)
  if (isTRUE(vb_correction)) {
    # nocov start
    if (isTRUE(kld)) {
      PE$KLD <- blank_na(col(summ_col("kld")))
    }
    if (isTRUE(vb_shift)) {
      PE$VBshift <- blank_na(col(summ_col("vb_shift_sigma")))
    }
  } # nocov end

  if (isTRUE(priors)) {
    # nocov start
    prior <- summ_col("Prior")
    prior[is.na(prior)] <- ""
    PE$Prior <- prior
  } # nocov end

  ## ----- Print ---------------------------------------------------------------
  cat("\nParameter Estimates:\n\n")
  if (is_binary_fit(int)) {
    pe_header_line(
      "Parameterization",
      if (isTRUE(int$marker$theta)) "THETA" else "DELTA"
    )
    pe_header_line("Link function", toupper(int$binary$link))
    pe_header_line("Factors integrated out by", toupper(int$binary$inner))
  }
  if (!is.null(latent_ar_spec(int))) {
    pe_header_line("Lag centring", "LATENT")
  }
  pe_header_line("Marginalisation method", toupper(int$marginal_method))
  if (!is.null(scan_label)) {
    pe_header_line("Marginal scan", scan_label)
  }
  pe_header_line("VB correction", toupper(vb_label), vb_name_width)
  print_estimates(
    PE,
    nd = nd,
    group_label = lavaan::lavInspect(object, "group.label"),
    level_label = lavaan::lavInspect(object, "level.label")
  )

  # A binary fit that is reported on another scale (see R/binary-marker.R)
  if (!is.null(int$marker)) {
    cat("\n  Estimates are posterior medians, and SDs are scaled MADs\n")
  }

  if (length(rs_labels) > 0) {
    rs_names <- paste(rs_labels, collapse = ", ")
    cat(
      "\n  (",
      rs_names,
      ")  random slope",
      if (length(rs_labels) > 1L) "s" else "",
      ": mean, variance and regressions appear as ",
      rs_names,
      " at Level 2\n",
      sep = ""
    )
  }

  # Note := rows summarised over part of the posterior (see defined_draws())
  undef <- int$def_undefined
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
#' @param estimates Logical; if TRUE, print parameter estimates table. Its
#'   numbers are those of [parameterestimates()], which returns them as a data
#'   frame.
#' @param ci Logical. If TRUE (default), show the equal-tailed credible
#'   interval at `level`. Its columns are titled by their quantiles, such as
#'   2.5% and 97.5%.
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
#' @param nd Integer. The number of decimal places of the numbers in the
#'   estimates table, the estimates included.
#' @param level The probability of the credible interval, a number between 0
#'   and 1. Defaults to 0.95.
#'
#' @name summary
#' @rdname INLAvaan-class
#' @aliases summary,INLAvaan-method
#' @export
setMethod("summary", "INLAvaan", summary_inlavaan)
