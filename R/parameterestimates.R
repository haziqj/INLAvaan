#' Posterior summaries of the parameters as a data frame
#'
#' The posterior summary of each parameter of an INLAvaan fit, as a numeric
#' data frame with the rows and the column names of
#' [lavaan::parameterEstimates()]. Use it for your own tables, or to collect the
#' estimates of many fits in a simulation. [summary()] prints the same numbers.
#'
#' @param object An object of class [INLAvaan]. Any other object, such as a
#'   lavaan or blavaan fit, is passed to [lavaan::parameterEstimates()] with all
#'   its arguments.
#' @param ... For an INLAvaan fit: `se` and `ci` (`FALSE` drops the columns),
#'   and the arguments of [lavaan::parameterEstimates()] that choose rows
#'   (`remove.eq`, `remove.ineq`, `remove.system.eq`, `remove.def`,
#'   `remove.nonfree`, `remove.unused`, `remove.step1`, `remove.aux`) and
#'   `plabel`. Arguments that ask for standardised estimates, R-square or other
#'   output give an error. `zstat`, `pvalue`, `boot.ci.type`, `cov.std`,
#'   `fmi.options` and `header` are accepted, so that code written for lavaan
#'   runs, and change nothing: there is never a z or p-value column. For other
#'   objects: any argument of [lavaan::parameterEstimates()].
#' @param level The probability of the equal-tailed credible interval, between
#'   0 and 1. Defaults to 0.95. Give it by name.
#'
#' @returns A data frame of class `c("lavaan.data.frame", "data.frame")`, with
#'   one row per row of [lavaan::parameterEstimates()] and these columns, in
#'   this order: `lhs`, `op`, `rhs`, then `block`, `level`, `group`, `efa` and
#'   `label` where lavaan gives them, then `est`, `se`, `ci.lower` and
#'   `ci.upper`, and `plabel` if asked for. `est`, `se`, `ci.lower` and
#'   `ci.upper` are numeric.
#'
#' @details
#' ## Columns
#'
#' `est` is the posterior mean, `se` the posterior standard deviation, and
#' `ci.lower` and `ci.upper` the bounds of the equal-tailed credible interval
#' at `level`. The other columns are those of [lavaan::parameterEstimates()]:
#' `block` and `group` for a model with several groups, `block` and `level`
#' for a two-level model, and `label` when the model has labels. There is no
#' z statistic and no p-value.
#'
#' `as.data.frame()` gives a plain data frame. The class `lavaan.data.frame`
#' only makes `print()` round the numbers to three decimals.
#'
#' ## Where the interval comes from
#'
#' The interval is equal-tailed: its bounds are the quantiles of the
#' posterior at \eqn{(1 - \mathrm{level})/2}{(1 - level)/2} and
#' \eqn{(1 + \mathrm{level})/2}{(1 + level)/2}.
#' A free parameter uses the quantiles of its skew-normal (or normal) marginal.
#' A covariance, a defined (`:=`) parameter, the variance or intercept of a
#' composite, or an intercept that the fit centres (see `centring` in
#' [inlavaan_control()]) uses the skew-normal fitted to its posterior draws, or
#' the quantiles of the draws themselves. The interval is never the mean plus
#' or minus a multiple of the standard deviation. No random numbers are drawn,
#' so the same call always gives the same numbers, and the interval at a lower
#' level lies inside the interval at a higher level.
#'
#' The bounds of the rows summarised from draws carry Monte Carlo error, which
#' grows as `level` nears 1, because fewer draws lie in each tail. For such a
#' level, fit the model with a larger `nsamp`.
#'
#' ## Fixed parameters and other rows
#'
#' A fixed parameter, such as a loading fixed to 1, has the value it is fixed
#' at in `est`, 0 in `se`, and both bounds at its value, as in lavaan. An
#' equality constraint such as `a == b` or `a == 0.8` is built into the
#' parameters, so the table has no rows for constraints. A defined parameter
#' that is undefined in almost every draw has `NA` in every column.
#'
#' `remove.nonfree = TRUE` keeps the meaning it has in lavaan: it drops every
#' row that is not a free parameter, so also the scaling parameters and the
#' variances and intercepts of composites, whose posteriors come from the
#' draws. To keep every row that has a posterior spread, keep the rows with
#' `se > 0` instead.
#'
#' The variance and the intercept of a composite hold their posterior means,
#' as [summary()] shows them. In [lavaan::parameterEstimates()] they hold the
#' values at the posterior means of the weights.
#'
#' For a model with random slopes (lavaan's `rv()`), the level-1 regression
#' that carries a slope is fixed at 0, so it reads 0 in every column. The
#' slope's own rows are at level 2.
#'
#' ## lavaan and blavaan
#'
#' INLAvaan exports `parameterEstimates()` and `parameterestimates()`, which
#' mask those of lavaan when INLAvaan is attached after lavaan. A call on any
#' object that is not an INLAvaan fit goes to [lavaan::parameterEstimates()]
#' with all its arguments, so a lavaan or blavaan fit gets what lavaan gives
#' it. If lavaan is attached after INLAvaan, lavaan's functions mask these,
#' and an INLAvaan fit then gets only the posterior means. Call
#' `INLAvaan::parameterestimates()` in that case.
#'
#' ## Fits from earlier versions
#'
#' Level 0.95 always works, because it reads the stored summary. Another level
#' needs the posterior draws of the parameters that are summarised from draws
#' with no skew-normal fitted to them (with `marginal_method = "gaussian"`, for
#' example). A fit made by an earlier version did not keep them, so such a
#' call stops. Fit the model again with `fit <- update(fit)`.
#'
#' @seealso [summary()], [standardisedsolution()], [coef()], [vcov()]
#'
#' @example inst/examples/ex-parameterestimates.R
#' @export
#' @name parameterestimates
#' @rdname parameterestimates
parameterestimates <- function(object, ..., level = 0.95) {
  if (!inherits(object, "INLAvaan")) {
    if (inherits(object, "inlavaan_internal")) {
      cli_abort(
        c(
          "{.fn parameterestimates} needs the fitted {.cls INLAvaan} object,
           not its internal list.",
          "i" = "Pass the object that {.fn acfa}, {.fn asem} or
                 {.fn inlavaan} returned."
        ),
        class = "inlavaan_pe_args",
        call = NULL
      )
    }
    # lavaan's own function, with lavaan's arguments in lavaan's order. The
    # level is passed only when it was given, so that a positional call reaches
    # lavaan unchanged.
    if (missing(level)) {
      return(lavaan::parameterEstimates(object, ...))
    }
    return(lavaan::parameterEstimates(object, ..., level = level))
  }

  args <- pe_args(list(...))
  check_pe_level(level)
  ci <- isTRUE(args$se) && isTRUE(args$ci)
  pe <- pe_table(
    object,
    level = level,
    ci = ci,
    output = "data.frame",
    frame_args = args$frame
  )
  pe$pt_row <- pe$summary_row <- NULL
  if (!isTRUE(args$se)) {
    pe$se <- NULL
  }
  if (!ci) {
    pe$ci.lower <- pe$ci.upper <- NULL
  }
  class(pe) <- c("lavaan.data.frame", "data.frame")
  pe
}

#' @name parameterestimates
#' @rdname parameterestimates
#' @export
parameterEstimates <- parameterestimates

## ----- Arguments -------------------------------------------------------------

# The arguments of lavaan::parameterEstimates() that choose the rows, which are
# passed on in snake case.
pe_frame_args <- c(
  "remove_system_eq",
  "remove_eq",
  "remove_ineq",
  "remove_def",
  "remove_nonfree",
  "remove_step1",
  "remove_unused",
  "remove_aux",
  "plabel"
)

# Arguments of lavaan::parameterEstimates() that change nothing in a table of
# posterior summaries, accepted with any value.
pe_ignored_args <- c(
  "zstat",
  "pvalue",
  "boot_ci_type",
  "cov_std",
  "fmi_options",
  "header"
)

# Arguments accepted only when they ask for nothing, and why
pe_false_args <- c(
  standardized = "Standardised posterior estimates come from
                  {.fn standardisedsolution}.",
  rsquare = "{.code summary(fit, rsquare = TRUE)} prints the R-square.",
  fmi = "The fraction of missing information is not defined for an INLAvaan
         fit.",
  add_attributes = "{.fn parameterestimates} returns a data frame.
                    {.fn summary} prints the table.",
  output = "{.fn parameterestimates} returns a data frame. {.fn summary}
            prints the table."
)

# The arguments in `...` of parameterestimates() for an INLAvaan fit. A name is
# read with `.` as `_`, so remove.eq and remove_eq are the same argument, and
# standardised is standardized. Returns the arguments for lavaan's table
# (`frame`) and the flags `se` and `ci`. Anything else is an error.
pe_args <- function(dots) {
  out <- list(frame = list(), se = TRUE, ci = TRUE)
  if (length(dots) == 0L) {
    return(out)
  }
  nms <- names(dots) %||% rep("", length(dots))
  key <- gsub(".", "_", nms, fixed = TRUE)
  key[key == "standardised"] <- "standardized"

  is_flag <- function(x) is.logical(x) && length(x) == 1L && !is.na(x)
  unnamed <- !nzchar(nms)
  dup <- unique(key[!unnamed & duplicated(key)])
  unknown <- not_flag <- refused <- character(0)
  for (i in which(!unnamed & !key %in% dup)) {
    k <- key[i]
    x <- dots[[i]]
    if (k %in% c(pe_frame_args, "se", "ci")) {
      if (!is_flag(x)) {
        not_flag <- c(not_flag, nms[i])
      } else if (k %in% pe_frame_args) {
        out$frame[[k]] <- x
      } else {
        out[[k]] <- x
      }
    } else if (k %in% pe_ignored_args) {
      next
    } else if (k == "output") {
      ok <- is.character(x) &&
        length(x) == 1L &&
        tolower(x) %in% c("data.frame", "table")
      if (!ok) {
        refused <- c(refused, k)
      }
    } else if (k %in% names(pe_false_args)) {
      ok <- identical(x, FALSE) ||
        (k == "standardized" && is.character(x) && length(x) == 0L)
      if (!ok) {
        refused <- c(refused, k)
      }
    } else {
      unknown <- c(unknown, nms[i])
    }
  }

  bad <- c(nms[!unnamed & key %in% dup], unknown, not_flag)
  bad <- c(bad, nms[!unnamed & key %in% refused])
  if (length(bad) == 0L && !any(unnamed)) {
    return(out)
  }
  bullets <- character(0)
  if (any(unnamed)) {
    bullets <- c(
      bullets,
      "x" = "Arguments after {.arg object} must be named.",
      "i" = "Give the level by name, for example {.code level = 0.9}."
    )
  }
  if (length(dup) > 0L) {
    bullets <- c(
      bullets,
      "x" = "{.arg {nms[!unnamed & key %in% dup]}} name the same argument."
    )
  }
  if (length(unknown) > 0L) {
    bullets <- c(
      bullets,
      "x" = "{.fn parameterestimates} has no argument{?s} {.arg {unknown}} for
             an INLAvaan fit.",
      "i" = "It takes {.arg level}, {.arg se}, {.arg ci} and the arguments of
             lavaan that choose rows, such as {.arg remove.nonfree}."
    )
  }
  if (length(not_flag) > 0L) {
    bullets <- c(
      bullets,
      "x" = "{.arg {not_flag}} must be {.code TRUE} or {.code FALSE}."
    )
  }
  why <- unique(pe_false_args[unique(refused)])
  names(why) <- rep("i", length(why))
  bullets <- c(bullets, why)
  header <- if (length(bad) > 0L) {
    "{.fn parameterestimates} cannot use {.arg {bad}} for an INLAvaan fit."
  } else {
    "{.fn parameterestimates} cannot use an unnamed argument for an INLAvaan
     fit."
  }
  cli_abort(c(header, bullets), class = "inlavaan_pe_args", call = NULL)
}

# One finite number strictly between 0 and 1
check_pe_level <- function(level) {
  ok <- is.numeric(level) &&
    length(level) == 1L &&
    is.finite(level) &&
    level > 0 &&
    level < 1
  if (!ok) {
    given <- deparse1(level)
    cli_abort(
      c(
        "{.arg level} must be one number between 0 and 1.",
        "x" = "You gave {.code {given}}."
      ),
      class = "inlavaan_pe_level",
      call = NULL
    )
  }
  invisible(level)
}

## ----- The table -------------------------------------------------------------

# The one source of the numbers of parameterestimates() and summary(): lavaan's
# table of the fit (its rows, its identifying columns and its order), with est,
# se, ci.lower and ci.upper taken from the posterior summary right after est.
# Two more columns map each row to its parameter-table row (pt_row) and to its
# row of the summary (summary_row). The callers drop them.
pe_table <- function(
  object,
  level = 0.95,
  ci = TRUE,
  output = c("data.frame", "text"),
  rsquare = FALSE,
  frame_args = list(),
  fn = "parameterestimates"
) {
  output <- match.arg(output)
  int <- object@external$inlavaan_internal
  check_saved_ordinal_fit(int, fn)
  summ <- int$summary

  # lavaan refuses the R-square of a random-slope model, so the frame is that of
  # a copy without the random-slope flags. Its rows are the same.
  pe_object <- object
  if (has_random_slopes(object@Model)) {
    pe_object <- rs_without_flags(object)
  }
  # lavaan also standardises the := rows for the R-square, where they may be
  # undefined.
  pe <- muffle_nan_warnings(do.call(
    lavaan::parameterEstimates,
    c(
      list(
        quote(pe_object),
        se = FALSE,
        zstat = FALSE,
        pvalue = FALSE,
        ci = FALSE,
        standardized = FALSE,
        fmi = FALSE,
        rsquare = rsquare,
        header = FALSE,
        output = output
      ),
      frame_args
    )
  ))

  pt <- object@ParTable
  pt_row <- pe_partable_rows(pe, pt)
  summary_row <- pe_summary_rows(pt, rownames(summ))[pt_row]
  # nocov start
  if (anyNA(pt_row[pe$op != "r2"])) {
    cli_abort(
      "Some rows of lavaan's table have no row in the parameter table.",
      .internal = TRUE
    )
  }
  free_row <- !is.na(pt_row) & pt$free[pt_row] > 0L
  if (anyNA(summary_row[free_row])) {
    cli_abort(
      "Some free parameters have no row in the posterior summary.",
      .internal = TRUE
    )
  } # nocov end

  has <- !is.na(summary_row)
  fixed <- !has &
    !is.na(pt_row) &
    !pt$op[pt_row] %in% c(":=", "==", "<", ">")

  est <- pe$est
  est[has] <- summ$Mean[summary_row[has]]
  se <- rep(NA_real_, length(est))
  se[has] <- summ$SD[summary_row[has]]
  se[fixed] <- 0
  lower <- upper <- rep(NA_real_, length(est))
  if (isTRUE(ci)) {
    q <- pe_quantiles(int, level, rows = unique(summary_row[has]), fn = fn)
    lower[has] <- q[summary_row[has], 1L]
    upper[has] <- q[summary_row[has], 2L]
    lower[fixed] <- est[fixed]
    upper[fixed] <- est[fixed]
  }

  pe$est <- est
  pe$se <- se
  pe$ci.lower <- lower
  pe$ci.upper <- upper
  # The three new columns right after est, as in lavaan's own table
  new_cols <- c("se", "ci.lower", "ci.upper")
  rest <- setdiff(names(pe), new_cols)
  at <- match("est", rest)
  pe <- pe[c(rest[seq_len(at)], new_cols, rest[-seq_len(at)])]
  pe$pt_row <- pt_row
  pe$summary_row <- summary_row
  pe
}

## ----- Row maps --------------------------------------------------------------

# The parameter-table row of each row of a lavaan output table, by lhs, op, rhs
# and, when the table has one, block. Rows that lavaan adds, such as R-square,
# get NA.
pe_partable_rows <- function(pe, pt) {
  key <- function(df, blk) {
    k <- paste(df$lhs, df$op, df$rhs, sep = "\r")
    if (blk) paste(k, df$block, sep = "\r") else k
  }
  blk <- !is.null(pe$block)
  match(key(pe, blk), key(pt, blk))
}

# The row of the fit's summary for each parameter-table row: a free parameter by
# its (packed) free index, so parameters held equal share a row, and a := or
# composite row by its name. NA for every other row.
pe_summary_rows <- function(pt, summary_names) {
  out <- rep(NA_integer_, length(pt$lhs))
  free <- pt$free > 0L
  out[free] <- pt$free[free]
  named <- pt$op == ":="
  named[composite_derived_rows(pt)] <- TRUE
  # The residual variances of binary items, which only their fits summarise
  named[pt$mat %in% "theta_var" & !free] <- TRUE
  out[named] <- match(pt$names[named], summary_names)
  out
}

## ----- Intervals -------------------------------------------------------------

# The bounds of the equal-tailed interval at `level` for every row of the
# summary, as a matrix of two columns. The rows not in `rows` may be NA. Level
# 0.95 reads the stored quantiles, which every fit has.
pe_quantiles <- function(int, level, rows, fn = "parameterestimates") {
  if (abs(level - 0.95) < 1e-10) {
    out <- as.matrix(int$summary[, c("2.5%", "97.5%")])
    dimnames(out) <- list(rownames(int$summary), NULL)
    return(out)
  }
  check_fit_layout(int, fn)
  a <- (1 - level) / 2
  summary_quantiles(int, c(a, 1 - a), rows = rows, fn = fn)
}

# The quantiles at `probs` of the posterior of the summary rows in `rows`, one
# row per row of the summary (NA for the others). A row with kept draws uses
# their type-7 quantiles, a row with a skew-normal fitted to its draws the
# quantiles of that fit, a correlation with a reordered scan (see
# cor_map_scans()) the quantiles of the marginal of its own coordinate, mapped
# by ginv, and a free parameter the quantiles of its marginal, mapped by ginv.
# These are the computations that gave the stored quantiles, so the stored ones
# are reproduced exactly. No random numbers are drawn.
summary_quantiles <- function(
  int,
  probs,
  rows = seq_len(nrow(int$summary)),
  fn = "parameterestimates"
) {
  summ <- int$summary
  nms <- rownames(summ)
  m <- length(int$theta_star)
  pt <- int$partable
  ptfree <- which(pt$free > 0L & !duplicated(pt$free))
  ad <- int$approx_data
  draws <- int$summary_draws
  sn <- sn_fitted_names(ad, m)
  drawn <- drawn_row_names(int)
  method <- int$marginal_method
  # NULL in a fit made before cor_marginals = "scan", or without it
  scans <- int$cor_scans
  # The correlations of the xcpc map whose skew-normal is on the atanh scale
  # (see summarise_cor_draws_sn())
  on_atanh <- if (identical(attr(pt, "cor_map")$draws_scale, "atanh")) {
    pt$names[cor_map_summary_rows(pt, int$cov_as_cor, rownames(scans))]
  }

  out <- matrix(NA_real_, nrow(summ), length(probs))
  dimnames(out) <- list(nms, NULL)
  no_draws <- character(0)
  resid <- NULL
  if (is_binary_fit(int) && any(rows > m)) {
    resid <- binary_residual_draws(int)
  }
  for (i in rows) {
    nm <- nms[i]
    if (nm %in% colnames(resid)) {
      out[i, ] <- stats::quantile(resid[, nm], probs, names = FALSE)
    } else if (nm %in% colnames(draws)) {
      y <- draws[, nm]
      y <- y[is.finite(y)]
      if (length(y) >= 2L) {
        out[i, ] <- stats::quantile(y, probs, names = FALSE)
      }
    } else if (nm %in% sn) {
      # The fit to the draws is the row of this name after the marginals
      j <- m + match(nm, rownames(ad)[-seq_len(m)])
      q <- qsnorm(
        probs,
        xi = ad[j, "xi"],
        omega = ad[j, "omega"],
        alpha = ad[j, "alpha"]
      )
      out[i, ] <- if (nm %in% on_atanh) tanh(q) else q
    } else if (nm %in% rownames(scans)) {
      ginv <- pt$ginv[[match(nm, pt$names)]]
      out[i, ] <- ginv(qsnorm(
        probs,
        xi = scans[nm, "xi"],
        omega = scans[nm, "omega"],
        alpha = scans[nm, "alpha"]
      ))
    } else if (nm %in% drawn) {
      no_draws <- c(no_draws, nm)
    } else if (i <= m) {
      ginv <- pt$ginv[[ptfree[i]]]
      if (pt$mat[ptfree[i]] %in% "lambda_std") {
        sn_i <- sample_params_marginals(int$theta_star, int$Omega, method, ad)
        out[i, ] <- sin(qsnorm_angle(
          probs,
          sn_i[i, "xi"],
          sn_i[i, "omega"],
          sn_i[i, "alpha"]
        ))
      } else if (identical(method, "skewnorm")) {
        out[i, ] <- ginv(qsnorm(
          probs,
          xi = ad[i, "xi"],
          omega = ad[i, "omega"],
          alpha = ad[i, "alpha"]
        ))
      } else if (identical(method, "gaussian")) {
        out[i, ] <- ginv(stats::qnorm(
          probs,
          mean = int$theta_star[i],
          sd = sqrt(int$Omega[i, i])
        ))
      } else {
        # nocov start
        cli_abort(
          "Unknown marginal method {.val {method}}.",
          .internal = TRUE
        )
      } # nocov end
    }
  }

  if (length(no_draws) > 0L) {
    # nocov start
    if (!is.null(draws)) {
      cli_abort(
        "The fit keeps no draws for {.val {no_draws}}.",
        .internal = TRUE
      )
    } # nocov end
    made_with <- if (is.null(int$version)) {
      "an older version of INLAvaan" # nocov
    } else {
      paste("INLAvaan", int$version)
    }
    lvl <- 1 - 2 * probs[1L]
    cli_abort(
      c(
        "{.fn {fn}} cannot give the interval at level {lvl} for
         {.val {no_draws}}.",
        "i" = "This fit ({made_with}) does not keep their posterior draws.",
        "i" = "Fit the model again, for example with
               {.code fit <- update(fit)}, or use {.code level = 0.95}."
      ),
      class = "inlavaan_old_fit",
      call = NULL
    )
  }
  out
}

# The names of the summary rows that the fit summarised from posterior draws:
# the free covariances (unless cov_as_cor), the := parameters, the composite
# variances and intercepts, the centred intercepts (see R/centring.R), and the
# correlations of the xcpc map that have no reordered scan of their own (see
# R/cor-map.R). The same selection as in inlavaan().
drawn_row_names <- function(int) {
  pt <- int$partable
  cov_rows <- integer(0)
  if (!isTRUE(int$cov_as_cor)) {
    cov_rows <- grep("cov", pt$mat)
    cov_rows <- cov_rows[
      pt$free[cov_rows] > 0 & !duplicated(pt$free)[cov_rows]
    ]
  }
  rows <- c(
    cov_rows,
    which(pt$op == ":="),
    composite_derived_rows(pt),
    centring_summary_rows(pt),
    cor_map_summary_rows(pt, int$cov_as_cor, rownames(int$cor_scans))
  )
  intersect(pt$names[unique(rows)], rownames(int$summary))
}
