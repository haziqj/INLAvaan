# The adapter between inlavaan() and the engine, the files R/vanilla-*.R that
# INLAvaan copies from inlavanilla (see inst/inlavanilla.lock). The engine runs
# the stages of a fit on the theta scale: the mode and the Laplace
# approximation, the VB correction of the mean, and the skew-normal marginals.
# INLAvaan gives it the log-posterior, its gradient and, where INLAvaan knows
# more than the engine, the Hessian at the mode. It builds the fields of the
# internal list from what the engine returns. Only this file calls
# vanilla_core().

## ----- Hooks -----------------------------------------------------------------

# The log-posterior and its gradient for the engine. `lp` is joint_lp() as it
# is, because the engine reads -1e40 as a failed point itself. `gr` returns NA
# where joint_lp() fails: the VB correction and the ridge bend call the
# gradient alone at some points, and see a failed point only through a
# gradient that is not finite, while joint_lp_grad() is finite there. A failed
# point is what the engine's failed_lp() reads as one (NA, NaN, or -1e39 and
# below), so that the gradient fails exactly where the stages see a failed
# log-posterior. A value of +Inf is not a failure to the engine, so its
# gradient is computed. lavaan warns that Sigma.hat is not positive definite at
# a failed point, so that warning is muffled. A one-entry memo of the last
# value of joint_lp() saves the extra call when nlminb() asks for the gradient
# at the point whose objective it has just taken.
engine_fns <- function(joint_lp, joint_lp_grad) {
  memo <- new.env(parent = emptyenv())
  memo$theta <- NULL
  memo$value <- NA_real_
  lp <- function(theta) {
    value <- joint_lp(theta)
    memo$theta <- theta
    memo$value <- value
    value
  }
  gr <- function(theta) {
    value <- if (identical(theta, memo$theta)) {
      memo$value
    } else {
      joint_lp(theta)
    }
    if (identical(failed_lp(value), -Inf)) {
      return(rep(NA_real_, length(theta)))
    }
    withCallingHandlers(
      joint_lp_grad(theta),
      warning = function(w) {
        # nocov start
        if (grepl("Sigma.hat", conditionMessage(w), fixed = TRUE)) {
          tryInvokeRestart("muffleWarning")
        }
        # nocov end
      }
    )
  }
  list(lp = lp, gr = gr)
}

# The Hessian of the log-posterior at the mode, for the engine's `hess_mode`,
# or NULL, and the engine then takes central differences of `gr` itself. With
# `method = "forward"` the columns are forward differences of the gradient
# (fast_jacobian()). On the saturated-means fast path (`fastpath` from
# saturated_mean_idx()) only the columns of the other parameters are
# differenced. The cross block of the intercept rows and those columns is then
# mirrored from the rows that the differenced columns already hold, because it
# is not zero at the mode: the prior pulls the fitted means away from the
# sample means. The intercept block is analytic, -(n Sigma^-1 + P) with Sigma
# the model-implied covariance at `theta` (`implied_cov`) and P the prior
# precision of the intercepts, zero with `add_priors = FALSE`. The matrix is
# returned as differenced, not symmetrised, so that the engine's check of its
# symmetry sees it.
engine_hess_mode <- function(
  joint_lp_grad,
  method,
  fastpath,
  n,
  implied_cov,
  add_priors
) {
  if (is.null(fastpath) && method == "central") {
    return(NULL)
  }
  function(theta) {
    theta <- as.numeric(theta)
    if (is.null(fastpath)) {
      return(fast_jacobian(joint_lp_grad, theta, method = method))
    }
    fp <- fastpath$idx
    cc <- setdiff(seq_along(theta), fp)
    H <- fast_jacobian(joint_lp_grad, theta, cols = cc, method = method)
    H[cc, fp] <- t(H[fp, cc, drop = FALSE])
    prec <- if (isTRUE(add_priors)) fastpath$prec else 0
    sp <- fastpath$sigma_pos
    H[fp, fp] <- -(n *
      chol2inv(chol(implied_cov(theta)))[sp, sp, drop = FALSE] +
      diag(prec, length(fp)))
    H
  }
}

# The log-posterior at the start values must be finite, or the fit cannot
# start. The engine checks this too, but in its own words, which name its
# arguments.
engine_check_start <- function(joint_lp, init) {
  value <- joint_lp(init)
  if (!is.finite(value) || value <= -1e39) {
    cli_abort(c(
      "The log-posterior cannot be evaluated at the starting values.",
      "x" = "The model-implied covariance matrix is not positive definite
             there, or a prior density is zero.",
      "i" = "Check that the model is identified, or give starting values in
             the model syntax, such as {.code start(1)*x1}."
    ))
  }
  invisible(value)
}

## ----- The call --------------------------------------------------------------

# vanilla_core() with the arguments given. The engine raises its errors with
# the call inla_vanilla(), the function of inlavanilla that users of INLAvaan
# never call, so the call is dropped and the error raised again. When the check
# of the one-step VB correction fails, the engine warns in its own words and
# with its own class. That warning is muffled here: the fit records the failed
# check in its diagnostics (vb_solve), and warn_fit_diagnostics() reports it in
# INLAvaan's words, in the one warning at the end of the fit. The engine's
# checks of the gradient and of the Hessian at the mode warn in words that name
# the arguments of inla_vanilla(), so engine_hessian_warning() raises them
# again in INLAvaan's words, and the engine's warning is muffled. `inexact`, a
# function or NULL, says at the time of the warning whether the log-posterior
# is known to be inexact (fits of response patterns that did not converge, for
# binary items), which then explains the failed check.
engine_call <- function(..., inexact = NULL) {
  tryCatch(
    withCallingHandlers(
      vanilla_core(...),
      inlavanilla_vb_check_warning = function(w) {
        tryInvokeRestart("muffleWarning")
      },
      message = function(m) {
        text <- engine_serial_note(conditionMessage(m))
        if (!is.null(text)) {
          message(text)
          tryInvokeRestart("muffleMessage")
        }
      },
      inlavanilla_warning = function(w) {
        known <- !is.null(inexact) && isTRUE(inexact())
        if (engine_hessian_warning(warning_text(w), inexact = known)) {
          tryInvokeRestart("muffleWarning")
        }
      }
    ),
    inlavanilla_error = function(e) {
      e$call <- NULL
      e$message <- engine_error_text(conditionMessage(e), e$parent)
      stop(e)
    }
  )
}

# The engine's note that a stage runs serially because the log-posterior
# cannot be sent to a separate R session advises the caller of inla_vanilla()
# on compiled code in its own `logpost`. In INLAvaan the function is INLAvaan's,
# so the note is worded again with the engine's reason. Returns NULL for any
# other message, which then passes unchanged.
engine_serial_note <- function(msg) {
  flat <- gsub("\\s+", " ", cli::ansi_strip(msg))
  if (!grepl("will run serially, because `", flat, fixed = TRUE)) {
    return(NULL)
  }
  hit <- regmatches(
    flat,
    regexec("^(.*) will run serially, because `[^`]+` (.+?)\\. Compiled", flat)
  )[[1]]
  if (length(hit) < 3L) {
    return(NULL)
  }
  paste0(
    hit[[2]],
    " will run serially: the parallel workers could not be set up (",
    hit[[3]],
    "). Set `cores = 1` to run serially without this note."
  )
}

# Three errors of the engine advise the caller of inla_vanilla() on its own
# `logpost` and `grad`: an error inside the log-posterior, a VB mean that
# cannot be computed, and a Hessian at the mode that is not positive definite.
# In INLAvaan these functions are INLAvaan's, so the advice is not something a
# user can act on. The engine's message is matched by its words and worded
# again for INLAvaan's users, with the numbers the engine gave. Any other
# message is returned unchanged.
engine_error_text <- function(msg, parent = NULL) {
  flat <- gsub("\\s+", " ", cli::ansi_strip(msg))
  pick <- function(pattern) {
    hit <- regmatches(flat, regexec(pattern, flat, perl = TRUE))[[1]]
    if (length(hit) < 2L) NA_character_ else hit[[2]]
  }
  report <- paste(
    "If the model is valid, this may be a bug in INLAvaan. Please report it",
    "at {.url https://github.com/haziqj/INLAvaan/issues}, with the model."
  )
  if (grepl("The fit stopped with an error while", flat, fixed = TRUE)) {
    stage <- pick("error while (.+?)\\.")
    stage <- sub("logpost", "the log-posterior", stage, fixed = TRUE)
    stage <- sub(" at init", " at the starting values", stage, fixed = TRUE)
    at <- pick("tried was (.+?)\\.\\s+\\S+\\s+If ")
    bullets <- c(
      "The fit stopped with an error while {stage}.",
      "i" = if (!is.na(at)) "The last parameter values tried were {at}.",
      "i" = "Check the model, the data and the priors.",
      "i" = report
    )
  } else if (
    grepl("The VB mean correction cannot be computed", flat, fixed = TRUE)
  ) {
    at <- pick(
      "(?:node at|for example at) (.+?)(?:, where|\\.\\s+\\S+\\s+The nodes)"
    )
    bullets <- c(
      "The variational Bayes (VB) correction of the posterior mean cannot be
       computed.",
      "x" = paste0(
        "The log-posterior cannot be evaluated at some points near the ",
        "posterior mode",
        if (!is.na(at)) ", for example at {at}",
        "."
      ),
      "i" = "Check that the model is identified and that the priors keep each
             variance away from zero, or refit with
             {.code vb_correction = \"none\"}."
    )
  } else if (grepl("The Hessian at the posterior mode", flat, fixed = TRUE)) {
    problem <- pick("The Hessian at the posterior mode (.+?)\\.")
    opt_msg <- gsub('"', "", pick("Optimiser message: (.+?)\\.?$"))
    bullets <- c(
      "The curvature of the posterior at its mode (the Hessian) {problem}.",
      "i" = "The model may not be identified, the priors may be too flat, or
             the optimiser stopped short of the mode.",
      "i" = if (!is.na(opt_msg)) "The optimiser says: {opt_msg}.",
      "i" = "Check that the model is identified, set stronger priors with
             {.arg dp}, or try other starting values, such as
             {.code start(1)*x1} in the model syntax."
    )
  } else {
    return(msg)
  }
  out <- cli::format_error(bullets)
  if (!is.null(parent)) {
    out <- paste0(out, "\nCaused by error: ", conditionMessage(parent))
  }
  out
}

# The engine checks the Hessian at the mode in three ways, and each failed
# check warns with the class inlavanilla_warning only: the Jacobian of the
# gradient is not symmetric, the Hessian that INLAvaan gives (hess_mode) is not
# symmetric, or it differs from central differences of the gradient. In
# INLAvaan the gradient and that Hessian are INLAvaan's own, so a failed check
# is not about anything the user gave. The warnings are matched by their words
# in the plain `text` of the engine's warning, and raised again in INLAvaan's
# words with the engine's number, with the class inlavaan_hessian_warning.
# Returns TRUE when it raised one, and FALSE for any other engine warning,
# which then passes unchanged. With `inexact = TRUE` the log-posterior is known
# to be inexact, so the warning names that cause in place of a possible bug.
engine_hessian_warning <- function(text, inexact = FALSE) {
  number <- function(pattern) {
    hit <- regmatches(text, regexec(pattern, text))[[1]]
    if (length(hit) < 2L) NA_character_ else hit[[2]]
  }
  is_grad <- grepl("does not look like the gradient of", text, fixed = TRUE)
  is_hess <- grepl("does not look like the Hessian of", text, fixed = TRUE)
  if (!is_grad && !is_hess) {
    return(FALSE)
  }
  # The engine writes the numbers with the decimal mark of the option OutDec.
  # Each ends with a digit, so that a comma after it is not taken.
  value <- "([-+0-9.,eE]*[0-9])"
  asymmetry <- number(paste("relative asymmetry", value))
  discrepancy <- number(paste("central differences of the gradient by", value))
  report <- if (isTRUE(inexact)) {
    paste(
      "Fits of response patterns did not converge, so the log-posterior and",
      "its gradient are inexact. See the warning at the end of the fit."
    )
  } else {
    paste(
      "This may be a bug in INLAvaan. Please report it at",
      "{.url https://github.com/haziqj/INLAvaan/issues}, with the model."
    )
  }
  if (is_grad) {
    msg <- c(
      "INLAvaan's gradient of the log-posterior does not look right for this
       model.",
      "x" = "Its Jacobian at the mode is not symmetric (relative asymmetry
             {asymmetry}), as the Hessian of a function must be.",
      "i" = "A wrong gradient gives a wrong mode and wrong marginals.",
      "i" = report
    )
  } else if (!is.na(asymmetry)) {
    msg <- c(
      "INLAvaan's Hessian at the mode does not look right for this model.",
      "x" = "It is not symmetric (relative asymmetry {asymmetry}), as the
             Hessian of a function must be.",
      "i" = "The fit used its symmetric part. A wrong Hessian gives a wrong
             covariance and wrong marginals.",
      "i" = report
    )
  } else {
    msg <- c(
      "INLAvaan's Hessian at the mode does not look right for this model.",
      "x" = "It differs from central differences of the gradient by
             {discrepancy}, in units where the Hessian is the identity.",
      "i" = "A wrong Hessian gives a wrong covariance and wrong marginals.",
      "i" = "With {.code control = inlavaan_control(hessian = \"forward\")},
             try {.code hessian = \"central\"}.",
      "i" = report
    )
  }
  cli_warn(msg, class = "inlavaan_hessian_warning")
  TRUE
}

# The segments optim and vb of the timing of inlavaan(), from the engine's
# `timing` (`et`) and the wall time since timing$start_time, which then starts
# the next segment. optim takes the engine's start checks and its Laplace
# stage, and whatever wall time the engine did not count. The engine's
# marginals and diagnostics go to INLAvaan's marginals segment. Its total is
# never copied, because the timing slot adds the segments up.
engine_timing <- function(timing, et) {
  now <- proc.time()[3]
  wall <- now - timing$start_time
  timing$optim <- et[["init"]] + et[["laplace"]] + max(wall - et[["total"]], 0)
  timing$vb <- et[["vb"]]
  timing$start_time <- now
  timing
}

## ----- Fields ----------------------------------------------------------------

# The fields of the internal list that come from the engine's result `core`,
# in the layout of INLAvaan 0.3.x: theta_star is the VB mean and
# theta_star_novbc the mode, both unnamed. `loglik_x_adj` is the constant of
# a two-level fit under fixed.x (twolevel_fixedx_loglik_adj()). The engine's
# log marginal likelihood already holds the VB term, so it is not added
# again. The gradient at the mode is the engine's, which has the sign of
# nlminb()'s objective, as opt$dx_analytic had. With no VB correction the VB
# fields are NA, as before. A Gaussian marginal of the fast path has the VB
# mean as xi, the Laplace SD as omega, alpha 0, and NA for logC, nmad and
# gamma1, since it has no scan. The field `engine` keeps the engine's
# diagnostics, scans, counts and timing, whether the engine had a gradient
# (`has_grad`), and the release of inlavanilla that the engine files come from.
engine_fields <- function(core, loglik_x_adj = 0) {
  m <- length(core$mode)
  parnames <- names(core$mode)
  vb_on <- core$vb_correction != "none"
  shift <- unname(core$mean_vb - core$mode)
  dg <- core$diagnostics
  opt <- core$opt
  opt$dx <- unname(dg$optim$grad)
  opt$dx_analytic <- opt$dx
  approx_data <- NULL
  if (core$marginals == "skewnorm") {
    rows <- lapply(seq_len(m), function(j) core$sn[j, ])
    names(rows) <- parnames
    approx_data <- approx_data_rows(rows)
  }
  list(
    theta_star = unname(core$mean_vb),
    theta_star_novbc = unname(core$mode),
    Omega = core$cov,
    approx_data = approx_data,
    mloglik = unname(core$logml) + loglik_x_adj,
    opt = opt,
    vb = list(
      opt = if (vb_on) {
        list(
          par = shift,
          objective = NA_real_,
          iterations = dg$vb$iterations,
          fallback = dg$vb$fallback
        )
      } else {
        NA
      },
      n_qmc = NA_integer_,
      method = if (vb_on) core$vb_correction else NA_character_,
      correction = if (vb_on) shift else NA,
      mcse = if (vb_on) rep(NA_real_, m) else NA,
      kld = if (vb_on) shift^2 / (2 * diag(core$cov)) else NA,
      kld_global = if (vb_on) dg$vb$kld_global else NA
    ),
    visual_debug = engine_visual_debug(core),
    engine = c(
      core[c(
        "diagnostics",
        "scan",
        "counts",
        "timing",
        "logml_laplace",
        "lp_max",
        "restart",
        "vb_correction",
        "marginals",
        "marginal_scan",
        "fallback",
        "workers",
        "has_grad"
      )],
      as.list(engine_lock())
    )
  )
}

# The scans in the layout of INLAvaan 0.3.x, for plot(type = "sn_fit"): per
# parameter, the log-posterior along its scan (Original), the same with the
# volume correction (Corrected) and the fitted skew-normal (SN_Fit), on the
# whitened scale, with the fit in the attribute sn_params. NULL for a
# parameter with no scan, and NULL in all with Gaussian marginals. Each curve
# is normalised over its finite points, since a scan can leave a point NA
# where the volume correction fails (marginal_scan = "exact").
engine_visual_debug <- function(core) {
  sc <- core$scan
  if (is.null(sc)) {
    return(NULL)
  }
  sds <- sqrt(diag(core$cov))
  peak <- function(y) max(y[is.finite(y)])
  out <- lapply(seq_along(core$mode), function(j) {
    raw <- sc$logpost[, j]
    if (!any(is.finite(raw))) {
      return(NULL)
    }
    y <- raw + sc$width[, j]
    p <- c(
      xi = (core$sn[j, "xi"] - core$mode[[j]]) / sds[[j]],
      omega = core$sn[j, "omega"] / sds[[j]],
      alpha = core$sn[j, "alpha"],
      logC = core$sn[j, "logC"]
    )
    vd <- data.frame(
      x = sc$z,
      Original = exp(raw - peak(raw)),
      Corrected = exp(y - peak(y)),
      SN_Fit = dsnorm(
        x = sc$z,
        xi = p[["xi"]],
        omega = p[["omega"]],
        alpha = p[["alpha"]],
        logC = p[["logC"]]
      )
    )
    attr(vd, "sn_params") <- p
    vd
  })
  names(out) <- names(core$mode)
  out
}

# The release and the commit of inlavanilla that the engine files come from,
# as inst/inlavanilla.lock records them
engine_lock <- function() {
  path <- system.file("inlavanilla.lock", package = "INLAvaan")
  lines <- if (nzchar(path)) readLines(path, warn = FALSE) else character() # nocov
  field <- function(key) {
    hit <- grep(paste0("^", key, ":"), lines, value = TRUE)
    # nocov start
    if (length(hit) == 0L) {
      return(NA_character_)
    }
    # nocov end
    trimws(sub("^[^:]*:", "", hit[[1L]]))
  }
  c(release = field("Release"), commit = field("Commit"))
}
