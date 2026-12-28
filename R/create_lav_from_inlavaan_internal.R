create_lav_from_inlavaan_internal <- function(fit0, fit_inlv) {
  ## ----- Update Model and implied slots --------------------------------------
  x <- fit_inlv$coefficients
  fit0@Model <- lavaan::lav_model_set_parameters(fit0@Model, x)
  # fit0@Model@estimator <- "BAYES"
  fit0@implied <- lavaan::lav_model_implied(fit0@Model)
  if (any(fit_inlv$partable$op == ":=")) {
    fit0@Model@def.function <- def_function_in_pt_order(
      fit0@Model@def.function,
      fit_inlv$partable$lhs[fit_inlv$partable$op == ":="]
    )
  }

  # lavaan refuses the moments of any model with a lag column. For shared slopes
  # on observed lags they are those of an ordinary two-level regression.
  if (!has_random_slopes(fit0@Model) && is.null(latent_ar_spec(fit_inlv))) {
    fit0@Model <- rs_without_flags(fit0)@Model
  }

  ## ----- Update ParTable slot ------------------------------------------------

  SD <- fit_inlv$summary[, "SD"] # free only

  pt <- fit_inlv$partable
  pt$est[pt$free > 0] <- x[pt$free[pt$free > 0]]
  pt$se[pt$free > 0] <- SD[pt$free[pt$free > 0]]

  # Composite variances and intercepts are functions of the weights, which the
  # model matrices already hold at x. Read them back, as lavaan does after its
  # own fit, so that the parameter table and the model matrices agree (lavaan's
  # standardisation and R-square divide one by the other). Their posterior SDs
  # come from the draws.
  comp_rows <- composite_derived_rows(pt)
  if (length(comp_rows) > 0L) {
    est_user <- lavaan::lav_model_get_parameters(
      fit0@Model,
      type = "user",
      extra = FALSE
    )
    pt$est[comp_rows] <- est_user[comp_rows]
    pt$se[comp_rows] <- fit_inlv$summary[pt$names[comp_rows], "SD"]
  }

  # The residual variance of a binary item is 1 less its communality, which
  # the model matrices hold at x
  item_rows <- binary_residual_rows(pt, fit_inlv)
  if (length(item_rows) > 0L) {
    pt$est[item_rows] <- lavaan::lav_model_get_parameters(
      fit0@Model,
      type = "user",
      extra = FALSE
    )[item_rows]
  }

  pt$par <- pt$parstart
  pt$par[pt$free > 0] <- fit_inlv$theta_star[pt$free[pt$free > 0]]
  if (!is.null(fit_inlv$marker)) {
    # The internal values are those of another scale (see R/binary-marker.R)
    pt$par[] <- NA_real_
  }

  # Update defined parameters
  if (any(pt$op == ":=")) {
    pt_def_rows <- which(pt$op == ":=")
    def_names <- pt$names[pt_def_rows]

    pt$est[pt_def_rows] <- fit_inlv$summary[def_names, "Mean"]
    pt$se[pt_def_rows] <- fit_inlv$summary[def_names, "SD"]
  }

  # Manually change the slack column
  # slack_values <- as.vector(fit0@Model@con.jac %*% x - fit0@Model@ceq.rhs)
  # pt$est[pt$op == "=="] <- slack_values

  # Flatten functions list
  pt$g <- sapply(pt$g, as_fun_string)
  pt$g_prime <- sapply(pt$g_prime, as_fun_string)
  pt$ginv <- sapply(pt$ginv, as_fun_string)
  pt$ginv_prime <- sapply(pt$ginv_prime, as_fun_string)
  pt$ginv_prime2 <- sapply(pt$ginv_prime2, as_fun_string)

  fit0@ParTable <- pt
  # lavaan restores the column names from this cache, by position
  fit0@pta$names <- names(pt)

  ## ----- Update Options slot -------------------------------------------------
  fit0@Options$optim.method <- fit_inlv$optim_method
  fit0@Options$do.fit <- TRUE
  fit0@Options$estimator <- "Bayes"
  fit0@Options$se <- "standard"

  ## ----- Update Fit slot -----------------------------------------------------
  fit0@Fit@x <- x
  fit0@Fit@est <- pt$est
  fit0@Fit@se <- pt$se
  fit0@Fit@start <- pt$start

  # The engine's mode search is nlminb()
  fit0@Fit@iterations <- as.integer(fit_inlv$opt$iterations)
  fit0@Fit@converged <- fit_inlv$opt$convergence == 0L
  fit0@Fit@fx <- fit_inlv$opt$objective
  fit0@Fit@Sigma.hat <- fit0@implied

  fit0@Fit@test <- list(
    mloglik = list(
      test = "mloglik",
      stat = fit_inlv$mloglik,
      stat.group = fit_inlv$mloglik, # FIXME
      df = NA,
      refdistr = NA,
      pvalue = NA
    )
  )
  if (!is.null(fit_inlv$ppp)) {
    fit0@Fit@test <- c(
      fit0@Fit@test,
      list(
        ppp = list(
          test = "ppp",
          stat = fit_inlv$ppp,
          stat.group = fit_inlv$ppp, # FIXME
          df = NA,
          refdistr = NA,
          pvalue = NA
        )
      )
    )
  }

  ## ----- Update optim slot ---------------------------------------------------
  fit0@optim$x <- fit_inlv$opt$par
  fit0@optim$dx <- fit_inlv$opt$dx
  fit0@optim$npar <- length(x)

  fit0@optim$fx <- fit0@Fit@fx
  fit0@optim$fx.group <- fit0@Fit@fx.group # FIXME: What's this?
  fit0@optim$iterations <- fit0@Fit@iterations
  fit0@optim$converged <- fit0@Fit@converged

  ## ----- Update loglik slot --------------------------------------------------
  # if (fit_inlv$method == "ucminf") {
  #   fit0@loglik$loglik <- fit_inlv$numFit$value
  # } else if (fit_inlv$method == "SA") {
  #   fit0@loglik$loglik <- fit_inlv$stoFit@nll
  # }
  # fit0@loglik$estimator <- "ML"  # FIXME: to turn off warning for now
  # if (!is.null(vars)) {
  #   fit0@loglik$AIC <- get_AIC(NLL = fit0@loglik$loglik, INVH = vars$invH,
  #                              J = vars$J)
  #   fit0@loglik$BIC <- get_BIC(NLL = fit0@loglik$loglik, INVH = vars$invH,
  #                              J = vars$J, N = n)
  # }
  fit0@loglik <- list()

  ## ----- Update vcov slot ----------------------------------------------------
  # vcov_x has one row per free index, but lavaan (like coef()) keeps one row
  # per free partable row, so parameters held equal repeat their shared row.
  free_idx <- pt$free[pt$free > 0]
  vcov_x <- fit_inlv$vcov_x[free_idx, free_idx, drop = FALSE]
  dimnames(vcov_x) <- rep(list(pt$names[pt$free > 0]), 2)
  fit0@vcov <- list(
    vcov = vcov_x, # Sample-based vcov (lavaan parameterisation)
    vcov_theta = fit_inlv$Omega # Laplace vcov (theta parameterisation)
  )

  ## ----- Update test slot ----------------------------------------------------
  fit0@test <- fit0@Fit@test

  ## ----- Change baseline slot ------------------------------------------------
  fit0@baseline <- list()

  ## ----- Change timing slot --------------------------------------------------
  # fit_inlv$timing already spans the whole inlavaan() call: its clock starts
  # at the top and its "init" segment closes only after the do.fit = FALSE
  # lavaan setup, so every lavaan-side stage in fit0@timing is contained in
  # "init". Unioning the two lists here (as done previously) double-counted
  # the whole lavaan setup and silently summed the names both sides share
  # (init, optim, loglik, test). Report INLAvaan's own segments only;
  # as.numeric() drops the "elapsed" name proc.time() attaches.
  fit0@timing <- lapply(fit_inlv$timing, as.numeric)
  fit0@timing$total <- sum(unlist(fit0@timing))

  ## ----- Return --------------------------------------------------------------
  # The cache is an environment, so that later calls can keep results in it
  # (the independence baseline of bfit_indices()) although S4 objects are
  # copied
  fit0@external <- list(
    inlavaan_internal = fit_inlv, #[!grepl("lav", names(fit_inlv))]
    cache = new.env(parent = emptyenv())
  )
  fit0
}

# lavaan sorts the := definitions into dependency order inside def.function()
# but writes its output back to the := rows by position, so a definition that
# uses a later one lands on the wrong row (e.g. in standardizedSolution()).
# Returning the definitions in partable order keeps every row on its own value.
def_function_in_pt_order <- function(def_function, def_lhs) {
  force(def_function)
  force(def_lhs)
  function(.x., ...) def_function(.x., ...)[def_lhs]
}
