dat <- lavaan::HolzingerSwineford1939
mod <- "
  visual  =~ x1 + x2 + x3
  textual =~ x4 + x5 + x6
"
fit <- acfa(
  mod,
  dat,
  silent = TRUE,
  nsamp = 3,
  test = "none",
  vb_correction = "none",
  marginal_method = "gaussian"
)
# The default marginal method, so the skew-normal columns are populated.
fit_sn <- acfa(
  mod,
  dat,
  silent = TRUE,
  nsamp = 3,
  test = "none",
  vb_correction = "none"
)
# The straight scan of the models of this file leaves a curved ridge in a few
# parameters (a ridge bend above 1), which the fit-time warning names. The
# tests of the other checks take the internal list of a fit with every bend
# set to zero, so that each of them sees its own check alone.
no_bend <- function(int) {
  bend <- int$engine$diagnostics$marginals$ridge_bend
  bend[!is.na(bend)] <- 0
  int$engine$diagnostics$marginals$ridge_bend <- bend
  int
}

# ---- diagnostics() ----

test_that("diagnostics(type = 'global') returns named numeric vector", {
  dg <- diagnostics(fit)
  expect_s3_class(dg, "diagnostics.INLAvaan")
  expect_type(dg, "double")
  # The engine's names in its order, then INLAvaan's, then the deprecated ones
  expected_names <- c(
    "npar",
    "converged",
    "iterations",
    "grad_inf",
    "grad_inf_rel",
    "grad_l2",
    "mode_shift_max",
    "hess_cond",
    "hess_cond_cor",
    "vb_applied",
    "vb_shift_max",
    "vb_kld_global",
    "kld_max",
    "kld_mean",
    "nmad_max",
    "nmad_mean",
    "unscanned_mass_max",
    "grad_gap_max",
    "vb_fallback",
    "vb_step_max",
    "vb_lhat",
    "vb_j0",
    "vb_j1",
    "vb_solve",
    "mean_gap_max",
    "ridge_bend_max",
    "n_heavy_tails",
    "nsamp",
    "psi_npd_share",
    "theta_npd_share",
    "inner_not_conv",
    "inner_grad_max",
    "vb_mcse_max",
    "vb_mcse_mean"
  )
  expect_named(dg, expected_names)
  expect_equal(unname(dg["npar"]), length(coef(fit)))
  expect_equal(unname(dg["converged"]), 1)
  expect_equal(unname(dg["nsamp"]), 3)
  expect_true(all(is.na(dg[c("vb_mcse_max", "vb_mcse_mean")])))
  # The engine's numbers
  int <- get_inlavaan_internal(fit)
  ed <- int$engine$diagnostics
  eng <- diagnostics_internal(ed$optim, ed$vb, ed$marginals, int$theta_star)
  n_eng <- length(eng$global)
  expect_identical(unclass(dg)[seq_len(n_eng)], unclass(eng$global))
  # hess_cond is that of the covariance matrix, as before
  ev <- eigen(int$Omega, only.values = TRUE)$values
  expect_equal(dg[["hess_cond"]], max(ev) / min(ev))
})

test_that("diagnostics(type = 'param') returns data frame", {
  dp <- diagnostics(fit, type = "param")
  expect_s3_class(dp, "diagnostics.INLAvaan.param")
  expect_s3_class(dp, "data.frame")
  expect_equal(nrow(dp), length(coef(fit)))
  expect_named(
    dp,
    c(
      "names",
      "grad",
      "grad_abs",
      "grad_rel",
      "mode_shift_sigma",
      "kld",
      "vb_shift",
      "vb_shift_sigma",
      "nmad",
      "alpha",
      "unscanned_mass",
      "grad_gap",
      "vb_step_sigma",
      "mean_gap",
      "gamma1",
      "tails",
      "ridge_bend",
      "grad_num",
      "grad_diff",
      "vb_mcse_sigma"
    )
  )
  expect_identical(dp$names, names(coef(fit)))
  # Deprecated in 0.4.0: grad_gap checks the gradient instead
  expect_true(all(is.na(dp[c("grad_num", "grad_diff", "vb_mcse_sigma")])))
  expect_true(all(is.finite(dp$grad_gap)))
  expect_equal(diagnostics(fit)[["grad_gap_max"]], max(dp$grad_gap))
})

test_that("diagnostics() reports the skew-normal marginal fit", {
  glob <- diagnostics(fit_sn)
  dp <- diagnostics(fit_sn, type = "param")
  expect_true(all(c("alpha", "unscanned_mass") %in% names(dp)))
  expect_true(all(is.finite(dp$alpha)))
  expect_true(all(is.finite(dp$unscanned_mass)))
  expect_true(all(dp$unscanned_mass > 0 & dp$unscanned_mass < 1))
  # A healthy fit leaves next to nothing outside the scanned window: the
  # Gaussian reference is 6.3e-05 and this model sits near 2.5e-04.
  expect_lt(max(dp$unscanned_mass), 0.05)
  expect_equal(glob[["unscanned_mass_max"]], max(dp$unscanned_mass))
  expect_true(all(dp$tails))
  expect_equal(glob[["n_heavy_tails"]], 0)
  # The names before 0.4.0 are gone
  expect_false("scan_end_mass_max" %in% names(glob))
  expect_false("scan_end_mass" %in% names(dp))
})

test_that("the skew-normal diagnostics are NA for another method", {
  glob <- diagnostics(fit)
  dp <- diagnostics(fit, type = "param")
  expect_true(is.na(glob[["unscanned_mass_max"]]))
  expect_true(is.na(glob[["nmad_max"]]))
  expect_true(all(is.na(dp$alpha)))
  expect_true(all(is.na(dp$unscanned_mass)))
})

# ---- fit-time diagnostics warnings ----

test_that("a healthy fit passes warn_fit_diagnostics() silently", {
  int <- INLAvaan:::get_inlavaan_internal(fit)
  expect_no_warning(INLAvaan:::warn_fit_diagnostics(int))
})

test_that("an unconverged optimiser triggers the fit-time warning", {
  w <- expect_warning(
    suppressMessages(acfa(
      mod,
      dat,
      nsamp = 3,
      test = "none",
      vb_correction = "none",
      marginal_method = "gaussian",
      std.lv = TRUE, # keeps the Hessian PD at the early stopping point
      control = inlavaan_control(mode_maxit = 2)
    )),
    class = "inlavaan_diagnostics_warning"
  )
  msg <- gsub("\\s+", " ", cli::ansi_strip(conditionMessage(w)))
  expect_match(msg, "did not converge")
  expect_match(msg, "the gradient there is not zero")
  # The advice names the entries of inlavaan_control() that raise the limits
  expect_match(msg, "mode_maxit", fixed = TRUE)
  expect_match(msg, "inlavaan_control()", fixed = TRUE)
  # The bullet on the mode gives the message of nlminb() and the advice, so
  # the bullet on the convergence does not repeat them
  expect_match(msg, "The optimiser did not converge.", fixed = TRUE)
  count <- function(pattern) {
    lengths(regmatches(msg, gregexpr(pattern, msg, fixed = TRUE)))
  }
  expect_identical(count("iteration limit reached"), 1L)
  expect_identical(count("mode_maxit"), 1L)
})

test_that("an optimiser that stops short near the mode gets advice", {
  int <- get_inlavaan_internal(fit)
  warning_for <- function(message) {
    int$engine$diagnostics$optim$convergence <- 1L
    int$engine$diagnostics$optim$message <- message
    w <- expect_warning(
      warn_fit_diagnostics(int),
      class = "inlavaan_diagnostics_warning"
    )
    gsub("\\s+", " ", cli::ansi_strip(conditionMessage(w)))
  }
  # Stopped at a limit, with the mode not flagged
  msg <- warning_for("iteration limit reached without convergence (10)")
  expect_match(
    msg,
    "flagged 1 potential issue, which concerns the posterior approximation:",
    fixed = TRUE
  )
  expect_match(
    msg,
    "did not converge: iteration limit reached without convergence (10).",
    fixed = TRUE
  )
  expect_match(
    msg,
    "Raise `mode_maxit` or `mode_maxeval` in `inlavaan_control()`.",
    fixed = TRUE
  )
  expect_no_match(msg, "says:", fixed = TRUE)
  # Stopped for another reason
  msg <- warning_for("false convergence (8)")
  expect_match(msg, "did not converge: false convergence (8).", fixed = TRUE)
  expect_match(msg, "Try other starting values", fixed = TRUE)
  expect_no_match(msg, "mode_maxit", fixed = TRUE)
})

test_that("silent = TRUE prints nothing, and the fit records its warnings", {
  fit_unconverged <- function(...) {
    acfa(
      mod,
      dat,
      nsamp = 3,
      test = "none",
      vb_correction = "none",
      marginal_method = "gaussian",
      std.lv = TRUE,
      control = inlavaan_control(mode_maxit = 2),
      ...
    )
  }
  expect_silent(fit_s <- fit_unconverged(silent = TRUE))
  rec <- get_inlavaan_internal(fit_s, "warnings")
  expect_length(rec, 1L)
  expect_match(rec, "did not converge")

  # Without silent the warning is raised, and the same text is recorded
  w <- expect_warning(
    fit_v <- suppressMessages(fit_unconverged()),
    class = "inlavaan_diagnostics_warning"
  )
  expect_identical(
    get_inlavaan_internal(fit_v, "warnings"),
    cli::ansi_strip(conditionMessage(w))
  )
  expect_identical(rec, get_inlavaan_internal(fit_v, "warnings"))

  # Messages are muffled too
  expect_silent(acfa(
    mod,
    dat,
    likelihood = "wishart",
    silent = TRUE,
    nsamp = 3,
    test = "none",
    vb_correction = "none",
    marginal_method = "gaussian"
  ))
  expect_identical(get_inlavaan_internal(fit, "warnings"), character(0))
  expect_error(acfa(mod, dat, silent = NA), "silent")
  # verbose = TRUE prints the details, which silent = TRUE would muffle
  expect_error(
    acfa(mod, dat, verbose = TRUE, silent = TRUE),
    "cannot both be"
  )
  expect_error(acfa(mod, dat, verbose = NA), "verbose")
})

test_that("warn_fit_diagnostics() flags high NMAD marginals by name", {
  int <- no_bend(INLAvaan:::get_inlavaan_internal(fit_sn))
  int$engine$diagnostics$marginals$nmad[1:4] <- c(0.5, 0.3, 0.2, 0.15)
  w <- expect_warning(
    INLAvaan:::warn_fit_diagnostics(int),
    class = "inlavaan_diagnostics_warning"
  )
  expect_match(conditionMessage(w), "NMAD")
  expect_match(conditionMessage(w), names(coef(fit_sn))[1], fixed = TRUE)
  expect_match(conditionMessage(w), "1 other") # top 3 shown, 1 elided
  expect_match(
    conditionMessage(w),
    "flagged 1 potential issue, which concerns the posterior approximation:"
  )
  expect_match(conditionMessage(w), "?diagnostics", fixed = TRUE)
})

test_that("a healthy skew-normal fit passes warn_fit_diagnostics() silently", {
  int <- no_bend(INLAvaan:::get_inlavaan_internal(fit_sn))
  expect_no_warning(INLAvaan:::warn_fit_diagnostics(int))
})

test_that("warn_fit_diagnostics() flags a marginal that outruns the scan", {
  int <- INLAvaan:::get_inlavaan_internal(fit_sn)
  int$engine$diagnostics$marginals$unscanned_mass[1] <- 0.71
  w <- expect_warning(
    INLAvaan:::warn_fit_diagnostics(int),
    class = "inlavaan_diagnostics_warning"
  )
  expect_match(conditionMessage(w), "beyond the scanned")
  expect_match(conditionMessage(w), names(coef(fit_sn))[1], fixed = TRUE)
  expect_no_match(conditionMessage(w), "far from the posterior mass")
  # Past 0.9 the mode itself is in doubt
  int$engine$diagnostics$marginals$unscanned_mass[1] <- 0.95
  w <- expect_warning(
    INLAvaan:::warn_fit_diagnostics(int),
    class = "inlavaan_diagnostics_warning"
  )
  expect_match(conditionMessage(w), "far from the posterior mass")
})

test_that("warn_fit_diagnostics() flags large VB shifts", {
  int <- INLAvaan:::get_inlavaan_internal(fit)
  m <- length(coef(fit))
  ed <- int$engine$diagnostics
  ed$vb <- list(
    iterations = 1L,
    fallback = FALSE,
    one_pass = TRUE,
    solve = FALSE,
    check = c(lhat = 0.2, j0 = -0.1, j1 = 0.1),
    check_worst = names(coef(fit))[1],
    kld_global = 1
  )
  ed$marginals$vb_shift_sigma <- rep(2, m)
  ed$marginals$kld <- rep(2, m)
  int$engine$diagnostics <- ed
  w <- expect_warning(
    INLAvaan:::warn_fit_diagnostics(int),
    class = "inlavaan_diagnostics_warning"
  )
  expect_match(conditionMessage(w), "VB correction shifted")
  expect_no_match(conditionMessage(w), "failed its check")
})

test_that("the advice on an unsettled VB correction names no ended argument", {
  int <- get_inlavaan_internal(fit_sn)
  expect_true(int$engine$has_grad)
  m <- length(coef(fit_sn))
  ed <- int$engine$diagnostics
  ed$vb <- list(
    iterations = 1L,
    fallback = FALSE,
    one_pass = TRUE,
    solve = FALSE,
    check = c(lhat = 0.2, j0 = -0.1, j1 = 0.1),
    check_worst = names(coef(fit_sn))[1],
    kld_global = 0.01
  )
  ed$marginals$vb_shift_sigma <- rep(0.1, m)
  ed$marginals$kld <- rep(0.005, m)
  ed$marginals$vb_step_sigma <- c(0.5, rep(0.01, m - 1L))
  int$engine$diagnostics <- ed
  message_of <- function(int) {
    w <- expect_warning(
      warn_fit_diagnostics(int),
      class = "inlavaan_diagnostics_warning"
    )
    gsub("\\s+", " ", cli::ansi_strip(conditionMessage(w)))
  }
  msg <- message_of(int)
  expect_match(msg, "did not converge", fixed = TRUE)
  expect_no_match(msg, "numerical_grad", fixed = TRUE)
  # Every fit has the analytic gradient, so INLAvaan has no advice for a fit
  # without one, and the warning is the same whatever has_grad says.
  int$engine$has_grad <- FALSE
  expect_identical(message_of(int), msg)
  int$engine$has_grad <- NULL
  expect_identical(message_of(int), msg)
})

test_that("warn_fit_diagnostics() reports a failed VB one-step check", {
  int <- no_bend(get_inlavaan_internal(fit_sn))
  m <- length(coef(fit_sn))
  worst <- names(coef(fit_sn))[2]
  ed <- int$engine$diagnostics
  ed$vb <- list(
    iterations = 4L,
    fallback = FALSE,
    one_pass = FALSE,
    solve = TRUE,
    check = c(lhat = 1.8, j0 = -0.2, j1 = 0.3),
    check_worst = worst,
    kld_global = 0.01
  )
  ed$marginals$vb_shift_sigma <- rep(0.1, m)
  ed$marginals$kld <- rep(0.005, m)
  # A solve that stopped within the settling level counts as solved
  ed$marginals$vb_step_sigma <- c(0.05, rep(0.01, m - 1L))
  int$engine$diagnostics <- ed
  expect_equal(diagnostics_fit(int)$global[["vb_solve"]], 1)
  message_of <- function(int) {
    w <- expect_warning(
      warn_fit_diagnostics(int),
      class = "inlavaan_diagnostics_warning"
    )
    gsub("\\s+", " ", cli::ansi_strip(conditionMessage(w)))
  }
  msg <- message_of(int)
  expect_match(
    msg,
    "flagged 1 potential issue, which concerns the posterior approximation:",
    fixed = TRUE
  )
  expect_match(
    msg,
    "correction of the posterior mean failed its accuracy check",
    fixed = TRUE
  )
  expect_match(msg, paste0("most of all for `", worst, "`"), fixed = TRUE)
  expect_match(
    msg,
    "INLAvaan used the slower iterative VB correction instead.",
    fixed = TRUE
  )
  expect_match(msg, "compare with MCMC if they matter.", fixed = TRUE)
  expect_no_match(msg, "did not converge", fixed = TRUE)
  # The skew-normal marginals do not rest on the VB mean, and the Gaussian
  # marginals do. This fit has no mean structure, so every parameter is scanned
  # and the hint names no posterior mean.
  expect_no_match(msg, "posterior means", fixed = TRUE)
  int$marginal_method <- "gaussian"
  expect_match(message_of(int), "Treat the posterior means,", fixed = TRUE)
  # A solve that stopped short is not said to have solved the equation, and
  # the step still to go is in the bullet on the check, not in one of its own
  int$engine$diagnostics$marginals$vb_step_sigma <- c(
    0.01,
    0.5,
    rep(0.01, m - 2L)
  )
  msg <- message_of(int)
  expect_match(
    msg,
    "flagged 1 potential issue, which concerns the posterior approximation:",
    fixed = TRUE
  )
  expect_no_match(msg, "solved instead", fixed = TRUE)
  expect_match(
    msg,
    paste0("stopped early: one more step would move `", worst, "` by 0.5"),
    fixed = TRUE
  )
  expect_no_match(msg, "did not converge", fixed = TRUE)
})

test_that("VB warnings name the unscanned intercepts that VB moved", {
  # With a saturated mean structure the intercepts have no scan: their
  # marginals are Gaussian and centred on the VB mean, so a doubt about the VB
  # mean is a doubt about the posterior means of the intercepts that the VB
  # correction moved. An intercept moved when its own VB shift, or its own step
  # still to go, is over 0.1 posterior SDs.
  fit_fp <- acfa(
    "visual =~ x1 + x2 + x3 + x4",
    dat,
    meanstructure = TRUE,
    silent = TRUE,
    nsamp = 3,
    test = "none"
  )
  # Apart from the ridge bend of this model, the fit raises nothing
  int <- no_bend(get_inlavaan_internal(fit_fp))
  expect_no_warning(warn_fit_diagnostics(int))
  m <- length(coef(fit_fp))
  scan <- int$engine$diagnostics$marginals$marginal_scan
  expect_identical(names(coef(fit_fp))[is.na(scan)], paste0("x", 1:4, "~1"))
  message_of <- function(int) {
    w <- expect_warning(
      warn_fit_diagnostics(int),
      class = "inlavaan_diagnostics_warning"
    )
    gsub("\\s+", " ", cli::ansi_strip(conditionMessage(w)))
  }
  at <- function(name) match(name, names(coef(fit_fp)))
  engine_line <- function(moved) {
    paste0(
      "The Gaussian marginals of ",
      moved,
      " are centred on the VB mean; `vb_correction = \"none\"` centres them ",
      "at the mode."
    )
  }
  care <- "the marginal log-likelihood, the DIC, the LOO and the WAIC with care"

  # A failed one-step check with no intercept moved: the hint reads as in a fit
  # with no mean structure.
  failed <- int
  failed$engine$diagnostics$vb$solve <- TRUE
  failed$engine$diagnostics$vb$one_pass <- FALSE
  failed$engine$diagnostics$marginals$vb_step_sigma <- rep(0.01, m)
  msg <- message_of(failed)
  expect_match(
    msg,
    "flagged 1 potential issue, which concerns the posterior approximation:",
    fixed = TRUE
  )
  expect_match(msg, paste0("Treat ", care), fixed = TRUE)
  expect_no_match(msg, "posterior means", fixed = TRUE)
  expect_no_match(msg, "Gaussian marginals of", fixed = TRUE)
  # The hint lists the posterior means of the intercepts that moved, and only
  # those, with what else rests on the VB mean. The step still to go after the
  # solve moves an intercept as a shift does. The most affected comes first.
  moved <- failed
  moved$engine$diagnostics$marginals$vb_step_sigma[at("x4~1")] <- 0.08
  moved$engine$diagnostics$marginals$vb_step_sigma[at("x3~1")] <- 0.09
  moved$engine$diagnostics$marginals$vb_shift_sigma[at("x4~1")] <- 0.1
  moved$engine$diagnostics$marginals$vb_shift_sigma[at("x2~1")] <- -0.3
  moved$engine$diagnostics$marginals$vb_shift_sigma[at("x1~1")] <- 0.15
  msg <- message_of(moved)
  expect_match(
    msg,
    "flagged 1 potential issue, which concerns the posterior approximation:",
    fixed = TRUE
  )
  expect_match(
    msg,
    "INLAvaan used the slower iterative VB correction instead.",
    fixed = TRUE
  )
  expect_match(
    msg,
    paste0(
      "Treat the posterior means of the intercepts (`x2~1`, `x1~1`), ",
      care
    ),
    fixed = TRUE
  )
  moved$engine$diagnostics$marginals$vb_step_sigma[at("x3~1")] <- 0.5
  msg <- message_of(moved)
  expect_match(
    msg,
    "stopped early: one more step would move `x3~1` by 0.5",
    fixed = TRUE
  )
  expect_match(
    msg,
    paste0(
      "Treat the posterior means of the intercepts (`x3~1`, `x2~1`, `x1~1`), ",
      care
    ),
    fixed = TRUE
  )
  expect_no_match(msg, "Gaussian marginals of", fixed = TRUE)
  # With Gaussian marginals the hint names every posterior mean
  moved$marginal_method <- "gaussian"
  msg <- message_of(moved)
  expect_match(msg, "Treat the posterior means, the marginal", fixed = TRUE)
  expect_no_match(msg, "intercepts", fixed = TRUE)

  # A VB shift of a loading over 1 SD, with no intercept moved: the warning has
  # no line on the intercepts.
  shifted <- int
  shifted$engine$diagnostics$marginals$vb_shift_sigma[1] <- 1.5
  msg <- message_of(shifted)
  expect_match(
    msg,
    "flagged 1 potential issue, which concerns the posterior approximation:",
    fixed = TRUE
  )
  expect_match(msg, "The VB correction shifted", fixed = TRUE)
  expect_no_match(msg, "Gaussian marginals of", fixed = TRUE)
  # A shift at the level is not a move
  shifted$engine$diagnostics$marginals$vb_shift_sigma[at("x2~1")] <- 0.1
  expect_no_match(message_of(shifted), "Gaussian marginals of", fixed = TRUE)
  # The engine's line follows the bullet with the intercepts that moved, and
  # only those, the most affected first.
  shifted$engine$diagnostics$marginals$vb_shift_sigma[at("x1~1")] <- 0.2
  shifted$engine$diagnostics$marginals$vb_shift_sigma[at("x3~1")] <- -0.4
  msg <- message_of(shifted)
  expect_match(
    msg,
    "flagged 1 potential issue, which concerns the posterior approximation:",
    fixed = TRUE
  )
  expect_match(msg, engine_line("`x3~1`, `x1~1`"), fixed = TRUE)
  shifted$marginal_method <- "gaussian"
  expect_no_match(message_of(shifted), "Gaussian marginals of", fixed = TRUE)

  # A VB correction that did not settle, with no intercept moved: no line
  unsettled <- int
  unsettled$engine$diagnostics$marginals$vb_step_sigma <- c(
    0.5,
    rep(0.01, m - 1L)
  )
  msg <- message_of(unsettled)
  expect_match(msg, "did not converge", fixed = TRUE)
  expect_no_match(msg, "Gaussian marginals of", fixed = TRUE)
  # A step still to go moves an intercept as a shift does, and the names are in
  # the order of the larger of the two. The engine's line follows the line on
  # the skew-normal marginals.
  unsettled$engine$diagnostics$marginals$vb_step_sigma[at("x4~1")] <- 0.3
  unsettled$engine$diagnostics$marginals$vb_shift_sigma[at("x2~1")] <- 0.2
  msg <- message_of(unsettled)
  expect_match(msg, "did not converge", fixed = TRUE)
  expect_match(msg, engine_line("`x4~1`, `x2~1`"), fixed = TRUE)
  expect_lt(
    regexpr("leaves it out.", msg, fixed = TRUE),
    regexpr("Gaussian marginals of", msg, fixed = TRUE)
  )

  # Both bullets on the VB correction: the engine's line comes once, and the
  # hint of the failed check names the same intercepts. It names a single one
  # in the singular.
  both <- failed
  both$engine$diagnostics$marginals$vb_shift_sigma[1] <- 1.5
  both$engine$diagnostics$marginals$vb_shift_sigma[at("x2~1")] <- 0.3
  msg <- message_of(both)
  expect_match(
    msg,
    "flagged 2 potential issues, which concern the posterior approximation:",
    fixed = TRUE
  )
  expect_match(msg, engine_line("`x2~1`"), fixed = TRUE)
  expect_identical(
    lengths(regmatches(
      msg,
      gregexpr("Gaussian marginals of", msg, fixed = TRUE)
    )),
    1L
  )
  expect_match(
    msg,
    paste0("Treat the posterior mean of the intercept `x2~1`, ", care),
    fixed = TRUE
  )
  # Both cut the list at three names, the most affected, and count the rest
  many <- both
  many$engine$diagnostics$marginals$vb_shift_sigma[at("x1~1")] <- 0.2
  many$engine$diagnostics$marginals$vb_shift_sigma[at("x3~1")] <- -0.6
  many$engine$diagnostics$marginals$vb_shift_sigma[at("x4~1")] <- 0.4
  msg <- message_of(many)
  cut <- "`x3~1`, `x4~1`, `x2~1` and 1 other"
  expect_match(msg, engine_line(cut), fixed = TRUE)
  expect_match(
    msg,
    paste0("Treat the posterior means of the intercepts (", cut, "), ", care),
    fixed = TRUE
  )
  # With no intercept moved, neither names the intercepts
  both$engine$diagnostics$marginals$vb_shift_sigma[at("x2~1")] <- 0
  msg <- message_of(both)
  expect_match(
    msg,
    "flagged 2 potential issues, which concern the posterior approximation:",
    fixed = TRUE
  )
  expect_match(msg, paste0("Treat ", care), fixed = TRUE)
  expect_no_match(msg, "Gaussian marginals of", fixed = TRUE)
  expect_no_match(msg, "posterior means", fixed = TRUE)
})

test_that("a VB shift of a loading alone gives no line on the intercepts", {
  # On its first 100 rows this model has a loading that the VB correction moves
  # by more than 1 posterior SD, and intercepts that it does not move.
  fit_shift <- acfa(
    "f =~ x1 + x2 + x3",
    dat[1:100, ],
    meanstructure = TRUE,
    silent = TRUE,
    nsamp = 3,
    test = "none"
  )
  dg <- diagnostics(fit_shift, type = "param")
  intercept <- dg$names %in% paste0("x", 1:3, "~1")
  expect_identical(sum(intercept), 3L)
  expect_true(all(is.na(dg$marginal_scan[intercept])))
  expect_gt(max(abs(dg$vb_shift_sigma[!intercept])), 1)
  expect_lt(max(abs(dg$vb_shift_sigma[intercept])), 1e-3)
  # The fit records the warning that it muffles
  rec <- get_inlavaan_internal(fit_shift, "warnings")
  expect_length(rec, 1L)
  msg <- gsub("\\s+", " ", rec)
  # The two issues are the VB shift and the curved ridge of this small sample
  expect_match(
    msg,
    "flagged 2 potential issues, which concern the posterior approximation:",
    fixed = TRUE
  )
  expect_match(msg, "The VB correction shifted `f=~x3`", fixed = TRUE)
  expect_match(
    msg,
    "the posterior curves away from the default scan",
    fixed = TRUE
  )
  expect_no_match(msg, "Gaussian marginals of", fixed = TRUE)
})

test_that("a fit that fails the VB one-step check warns once, in INLAvaan's words", {
  # On its first 60 rows the posterior of this model is far from Gaussian:
  # the one step does not shrink the residual of the VB equation (vb_lhat is
  # about 2).
  caught <- list()
  fit_vb <- withCallingHandlers(
    suppressMessages(acfa(
      "visual =~ x1 + x2 + x3",
      dat[1:60, ],
      nsamp = 3,
      test = "none"
    )),
    warning = function(w) {
      caught[[length(caught) + 1L]] <<- w
      tryInvokeRestart("muffleWarning")
    }
  )
  dg <- diagnostics(fit_vb)
  expect_equal(dg[["vb_solve"]], 1)
  expect_gt(dg[["vb_lhat"]], 1)
  # The engine's own warning is muffled, and the fit warning reports the check
  expect_length(caught, 1L)
  w <- caught[[1L]]
  expect_s3_class(w, "inlavaan_diagnostics_warning")
  expect_false(inherits(w, "inlavanilla_warning"))
  msg <- gsub("\\s+", " ", cli::ansi_strip(conditionMessage(w)))
  expect_match(
    msg,
    "correction of the posterior mean failed its accuracy check",
    fixed = TRUE
  )
  worst <- get_inlavaan_internal(fit_vb)$engine$diagnostics$vb$check_worst
  expect_match(msg, paste0("most of all for `", worst, "`"), fixed = TRUE)
  expect_identical(
    get_inlavaan_internal(fit_vb, "warnings"),
    cli::ansi_strip(conditionMessage(w))
  )
})

test_that("a healthy fit passes the VB one-step check silently", {
  fit_ok <- acfa(mod, dat, silent = TRUE, nsamp = 3, test = "none")
  # Apart from the ridge bend of this model, the fit raises nothing
  expect_no_warning(
    warn_fit_diagnostics(no_bend(get_inlavaan_internal(fit_ok)))
  )
  expect_no_match(
    paste(get_inlavaan_internal(fit_ok, "warnings"), collapse = " "),
    "VB correction",
    fixed = TRUE
  )
  dg <- diagnostics(fit_ok)
  expect_equal(dg[["vb_solve"]], 0)
  expect_lt(dg[["vb_lhat"]], 1)
  expect_true(all(abs(dg[c("vb_j0", "vb_j1")]) < 1))
  # After a passed check the one step stands, with no step still to go
  expect_true(get_inlavaan_internal(fit_ok)$engine$diagnostics$vb$one_pass)
  expect_true(is.na(dg[["vb_step_max"]]))
  # The full correction iterates to its fixed point, and has no check
  fit_full <- acfa(
    mod,
    dat,
    silent = TRUE,
    nsamp = 3,
    test = "none",
    vb_correction = "full"
  )
  dg_full <- diagnostics(fit_full)
  expect_true(all(is.na(dg_full[c("vb_lhat", "vb_j0", "vb_j1", "vb_solve")])))
})

test_that("warn_fit_diagnostics() flags a near-singular Hessian", {
  int <- INLAvaan:::get_inlavaan_internal(fit)
  # The check reads the condition number on the correlation scale
  int$engine$diagnostics$optim$hess_cond <- 1e12
  expect_no_warning(INLAvaan:::warn_fit_diagnostics(int))
  int$engine$diagnostics$optim$hess_cond_cor <- 1e12
  w <- expect_warning(
    INLAvaan:::warn_fit_diagnostics(int),
    class = "inlavaan_diagnostics_warning"
  )
  expect_match(conditionMessage(w), "nearly singular")
})

test_that("warn_fit_diagnostics() flags a gradient that does not match", {
  int <- INLAvaan:::get_inlavaan_internal(fit)
  int$engine$diagnostics$marginals$grad_gap[2] <- 0.5
  w <- expect_warning(
    INLAvaan:::warn_fit_diagnostics(int),
    class = "inlavaan_diagnostics_warning"
  )
  msg <- conditionMessage(w)
  expect_match(msg, "analytic gradient does not match")
  expect_match(msg, names(coef(fit))[2], fixed = TRUE)
  # The advice line that follows is not counted as an issue
  expect_match(
    msg,
    "flagged 1 potential issue, which concerns the posterior approximation:"
  )
})

test_that("warn_fit_diagnostics() flags heavy tails", {
  int <- INLAvaan:::get_inlavaan_internal(fit_sn)
  int$engine$diagnostics$marginals$tails[3] <- FALSE
  w <- expect_warning(
    INLAvaan:::warn_fit_diagnostics(int),
    class = "inlavaan_diagnostics_warning"
  )
  expect_match(conditionMessage(w), "Heavy tails")
  expect_match(conditionMessage(w), names(coef(fit_sn))[3], fixed = TRUE)
  expect_equal(diagnostics_fit(int)$global[["n_heavy_tails"]], 1)
})

test_that("heavy tails on a loading of a factor with a marker get a hint", {
  int <- no_bend(INLAvaan:::get_inlavaan_internal(fit_sn))
  loading <- match("visual=~x2", names(coef(fit_sn)))
  int$engine$diagnostics$marginals$tails[loading] <- FALSE
  w <- expect_warning(
    issues <- INLAvaan:::warn_fit_diagnostics(int),
    class = "inlavaan_diagnostics_warning"
  )
  msg <- conditionMessage(w)
  expect_match(msg, "std.lv = TRUE", fixed = TRUE)
  # The hint is not an issue of its own
  expect_match(
    msg,
    "flagged 1 potential issue, which concerns the posterior approximation:"
  )
  # It follows the bullet that it explains
  at <- which(startsWith(issues, "Heavy tails"))
  expect_identical(names(issues)[at + 1L], "i")
  expect_match(issues[[at + 1L]], "std.lv = TRUE", fixed = TRUE)
})

test_that("heavy tails get no hint where std.lv = TRUE cannot help", {
  # A residual variance
  int <- INLAvaan:::get_inlavaan_internal(fit_sn)
  variance <- match("x1~~x1", names(coef(fit_sn)))
  int$engine$diagnostics$marginals$tails[variance] <- FALSE
  w <- expect_warning(
    INLAvaan:::warn_fit_diagnostics(int),
    class = "inlavaan_diagnostics_warning"
  )
  expect_match(conditionMessage(w), "Heavy tails")
  expect_false(grepl("std.lv", conditionMessage(w), fixed = TRUE))

  # A loading of a factor with a fixed variance and no marker
  fit_lv <- acfa(
    mod,
    dat,
    std.lv = TRUE,
    silent = TRUE,
    nsamp = 3,
    test = "none",
    vb_correction = "none"
  )
  int <- INLAvaan:::get_inlavaan_internal(fit_lv)
  loading <- match("visual=~x2", names(coef(fit_lv)))
  int$engine$diagnostics$marginals$tails[loading] <- FALSE
  w <- expect_warning(
    INLAvaan:::warn_fit_diagnostics(int),
    class = "inlavaan_diagnostics_warning"
  )
  expect_match(conditionMessage(w), "Heavy tails")
  expect_false(grepl("std.lv", conditionMessage(w), fixed = TRUE))
})

test_that("heavy_marker_loading() needs a flagged loading and a marker", {
  pt <- INLAvaan:::get_inlavaan_internal(fit_sn)$partable
  expect_true(INLAvaan:::heavy_marker_loading("textual=~x6", pt))
  expect_true(INLAvaan:::heavy_marker_loading(c("x1~~x1", "visual=~x3"), pt))
  expect_false(INLAvaan:::heavy_marker_loading("visual~~textual", pt))
  expect_false(INLAvaan:::heavy_marker_loading(character(0), pt))
  # A loading freed by hand, on a factor with a fixed variance
  pt$free[pt$names == "textual=~x4"] <- max(pt$free) + 1L
  pt$ustart[pt$names == "textual=~x4"] <- NA
  expect_false(INLAvaan:::heavy_marker_loading("textual=~x6", pt))
  expect_true(INLAvaan:::heavy_marker_loading("visual=~x2", pt))
})

test_that("warn_fit_diagnostics() names the marginals on a curved ridge", {
  int <- no_bend(get_inlavaan_internal(fit_sn))
  m <- length(coef(fit_sn))
  message_of <- function(int) {
    w <- expect_warning(
      warn_fit_diagnostics(int),
      class = "inlavaan_diagnostics_warning"
    )
    gsub("\\s+", " ", cli::ansi_strip(conditionMessage(w)))
  }
  # A bend up to the level of the warning stays silent
  int$engine$diagnostics$marginals$ridge_bend <- rep(1, m)
  expect_no_warning(warn_fit_diagnostics(int))
  # Above it the warning names the parameters, the worst first, and the scan
  # that follows the ridge
  int$engine$diagnostics$marginals$ridge_bend[c(2, 5)] <- c(1.5, 3)
  msg <- message_of(int)
  expect_match(
    msg,
    "flagged 1 potential issue, which concerns the posterior approximation:",
    fixed = TRUE
  )
  expect_match(
    msg,
    "the posterior curves away from the default scan (ridge bend > 1)",
    fixed = TRUE
  )
  expect_match(
    msg,
    paste0(
      "The posterior SD is probably too small for `",
      names(coef(fit_sn))[5],
      "` (3.00), `",
      names(coef(fit_sn))[2],
      "` (1.50):"
    ),
    fixed = TRUE
  )
  expect_match(msg, "marginal_scan = \"laplace\"", fixed = TRUE)
  # A bend that could not be computed is flagged too
  int$engine$diagnostics$marginals$ridge_bend[7] <- Inf
  expect_match(message_of(int), names(coef(fit_sn))[7], fixed = TRUE)
  # The laplace scan follows the ridge, so its bend is not flagged
  followed <- int
  followed$engine$diagnostics$marginals$marginal_scan[c(5, 7)] <- "laplace"
  msg <- message_of(followed)
  expect_match(msg, names(coef(fit_sn))[2], fixed = TRUE)
  expect_no_match(msg, names(coef(fit_sn))[5], fixed = TRUE)
  followed$engine$diagnostics$marginals$marginal_scan[] <- "laplace"
  expect_no_warning(warn_fit_diagnostics(followed))
  # A Gaussian fit has no scan
  gauss <- no_bend(get_inlavaan_internal(fit))
  gauss$engine$diagnostics$marginals$ridge_bend <- rep(3, length(coef(fit)))
  expect_no_warning(warn_fit_diagnostics(gauss))
})

test_that("a fit with a curved ridge warns, and names its remedy", {
  # The two-factor model of this file has a bend above 1 in x1~~x1 at the
  # default scan, and the fit-time warning of the fit says so
  bend <- diagnostics(fit_sn, type = "param")
  expect_gt(bend$ridge_bend[bend$names == "x1~~x1"], 1)
  msg <- paste(get_inlavaan_internal(fit_sn, "warnings"), collapse = " ")
  expect_match(
    msg,
    "the posterior curves away from the default scan",
    fixed = TRUE
  )
  expect_match(msg, "`x1~~x1`", fixed = TRUE)
  expect_match(msg, "marginal_scan = \"laplace\"", fixed = TRUE)
})

test_that("print.diagnostics.INLAvaan works", {
  dg <- diagnostics(fit)
  expect_output(print(dg))
})

test_that("print.diagnostics.INLAvaan.param works", {
  dp <- diagnostics(fit, type = "param")
  expect_output(print(dp))
})

# ---- timing() ----

test_that("timing(what = 'total') returns total time", {
  tt <- timing(fit)
  expect_s3_class(tt, "timing.INLAvaan")
  expect_type(tt, "double")
  expect_named(tt, "total")
  expect_true(tt > 0)
})

test_that("timing(what = 'all') returns all segments", {
  tt <- timing(fit, what = "all")
  expect_s3_class(tt, "timing.INLAvaan")
  expect_true(length(tt) > 1)
  expect_true("total" %in% names(tt))
})

test_that("timing(what = ...) selects specific segments", {
  tt <- timing(fit, what = c("optim", "total"))
  expect_named(tt, c("optim", "total"))
})

test_that("timing rejects unknown segments", {
  expect_error(timing(fit, what = "nonexistent"), "Unknown")
})

test_that("timing distinguishes a not-run loo/waic from an unknown segment", {
  # fit above uses test = "none", so "loo"/"waic" are valid segment names
  # that simply were not computed for this fit
  expect_error(timing(fit, what = "loo"), "not computed", fixed = TRUE)
  expect_error(timing(fit, what = "waic"), "not computed", fixed = TRUE)
  expect_error(timing(fit, what = c("loo", "nonexistent")), "Unknown")
  expect_error(
    timing(fit, what = c("loo", "nonexistent")),
    "not computed",
    fixed = TRUE
  )
})

test_that("timing segments are disjoint and sum to the total", {
  tt <- timing(fit, what = "all")
  # the lavaan setup is inside "init", not a second set of segments; the
  # absolute start_time stamp is not a duration and must not be exposed
  expect_false(any(c("start_time", "ov.names", "SampleStats") %in% names(tt)))
  expect_equal(
    unname(tt[["total"]]),
    sum(tt[setdiff(names(tt), "total")]),
    tolerance = 1e-8
  )
})

test_that("print.timing.INLAvaan works", {
  tt <- timing(fit, what = "all")
  expect_output(print(tt))
})

# ---- positive definiteness of psi and theta ----

pd_mod <- "
  ind60 =~ x1 + x2 + x3
  dem60 =~ y1 + y2 + y3 + y4
  dem65 =~ y5 + y6 + y7 + y8
  dem60 ~ ind60
  dem65 ~ ind60 + dem60
  y1 ~~ y5
  y2 ~~ y4 + y6
  y3 ~~ y7
  y4 ~~ y8
  y6 ~~ y8
"
fit_pd <- asem(
  pd_mod,
  lavaan::PoliticalDemocracy,
  silent = TRUE,
  nsamp = 20,
  test = "none"
)

test_that("a model with residual covariances has PD psi and theta", {
  dg <- diagnostics(fit_pd)
  expect_equal(dg[["psi_npd_share"]], 0)
  expect_equal(dg[["theta_npd_share"]], 0)
  int <- INLAvaan:::get_inlavaan_internal(fit_pd)
  expect_true(all(int$cov_pd$est_ok))
})

test_that("cov_pd_check() finds a residual block that is not PD", {
  int <- INLAvaan:::get_inlavaan_internal(fit_pd)
  x <- int$coefficients
  # Correlations of 0.9, 0.9, 0.9 and -0.9 around the cycle y2-y4-y8-y6
  # cannot hold together: the smallest eigenvalue of that block is -0.27.
  set_cor <- function(x, a, b, r) {
    x[[paste0(a, "~~", b)]] <- r *
      sqrt(x[[paste0(a, "~~", a)]] * x[[paste0(b, "~~", b)]])
    x
  }
  x <- set_cor(x, "y2", "y4", 0.9)
  x <- set_cor(x, "y2", "y6", 0.9)
  x <- set_cor(x, "y4", "y8", 0.9)
  x <- set_cor(x, "y6", "y8", -0.9)
  x_samp <- rbind(x, x, int$coefficients, int$coefficients)
  res <- INLAvaan:::cov_pd_check(x, x_samp, int$lavmodel)
  expect_false(res$est_ok[["theta"]])
  expect_true(res$est_ok[["psi"]])
  expect_equal(res$npd_share[["theta"]], 0.5)
  expect_equal(res$npd_share[["psi"]], 0)
})

test_that("a CFA without free covariances in theta skips the check", {
  int <- INLAvaan:::get_inlavaan_internal(fit)
  # psi has the factor covariance, theta is diagonal
  expect_equal(int$cov_pd$npd_share[["theta"]], 0)
})

test_that("warn_fit_diagnostics() flags psi and theta that are not PD", {
  int <- INLAvaan:::get_inlavaan_internal(fit_pd)
  int$cov_pd$est_ok[["psi"]] <- FALSE
  int$cov_pd$npd_share[["theta"]] <- 0.25
  w <- expect_warning(
    INLAvaan:::warn_fit_diagnostics(int),
    class = "inlavaan_diagnostics_warning"
  )
  expect_match(conditionMessage(w), "latent variables")
  expect_match(conditionMessage(w), "posterior estimates")
  expect_match(conditionMessage(w), "25.0% of the posterior draws")
})

test_that("a small share of draws that are not PD stays silent", {
  int <- INLAvaan:::get_inlavaan_internal(fit_pd)
  int$cov_pd$npd_share[["theta"]] <- 0.005
  expect_no_warning(INLAvaan:::warn_fit_diagnostics(int))
})

test_that("fits saved without cov_pd report NA and do not warn", {
  int <- INLAvaan:::get_inlavaan_internal(fit_pd)
  int$cov_pd <- NULL
  glob <- INLAvaan:::diagnostics_fit(int)$global
  expect_true(is.na(glob[["psi_npd_share"]]))
  expect_no_warning(INLAvaan:::warn_fit_diagnostics(int))
})

test_that("the summary header counts the issues the warning flagged", {
  # The header of the converged fit of this file. The loop sets by hand the
  # count of issues that a fit-time warning would set.
  expect_true(any(grepl("ended normally", capture.output(show(fit)))))
  flagged <- fit
  for (n in 1:2) {
    flagged@external$inlavaan_internal$n_flagged <- n
    out <- capture.output(show(flagged))
    expect_true(any(grepl(
      paste0("ended after .*; ", n, " issues? flagged"),
      out
    )))
    expect_false(any(grepl("ended normally", out)))
  }
  # A fit that the warning flags. Whether the optimiser converges on the flat
  # ridge of this model, which the data do not identify, rests on the
  # platform, and the header reads "ended normally" only if it does.
  skip_on_cran()
  fit <- muffle_fit_diagnostics(
    acfa("f =~ x1 + x2", lavaan::HolzingerSwineford1939, silent = TRUE)
  )
  n <- get_inlavaan_internal(fit)$n_flagged
  expect_gt(n, 0L)
  out <- capture.output(show(fit))
  expect_true(any(grepl(paste0("; ", n, " issues? flagged"), out)))
  expect_false(any(grepl("ended normally", out)))
})

test_that("the edge check finds a singular factor correlation matrix", {
  skip_on_cran()
  mod <- "
    visual  =~ x1 + x2 + x3
    textual =~ x4 + x5 + x6
    speed   =~ x7 + x8 + x9
  "
  fit <- acfa(mod, dat, silent = TRUE, nsamp = 3, test = "none")
  int <- get_inlavaan_internal(fit)
  expect_false(int$cor_edge$at_edge)
  expect_gt(int$cor_edge$min_eigen, 0.1)
  # A covariance of visual and textual at the product of their SDs makes the
  # factor correlation 1, and the matrix singular
  pt <- int$partable
  x <- lavaan::lav_model_get_parameters(int$lavmodel)
  free_of <- function(lhs, op, rhs) {
    pt$free[pt$lhs == lhs & pt$op == op & pt$rhs == rhs]
  }
  v1 <- x[free_of("visual", "~~", "visual")]
  v2 <- x[free_of("textual", "~~", "textual")]
  x[free_of("visual", "~~", "textual")] <- sqrt(v1 * v2)
  expect_lt(abs(cor_edge_min_eigen(x, int$lavmodel)), 1e-8)
})

test_that("a mode at the edge of the correlation matrices is named first", {
  skip_on_cran()
  mod <- "
    visual  =~ x1 + x2 + x3
    textual =~ x4 + x5 + x6
    speed   =~ x7 + x8 + x9
  "
  int <- get_inlavaan_internal(
    acfa(mod, dat, silent = TRUE, nsamp = 3, test = "none")
  )
  # The state of a fit that stopped at the edge: a gradient check and a ridge
  # bend that the edge explains
  int$cor_edge <- list(min_eigen = 1e-6, at_edge = TRUE)
  int$engine$diagnostics$marginals$grad_gap[1L] <- 0.5
  int$engine$diagnostics$marginals$ridge_bend[1L] <- 5
  w <- tryCatch(warn_fit_diagnostics(int), warning = function(w) w)
  expect_s3_class(w, "inlavaan_diagnostics_warning")
  msg <- conditionMessage(w)
  expect_match(msg, "edge of the positive definite")
  expect_match(msg, "cor_map = \"xcpc\"")
  expect_no_match(msg, "analytic gradient")
  expect_no_match(msg, "ridge bend")
  # Away from the edge the same checks are reported
  int$cor_edge$at_edge <- FALSE
  w <- tryCatch(warn_fit_diagnostics(int), warning = function(w) w)
  expect_match(conditionMessage(w), "analytic gradient")
  expect_match(conditionMessage(w), "ridge bend")
  expect_no_match(conditionMessage(w), "edge of the positive definite")
})
