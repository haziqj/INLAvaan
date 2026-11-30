test_that("fast-path intercepts take the VB shift and sit at the VB mean", {
  mod <- "
    visual =~ x1 + x2 + x3
    textual =~ x4 + x5 + x6
  "
  invisible(capture.output(suppressMessages(
    fit <- inlavaan(
      mod,
      data = lavaan::HolzingerSwineford1939,
      model.type = "cfa",
      meanstructure = TRUE,
      silent = TRUE,
      nsamp = 3,
      test = "none",
      control = inlavaan_control(debug = TRUE)
    )
  )))

  pt <- fit$partable
  nu_id <- pt$free[pt$mat == "nu" & pt$free > 0]
  ad <- fit$approx_data[seq_along(fit$theta_star), ]
  sds <- unname(sqrt(diag(fit$Omega)))
  scan_cols <- c("logC", "nmad", "gamma1")

  # The fast path recognised this mean structure when the intercepts have no
  # scan and the other parameters have one. If it ever stops doing so, these
  # expectations are the tripwire.
  expect_gt(length(nu_id), 0)
  expect_true(all(is.na(ad[nu_id, scan_cols])))
  expect_true(all(is.finite(ad[-nu_id, scan_cols])))

  # The marginal of an intercept is the Gaussian at its VB mean, with the
  # Laplace SD.
  expect_equal(unname(ad[nu_id, "xi"]), unname(fit$theta_star[nu_id]))
  expect_equal(unname(ad[nu_id, "omega"]), sds[nu_id])
  expect_true(all(ad[nu_id, "alpha"] == 0))

  # The intercepts take the VB shift as every other parameter does. The default
  # normal(0, 32) prior is nearly flat on these data, so the intercepts hardly
  # depend on the other parameters and their shift is tiny: at most 8.9e-05
  # posterior SDs here, where the other parameters move by 0.02 to 0.24. No
  # intercept has a shift of exactly zero, which is what a held shift gives.
  shift_sd <- fit$vb$correction / sds
  expect_true(all(shift_sd[nu_id] != 0))
  expect_lt(max(abs(shift_sd[nu_id])), 1e-3)
  expect_gt(min(abs(shift_sd[-nu_id])), 0.01)
})

test_that("the fast path is off when every intercept is fixed", {
  hs <- lavaan::HolzingerSwineford1939
  hs[c("x1", "x2", "x3")] <- scale(hs[c("x1", "x2", "x3")], scale = FALSE)
  fit <- acfa(
    "visual =~ x1 + x2 + x3\nx1 ~ 0*1\nx2 ~ 0*1\nx3 ~ 0*1",
    hs,
    meanstructure = TRUE,
    silent = TRUE,
    nsamp = 3,
    test = "none",
    marginal_method = "gaussian"
  )
  int <- get_inlavaan_internal(fit)
  expect_true(any(int$partable$mat == "nu"))
  expect_null(saturated_mean_idx(
    int$partable,
    int$lavmodel,
    int$lavsamplestats,
    int$lavdata,
    FALSE
  ))
})

test_that("a prior that pulls the intercepts gives them their VB shift", {
  # Issue 37. The prior normal(0, 1) pulls the intercepts away from the sample
  # means, which are near 5, so the intercepts depend on the loadings and the
  # variances, and their posterior means are not at their modes. With the VB
  # shift of the intercepts held at zero, as it was before, the shift of x1~1
  # was 0 and not 0.38 posterior SDs, kld_global was 1.648 and not 0.425, and
  # the marginal log-likelihood was -83.391 and not -84.614.
  set.seed(123)
  x1 <- rnorm(12, 5, 1)
  x2 <- rnorm(12, 5, 1)
  x3 <- rnorm(12, 5, 1)
  dat <- data.frame(
    x1 = x1,
    x2 = x2 + 0.7 * (x1 - 5),
    x3 = x3 + 0.7 * (x1 - 5)
  )
  fit_internal <- function() {
    get_inlavaan_internal(acfa(
      "f =~ x1 + x2 + x3",
      dat,
      meanstructure = TRUE,
      dp = priors_for(nu = "normal(0, 1)"),
      silent = TRUE,
      nsamp = 3,
      test = "none"
    ))
  }
  int <- fit_internal()
  # The same model with the fast path switched off, so that every parameter is
  # scanned and the engine treats the intercepts as any other parameter.
  int_scanned <- with_mocked_bindings(
    fit_internal(),
    saturated_mean_idx = function(...) NULL
  )

  m <- length(int$theta_star)
  ad <- int$approx_data[seq_len(m), ]
  fp <- grep("~1$", rownames(ad))
  sds <- unname(sqrt(diag(int$Omega)))
  expect_identical(rownames(ad)[fp], c("x1~1", "x2~1", "x3~1"))
  expect_true(all(is.na(ad[fp, "nmad"])))
  expect_true(all(is.finite(int_scanned$approx_data[seq_len(m), "nmad"])))

  # The intercepts take the VB shift, and their marginal is the Gaussian at the
  # VB mean with the Laplace SD.
  shift_sd <- (int$theta_star - int$theta_star_novbc) / sds
  expect_equal(shift_sd[fp], c(0.380, -0.036, 0.193), tolerance = 0.01)
  expect_equal(unname(ad[fp, "xi"]), int$theta_star[fp])
  expect_equal(unname(ad[fp, "omega"]), sds[fp])
  expect_true(all(ad[fp, "alpha"] == 0))

  # The fast path changes how the fit is computed and not what it estimates:
  # the mode, the VB mean of every parameter, the VB term of the marginal
  # log-likelihood and the marginal log-likelihood are those of the fit
  # without it. Measured, the VB means differ by 2e-09 posterior SDs,
  # kld_global by 2e-10 and the marginal log-likelihood by 2e-09.
  expect_equal(int$theta_star_novbc, int_scanned$theta_star_novbc)
  expect_lt(max(abs(int$theta_star - int_scanned$theta_star) / sds), 1e-6)
  expect_equal(int$vb$kld_global, 0.425, tolerance = 1e-3)
  expect_equal(
    int$vb$kld_global,
    int_scanned$vb$kld_global,
    tolerance = 1e-6
  )
  expect_equal(int$mloglik, -84.614, tolerance = 1e-5)
  expect_equal(int$mloglik, int_scanned$mloglik, tolerance = 1e-8)
})

test_that("the fast path and a forward Hessian give the VB solve of the differences", {
  skip_on_cran()
  # On this fit the one-step check fails and the VB solve runs to its cap. The
  # engine counts a Hessian that INLAvaan gives it at the mode as the central
  # differences of the gradient it replaces, so the cap, and with it the VB
  # mean and the marginal log-likelihood, do not depend on how that Hessian
  # was taken. Before, the Hessian counted as one call, and the VB means of the
  # fast path and of the fit without it were 0.35 posterior SDs apart.
  hs <- lavaan::HolzingerSwineford1939[1:30, ]
  fit_internal <- function(...) {
    get_inlavaan_internal(suppressWarnings(acfa(
      "visual =~ x1 + x2 + x3\n textual =~ x4 + x5 + x6",
      hs,
      meanstructure = TRUE,
      silent = TRUE,
      nsamp = 3,
      test = "none",
      ...
    )))
  }
  fast <- fit_internal()
  differences <- with_mocked_bindings(
    fit_internal(),
    saturated_mean_idx = function(...) NULL
  )
  forward <- fit_internal(control = list(hessian = "forward"))
  # A fit that passes the check takes its two passes only.
  expect_gt(fast$vb$opt$iterations, 2)
  sds <- sqrt(diag(differences$Omega))
  expect_lt(max(abs(fast$theta_star - differences$theta_star) / sds), 1e-6)
  expect_equal(fast$mloglik, differences$mloglik, tolerance = 1e-8)
  expect_lt(max(abs(forward$theta_star - differences$theta_star) / sds), 1e-5)
  expect_equal(forward$mloglik, differences$mloglik, tolerance = 1e-7)
})

test_that("the deterministic VB shift reports no quadrature error", {
  mod <- "
    visual =~ x1 + x2 + x3
    textual =~ x4 + x5 + x6
  "
  fit <- inlavaan(
    mod,
    data = lavaan::HolzingerSwineford1939,
    model.type = "cfa",
    meanstructure = TRUE,
    marginal_method = "gaussian",
    silent = TRUE,
    nsamp = 3,
    test = "none"
  )

  glob <- diagnostics(fit, type = "global")
  par <- diagnostics(fit, type = "param")

  # The names stay, with NA: the shift comes from a deterministic rule
  expect_true(all(c("vb_mcse_max", "vb_mcse_mean") %in% names(glob)))
  expect_true("vb_mcse_sigma" %in% names(par))
  expect_true(is.na(glob[["vb_mcse_max"]]))
  expect_true(is.na(glob[["vb_mcse_mean"]]))
  expect_true(all(is.na(par$vb_mcse_sigma)))
  expect_equal(glob[["vb_applied"]], 1)
  expect_equal(glob[["vb_shift_max"]], max(abs(par$vb_shift_sigma)))
})

test_that("no VB correction means no quadrature error to report", {
  invisible(capture.output(suppressMessages(
    fit <- inlavaan(
      "visual =~ x1 + x2 + x3",
      data = lavaan::HolzingerSwineford1939,
      model.type = "cfa",
      vb_correction = FALSE,
      marginal_method = "gaussian",
      silent = TRUE,
      nsamp = 3,
      test = "none"
    )
  )))

  expect_true(is.na(diagnostics(fit, type = "global")[["vb_shift_max"]]))
  expect_true(is.na(diagnostics(fit, type = "global")[["vb_mcse_max"]]))
  expect_true(all(is.na(diagnostics(fit, type = "param")$vb_mcse_sigma)))
})

test_that("the VB shift adds its location term to the marginal log-likelihood", {
  mod <- "
    visual =~ x1 + x2 + x3
    textual =~ x4 + x5 + x6
  "
  fit_with_vb <- function(vb_correction) {
    invisible(capture.output(suppressMessages(
      fit <- acfa(
        mod,
        lavaan::HolzingerSwineford1939,
        meanstructure = TRUE,
        vb_correction = vb_correction,
        marginal_method = "gaussian",
        silent = TRUE,
        nsamp = 3,
        test = "none"
      )
    )))
    fit
  }
  fit_on <- fit_with_vb(TRUE)
  fit_off <- fit_with_vb(FALSE)

  # The term is the KL divergence between the Laplace Gaussian and its
  # VB-shifted copy.
  int <- get_inlavaan_internal(fit_on)
  delta <- int$vb$correction
  kld <- 0.5 * drop(crossprod(delta, solve(int$Omega, delta)))
  expect_equal(diagnostics(fit_on)[["vb_kld_global"]], kld)

  # The VB step changes neither the mode nor the Hessian, so the two fits
  # share the Laplace value and differ by the location term alone. The term
  # is a small positive correction. The old code subtracted about m / 2.
  expect_equal(as.numeric(logLik(fit_on)) - as.numeric(logLik(fit_off)), kld)
  expect_gt(kld, 0)
  expect_lt(kld, 1)
})
