dat <- lavaan::HolzingerSwineford1939
mod <- "
  visual  =~ x1 + x2 + x3
  textual =~ x4 + x5 + x6
"

# Fit shared models once (fast defaults)
fit_notest <- acfa(
  mod,
  dat,
  silent = TRUE,
  nsamp = 3,
  test = "none",
  vb_correction = FALSE,
  marginal_method = "gaussian"
)
fit_test <- acfa(
  mod,
  dat,
  silent = TRUE,
  nsamp = 10,
  vb_correction = FALSE,
  marginal_method = "gaussian"
)

null_mod <- "
  x1 ~~ x1
  x2 ~~ x2
  x3 ~~ x3
  x4 ~~ x4
  x5 ~~ x5
  x6 ~~ x6
"
fit_null <- acfa(
  null_mod,
  dat,
  silent = TRUE,
  nsamp = 3,
  vb_correction = FALSE,
  marginal_method = "gaussian"
)

test_that("Basic fitMeasures returns expected names", {
  fm <- fitMeasures(fit_notest)
  expect_s3_class(fm, "fitmeasures.inlavaan_internal")
  expect_true("npar" %in% names(fm))
  expect_true("margloglik" %in% names(fm))
})

test_that("The deviance chi-square at the ML estimate is lavaan's chi-square", {
  skip_lavaan_internals()
  # fit_notest has no mean structure, whose saturated means INLAvaan
  # marginalises. The chi-square still compares profiled logliks.
  fit_ml <- lavaan::cfa(mod, dat)
  int <- get_inlavaan_internal(fit_notest)
  chisq <- compute_chisq_dev(
    fit_notest,
    matrix(lavaan::coef(fit_ml), 1L),
    int$lavmodel,
    int$lavsamplestats,
    int$lavdata,
    reconstruct_lavoptions(fit_notest),
    NULL
  )
  expect_equal(
    chisq,
    unname(lavaan::fitMeasures(fit_ml, "chisq")),
    tolerance = 1e-6
  )
})

test_that("Bayesian absolute fit indices are computed with test != 'none'", {
  fm <- fitMeasures(fit_test)
  abs_names <- c("BRMSEA", "BGammaHat", "adjBGammaHat", "BMc")
  for (nm in abs_names) {
    expect_true(nm %in% names(fm), info = paste(nm, "missing"))
  }
  expect_true(fm["BRMSEA"] >= 0)
  expect_true(fm["BGammaHat"] > 0 && fm["BGammaHat"] <= 1)
  expect_true(fm["BMc"] > 0 && fm["BMc"] <= 1)
})

test_that("Incremental indices use an automatic independence baseline", {
  fm <- fitMeasures(fit_test)
  inc_names <- c("BCFI", "BTLI", "BNFI")
  for (nm in inc_names) {
    expect_true(nm %in% names(fm), info = paste(nm, "missing"))
  }
  expect_true(fm["BCFI"] >= 0 && fm["BCFI"] <= 1)
  # The same numbers as an explicit independence baseline, up to the
  # Monte Carlo noise of the draws
  fm_null <- fitMeasures(fit_test, baseline.model = fit_null)
  expect_equal(unname(fm["BCFI"]), unname(fm_null["BCFI"]), tolerance = 0.2)
})

test_that("baseline.model = FALSE skips the incremental indices", {
  fm <- fitMeasures(fit_test, baseline.model = FALSE)
  for (nm in c("BCFI", "BTLI", "BNFI")) {
    expect_false(nm %in% names(fm), info = paste(nm, "should be absent"))
  }
  expect_true("BRMSEA" %in% names(fm))
})

test_that("Absolute indices alone do not fit a baseline", {
  fm <- fitMeasures(fit_test, fit.measures = c("BRMSEA", "BGammaHat"))
  expect_setequal(names(fm), c("BRMSEA", "BGammaHat"))
})

test_that("An independence model has no incremental indices of its own", {
  fm <- fitMeasures(fit_null)
  expect_false("BCFI" %in% names(fm))
  expect_true("BRMSEA" %in% names(fm))
})

test_that("A model with latent variables is not an independence model", {
  skip_lavaan_internals()
  expect_true(is_independence_partable(fit_null@ParTable))
  # The free parameters of this growth model are variances and intercepts
  # only, but its growth factors make it no independence model
  pt_growth <- lavaan::lavaanify(
    "
    i =~ 1*t1 + 1*t2 + 1*t3 + 1*t4
    s =~ 0*t1 + 1*t2 + 2*t3 + 3*t4
    i ~~ 0*s
    ",
    model.type = "growth",
    auto = TRUE
  )
  i <- pt_growth$free > 0
  expect_true(all(
    (pt_growth$op[i] == "~~" & pt_growth$lhs[i] == pt_growth$rhs[i]) |
      pt_growth$op[i] == "~1"
  ))
  expect_false(is_independence_partable(pt_growth))
})

test_that("A baseline with the same free parameters warns", {
  expect_warning(
    fitMeasures(fit_test, baseline.model = fit_test),
    "same free parameters"
  )
})

test_that("Incremental indices computed with baseline.model", {
  fm <- fitMeasures(fit_test, baseline.model = fit_null)
  inc_names <- c("BCFI", "BTLI", "BNFI")
  for (nm in inc_names) {
    expect_true(nm %in% names(fm), info = paste(nm, "missing"))
  }
})

test_that("baseline.model must be INLAvaan", {
  expect_error(fitMeasures(fit_test, baseline.model = "not_a_model"))
})

test_that("Selecting specific fit measures works", {
  fm <- fitMeasures(fit_test, fit.measures = c("BRMSEA", "BMc"))
  expect_equal(length(fm), 2)
  expect_named(fm, c("BRMSEA", "BMc"))
})

test_that("rescale = 'MCMC' produces fit indices", {
  fm <- fitMeasures(fit_test, rescale = "MCMC")
  abs_names <- c("BRMSEA", "BGammaHat", "adjBGammaHat", "BMc")
  for (nm in abs_names) {
    expect_true(nm %in% names(fm), info = paste(nm, "missing"))
  }
  expect_true(fm["BRMSEA"] >= 0)
})

test_that("rescale = 'devM' and 'MCMC' give different results", {
  fm_devm <- fitMeasures(fit_test, fit.measures = "BRMSEA", rescale = "devM")
  fm_mcmc <- fitMeasures(fit_test, fit.measures = "BRMSEA", rescale = "MCMC")
  expect_false(identical(fm_devm, fm_mcmc))
})

# --- bfit_indices S3 class tests ---

test_that("bfit_indices returns correct S3 class", {
  bfi <- bfit_indices(fit_test)
  expect_s3_class(bfi, "bfit_indices")
  expect_true(is.list(bfi$indices))
  expect_true(is.list(bfi$details))
})

test_that("bfit_indices stores per-sample vectors", {
  bfi <- bfit_indices(fit_test)
  for (nm in names(bfi$indices)) {
    expect_true(is.numeric(bfi$indices[[nm]]))
    expect_equal(length(bfi$indices[[nm]]), 10)
  }
})

test_that("summary.bfit_indices returns data.frame with correct columns", {
  bfi <- bfit_indices(fit_test)
  tab <- summary(bfi)
  expect_s3_class(tab, "data.frame")
  expect_equal(
    colnames(tab),
    c("Mean", "SD", "2.5%", "25%", "50%", "75%", "97.5%", "Mode")
  )
  expect_equal(nrow(tab), length(bfi$indices))
  expect_equal(rownames(tab), names(bfi$indices))
})

test_that("The summary table of bfit_indices prints its quantile names", {
  tab <- summary(bfit_indices(fit_test))
  expect_s3_class(tab, "lavaan.data.frame")
  out <- capture.output(print(tab))
  expect_true(any(grepl("Posterior summary", out, fixed = TRUE)))
  expect_true(any(grepl("2.5%", out, fixed = TRUE)))
  expect_true(any(grepl("97.5%", out, fixed = TRUE)))
  expect_false(any(grepl("X2.5.", out, fixed = TRUE)))
  # A subset of rows keeps the printer
  out_row <- capture.output(print(tab["BRMSEA", ]))
  expect_true(any(grepl("BRMSEA", out_row, fixed = TRUE)))
  expect_true(any(grepl("97.5%", out_row, fixed = TRUE)))
})

test_that("print.bfit_indices runs without error", {
  bfi <- bfit_indices(fit_test)
  expect_output(print(bfi))
})

test_that("bfit_indices details has expected fields", {
  bfi <- bfit_indices(fit_test)
  expect_true(all(
    c("chisq", "df", "pD", "rescale", "nsamp") %in%
      names(bfi$details)
  ))
  expect_equal(bfi$details$nsamp, 10)
  expect_equal(bfi$details$rescale, "devM")
})

test_that("print.fitmeasures.inlavaan_internal formats output", {
  fm <- fitMeasures(fit_test)
  expect_output(print(fm), "npar")
  expect_output(print(fm), "margloglik")
})

test_that("fitMeasures errors on unrecognised measure names", {
  expect_error(fitMeasures(fit_test, fit.measures = "nonexistent_measure"))
})

test_that("bfit_indices errors for non-INLAvaan object", {
  expect_error(bfit_indices("not_a_model"), class = "error")
})

test_that("bfit_indices errors when DIC not available and rescale = devM", {
  expect_error(bfit_indices(fit_notest, rescale = "devM"), "DIC not available")
})

test_that("bfit_indices errors for non-INLAvaan baseline.model", {
  expect_error(
    bfit_indices(fit_test, baseline.model = "not_a_model"),
    class = "error"
  )
})

## ----- Saturated log-likelihood and moment count come from lavaan -----------

test_that("Moment count excludes fixed exogenous covariates, as in lavaan", {
  skip_lavaan_internals()
  fit_x <- acfa(
    "f =~ x1 + x2 + x3\n f ~ ageyr",
    dat,
    silent = TRUE,
    nsamp = 20,
    vb_correction = FALSE,
    marginal_method = "gaussian"
  )
  b <- bfit_indices(fit_x, baseline.model = FALSE)
  # df = p - pD, so p = df + pD must be lavaan's count (9, not 10)
  expect_equal(
    b$details$df + b$details$pD,
    lavaan::lav_partable_ndat(fit_x@ParTable)
  )
  expect_equal(lavaan::lav_partable_ndat(fit_x@ParTable), 9)
})

test_that("Moment counts without composites are lavaan's", {
  skip_lavaan_internals()
  expect_equal(
    count_sample_moments(fit_test@ParTable),
    lavaan::lav_partable_ndat(fit_test@ParTable)
  )
  fit_mg <- lavaan::cfa(mod, dat, group = "school", do.fit = FALSE)
  expect_equal(
    count_sample_moments(fit_mg@ParTable),
    lavaan::lav_partable_ndat(fit_mg@ParTable)
  )
})

test_that("Two-level fit indices use the saturated model of both levels", {
  skip_on_cran()
  d2 <- lavaan::Demo.twolevel[lavaan::Demo.twolevel$cluster %in% 1:60, ]
  mod2 <- "
    level: 1
      fw =~ y1 + y2 + y3
      fw ~ x1
    level: 2
      fb =~ y1 + y2 + y3
      fb ~ w1
  "
  fit2 <- asem(
    mod2,
    d2,
    cluster = "cluster",
    silent = TRUE,
    nsamp = 30,
    vb_correction = FALSE,
    marginal_method = "gaussian"
  )
  fm <- fitMeasures(fit2)
  idx <- c("BRMSEA", "BGammaHat", "BCFI", "BTLI")
  expect_true(all(is.finite(fm[idx])))
  # The deviance chi-square at the ML estimate is lavaan's chi-square. With a
  # wrong saturated log-likelihood, BGammaHat was 1 and BTLI 3.5 here. lavaan
  # warns about a negative variance estimate.
  fit_ml <- suppressWarnings(lavaan::sem(mod2, d2, cluster = "cluster"))
  int <- get_inlavaan_internal(fit2)
  chisq <- compute_chisq_dev(
    fit2,
    matrix(lavaan::coef(fit_ml), 1L),
    int$lavmodel,
    int$lavsamplestats,
    int$lavdata,
    reconstruct_lavoptions(fit2),
    NULL
  )
  expect_equal(
    chisq,
    unname(lavaan::fitMeasures(fit_ml, "chisq")),
    tolerance = 1e-5
  )
  b <- bfit_indices(fit2, baseline.model = FALSE)
  expect_equal(
    b$details$df + b$details$pD,
    lavaan::lav_partable_ndat(fit2@ParTable)
  )

  # Missing data at level 1: the h1 log-likelihood covers it too
  set.seed(3)
  d2$y1[sample(nrow(d2), 40)] <- NA
  fit2m <- asem(
    mod2,
    d2,
    cluster = "cluster",
    missing = "ml",
    silent = TRUE,
    nsamp = 30,
    vb_correction = FALSE,
    marginal_method = "gaussian"
  )
  fmm <- fitMeasures(fit2m)
  expect_true(all(is.finite(fmm[idx])))
})

## ----- Composites ------------------------------------------------------------

mod_comp <- "
  C <~ x1 + x2 + x3
  x4 ~ C
  x5 ~ C
  x4 ~~ x5
"

# With composites.cov = "fixed" the (co)variances of composite indicators are
# fixed at their sample values, so they are not sample moments the model has to
# fit
test_that("Each group's fixed composite moments are removed once", {
  skip_on_cran()
  fit_mg <- asem(
    mod_comp,
    dat,
    composites.cov = "fixed",
    group = "school",
    silent = TRUE,
    nsamp = 20,
    test = "none",
    vb_correction = FALSE,
    marginal_method = "gaussian"
  )
  # Per group 15 covariances and 5 means, less 6 fixed indicator moments
  expect_equal(count_sample_moments(fit_mg@ParTable), 28)
  b <- bfit_indices(fit_mg, baseline.model = FALSE, rescale = "MCMC")
  # Against 24 parameters, which lavaan's own count puts at df = -8
  expect_equal(b$details$df, 4)
  expect_true("BRMSEA" %in% names(b$indices))

  # One group is counted as lavaan counts it
  fit_one <- lavaan::sem(mod_comp, dat, do.fit = FALSE)
  expect_equal(count_sample_moments(fit_one@ParTable), 9)
  expect_equal(
    count_sample_moments(fit_one@ParTable),
    lavaan::lav_partable_ndat(fit_one@ParTable)
  )

  # An indicator covariance fixed by the user is tested, so it counts
  fit_fix <- lavaan::sem(
    paste(mod_comp, "\n x1 ~~ 0.3*x2"),
    dat,
    do.fit = FALSE
  )
  expect_equal(count_sample_moments(fit_fix@ParTable), 10)
})

test_that("The baseline is scaled by its own moment count", {
  p_used <- numeric(0)
  rescale_original <- rescale_chisq
  local_mocked_bindings(
    rescale_chisq = function(chisq_dev, pD, npar, p, N, Ngr, rescale) {
      p_used <<- c(p_used, p)
      rescale_original(chisq_dev, pD, npar, p, N, Ngr, rescale)
    }
  )
  fit_comp <- asem(
    mod_comp,
    dat,
    composites.cov = "fixed",
    silent = TRUE,
    nsamp = 20,
    test = "none",
    vb_correction = FALSE,
    marginal_method = "gaussian"
  )
  bfit_indices(fit_comp, rescale = "MCMC")
  # The composite model fixes six indicator moments, which its independence
  # baseline estimates
  expect_equal(p_used, c(9, 15))

  # Without composites the two counts agree
  p_used <- numeric(0)
  bfit_indices(fit_test, baseline.model = fit_null)
  expect_equal(p_used, c(21, 21))
})

test_that("BCFI follows lavaan when the baseline has no noncentrality", {
  expect_equal(compute_BCFI(c(1, 2, 0), c(4, 0, 0)), c(0.75, 0, 1))
  # A draw that could not be scored stays missing
  expect_equal(
    compute_BCFI(c(1, NA, 0, 1), c(4, 0, NA, 0)),
    c(0.75, NA, NA, 0)
  )
})

test_that("A draw that could not be scored is left out of the fit indices", {
  # The log-likelihood of a draw fails with -1e40, as inlav_model_loglik()
  # returns it
  fit_bad <- fit_test
  fit_bad@external$inlavaan_internal$DIC$loglik_samp[2] <- -1e40
  expect_warning(
    bfi <- bfit_indices(fit_bad, baseline.model = FALSE),
    "1 of 10 posterior draws of the model"
  )
  expect_true(is.na(bfi$details$chisq[2]))
  expect_true(all(vapply(bfi$indices, function(v) is.na(v[2]), NA)))
  bfi_ok <- bfit_indices(fit_test, baseline.model = FALSE)
  expect_equal(bfi$indices$BRMSEA[-2], bfi_ok$indices$BRMSEA[-2])
  expect_equal(
    summary(bfi)["BRMSEA", "Mean"],
    mean(bfi_ok$indices$BRMSEA[-2])
  )

  # A failed draw of the baseline leaves only the incremental indices of that
  # draw out
  rec <- independence_record(fit_test, 10L)
  rec$loglik_samp[3] <- -1e40
  expect_warning(
    bfi_b <- bfit_indices(fit_test, baseline.model = rec),
    "1 of 10 posterior draws of the baseline model"
  )
  expect_true(all(is.na(c(bfi_b$indices$BCFI[3], bfi_b$indices$BNFI[3]))))
  expect_false(is.na(bfi_b$indices$BRMSEA[3]))

  # fitMeasures() reports the means of the other draws
  expect_warning(fm <- fitMeasures(fit_bad), "could not be scored")
  expect_true(all(is.finite(fm[c("BRMSEA", "BCFI", "BTLI", "BNFI")])))
  expect_true(all(abs(fm[c("BRMSEA", "BCFI", "BTLI", "BNFI")]) < 10))
})

test_that("At df <= 0 the indices that are not defined are NA or left out", {
  skip_on_cran()
  fit_fast <- function(model, ...) {
    acfa(
      model,
      dat,
      silent = TRUE,
      nsamp = 20,
      test = "none",
      vb_correction = FALSE,
      marginal_method = "gaussian",
      ...
    )
  }
  # Just identified: p = npar = 6, so df = 0 with rescale = "MCMC". Before,
  # BTLI was -Inf in each draw.
  fit_ji <- fit_fast("visual =~ x1 + x2 + x3")
  expect_warning(
    bfi <- bfit_indices(fit_ji, rescale = "MCMC"),
    class = "inlavaan_bfit_df"
  )
  expect_identical(bfi$details$df, 0)
  expect_named(bfi$indices, c("BCFI", "BTLI", "BNFI"))
  expect_true(all(is.na(bfi$indices$BTLI)))
  expect_true(all(is.finite(bfi$indices$BCFI)))
  expect_true(all(is.finite(bfi$indices$BNFI)))
  expect_true(is.na(summary(bfi)["BTLI", "Mean"]))
  expect_warning(
    fm <- fitMeasures(fit_ji, rescale = "MCMC"),
    "BMc, and BTLI are not defined"
  )
  expect_true(is.na(fm[["BTLI"]]) && !is.nan(fm[["BTLI"]]))
  expect_true(is.finite(fm[["BCFI"]]))
  expect_false("BRMSEA" %in% names(fm))

  # The approximate equalities give npar = 19 and p = 18, so df = -1. Before,
  # BTLI was above 1 in each draw.
  fit_wig <- fit_fast(
    "visual =~ x1 + x2 + x3",
    group = "school",
    group.equal = c("loadings", "intercepts"),
    wiggle = c("loadings", "intercepts"),
    wiggle.sd = 0.5
  )
  expect_warning(
    bfi <- bfit_indices(fit_wig, rescale = "MCMC"),
    "BMc, BCFI, and BTLI are not defined"
  )
  expect_identical(bfi$details$df, -1)
  expect_true(all(is.na(bfi$indices$BCFI)))
  expect_true(all(is.na(bfi$indices$BTLI)))
  expect_true(all(is.finite(bfi$indices$BNFI)))

  # Without a baseline only the absolute indices are named
  expect_warning(
    bfi <- bfit_indices(fit_wig, rescale = "MCMC", baseline.model = FALSE),
    "BMc are not defined"
  )
  expect_length(bfi$indices, 0L)

  # At df > 0 nothing changes and nothing warns
  expect_no_warning(
    bfi <- bfit_indices(fit_test, baseline.model = fit_null),
    class = "inlavaan_bfit_df"
  )
  expect_true(all(is.finite(bfi$indices$BTLI)))
})

test_that("bfit_indices() with a baseline that kept no log-likelihoods", {
  fit_dic <- cheap_fit(hs40_mod, meanstructure = TRUE, test = "dic")
  base <- cheap_fit(
    "x1 ~~ x1\n x2 ~~ x2\n x3 ~~ x3\n x4 ~~ x4\n x5 ~~ x5\n x6 ~~ x6",
    meanstructure = TRUE
  )
  expect_s3_class(bfit_indices(fit_dic, baseline.model = base), "bfit_indices")
  expect_output(print(summary(bfit_indices(fit_dic))), "Posterior summary")
  # One draw puts pD outside (0, p), so pD falls back to the parameter count
  expect_s3_class(
    suppressWarnings(bfit_indices(fit_dic, nsamp = 1)),
    "bfit_indices"
  )
})
