HS_model <- "
  visual  =~ x1 + x2 + x3
  textual =~ x4 + x5 + x6
  speed   =~ x7 + x8 + x9
"

# Small deterministic subset of HolzingerSwineford1939 shared by every acfa()
# call in this file, in place of the full 301-row dataset
set.seed(1)
dat <- lavaan::HolzingerSwineford1939[
  sample(nrow(lavaan::HolzingerSwineford1939), 40),
]

# One unit of this fit has no second-order lpd, which the blocks on the
# substituted term need.
fit <- acfa(
  HS_model,
  dat,
  meanstructure = TRUE,
  silent = TRUE,
  nsamp = 3,
  test = "none",
  vb_correction = FALSE,
  marginal_method = "gaussian"
)
res <- loo(fit)
# Shared across two test_that() blocks that both need a copy of `fit` with
# LOO stored via add_loo() -- historically each block called add_loo(fit)
# separately, but the call is deterministic so it is computed once here.
# add_loo() also stores the WAIC (same Taylor pass); on this fixture unit 5
# has no second-order lpd, so waic_from_taylor() warns
fit_with_loo <- suppressWarnings(add_loo(fit))

test_that("a unit without a second-order lpd gives its first-order term", {
  expect_equal(res$type, "loso")
  expect_equal(res$n_units, 40L)
  # Every log CPO term exists here, but one unit has no second-order lpd, so
  # elpd_loo keeps its second order and that unit contributes its first-order
  # difference to p_loo. Unit 5 has k_min = -1.22 and the largest k_max is
  # 0.55, far from the thresholds of -1 and 1.
  expect_equal(res$n_ok, res$n_units)
  expect_lt(res$n_lpd_ok, res$n_units)
  expect_equal(res$n_lpd_ok, sum(res$per_unit$k_min > -1))
  expect_true(res$use_second)
  expect_equal(unname(res$estimates["elpd_loo", "Estimate"]), res$elpd_2)
  expect_equal(unname(res$estimates["p_loo", "Estimate"]), res$p_loo_2)
  # ... covering every unit, not only those with a second-order lpd
  pu_all <- res$per_unit
  has2 <- !is.na(pu_all$lpd_2)
  expect_equal(
    res$p_loo_2,
    sum((pu_all$lpd_2 - pu_all$log_cpo_2)[has2]) +
      sum((pu_all$lpd_1 - pu_all$log_cpo_1)[!has2])
  )
})

test_that("a substituted lpd unit is silent at the console", {
  # A missing lpd term is the ordinary state of an SEM fit, elpd_loo is
  # untouched, and the substituted first-order contribution is accurate to
  # within ~10% -- a smaller error than the second-order lpd's own bias on
  # the units that keep it, which is not announced either. Saying anything
  # here would misdirect and would drown the k_max >= 1 warning, which is the
  # rare and consequential one (test-loo-loco.R).
  expect_no_warning(loo(fit, cores = 1L))
  expect_no_message(loo(fit, cores = 1L))
  expect_no_warning(fitMeasures(fit_with_loo, "p_loo"))
  expect_no_message(fitMeasures(fit_with_loo, "p_loo"))
  # It is recorded where someone looking for it will find it
  expect_lt(res$n_lpd_ok, res$n_units)
  expect_output(print(res), "first-order contributions")
})

test_that("loo object structure and internal identities", {
  expect_s3_class(res, "inlavaan_loo")
  expect_named(
    res$per_unit,
    c(
      "unit",
      "nobs",
      "l_star",
      "score_norm",
      "lpd_1",
      "lpd_2",
      "log_cpo_1",
      "log_cpo_2",
      "det_term",
      "k_max",
      "k_min",
      "k_sum",
      "k_ssq",
      "ok"
    )
  )
  expect_true(all(res$per_unit$ok))
  expect_true(all(res$per_unit$nobs == 1L))

  # First-order CPO and LPD are symmetric about l_star by construction
  expect_equal(
    res$per_unit$lpd_1 + res$per_unit$log_cpo_1,
    2 * res$per_unit$l_star
  )
  expect_equal(
    unname(res$estimates["elpd_loo", "Estimate"]),
    res$elpd_2
  )
  expect_equal(
    unname(res$estimates["looic", "Estimate"]),
    -2 * res$elpd_2
  )
  expect_equal(
    unname(res$estimates["looic", "SE"]),
    2 * res$se_2
  )

  # The totals are sums over the units, and each standard error is that of a
  # sum.
  pu <- res$per_unit
  expect_equal(res$elpd_1, sum(pu$log_cpo_1))
  expect_equal(res$elpd_2, sum(pu$log_cpo_2))
  expect_equal(res$p_loo_1, sum(pu$lpd_1 - pu$log_cpo_1))
  expect_equal(res$se_1, sqrt(nrow(pu) * stats::var(pu$log_cpo_1)))
  expect_equal(res$se_2, sqrt(nrow(pu) * stats::var(pu$log_cpo_2)))

  expect_output(print(res), "Leave-one-subject-out")
  expect_output(print(res), "elpd_loo")
})

test_that("sum of unit logliks equals the model loglik at the mode", {
  skip_lavaan_internals()
  int <- get_inlavaan_internal(fit)
  x <- INLAvaan:::pars_to_x(int$theta_star, int$partable)
  lm_x <- lavaan::lav_model_set_parameters(int$lavmodel, x)
  opts <- fit@Options
  opts$estimator <- "ML"
  ll <- lavaan:::lav_model_loglik(
    lavdata = int$lavdata,
    lavsamplestats = int$lavsamplestats,
    lavimplied = lavaan::lav_model_implied(lm_x),
    lavmodel = lm_x,
    lavoptions = opts
  )$loglik
  expect_equal(sum(res$per_unit$l_star), ll, tolerance = 1e-6)
})

test_that("first-order only and unit subsetting", {
  res1 <- loo(fit, second_order = FALSE)
  expect_true(all(is.na(res1$per_unit$log_cpo_2)))
  expect_equal(res1$elpd_1, res$elpd_1)
  expect_equal(
    unname(res1$estimates["elpd_loo", "Estimate"]),
    res1$elpd_1
  )

  res25 <- loo(fit, units = 1:25)
  expect_equal(nrow(res25$per_unit), 25L)
  expect_equal(
    res25$per_unit$log_cpo_2,
    res$per_unit$log_cpo_2[1:25],
    tolerance = 1e-8
  )

  expect_error(loo(fit, units = c(1L, 1L)), "distinct")
  expect_error(loo(fit, units = 0L), "distinct")
})

test_that("theta/Omega override scores arbitrary summaries", {
  int <- get_inlavaan_internal(fit)
  res_same <- loo(fit, theta = int$theta_star, Omega = int$Omega)
  expect_true(res_same$theta_overridden)
  expect_equal(res_same$elpd_2, res$elpd_2)

  res_pert <- loo(fit, theta = int$theta_star * 1.01)
  expect_false(isTRUE(all.equal(res_pert$elpd_2, res$elpd_2)))

  # Conditioning a parameter to zero gives a singular Omega; the active
  # block restriction handles it
  p <- 1L
  theta_c <- int$theta_star -
    int$Omega[, p] * (int$theta_star[p] / int$Omega[p, p])
  Omega_c <- int$Omega -
    tcrossprod(int$Omega[, p]) / int$Omega[p, p]
  res_cond <- loo(fit, theta = theta_c, Omega = Omega_c, units = 1:10)
  expect_true(all(is.finite(res_cond$per_unit$log_cpo_1)))

  expect_error(loo(fit, theta = 1:3), "length")
  expect_error(loo(fit, Omega = diag(3)), "covariance")
})

test_that("deprecated Sigma argument is honoured with a warning", {
  local_deprecation_warnings()
  int <- get_inlavaan_internal(fit)
  w <- expect_warning(
    res_dep <- loo(fit, Sigma = int$Omega, units = 1:10),
    class = "inlavaan_deprecated_sigma"
  )
  expect_s3_class(w, "inlavaan_deprecated")
  res_new <- loo(fit, Omega = int$Omega, units = 1:10)
  expect_equal(res_dep$estimates, res_new$estimates)

  expect_error(
    loo(fit, Omega = int$Omega, Sigma = int$Omega),
    "deprecated former name"
  )
})

test_that("type override and parallel agree with serial", {
  expect_error(loo(fit, type = "loco"), "two-level")

  res_ser <- loo(fit, units = 1:10)
  res_par <- loo(fit, units = 1:10, cores = 2L)
  # Parallel (fork-based mclapply) and serial paths are algorithmically
  # identical but not bit-reproducible: floating-point reduction order in the
  # per-unit inner numerics can differ, so agreement is checked to numerical
  # tolerance rather than exact equality (any real divergence is O(1)).
  expect_equal(
    res_par$per_unit$log_cpo_2,
    res_ser$per_unit$log_cpo_2,
    tolerance = 1e-3
  )
})

test_that("equality constraints (ceq.simple) are handled", {
  skip_lavaan_internals()
  hs_eq <- "
    visual  =~ x1 + a*x2 + a*x3
    textual =~ x4 + x5 + x6
    speed   =~ x7 + x8 + x9
  "
  fit_eq <- acfa(
    hs_eq,
    dat,
    meanstructure = TRUE,
    silent = TRUE,
    nsamp = 3,
    test = "none",
    vb_correction = FALSE,
    marginal_method = "gaussian"
  )
  int <- get_inlavaan_internal(fit_eq)
  expect_true(int$lavmodel@ceq.simple.only)

  res_eq <- loo(fit_eq)
  expect_true(all(res_eq$per_unit$ok))

  # Total loglik consistency in the packed parameter space
  theta_unp <- as.numeric(int$lavmodel@ceq.simple.K %*% int$theta_star)
  x <- INLAvaan:::pars_to_x(theta_unp, int$partable)
  lm_x <- lavaan::lav_model_set_parameters(int$lavmodel, x)
  opts <- fit_eq@Options
  opts$estimator <- "ML"
  ll <- lavaan:::lav_model_loglik(
    lavdata = int$lavdata,
    lavsamplestats = int$lavsamplestats,
    lavimplied = lavaan::lav_model_implied(lm_x),
    lavmodel = lm_x,
    lavoptions = opts
  )$loglik
  expect_equal(sum(res_eq$per_unit$l_star), ll, tolerance = 1e-6)

  # Analytic unit score matches a numerical derivative in packed theta space
  Y1 <- int$lavdata@X[[1L]][1L, , drop = FALSE]
  s1 <- as.numeric(INLAvaan:::loso_scores_theta(
    int$theta_star,
    Y1,
    int$lavmodel,
    int$partable
  ))
  h <- 1e-6
  g_num <- vapply(
    seq_along(int$theta_star),
    function(k) {
      tp <- tm <- int$theta_star
      tp[k] <- tp[k] + h
      tm[k] <- tm[k] - h
      cp <- INLAvaan:::loo_grad_cache(tp, int$lavmodel, int$partable)
      cm <- INLAvaan:::loo_grad_cache(tm, int$lavmodel, int$partable)
      (INLAvaan:::loso_loglik_all(Y1, cp$mom[[1L]]) -
        INLAvaan:::loso_loglik_all(Y1, cm$mom[[1L]])) /
        (2 * h)
    },
    numeric(1)
  )
  expect_equal(s1, g_num, tolerance = 1e-5)
})

test_that("fit-time LOO via test = 'loo' and add_loo()", {
  # unit 5 has no second-order lpd, so the fit-time WAIC (test = "loo" now
  # stores both, see the bug fix below) warns and falls back to first order
  fit_loo <- suppressWarnings(acfa(
    HS_model,
    dat,
    meanstructure = TRUE,
    silent = TRUE,
    nsamp = 3,
    test = "loo",
    vb_correction = FALSE,
    marginal_method = "gaussian"
  ))
  stored <- get_inlavaan_internal(fit_loo, "loo")
  expect_s3_class(stored, "inlavaan_loo")
  # A second fit, which goes through the optimiser again
  expect_equal(stored$elpd_2, res$elpd_2, tolerance = 1e-4)

  # loo() returns the stored result for default arguments only
  expect_identical(loo(fit_loo), stored)
  res_sub <- loo(fit_loo, units = 1:5)
  expect_equal(nrow(res_sub$per_unit), 5L)

  # bug fix: test = "loo" stores the WAIC too (both come from one Taylor
  # pass), and the `test` record reflects the request and the by-product
  rec_loo <- get_inlavaan_internal(fit_loo, "test")
  expect_equal(rec_loo$requested, "loo")
  expect_equal(rec_loo$computed, c("loo", "waic"))
  expect_s3_class(get_inlavaan_internal(fit_loo, "waic"), "inlavaan_waic")
  expect_identical(waic(fit_loo), get_inlavaan_internal(fit_loo, "waic"))
  expect_null(get_inlavaan_internal(fit_loo, "ppp"))
  expect_null(get_inlavaan_internal(fit_loo, "DIC"))
  fm_loo <- fitMeasures(fit_loo)
  expect_true("waic" %in% names(fm_loo))
  expect_false(any(c("ppp", "dic") %in% names(fm_loo)))

  # add_loo() returns an updated copy; the original fit is unchanged
  fit2 <- fit_with_loo
  expect_null(fit@external$inlavaan_internal$loo)
  expect_s3_class(get_inlavaan_internal(fit2, "loo"), "inlavaan_loo")
  expect_equal(get_inlavaan_internal(fit2, "loo")$elpd_2, res$elpd_2)
  expect_identical(loo(fit2), get_inlavaan_internal(fit2, "loo"))

  # In CI the fit-time LOO must match loo() to the last digits
  skip_on_cran()
  expect_equal(stored$elpd_2, res$elpd_2, tolerance = 1e-10)
})

test_that("fitMeasures reports LOO measures on request or when stored", {
  # Not stored: bare fitMeasures() excludes the LOO measures
  fm_all <- fitMeasures(fit)
  expect_false(any(
    c("elpd_loo", "se_loo", "p_loo", "looic") %in%
      names(fm_all)
  ))

  # On request by name: computed on demand, agreeing with loo()
  fm <- fitMeasures(fit, c("elpd_loo", "se_loo", "p_loo", "looic"))
  expect_equal(unname(fm["elpd_loo"]), res$elpd_2, tolerance = 1e-10)
  expect_equal(unname(fm["looic"]), -2 * res$elpd_2, tolerance = 1e-10)
  expect_equal(unname(fm["se_loo"]), 2 * res$se_2, tolerance = 1e-10)
  expect_equal(
    unname(fm["p_loo"]),
    unname(res$estimates["p_loo", "Estimate"]),
    tolerance = 1e-10
  )

  # Stored: included in "all" for free
  fit2 <- fit_with_loo
  fm2 <- fitMeasures(fit2)
  expect_true(all(c("elpd_loo", "se_loo", "p_loo", "looic") %in% names(fm2)))
  expect_equal(unname(fm2["elpd_loo"]), res$elpd_2, tolerance = 1e-10)
})

test_that("waic() sanity and structure", {
  # This fit has one unit whose second-order lpd does not exist (k_min <=
  # -1), which is the WAIC's only existence condition, so the whole result
  # falls to first order and warns
  expect_warning(w <- waic(fit), class = "inlavaan_waic_first_order")
  expect_s3_class(w, "inlavaan_waic")
  expect_equal(w$n_units, 40L)
  expect_equal(w$type, "loso")
  expect_false(w$use_second)
  expect_lt(w$n_lpd_ok, w$n_units)
  expect_true(all(is.finite(w$per_unit$lpd)))
  expect_true(all(w$per_unit$p_waic > 0))
  expect_output(print(w), "first-order")

  # the fallback is exact, not merely lower-order: first-order WAIC IS the
  # first-order LOO score (lpd_1 - p_waic_1 = log_cpo_1 pointwise)
  expect_equal(
    unname(w$estimates["elpd_waic", "Estimate"]),
    res$elpd_1,
    tolerance = 1e-10
  )
  expect_equal(
    w$per_unit$elpd_waic,
    res$per_unit$log_cpo_1,
    tolerance = 1e-10
  )
  expect_equal(
    unname(w$estimates["waic", "Estimate"]),
    -2 * unname(w$estimates["elpd_waic", "Estimate"])
  )

  # requesting first order explicitly gives the same number, without a
  # warning: nothing had to be abandoned
  w1 <- waic(fit, second_order = FALSE)
  expect_equal(w1$estimates, w$estimates, tolerance = 1e-12)

  # deterministic: a recomputation reproduces the estimates, up to the
  # rounding of a BLAS that is not reproducible from call to call
  w_again <- suppressWarnings(waic(fit))
  expect_equal(w$estimates, w_again$estimates, tolerance = 1e-8)

  # the deprecated draws argument is ignored, with a warning
  msgs <- testthat::capture_warnings(waic(fit, nsamp = 100))
  expect_true(any(grepl("nsamp", msgs)))

  # no p_waic threshold is applied any more: a large pointwise p_waic is
  # not itself a reason to warn
  expect_true(max(w$per_unit$p_waic) > 0.4)

  # fitMeasures computes WAIC on request by name only
  expect_false("waic" %in% names(fitMeasures(fit)))
  fm <- suppressWarnings(fitMeasures(fit, c("waic", "p_waic", "se_waic")))
  expect_true(all(c("waic", "p_waic", "se_waic") %in% names(fm)))
})

test_that("single-level FIML is supported (see test-loo-missing.R)", {
  d_miss <- dat
  d_miss[1, "x1"] <- NA
  fit_miss <- acfa(
    HS_model,
    d_miss,
    meanstructure = TRUE,
    missing = "ml",
    silent = TRUE,
    nsamp = 3,
    test = "none",
    vb_correction = FALSE,
    marginal_method = "gaussian"
  )
  res_miss <- loo(fit_miss)
  expect_s3_class(res_miss, "inlavaan_loo")
  expect_equal(res_miss$flavour, "joint")
})

test_that("test = 'full' stores PPP, DIC, LOO and WAIC", {
  # the stored WAIC falls to first order here (unit 5 has no second-order
  # lpd), which warns at fit time
  fit_std <- suppressWarnings(acfa(
    HS_model,
    dat,
    meanstructure = TRUE,
    silent = TRUE,
    nsamp = 100,
    test = "full",
    vb_correction = FALSE,
    marginal_method = "gaussian"
  ))
  int <- get_inlavaan_internal(fit_std)

  expect_equal(int$test$requested, c("ppp", "dic", "loo", "waic"))
  expect_equal(int$test$computed, c("ppp", "dic", "loo", "waic"))
  expect_equal(int$test$skipped, character(0))

  expect_s3_class(int$loo, "inlavaan_loo")
  expect_equal(int$loo$n_units, 40L)
  # A second fit, which goes through the optimiser again
  expect_equal(int$loo$elpd_2, res$elpd_2, tolerance = 1e-4)
  expect_identical(loo(fit_std), int$loo)

  expect_s3_class(int$waic, "inlavaan_waic")
  expect_identical(waic(fit_std), int$waic)
  # the stored WAIC is the fit-time LOO aggregated on the lpd side, at
  # whichever order every unit's lpd term supports
  pu <- int$loo$per_unit
  quad <- 2 * (pu$lpd_1 - pu$l_star)
  expected <- if (isTRUE(int$waic$use_second)) {
    sum(pu$lpd_2 - quad - 0.5 * pu$k_ssq)
  } else {
    sum(pu$lpd_1 - quad)
  }
  expect_equal(
    unname(int$waic$estimates["elpd_waic", "Estimate"]),
    expected,
    tolerance = 1e-10
  )
  # non-default arguments still trigger a fresh computation
  w2 <- suppressWarnings(waic(fit_std, units = 1:10))
  expect_equal(w2$n_units, 10L)

  # stored results appear in fitMeasures' "all" for free
  fm <- fitMeasures(fit_std)
  expect_true(all(
    c("elpd_loo", "looic", "waic", "p_waic", "se_waic") %in% names(fm)
  ))
  expect_true(all(c("ppp", "dic", "p_dic") %in% names(fm)))
  expect_named(timing(fit_std, what = c("loo", "waic")), c("loo", "waic"))

  # In CI the fit-time LOO must match loo() to the last digits
  skip_on_cran()
  expect_equal(int$loo$elpd_2, res$elpd_2, tolerance = 1e-10)
})

test_that("the default test = 'standard' stores neither LOO nor WAIC", {
  fit_def <- acfa(
    HS_model,
    dat,
    meanstructure = TRUE,
    silent = TRUE,
    nsamp = 3,
    vb_correction = FALSE,
    marginal_method = "gaussian"
  )
  int <- get_inlavaan_internal(fit_def)
  expect_equal(int$test$computed, c("ppp", "dic"))
  expect_null(int$loo)
  expect_null(int$waic)
  fm <- fitMeasures(fit_def)
  expect_false(any(c("elpd_loo", "waic") %in% names(fm)))
  expect_error(timing(fit_def, what = "loo"), "not computed", fixed = TRUE)
  # loo()/waic() still compute on demand
  expect_s3_class(loo(fit_def), "inlavaan_loo")
})

test_that("the fit-time budget gate aborts with its own condition class", {
  int <- get_inlavaan_internal(fit)
  expect_error(
    INLAvaan:::inlav_loo(int, max_seconds = 1e-9),
    class = "inlavaan_loo_budget"
  )
})

test_that("test = 'waic' alone also stores both, regardless of nsamp", {
  fit_s3 <- suppressWarnings(acfa(
    HS_model,
    dat,
    meanstructure = TRUE,
    silent = TRUE,
    nsamp = 3,
    test = "waic",
    vb_correction = FALSE,
    marginal_method = "gaussian"
  ))
  int <- get_inlavaan_internal(fit_s3)
  # derived from the same Taylor pass, so no draws-based nsamp gate remains
  expect_equal(int$test$requested, "waic")
  expect_equal(int$test$computed, c("loo", "waic"))
  expect_s3_class(int$loo, "inlavaan_loo")
  expect_s3_class(int$waic, "inlavaan_waic")
})

test_that("the per-unit table holds the engine's Taylor terms", {
  # The inputs of taylor_terms(), caught on their way in
  seen <- NULL
  engine_terms <- taylor_terms
  local_mocked_bindings(
    taylor_terms = function(l, s, H = NULL, Omega, ...) {
      seen <<- list(l = l, s = s, H = H, Omega = Omega)
      engine_terms(l, s, H = H, Omega = Omega, ...)
    }
  )
  res5 <- loo(fit, units = 1:5)
  # They are the log-likelihoods and scores of the units at the posterior mean,
  # and the covariance of the fit.
  int <- get_inlavaan_internal(fit)
  scores_at <- function(theta) {
    unname(loso_scores_theta(theta, Y5, int$lavmodel, int$partable))
  }
  Y5 <- int$lavdata@X[[1L]][1:5, , drop = FALSE]
  mom <- loo_grad_cache(int$theta_star, int$lavmodel, int$partable)$mom[[1L]]
  expect_equal(as.numeric(seen$l), as.numeric(loso_loglik_all(Y5, mom)))
  expect_equal(unname(seen$s), scores_at(int$theta_star))
  expect_equal(unname(seen$Omega), unname(int$Omega))

  expect_named(
    res5$per_unit,
    c(
      "unit",
      "nobs",
      "l_star",
      "score_norm",
      "lpd_1",
      "lpd_2",
      "log_cpo_1",
      "log_cpo_2",
      "det_term",
      "k_max",
      "k_min",
      "k_sum",
      "k_ssq",
      "ok"
    )
  )
  expect_identical(res5$per_unit$ok, !is.na(res5$per_unit$log_cpo_2))
  # The determinant term and the second-order log CPO by their direct formulas,
  # log |I + Omega H_u| / 2 and l_u - s_u' (Omega^-1 + H_u)^-1 s_u / 2 + it. The
  # second-order lpd has the same formula with the signs of the score term, of
  # the determinant term and of H_u changed, and it exists while k_min is above
  # -1.
  m <- ncol(seen$Omega)
  for (u in 1:5) {
    H_u <- seen$H[,, u]
    det_u <- 0.5 * determinant(diag(m) + seen$Omega %*% H_u)$modulus[[1]]
    expect_equal(res5$per_unit$det_term[u], det_u, tolerance = 1e-10)
    s <- seen$s[u, ]
    cpo_u <- seen$l[u] -
      0.5 * sum(s * solve(solve(seen$Omega) + H_u, s)) +
      det_u
    expect_equal(res5$per_unit$log_cpo_2[u], cpo_u, tolerance = 1e-10)
    if (res5$per_unit$k_min[u] > -1) {
      lpd_u <- seen$l[u] +
        0.5 * sum(s * solve(solve(seen$Omega) - H_u, s)) -
        0.5 * determinant(diag(m) - seen$Omega %*% H_u)$modulus[[1]]
      expect_equal(res5$per_unit$lpd_2[u], lpd_u, tolerance = 1e-8)
    } else {
      expect_true(is.na(res5$per_unit$lpd_2[u]))
    }
  }

  # Each Hessian is the derivative of the unit's score
  skip_on_cran()
  h <- 1e-5
  for (k in seq_len(m)) {
    step <- replace(numeric(m), k, h)
    H_num <- (scores_at(int$theta_star + step) -
      scores_at(int$theta_star - step)) /
      (2 * h)
    expect_lt(max(abs(t(seen$H[, k, ]) - H_num)), 1e-5)
  }
})

test_that("loo(), waic(), and add_loo() follow future::plan() and cores override", {
  skip_if_not_installed("future")
  skip_if_not_installed("parallelly")

  expect_null(resolve_loo_cores(NULL))
  expect_identical(resolve_loo_cores(2), 2L)
  expect_identical(resolve_loo_cores(1), 1L)
  expect_identical(resolve_loo_cores(0), 1L)

  withr::local_options(inlavaan.loo_hessian = "differences")
  ser_loo <- loo(fit, units = 1:6, cores = 1L)
  ser_waic <- suppressWarnings(waic(fit, units = 1:6, cores = 1L))

  seen_groups <- NULL
  fail_first <- FALSE
  local_mocked_bindings(
    par_workers = function() 2L,
    par_has_future = function() TRUE,
    par_run = function(groups, job, data, setup, on_item) {
      seen_groups <<- groups
      lapply(seq_along(groups), function(k) {
        if (fail_first && k == 1L) {
          return(NULL)
        }
        job(groups[[k]], data)
      })
    }
  )

  # cores = NULL follows the active parallel plan for loo(), waic(), add_loo()
  seen_groups <- NULL
  par_loo <- suppressMessages(loo(fit, units = 1:6, verbose = TRUE))
  expect_length(seen_groups, 2L)
  expect_equal(
    par_loo$per_unit$log_cpo_2,
    ser_loo$per_unit$log_cpo_2,
    tolerance = 1e-4
  )

  seen_groups <- NULL
  par_waic <- suppressWarnings(waic(fit, units = 1:6))
  expect_length(seen_groups, 2L)
  expect_equal(par_waic$estimates, ser_waic$estimates, tolerance = 1e-4)

  seen_groups <- NULL
  fit_fresh <- acfa(
    HS_model,
    dat,
    meanstructure = TRUE,
    silent = TRUE,
    nsamp = 3,
    test = "none",
    vb_correction = FALSE,
    marginal_method = "gaussian",
    control = list(cor_map = "tanh")
  )
  fit_fresh <- suppressWarnings(add_loo(fit_fresh))
  expect_length(seen_groups, 2L)
  expect_s3_class(fit_fresh@external$inlavaan_internal$loo, "inlavaan_loo")

  # Partial worker failure falls back cleanly to serial evaluation
  seen_groups <- NULL
  fail_first <- TRUE
  fb_loo <- loo(fit, units = 1:6)
  fail_first <- FALSE
  expect_length(seen_groups, 2L)
  expect_equal(
    fb_loo$per_unit$log_cpo_2,
    ser_loo$per_unit$log_cpo_2,
    tolerance = 1e-4
  )

  # cores = 1 overrides the parallel plan
  seen_groups <- NULL
  ov1_loo <- loo(fit, units = 1:6, cores = 1L)
  expect_null(seen_groups)
  expect_equal(
    ov1_loo$per_unit$log_cpo_2,
    ser_loo$per_unit$log_cpo_2,
    tolerance = 1e-4
  )

  # Missing future falls back to serial with an informational message
  local_mocked_bindings(par_has_future = function() FALSE)
  seen_groups <- NULL
  expect_message(
    miss_loo <- loo(fit, units = 1:6, cores = 2L),
    "future"
  )
  expect_null(seen_groups)
  expect_equal(
    miss_loo$per_unit$log_cpo_2,
    ser_loo$per_unit$log_cpo_2,
    tolerance = 1e-4
  )
})

test_that("loo(), waic(), and add_loo() run on future multisession workers", {
  skip_on_cran()
  skip_if_not_installed("future")
  skip_if_not_installed("parallelly")
  skip_if(parallelly::availableCores() < 2L, "needs at least 2 cores")
  installed <- any(file.exists(file.path(
    .libPaths(),
    "INLAvaan",
    "Meta",
    "package.rds"
  )))
  skip_if_not(installed, "INLAvaan must be installed for PSOCK workers")

  withr::local_options(inlavaan.loo_hessian = "differences")
  old_plan <- future::plan()
  withr::defer(future::plan(old_plan))

  n_fut <- 0L
  orig_par_future <- par_future
  local_mocked_bindings(
    par_future = function(...) {
      n_fut <<- n_fut + 1L
      orig_par_future(...)
    }
  )

  ser_loo <- loo(fit, units = 1:6, cores = 1L)
  ser_waic <- suppressWarnings(waic(fit, units = 1:6, cores = 1L))

  future::plan(future::multisession, workers = 2)
  n_fut <- 0L
  par_loo <- suppressMessages(loo(fit, units = 1:6, verbose = TRUE))
  expect_identical(n_fut, 2L)
  expect_equal(
    par_loo$per_unit$log_cpo_2,
    ser_loo$per_unit$log_cpo_2,
    tolerance = 1e-8
  )

  n_fut <- 0L
  par_waic <- suppressWarnings(waic(fit, units = 1:6))
  expect_identical(n_fut, 2L)
  expect_equal(par_waic$estimates, ser_waic$estimates, tolerance = 1e-8)

  n_fut <- 0L
  fit_fresh <- acfa(
    HS_model,
    dat,
    meanstructure = TRUE,
    silent = TRUE,
    nsamp = 3,
    test = "none",
    vb_correction = FALSE,
    marginal_method = "gaussian",
    control = list(cor_map = "tanh")
  )
  invisible(suppressWarnings(add_loo(fit_fresh)))
  expect_identical(n_fut, 2L)

  # cores = 1 stays serial and leaves the active plan unchanged
  n_fut <- 0L
  invisible(loo(fit, units = 1:6, cores = 1L))
  expect_identical(n_fut, 0L)
  expect_identical(future::nbrOfWorkers(), 2L)

  # cores = 2 overrides sequential temporarily and restores it on exit
  future::plan(future::sequential)
  n_fut <- 0L
  ov2_loo <- loo(fit, units = 1:6, cores = 2L)
  expect_identical(n_fut, 2L)
  expect_identical(future::nbrOfWorkers(), 1L)
  expect_equal(
    ov2_loo$per_unit$log_cpo_2,
    ser_loo$per_unit$log_cpo_2,
    tolerance = 1e-8
  )
})

test_that("the progress signals of another call do not stop a parallel LOO", {
  skip_if_not_installed("future")
  # Another LOO, of a larger model, reports its item 99 here
  local_mocked_bindings(
    par_workers = function() 2L,
    par_has_future = function() TRUE,
    par_run = function(groups, job, data, setup, on_item) {
      signalCondition(structure(
        class = c("inlavaan_loo_tick", "condition"),
        list(message = "", call = NULL, item = 99L)
      ))
      lapply(groups, job, data)
    }
  )
  expect_identical(
    run_parallel_or_serial(5L, function(j) j + 1L),
    as.list(2:6)
  )
})

test_that("a parallel LOO does not send the signals of the engine's scans", {
  # A fit after an interrupted LOO would take them for its own
  seen <- character()
  out <- withCallingHandlers(
    par_item_job(1:3, list(fun = identity, tick = TRUE)),
    condition = function(cond) seen <<- c(seen, class(cond)[1L])
  )
  expect_identical(out, as.list(1:3))
  expect_identical(seen, rep("inlavaan_loo_tick", 3L))
})
