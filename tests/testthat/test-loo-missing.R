# Extended LOO suite. Its stored LOO numbers are regression pins: INLAvaan's
# own output, stored so that a change in the Taylor LOO shows up, and not an
# independent check. It runs off CRAN, and test-loo-loso.R covers the core LOO
# on CRAN.
skip_on_cran()

# FIML LOO (single-level, missing data). Under FIML the fitted likelihood is
# the observed-data likelihood, so each unit is scored on the entries it
# actually has, l_i = log N(y_i,obs; mu[o_i], Sigma[o_i, o_i]); the Taylor
# machinery is unchanged save for pattern-aware casewise kernels.

HS_model <- "
  visual  =~ x1 + x2 + x3
  textual =~ x4 + x5 + x6
  speed   =~ x7 + x8 + x9
"

# A 70-row subsample (bigger than a plain complete-data fixture, since 12%
# MCAR holes across 6 columns still need to yield a genuine mix of complete,
# single-hole, and multi-hole rows plus several distinct FIML patterns).
# MCAR holes in x4-x9 (x1-x3 kept complete so every row has >= 3 observed
# entries); the seed is set immediately before the holes so the dataset is
# reproducible and the pinned reference values are stable
make_miss <- function() {
  set.seed(1)
  d <- lavaan::HolzingerSwineford1939[
    sample(nrow(lavaan::HolzingerSwineford1939), 70),
    paste0("x", 1:9)
  ]
  set.seed(20260613)
  for (v in paste0("x", 4:9)) {
    d[[v]][runif(nrow(d)) < 0.12] <- NA
  }
  d
}
dat <- make_miss()

# The regression pins below were taken under the per-correlation tanh map,
# and they check the Taylor LOO, not the map of the correlation blocks
fit <- acfa(
  HS_model,
  dat,
  meanstructure = TRUE,
  missing = "ml",
  silent = TRUE,
  nsamp = 3,
  test = "none",
  vb_correction = FALSE,
  marginal_method = "gaussian",
  control = list(cor_map = "tanh")
)
res <- loo(fit)

test_that("the test dataset has the expected missingness", {
  expect_equal(sum(is.na(dat)), 55L)
  expect_equal(sum(!complete.cases(dat)), 41L)
  X <- get_inlavaan_internal(fit)$lavdata@X[[1L]]
  expect_equal(nrow(X), 70L) # no rows dropped under FIML
  expect_true(anyNA(X)) # NAs retained, not listwise-deleted
  expect_length(INLAvaan:::fiml_patterns(X), 18L)
})

test_that("FIML LOSO matches reference values", {
  # Regression pins: INLAvaan's own output on this exact fit, stored so that
  # a change in the Taylor LOO shows up. They are not an independent check.
  # The likelihood they rest on is checked below against lavaan's FIML loglik
  # and finite differences. Refreshed 2026-09-25 after the saturated-means fast path was switched
  # off under FIML: the mode (l_star) is unchanged, the Laplace covariance
  # now carries the mean/covariance coupling of the FIML information
  expect_equal(res$type, "loso")
  expect_equal(res$flavour, "joint")
  expect_equal(res$n_units, 70L)
  expect_equal(res$elpd_1, -811.1753858767, tolerance = 1e-4)
  expect_equal(res$elpd_2, -830.3571670168, tolerance = 1e-4)
  expect_equal(res$se_1, 21.9053202468, tolerance = 1e-4)
  expect_equal(res$se_2, 22.6162191421, tolerance = 1e-4)
  expect_equal(res$p_loo_1, 28.4929008194, tolerance = 1e-2)
  # A unit here has no second-order lpd and contributes its first-order
  # difference to p_loo, while elpd_loo keeps its second order (see
  # test-loo-loso.R).
  expect_equal(res$n_ok, res$n_units)
  expect_lt(res$n_lpd_ok, res$n_units)
  expect_true(res$use_second)
  expect_equal(res$p_loo_2, 33.6053890188, tolerance = 1e-2)
  expect_equal(unname(res$estimates["p_loo", "Estimate"]), res$p_loo_2)

  # rows spanning complete (4), one hole (2), and three holes (11)
  pu <- res$per_unit[c(4L, 2L, 11L), ]
  expect_equal(pu$unit, c(4L, 2L, 11L))
  expect_equal(
    pu$l_star,
    c(-10.03278944439, -10.69608891448, -8.96709021099),
    tolerance = 1e-4
  )
  expect_equal(
    pu$log_cpo_1,
    c(-10.09818170338, -10.80627348547, -9.08766423461),
    tolerance = 1e-4
  )
  expect_equal(
    pu$log_cpo_2,
    c(-10.24256502006, -10.96362783092, -9.20641924141),
    tolerance = 1e-4
  )
  expect_equal(
    pu$det_term,
    c(-0.14308926042, -0.15101483407, -0.10910637406),
    tolerance = 1e-3
  )
})

test_that("casewise observed-data logliks sum to the fitted FIML loglik", {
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

test_that("pattern-scattered scores match finite differences on missing rows", {
  # Analytic-vs-finite-difference agreement is sensitive to BLAS/compiler
  # differences across CRAN check flavours -- too fragile to assert there.
  skip_on_cran()
  int <- get_inlavaan_internal(fit)
  dv <- INLAvaan:::loso_data_view(
    int$lavmodel,
    int$lavdata,
    x_idx = int$lavsamplestats@x.idx
  )
  uv <- INLAvaan:::loso_resolve_units(int$lavdata, NULL)
  X <- int$lavdata@X[[1L]]
  miss_count <- rowSums(is.na(X))
  # complete, one-hole, and a maximally sparse row
  i_chk <- c(
    which(miss_count == 0L)[1L],
    which(miss_count == 1L)[1L],
    which(miss_count == max(miss_count))[1L]
  )
  s_an <- INLAvaan:::loso_scores_units(
    int$theta_star,
    uv,
    dv,
    int$lavmodel,
    int$partable
  )[i_chk, ]
  h <- 1e-6
  g_num <- vapply(
    seq_along(int$theta_star),
    function(k) {
      tp <- tm <- int$theta_star
      tp[k] <- tp[k] + h
      tm[k] <- tm[k] - h
      cp <- INLAvaan:::loo_grad_cache(tp, int$lavmodel, int$partable)
      cm <- INLAvaan:::loo_grad_cache(tm, int$lavmodel, int$partable)
      (INLAvaan:::loso_loglik_units(uv, dv, cp$mom)[i_chk] -
        INLAvaan:::loso_loglik_units(uv, dv, cm$mom)[i_chk]) /
        (2 * h)
    },
    numeric(length(i_chk))
  )
  expect_equal(max(abs(s_an - g_num)), 0, tolerance = 1e-6)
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
  expect_equal(
    res$per_unit$lpd_1 + res$per_unit$log_cpo_1,
    2 * res$per_unit$l_star
  )
  expect_equal(
    unname(res$estimates["elpd_loo", "Estimate"]),
    res$elpd_2
  )

  # unit subsetting addresses case numbers and agrees with the full run
  res10 <- loo(fit, units = 1:10)
  expect_equal(nrow(res10$per_unit), 10L)
  expect_equal(
    res10$per_unit$log_cpo_2,
    res$per_unit$log_cpo_2[1:10],
    tolerance = 1e-8
  )
})

test_that("waic() runs on a FIML fit and agrees loosely with loo()", {
  w <- suppressWarnings(waic(fit))
  expect_s3_class(w, "inlavaan_waic")
  expect_equal(w$n_units, 70L)
  expect_equal(w$type, "loso")
  expect_equal(w$flavour, "joint")
  expect_true(all(is.finite(w$per_unit$lpd)))
  # WAIC and LOO score the same expansion: exact agreement at first order,
  # loose at second (where they differ by the penalty gap)
  if (isTRUE(w$use_second)) {
    expect_equal(
      unname(w$estimates["elpd_waic", "Estimate"]),
      res$elpd_2,
      tolerance = 0.01
    )
  } else {
    expect_equal(
      unname(w$estimates["elpd_waic", "Estimate"]),
      res$elpd_1,
      tolerance = 1e-10
    )
  }
})

# Two-level FIML (per-cluster LOCO and the per-row override) is covered in
# test-loo-missing-2l.R.

test_that("a fully missing row is left out of the scored units", {
  # lavaan keeps the empty row in the data but ignores it in the fit
  fit_empty <- suppressWarnings(acfa(
    HS_model,
    rbind(dat, NA),
    meanstructure = TRUE,
    missing = "ml",
    silent = TRUE,
    nsamp = 3,
    test = "none",
    vb_correction = FALSE,
    marginal_method = "gaussian",
    control = list(cor_map = "tanh")
  ))
  expect_message(res_empty <- loo(fit_empty), "Not scoring 1 case")
  expect_equal(res_empty$per_unit$unit, 1:70)
  expect_equal(res_empty$per_unit$log_cpo_2, res$per_unit$log_cpo_2)
})

test_that("ml.x scores each row given the covariates it has", {
  d_x <- lavaan::PoliticalDemocracy[, c("y1", "y2", "y3", "y4", "x1", "x2")]
  set.seed(3)
  d_x$y1[sample(75, 8)] <- NA
  d_x$x1[sample(75, 6)] <- NA
  d_x[c(10, 20), c("x1", "x2")] <- NA # no observed covariate
  d_x[30, c("y1", "y2", "y3", "y4")] <- NA # covariates only
  fit_x <- suppressWarnings(asem(
    "dem =~ y1 + y2 + y3 + y4\n dem ~ x1 + x2",
    d_x,
    missing = "ml.x",
    silent = TRUE,
    nsamp = 3,
    test = "none",
    vb_correction = FALSE,
    marginal_method = "gaussian",
    control = list(cor_map = "tanh")
  ))
  expect_message(
    res_x <- loo(fit_x),
    "Not scoring 1 case with no observed outcome data"
  )
  expect_equal(res_x$flavour, "conditional")
  expect_equal(res_x$per_unit$unit, setdiff(1:75, 30L))
  expect_true(all(is.finite(res_x$per_unit$log_cpo_2)))

  # Each row's observed-data density less that of its observed covariates
  int <- get_inlavaan_internal(fit_x)
  mom <- INLAvaan:::loo_grad_cache(
    int$theta_star,
    int$lavmodel,
    int$partable
  )$mom[[1L]]
  X <- int$lavdata@X[[1L]]
  xi <- int$lavsamplestats@x.idx[[1L]]
  dens <- function(y, mu, S) {
    o <- which(!is.na(y))
    if (length(o) == 0L) {
      return(0)
    }
    INLAvaan:::mvn_loglik_rows(matrix(y[o], 1L), mu[o], S[o, o, drop = FALSE])
  }
  l_cond <- vapply(
    res_x$per_unit$unit,
    function(i) {
      dens(X[i, ], mom$mu, mom$Sigma) -
        dens(X[i, xi], mom$mu[xi], mom$Sigma[xi, xi])
    },
    numeric(1)
  )
  expect_equal(res_x$per_unit$l_star, l_cond, tolerance = 1e-10)
})
