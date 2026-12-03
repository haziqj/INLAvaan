# Extended LOO suite. Its stored LOO numbers are regression pins: INLAvaan's
# own output, stored so that a change in the Taylor LOO shows up, and not an
# independent check. It runs off CRAN, and test-loo-loso.R covers the core LOO
# on CRAN.
skip_on_cran()

# Conditional-flavour LOO for fixed.x fits: units are scored by the
# predictive density of their outcomes given their covariates, matching the
# (conditional) likelihood the model was fitted with.

HS_model_x <- "
  visual  =~ x1 + x2 + x3
  textual =~ x4 + x5 + x6
  speed   =~ x7 + x8 + x9
  visual ~ ageyr + grade
  textual ~ ageyr + grade
"
# The full HolzingerSwineford1939 has exactly one NA (in "grade"); na.omit it
# first, then subsample down to N = 90 (still comfortably satisfies the
# closed-form Student-t downdated-moments check below, which needs
# n - 1 - q > 0 with q = 2 covariates, and keeps every LOO unit's curvature
# well-behaved -- smaller subsamples occasionally push a left-out unit's
# downdated Hessian to non-positive-definite).
dat_x <- na.omit(
  lavaan::HolzingerSwineford1939[, c(paste0("x", 1:9), "ageyr", "grade")]
)
set.seed(123)
dat_x <- dat_x[sort(sample(nrow(dat_x), 90)), ]

fit_c <- asem(
  HS_model_x,
  dat_x,
  fixed.x = TRUE,
  meanstructure = TRUE,
  silent = TRUE,
  nsamp = 3,
  test = "none",
  vb_correction = FALSE,
  marginal_method = "gaussian"
)
res_c <- loo(fit_c)

# Shared with the "compare(loo = TRUE) enforces the flavour rules" test below
# (identical model/data/arguments, just fixed.x = FALSE)
fit_j <- asem(
  HS_model_x,
  dat_x,
  fixed.x = FALSE,
  meanstructure = TRUE,
  silent = TRUE,
  nsamp = 3,
  test = "none",
  vb_correction = FALSE,
  marginal_method = "gaussian"
)

# Total loglik of the fit at the INLAvaan mode (under fixed.x this is the
# conditional loglik)
ll_at_mode <- function(fit) {
  int <- get_inlavaan_internal(fit)
  K <- if (isTRUE(int$lavmodel@ceq.simple.only)) {
    int$lavmodel@ceq.simple.K
  } else {
    NULL
  }
  theta_unp <- if (is.null(K)) {
    int$theta_star
  } else {
    as.numeric(K %*% int$theta_star)
  }
  lm_x <- lavaan::lav_model_set_parameters(
    int$lavmodel,
    INLAvaan:::pars_to_x(theta_unp, int$partable)
  )
  opts <- fit@Options
  opts$estimator <- "ML"
  lavaan:::lav_model_loglik(
    lavdata = int$lavdata,
    lavsamplestats = int$lavsamplestats,
    lavimplied = lavaan::lav_model_implied(lm_x),
    lavmodel = lm_x,
    lavoptions = opts
  )$loglik
}

test_that("conditional LOSO on a fixed.x fit matches reference values", {
  # Regression pins: INLAvaan's own output on this exact fit, stored so that
  # a change in the Taylor LOO shows up. They are not an independent check.
  expect_equal(res_c$flavour, "conditional")
  expect_equal(res_c$type, "loso")
  expect_equal(res_c$n_units, 90L)
  expect_equal(res_c$elpd_1, -1134.0330682985, tolerance = 1e-4)
  # The intercepts of the items are centred (see R/centring.R), so every unit
  # has a second-order lpd.
  expect_equal(res_c$elpd_2, -1153.3662134892, tolerance = 1e-4)
  expect_equal(res_c$se_1, 21.0799322283, tolerance = 1e-3)
  expect_equal(res_c$se_2, 21.1169568221, tolerance = 1e-3)
  expect_equal(res_c$n_ok, res_c$n_units)
  expect_equal(res_c$n_lpd_ok, res_c$n_units)
  expect_true(res_c$use_second)
  expect_equal(res_c$p_loo_2, 36.0155390843, tolerance = 1e-2)
  expect_equal(unname(res_c$estimates["p_loo", "Estimate"]), res_c$p_loo_2)

  pu <- res_c$per_unit[c(1L, 45L, 90L), ]
  expect_equal(
    pu$l_star,
    c(-10.6710473345, -13.4890135349, -13.9737268755),
    tolerance = 1e-4
  )
  expect_equal(
    pu$log_cpo_2,
    c(-10.9517345328, -13.7916206350, -14.5441693255),
    tolerance = 1e-4
  )

  expect_output(print(res_c), "Leave-one-subject-out")
})

test_that("conditional unit logliks sum to the fitted likelihood", {
  expect_equal(sum(res_c$per_unit$l_star), ll_at_mode(fit_c), tolerance = 1e-6)
})

test_that("joint and conditional scales differ by the covariate predictive", {
  res_j <- loo(fit_j)
  expect_equal(res_j$flavour, "joint")

  # Closed form: the leave-one-out predictive of the saturated covariate
  # block is multivariate Student-t with downdated moments
  X <- as.matrix(dat_x[, c("ageyr", "grade")])
  n <- nrow(X)
  q <- ncol(X)
  lmvt <- function(x, mu, Lam, nu) {
    k <- length(x)
    ch <- chol(Lam)
    d2 <- sum(backsolve(ch, x - mu, transpose = TRUE)^2)
    lgamma((nu + k) / 2) -
      lgamma(nu / 2) -
      (k / 2) * log(nu * pi) -
      sum(log(diag(ch))) -
      ((nu + k) / 2) * log1p(d2 / nu)
  }
  xbar <- colMeans(X)
  A <- crossprod(sweep(X, 2L, xbar))
  lt <- vapply(
    seq_len(n),
    function(i) {
      m <- n - 1
      xb <- (n * xbar - X[i, ]) / m
      Am <- A - (n / m) * tcrossprod(X[i, ] - xbar)
      nu <- m - q
      lmvt(X[i, ], xb, Am * (m + 1) / (m * nu), nu)
    },
    numeric(1)
  )

  expect_equal(res_j$elpd_2 - res_c$elpd_2, sum(lt), tolerance = 2e-3)
})

twolevel_model_z <- "
  level: 1
    fw =~ y1 + y2 + y3
  level: 2
    fb =~ y1 + y2 + y3
    fb ~ w1 + w2
"
# Demo.twolevel's cluster sizes cycle 5, 10, 15, 20 every 4 cluster ids;
# keeping the first 24 cluster ids gives 300 rows across a representative mix
# of cluster sizes while running in a fraction of the time of the full 200
# clusters / 2500 rows.
d24 <- lavaan::Demo.twolevel[lavaan::Demo.twolevel$cluster %in% 1:24, ]

fit_2c <- asem(
  twolevel_model_z,
  d24,
  cluster = "cluster",
  fixed.x = TRUE,
  meanstructure = TRUE,
  silent = TRUE,
  nsamp = 3,
  test = "none",
  vb_correction = FALSE,
  marginal_method = "gaussian"
)

test_that("conditional LOCO with cluster-level covariates matches reference values", {
  # Regression pins: INLAvaan's own output on this exact fit, stored so that
  # a change in the Taylor LOO shows up. They are not an independent check.
  res_2c <- loo(fit_2c)
  expect_equal(res_2c$flavour, "conditional")
  expect_equal(res_2c$type, "loco")
  expect_equal(res_2c$n_units, 24L)
  expect_equal(res_2c$elpd_1, -1503.5857553604, tolerance = 1e-4)
  expect_equal(res_2c$elpd_2, -1515.1500934774, tolerance = 1e-4)
  expect_equal(res_2c$se_1, 142.9954162751, tolerance = 1e-3)
  expect_equal(res_2c$se_2, 144.0573657962, tolerance = 1e-3)

  pu <- res_2c$per_unit[c(1L, 12L, 24L), ]
  expect_equal(
    pu$l_star,
    c(-23.3368311865, -100.8922738534, -101.0054761098),
    tolerance = 1e-4
  )
  expect_equal(
    pu$log_cpo_2,
    c(-23.4605212734, -102.1991697020, -101.5943866124),
    tolerance = 1e-4
  )

  # The subtracted covariate constant is pinned by the loglik identity
  expect_equal(
    sum(res_2c$per_unit$l_star),
    ll_at_mode(fit_2c),
    tolerance = 1e-6
  )

  # Row-deletion override runs on the conditional flavour (the covariate
  # constant cancels between the full and downdated cluster terms)
  expect_warning(
    res_row <- loo(fit_2c, type = "loso", units = 1:4),
    "leave-one-unit-out"
  )
  expect_equal(res_row$flavour, "conditional")
  expect_true(all(is.finite(res_row$per_unit$log_cpo_1)))
})

test_that("conditional LOCO with within-level covariates matches reference values", {
  # Regression pins: INLAvaan's own output on this exact fit, stored so that
  # a change in the Taylor LOO shows up. They are not an independent check.
  twolevel_model_wx <- "
    level: 1
      fw =~ y1 + y2 + y3
      fw ~ x1 + x2 + x3
    level: 2
      fb =~ y1 + y2 + y3
      fb ~ w1 + w2
  "
  fit_wx <- asem(
    twolevel_model_wx,
    d24,
    cluster = "cluster",
    fixed.x = TRUE,
    meanstructure = TRUE,
    silent = TRUE,
    nsamp = 3,
    test = "none",
    vb_correction = FALSE,
    marginal_method = "gaussian"
  )
  res_wx <- loo(fit_wx)
  expect_equal(res_wx$flavour, "conditional")
  expect_equal(res_wx$n_units, 24L)
  expect_equal(res_wx$elpd_1, -1455.6390218782, tolerance = 1e-4)
  expect_equal(res_wx$elpd_2, -1468.9588402195, tolerance = 1e-4)
  expect_equal(res_wx$se_1, 138.9590837453, tolerance = 1e-3)
  expect_equal(res_wx$se_2, 140.2301868846, tolerance = 1e-3)

  pu <- res_wx$per_unit[c(1L, 12L, 24L), ]
  expect_equal(
    pu$l_star,
    c(-22.5346219951, -101.6347742457, -100.0472924937),
    tolerance = 1e-4
  )
  expect_equal(
    pu$log_cpo_2,
    c(-22.7161458081, -103.2586591522, -100.9165757220),
    tolerance = 1e-4
  )

  # The general covariate constant is pinned by the loglik identity
  expect_equal(
    sum(res_wx$per_unit$l_star),
    ll_at_mode(fit_wx),
    tolerance = 1e-6
  )

  # Row-deletion override: the conditional row contribution equals the
  # conditional cluster loglik difference reconstructed from raw data
  expect_warning(
    res_row <- loo(fit_wx, type = "loso", units = c(2L, 50L)),
    "leave-one-unit-out"
  )
  expect_equal(res_row$flavour, "conditional")
  int <- get_inlavaan_internal(fit_wx)
  css <- INLAvaan:::loco_suff_stats(int$lavdata)
  X <- int$lavdata@X[[1L]]
  cache <- INLAvaan:::loo_grad_cache(
    int$theta_star,
    int$lavmodel,
    int$partable,
    two_level = TRUE
  )
  i <- 2L
  j <- css$cluster_idx[i]
  lcond <- function(cs) {
    INLAvaan:::loco_loglik_one(j, cs, cache$mom) -
      INLAvaan:::loo_fixedx_const_loco(int, cs, j, cache$mom)
  }
  rows <- setdiff(which(css$cluster_idx == j), i)
  Yj <- X[rows, , drop = FALSE]
  css_m <- css
  css_m$n_j[j] <- length(rows)
  css_m$S[[j]] <- crossprod(sweep(Yj, 2L, colMeans(Yj), "-"))
  css_m$ybar[j, ] <- colMeans(Yj)
  css_m$mean_d[[j]] <- colMeans(Yj)[css$zy_idx]
  expect_equal(
    res_row$per_unit$l_star[1L],
    lcond(css) - lcond(css_m),
    tolerance = 1e-8
  )

  # Within-only covariates (no cluster-level z) also run
  twolevel_model_w <- "
    level: 1
      fw =~ y1 + y2 + y3
      fw ~ x1 + x2
    level: 2
      fb =~ y1 + y2 + y3
  "
  fit_w <- asem(
    twolevel_model_w,
    d24,
    cluster = "cluster",
    fixed.x = TRUE,
    meanstructure = TRUE,
    silent = TRUE,
    nsamp = 3,
    test = "none",
    vb_correction = FALSE,
    marginal_method = "gaussian"
  )
  res_w <- loo(fit_w, units = 1:10)
  expect_equal(res_w$flavour, "conditional")
  expect_true(all(is.finite(res_w$per_unit$log_cpo_2)))
  expect_equal(
    sum(loo(fit_w)$per_unit$l_star),
    ll_at_mode(fit_w),
    tolerance = 1e-6
  )
})

test_that("conditional LOCO mixes both-level and within-only covariates", {
  # x1 is a covariate at both levels, x2 at the within level only and w1 at
  # the between level only. The subtracted covariate constant must be the
  # x-marginal of the implied joint: the stacked within covariates of a cluster
  # have mean 1 (x) mu_w + L mu_b and covariance I (x) Sigma_w + L Sigma_b L',
  # and w1 enters once through mu_b and Sigma_b.
  twolevel_model_mix <- "
    level: 1
      fw =~ y1 + y2 + y3
      fw ~ x1 + x2
    level: 2
      fb =~ y1 + y2 + y3
      fb ~ x1 + w1
  "
  d30 <- lavaan::Demo.twolevel[lavaan::Demo.twolevel$cluster <= 30, ]
  fit_mix <- asem(
    twolevel_model_mix,
    d30,
    cluster = "cluster",
    fixed.x = TRUE,
    silent = TRUE,
    nsamp = 3,
    test = "none",
    vb_correction = FALSE,
    marginal_method = "gaussian"
  )
  int <- get_inlavaan_internal(fit_mix)
  css <- INLAvaan:::loco_suff_stats(int$lavdata)
  mom <- INLAvaan:::loo_grad_cache(
    int$theta_star,
    int$lavmodel,
    int$partable,
    two_level = TRUE
  )$mom
  X <- int$lavdata@X[[1L]]
  ovn <- int$lavdata@ov.names[[1L]]
  l1 <- int$lavdata@ov.names.l[[1L]][[1L]]
  l2 <- int$lavdata@ov.names.l[[1L]][[2L]]
  v <- c("x1", "x2")
  v1 <- match(v, l1)
  # Selection matrices from the between-level variables to the covariates
  Lv <- outer(v, l2, "==") * 1
  Lz <- outer("w1", l2, "==") * 1
  ldmvn <- function(y, mu, S) {
    ch <- chol(S)
    d <- backsolve(ch, y - mu, transpose = TRUE)
    -0.5 * (length(y) * log(2 * pi) + 2 * sum(log(diag(ch))) + sum(d^2))
  }
  dense <- vapply(
    seq_along(css$n_j),
    function(j) {
      rows <- which(css$cluster_idx == j)
      n <- length(rows)
      L <- rbind(kronecker(matrix(1, n, 1), Lv), Lz)
      S <- L %*% mom$Sigma_b %*% t(L)
      iv <- seq_len(n * length(v))
      S[iv, iv] <- S[iv, iv] +
        kronecker(diag(n), mom$Sigma_w[v1, v1, drop = FALSE])
      mu <- c(rep(mom$mu_w[v1], n), 0) + as.vector(L %*% mom$mu_b)
      obs <- c(t(X[rows, match(v, ovn)]), X[rows[1L], match("w1", ovn)])
      ldmvn(obs, mu, S)
    },
    numeric(1)
  )
  expect_equal(
    INLAvaan:::loo_fixedx_const_loco(int, css, seq_along(css$n_j), mom),
    dense,
    tolerance = 1e-10
  )

  res_mix <- loo(fit_mix)
  expect_equal(res_mix$flavour, "conditional")
  expect_true(all(is.finite(res_mix$per_unit$log_cpo_2)))
})

test_that("waic scores fixed.x fits conditionally", {
  w <- suppressWarnings(waic(fit_c))
  expect_equal(w$flavour, "conditional")
  expect_true(all(is.finite(w$per_unit$lpd)))
})

test_that("compare(loo = TRUE) enforces the flavour rules", {
  # Conditional fits may condition on different covariate sets (covariate
  # selection); the outcome variables match, so the comparison is valid
  HS_model_x1 <- "
    visual  =~ x1 + x2 + x3
    textual =~ x4 + x5 + x6
    speed   =~ x7 + x8 + x9
    visual ~ ageyr
  "
  fit_c1 <- asem(
    HS_model_x1,
    dat_x,
    fixed.x = TRUE,
    meanstructure = TRUE,
    silent = TRUE,
    nsamp = 3,
    test = "none",
    vb_correction = FALSE,
    marginal_method = "gaussian"
  )
  cmp <- compare(fit_c, fit_c1, loo = TRUE)
  expect_true(all(
    c("ELPD", "SE", "elpd_diff", "se_diff") %in% names(cmp)
  ))
  expect_true(all(is.finite(cmp$se_diff)))

  # Mixing joint and conditional scores is refused
  expect_error(
    suppressWarnings(compare(fit_c, fit_j, loo = TRUE)),
    "mix joint and conditional"
  )
})

test_that("Conditional flavour works without a mean structure", {
  # Regression test: this combination (the default for SEM with exogenous
  # covariates) used to abort. The per-unit contribution is the difference
  # of two exchangeable case-deletion conditionals; the x-block term is a
  # theta-free constant evaluated at the frozen covariate moments.
  mod_x <- "
    visual  =~ x1 + x2 + x3
    visual  ~ grade
  "
  set.seed(123)
  dat_x <- lavaan::HolzingerSwineford1939[, c("x1", "x2", "x3", "grade")]
  dat_x <- dat_x[sort(sample(nrow(dat_x), 90)), ]
  fit <- asem(mod_x, dat_x, silent = TRUE, test = "none", nsamp = 3)
  expect_false(fit@Model@meanstructure)
  res <- loo(fit)
  int <- get_inlavaan_internal(fit)
  Y <- int$lavdata@X[[1L]]
  n <- nrow(Y)
  cc <- n / (n - 1)
  ybar <- colMeans(Y)
  x_idx <- int$lavsamplestats@x.idx[[1L]]
  Sg <- loo_grad_cache(
    int$theta_star,
    int$lavmodel,
    int$partable
  )$mom[[1L]]$Sigma
  ldmvn <- function(y, mu, S) {
    ch <- chol(S)
    d <- backsolve(ch, y - mu, transpose = TRUE)
    -0.5 * (length(y) * log(2 * pi) + 2 * sum(log(diag(ch))) + sum(d^2))
  }
  ii <- c(1L, ceiling(n / 2), n)
  l_closed <- vapply(
    ii,
    function(i) {
      ybar_m <- (n * ybar - Y[i, ]) / (n - 1)
      ldmvn(Y[i, ], ybar_m, cc * Sg) -
        ldmvn(Y[i, x_idx], ybar_m[x_idx], cc * Sg[x_idx, x_idx, drop = FALSE])
    },
    numeric(1)
  )
  expect_equal(res$per_unit$l_star[ii], l_closed, tolerance = 1e-10)
})

test_that("a fixed.x fit with a far covariate keeps its second order", {
  # grade is far from zero. Without centred intercepts (see R/centring.R)
  # some units of this fit lose their second-order term, and elpd_loo falls
  # back to first order.
  set.seed(20260612)
  d <- lavaan::HolzingerSwineford1939[, c(paste0("x", 1:6), "grade")]
  d <- d[sample(nrow(d), 120L), ]
  set.seed(1)
  fit <- asem(
    "
    visual  =~ x1 + x2 + x3
    textual =~ x4 + x5 + x6
    visual ~ grade
    textual ~ grade
    ",
    d,
    fixed.x = TRUE,
    meanstructure = TRUE,
    silent = TRUE,
    nsamp = 3,
    test = "none",
    marginal_method = "gaussian"
  )
  expect_no_warning(res <- loo(fit))
  expect_equal(res$n_units, 120L)
  expect_equal(res$n_lpd_ok, res$n_units)
  expect_true(res$use_second)
  expect_lt(abs(res$elpd_2 - (-1025.44)), 0.5)
})
