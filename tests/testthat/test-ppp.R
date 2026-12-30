dat <- na.omit(lavaan::HolzingerSwineford1939)
mod <- "
  visual  =~ x1 + x2 + x3
  textual =~ x4 + x5 + x6
  visual + textual ~ ageyr + grade
"

test_that("The joint moments are rebuilt from conditional.x moments", {
  skip_lavaan_internals()
  fit_cx <- lavaan::sem(mod, dat, conditional.x = TRUE)
  fit_jx <- lavaan::sem(mod, dat, meanstructure = TRUE)
  mom <- implied_joint_moments(
    lavaan::lav_model_implied(fit_cx@Model),
    1L,
    fit_cx@SampleStats@x.idx[[1L]]
  )
  implied_jx <- lavaan::lav_model_implied(fit_jx@Model)
  expect_equal(
    mom$cov,
    implied_jx$cov[[1L]],
    tolerance = 1e-4,
    ignore_attr = TRUE
  )
  expect_equal(
    mom$mean,
    as.numeric(implied_jx$mean[[1L]]),
    tolerance = 1e-4
  )
})

test_that("PPP agrees with and without conditional.x", {
  skip_on_cran()
  ppp <- vapply(
    c(FALSE, TRUE),
    function(cx) {
      set.seed(1)
      # Silence fit diagnostics on the intercepts, which do not bear on the PPP
      fit <- suppressWarnings(asem(
        mod,
        dat,
        conditional.x = cx,
        nsamp = 500,
        test = "ppp",
        silent = TRUE
      ))
      get_inlavaan_internal(fit, "ppp")
    },
    numeric(1)
  )
  expect_true(all(ppp >= 0 & ppp <= 1))
  expect_lt(abs(ppp[1] - ppp[2]), 0.1)
})

# The discrepancy of a regression with fixed covariates is that of the outcome
# given the covariates. Replicates also vary the covariate moments, so with the
# full discrepancy the PPP of a saturated regression is about 1.
test_that("Fixed covariates add no misfit to the PPP", {
  skip_on_cran()
  set.seed(42)
  n <- 200
  z <- matrix(rnorm(n * 6), n, 6, dimnames = list(NULL, paste0("z", 1:6)))
  dat_sat <- data.frame(y = drop(z %*% rep(0.3, 6)) + rnorm(n), z)
  fit <- lavaan::sem("y ~ z1 + z2 + z3 + z4 + z5 + z6", dat_sat)
  plan <- ppp_setup(fit@Model, fit@SampleStats, fit@Data)
  obs <- plan$block_obs[[1]]
  expect_equal(obs$x_idx, 2:7)

  # Another slope vector, so that the observed data have some misfit
  x <- replace(coef(fit), 1, coef(fit)[1] + 0.25)
  lavmodel_x <- lavaan::lav_model_set_parameters(fit@Model, x)
  implied <- lavaan::lav_model_implied(lavmodel_x)
  sigma <- implied$cov[[1]]
  s_rep <- function(seed) {
    set.seed(seed)
    stats::rWishart(1, n - 1, sigma)[,, 1] / (n - 1)
  }

  # The closed form for one outcome: with b and v the slopes and the residual
  # variance of sigma, log(v / v_s) + (residual variance of S at b) / v - 1
  conditional <- function(s) {
    b <- solve(sigma[-1, -1], sigma[-1, 1])
    v <- sigma[1, 1] - sum(b * sigma[-1, 1])
    v_s <- s[1, 1] - sum(s[-1, 1] * solve(s[-1, -1], s[-1, 1]))
    res <- s[1, 1] - 2 * sum(b * s[-1, 1]) + sum(b * s[-1, -1] %*% b)
    log(v / v_s) + res / v - 1
  }
  expect_equal(ppp_discrepancy(obs$S, sigma, obs$x_idx), conditional(obs$S))
  expect_equal(ppp_discrepancy(s_rep(1), sigma, 2:7), conditional(s_rep(1)))

  # ppp_draw() compares these discrepancies, draw by draw
  hit <- vapply(1:50, FUN.VALUE = numeric(1), function(seed) {
    set.seed(seed)
    ppp_draw(x, lavmodel_x, implied, fit@Model, plan)
  })
  expected <- vapply(1:50, FUN.VALUE = numeric(1), function(seed) {
    as.numeric(conditional(s_rep(seed)) >= conditional(obs$S))
  })
  expect_equal(hit, expected)
  expect_true(any(hit == 0) && any(hit == 1))
})

## ----- Composites ------------------------------------------------------------

mod_comp <- "
  C <~ x1 + x2 + x3
  x4 ~ C
  x5 ~ C
  x4 ~~ x5
"

test_that("composite_fixed_t() finds each group's fixed indicator block", {
  skip_lavaan_internals()
  fit_lav <- lavaan::sem(mod_comp, dat, group = "school", do.fit = FALSE)
  t_fixed <- composite_fixed_t(fit_lav@Model, fit_lav@ParTable, fit_lav@Data)
  expect_length(t_fixed, 2L)
  for (g in 1:2) {
    e <- t_fixed[[g]]
    # Three variances and three covariances, the covariances in both triangles
    expect_length(e$rows, 6L)
    expect_length(e$pos, 9L)
    expect_true(all(lavaan::parTable(fit_lav)$group[e$rows] == g))
    expect_equal(
      fit_lav@Model@GLIST[[e$mm]][e$pos],
      fit_lav@SampleStats@cov[[g]][e$rc]
    )
  }

  # A covariance fixed by the user is a constraint, not a plug-in
  fit_user <- lavaan::sem(
    paste(mod_comp, "x1 ~~ 0*x2"),
    dat,
    do.fit = FALSE
  )
  t_user <- composite_fixed_t(fit_user@Model, fit_user@ParTable, fit_user@Data)
  expect_length(t_user[[1]]$rows, 5L)

  # Nothing to find without composites
  fit_cfa <- lavaan::cfa(mod, dat, do.fit = FALSE)
  expect_null(composite_fixed_t(fit_cfa@Model, fit_cfa@ParTable, fit_cfa@Data))
})

# lavaan fixes the covariances of the composite indicators at their sample
# values, so the observed data have no misfit there. Replicates that kept the
# observed values would carry misfit in that block and push the PPP to about
# 0.8. The phantom specification of the same model conditions on the indicators
# as fixed covariates instead, and must give about the same PPP. INLAvaan frees
# these covariances by default, so the test asks for the fixed ones.
test_that("Fixed composite indicator covariances add no misfit to the PPP", {
  skip_on_cran()
  mod_phantom <- "
    C =~ 0
    C ~ 1*x1 + x2 + x3
    C ~~ 0*C
    x4 ~ C
    x5 ~ C
    x4 ~~ x5
  "
  ppp_of <- function(...) {
    set.seed(1)
    fit <- asem(..., nsamp = 500, test = "ppp", silent = TRUE)
    get_inlavaan_internal(fit, "ppp")
  }
  fixed <- ppp_of(mod_comp, dat, composites.cov = "fixed")
  expect_lt(abs(fixed - ppp_of(mod_phantom, dat)), 0.1)
})

# Two composites of three indicators each with corr(C1, C2) = 0.85, and two
# outcomes regressed on both. The rest of the data relate to the indicators only
# through C = w'x.
composite_sigma <- function(r = 0.85) {
  tm <- matrix(0.4, 3, 3)
  diag(tm) <- 1
  w <- c(1, 0.8, 0.6)
  v <- drop(crossprod(w, tm %*% w))
  wm <- cbind(c(w, 0, 0, 0), c(0, 0, 0, w))
  sxx <- kronecker(diag(2), tm)
  sxx[1:3, 4:6] <- tcrossprod(tm %*% w) * r / v
  sxx[4:6, 1:3] <- t(sxx[1:3, 4:6])
  b <- rbind(c(0.15, 0.1), c(0.05, 0.15))
  sxy <- sxx %*% wm %*% t(b)
  syy <- b %*% crossprod(wm, sxx %*% wm) %*% t(b) + diag(2)
  rbind(cbind(sxx, sxy), cbind(t(sxy), syy))
}
set.seed(2)
dat_two <- as.data.frame(
  matrix(rnorm(300 * 8), 300) %*% chol(composite_sigma())
)
names(dat_two) <- c(paste0("x", 1:6), "y1", "y2")
mod_two <- "
  C1 <~ x1 + x2 + x3
  C2 <~ x4 + x5 + x6
  y1 ~ C1 + C2
  y2 ~ C1 + C2
"

# A replicate's own indicator blocks move each w'Tw. Were the covariance of the
# composites kept at its raw value, their correlation would move with every
# replicate and add misfit that the observed data cannot have. The PPP of this
# model would then be about 0.87. With free indicator covariances, which need no
# such care, it is about 0.52.
test_that("PPP replicates keep the correlation of two composites", {
  skip_on_cran()
  ppp <- vapply(
    c("fixed", "free"),
    function(type) {
      set.seed(1)
      fit <- asem(
        mod_two,
        dat_two,
        composites.cov = type,
        nsamp = 500,
        test = "ppp",
        silent = TRUE
      )
      get_inlavaan_internal(fit, "ppp")
    },
    numeric(1)
  )
  expect_lt(abs(ppp[["fixed"]] - ppp[["free"]]), 0.1)
})

# Moments of a lavaan fit at its estimates in a replicate whose composite
# indicator blocks come from s_rep, with the correlations of the latent
# variables and the paths among them.
replicate_moments <- function(fit, s_rep) {
  lavmodel <- fit@Model
  e <- composite_fixed_t(lavmodel, fit@ParTable, fit@Data)[[1L]]
  lavmodel_rep <- lavmodel
  lavmodel_rep@GLIST[[e$mm]][e$pos] <- s_rep[e$rc]
  x <- lavaan::lav_model_get_parameters(lavmodel)
  plan <- composite_scale_plan(lavmodel, fit@ParTable)
  x_rows <- composite_rescale_x(
    x,
    lavaan::lav_model_set_parameters(lavmodel, x),
    lavaan::lav_model_set_parameters(lavmodel_rep, x),
    plan
  )
  m_rep <- composite_set_rows(lavmodel_rep, x_rows, plan)
  psi <- m_rep@GLIST$psi
  ib_inv <- solve(diag(nrow(psi)) - m_rep@GLIST$beta)
  list(
    cov = lavaan::lav_model_implied(m_rep)$cov[[1L]],
    lv_cor = cov2cor(ib_inv %*% psi %*% t(ib_inv)),
    beta = m_rep@GLIST$beta
  )
}

test_that("Replicates keep the standardised relations of composites", {
  skip_on_cran()
  fit_cov <- lavaan::sem(mod_two, dat_two)
  s_obs <- fit_cov@SampleStats@cov[[1L]]
  set.seed(3)
  s_rep <- stats::rWishart(1, 299, s_obs)[,, 1] / 299
  obs <- replicate_moments(fit_cov, s_obs)
  rep_cov <- replicate_moments(fit_cov, s_rep)
  # The correlation of the composites stays, and so do the paths out of them
  expect_equal(rep_cov$lv_cor[1:2, 1:2], obs$lv_cor[1:2, 1:2])
  expect_equal(rep_cov$beta, obs$beta)
  # C2 ~ C1 is the same model as C1 ~~ C2
  fit_reg <- lavaan::sem(sub("y1 ~", "C2 ~ C1\n  y1 ~", mod_two), dat_two)
  expect_equal(
    replicate_moments(fit_reg, s_rep)$cov,
    rep_cov$cov,
    tolerance = 1e-5
  )

  # A factor on composites, scaled by the loading on C1 or by std.lv
  mod_ho <- "
    C1 <~ x1 + x2 + x3
    C2 <~ x4 + x5 + x6
    C3 <~ x9 + x7 + x8
    F =~ C1 + C2 + C3
    ageyr ~ F
  "
  fit_mk <- lavaan::sem(mod_ho, dat)
  fit_sl <- lavaan::sem(mod_ho, dat, std.lv = TRUE)
  s_obs <- fit_mk@SampleStats@cov[[1L]]
  s_rep <- stats::rWishart(1, nrow(dat) - 1, s_obs)[,, 1] / (nrow(dat) - 1)
  rep_mk <- replicate_moments(fit_mk, s_rep)
  expect_equal(rep_mk$lv_cor, replicate_moments(fit_mk, s_obs)$lv_cor)
  expect_equal(
    replicate_moments(fit_sl, s_rep)$cov,
    rep_mk$cov,
    tolerance = 1e-5
  )
})

# A covariance held equal across groups has one entry in the packed x, but the
# composites change scale by different amounts in each group.
test_that("Replicates keep each group's correlation of composites", {
  skip_on_cran()
  dat_mg <- dat_two
  dat_mg$g <- rep(1:2, each = 150)
  fit <- lavaan::sem(
    mod_two,
    dat_mg,
    group = "g",
    group.equal = "lv.covariances",
    ceq.simple = TRUE
  )
  lavmodel <- fit@Model
  t_fixed <- composite_fixed_t(lavmodel, fit@ParTable, fit@Data)
  lavmodel_rep <- lavmodel
  set.seed(4)
  for (g in 1:2) {
    s_rep <- stats::rWishart(1, 149, fit@SampleStats@cov[[g]])[,, 1] / 149
    e <- t_fixed[[g]]
    lavmodel_rep@GLIST[[e$mm]][e$pos] <- s_rep[e$rc]
  }
  x <- lavaan::lav_model_get_parameters(lavmodel)
  plan <- composite_scale_plan(lavmodel, fit@ParTable)
  m_obs <- lavaan::lav_model_set_parameters(lavmodel, x)
  x_rows <- composite_rescale_x(
    x,
    m_obs,
    lavaan::lav_model_set_parameters(lavmodel_rep, x),
    plan
  )
  m_rep <- composite_set_rows(lavmodel_rep, x_rows, plan)
  composite_cor <- function(m, g) {
    cov2cor(m@GLIST[names(m@GLIST) == "psi"][[g]])[1:2, 1:2]
  }
  for (g in 1:2) {
    expect_equal(composite_cor(m_rep, g), composite_cor(m_obs, g))
  }
})

test_that("two-level PPP with a between variable missing in a cluster", {
  skip_on_cran()
  d_m <- lavaan::Demo.twolevel[lavaan::Demo.twolevel$cluster %in% 1:30, ]
  d_m$w1[d_m$cluster == 5] <- NA
  fit_m <- suppressWarnings(asem(
    "level: 1\n fw =~ y1 + y2 + y3\n level: 2\n fb =~ y1 + y2 + y3 + w1",
    d_m,
    cluster = "cluster",
    missing = "ml",
    silent = TRUE,
    test = "ppp",
    marginal_method = "gaussian",
    vb_correction = FALSE,
    nsamp = 3
  ))
  ppp <- fitmeasures(fit_m)[["ppp"]]
  expect_true(ppp >= 0 && ppp <= 1)
})

test_that("two-level PPP with a missing fixed covariate and a singleton cluster", {
  skip_on_cran()
  d_m <- lavaan::Demo.twolevel[lavaan::Demo.twolevel$cluster %in% 1:30, ]
  d_m <- d_m[!(d_m$cluster == 3 & duplicated(d_m$cluster)), ]
  d_m$x1[1:5] <- NA
  d_m$y1[6:8] <- NA
  fit_m <- suppressWarnings(asem(
    "level: 1\n fw =~ y1 + y2 + y3\n fw ~ x1\n level: 2\n fb =~ y1 + y2 + y3",
    d_m,
    cluster = "cluster",
    missing = "ml.x",
    fixed.x = TRUE,
    silent = TRUE,
    test = "ppp",
    marginal_method = "gaussian",
    vb_correction = FALSE,
    nsamp = 3
  ))
  ppp <- fitmeasures(fit_m)[["ppp"]]
  expect_true(ppp >= 0 && ppp <= 1)
})
