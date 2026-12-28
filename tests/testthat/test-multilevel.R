## ----- Shared fit (complete data) --------------------------------------------
mod_ml <- "
  level: 1
    fw =~ y1 + y2 + y3
    fw ~ x1 + x2 + x3
  level: 2
    fb =~ y1 + y2 + y3
    fb ~ w1 + w2
"
fit_ml <- asem(
  mod_ml,
  lavaan::Demo.twolevel,
  cluster = "cluster",
  silent = TRUE,
  test = "none",
  marginal_method = "gaussian",
  vb_correction = FALSE,
  nsamp = 3
)

test_that("Multilevel: fit and summary", {
  skip_on_cran()
  fit_lav <- lavaan::sem(mod_ml, lavaan::Demo.twolevel, cluster = "cluster")

  expect_s4_class(fit_ml, "INLAvaan")
  expect_no_error(capture.output(summary(fit_ml)))
  expect_equal(coef(fit_ml), coef(fit_lav), tolerance = 0.1)
  # Convergence (dx ~ 0) depends on the optimiser path, which varies with the
  # platform's BLAS/compiler -- too fragile to assert on CRAN's check farm.
  expect_equal(fit_ml@optim$dx, rep(0, length(coef(fit_ml))), tolerance = 1e-2)
})

test_that("Two-level conditional.x gives the joint fit", {
  skip_lavaan_internals()
  fit_cx <- asem(
    mod_ml,
    lavaan::Demo.twolevel,
    cluster = "cluster",
    conditional.x = TRUE,
    silent = TRUE,
    test = "none",
    marginal_method = "gaussian",
    vb_correction = FALSE,
    nsamp = 3
  )
  int_cx <- get_inlavaan_internal(fit_cx)
  int_ml <- get_inlavaan_internal(fit_ml)
  expect_equal(coef(fit_cx), coef(fit_ml), tolerance = 1e-8)
  expect_equal(int_cx$mloglik, int_ml$mloglik, tolerance = 1e-8)
  expect_false(isTRUE(int_cx$lavmodel@conditional.x))
})

test_that("Two-level conditional_x in snake case gives the joint fit", {
  skip_on_cran()
  fit_cx <- asem(
    mod_ml,
    lavaan::Demo.twolevel,
    cluster = "cluster",
    conditional_x = TRUE,
    silent = TRUE,
    test = "none",
    marginal_method = "gaussian",
    vb_correction = FALSE,
    nsamp = 3
  )
  int_cx <- get_inlavaan_internal(fit_cx)
  int_ml <- get_inlavaan_internal(fit_ml)
  # The estimates move by about 5e-9 when the data move by one unit in the
  # last place, and another BLAS rounds as differently as that. So they are
  # compared to a tolerance well above it.
  expect_equal(coef(fit_cx), coef(fit_ml), tolerance = 1e-4)
  expect_equal(int_cx$mloglik, int_ml$mloglik, tolerance = 1e-8)
})

test_that("Two-level conditional.x keeps fixed.x = TRUE under mimic = EQS", {
  skip_lavaan_internals()
  # Under mimic = "EQS", lavaan sets fixed.x = FALSE by default when
  # conditional.x = FALSE, which would model the covariates too.
  fit_cx <- asem(
    mod_ml,
    lavaan::Demo.twolevel,
    cluster = "cluster",
    conditional.x = TRUE,
    mimic = "EQS",
    silent = TRUE,
    test = "none",
    marginal_method = "gaussian",
    vb_correction = FALSE,
    nsamp = 3
  )
  int_cx <- get_inlavaan_internal(fit_cx)
  int_ml <- get_inlavaan_internal(fit_ml)
  expect_true(int_cx$lavmodel@fixed.x)
  expect_equal(coef(fit_cx), coef(fit_ml), tolerance = 1e-8)
  expect_equal(int_cx$mloglik, int_ml$mloglik, tolerance = 1e-8)
})

test_that("A multigroup two-level fit is the sum of its groups", {
  skip_lavaan_internals()
  dat <- lavaan::Demo.twolevel[lavaan::Demo.twolevel$cluster %in% 1:60, ]
  dat$g <- ifelse(dat$cluster %% 2 == 0, "a", "b")
  blk <- "
    level: 1
      fw =~ y1 + y2 + y3
      fw ~ x1
    level: 2
      fb =~ y1 + y2 + y3
  "
  mod <- paste0("group: a\n", blk, "group: b\n", blk)
  fit_args <- list(
    cluster = "cluster",
    silent = TRUE,
    test = "none",
    marginal_method = "gaussian",
    vb_correction = FALSE,
    nsamp = 3
  )
  fit_mg <- do.call(asem, c(list(mod, dat, group = "g"), fit_args))
  labels <- fit_mg@Data@group.label
  fit_g <- lapply(labels, function(lab) {
    do.call(asem, c(list(blk, dat[dat$g == lab, ]), fit_args))
  })
  fit_lav <- suppressWarnings(
    lavaan::sem(mod, dat, cluster = "cluster", group = "g")
  )
  expect_identical(names(coef(fit_mg)), names(coef(fit_lav)))
  int_mg <- get_inlavaan_internal(fit_mg)
  int_g <- lapply(fit_g, get_inlavaan_internal)
  expect_equal(
    int_mg$mloglik,
    int_g[[1L]]$mloglik + int_g[[2L]]$mloglik,
    tolerance = 1e-6
  )
  g2 <- grepl(".g2", names(coef(fit_mg)), fixed = TRUE)
  expect_equal(
    unname(coef(fit_mg)[!g2]),
    unname(coef(fit_g[[1L]])),
    tolerance = 1e-3
  )
  expect_equal(
    unname(coef(fit_mg)[g2]),
    unname(coef(fit_g[[2L]])),
    tolerance = 1e-3
  )
  # The clusters of both groups are scored, with their group
  loo_mg <- loo(fit_mg, second_order = FALSE)
  loo_g <- lapply(fit_g, loo, second_order = FALSE)
  expect_equal(
    loo_mg$elpd_1,
    loo_g[[1L]]$elpd_1 + loo_g[[2L]]$elpd_1,
    tolerance = 1e-3
  )
  expect_identical(unique(loo_mg$per_unit$group), labels)
})

test_that("Two-level groups written as text fit as groups written as numbers", {
  skip_lavaan_internals()
  # lavaan keeps the labels of `group:` blocks as text in its table. The fit
  # numbers them, as it does for `group: 1` and `group: 2`.
  dat <- lavaan::Demo.twolevel[lavaan::Demo.twolevel$cluster %in% 1:60, ]
  dat$g_txt <- ifelse(dat$cluster %% 2 == 1, "a", "b")
  dat$g_num <- ifelse(dat$cluster %% 2 == 1, 1L, 2L)
  blk <- "
    level: 1
      fw =~ y1 + y2 + y3
    level: 2
      fb =~ y1 + y2 + y3
  "
  fit_args <- list(
    cluster = "cluster",
    silent = TRUE,
    test = "none",
    marginal_method = "gaussian",
    vb_correction = FALSE,
    nsamp = 3
  )
  mod_txt <- paste0("group: a\n", blk, "group: b\n", blk)
  mod_num <- paste0("group: 1\n", blk, "group: 2\n", blk)
  fit_txt <- do.call(asem, c(list(mod_txt, dat, group = "g_txt"), fit_args))
  fit_num <- do.call(asem, c(list(mod_num, dat, group = "g_num"), fit_args))
  expect_identical(fit_txt@ParTable$group, fit_num@ParTable$group)
  expect_equal(coef(fit_txt), coef(fit_num))
  expect_identical(
    parameterestimates(fit_txt)$group,
    parameterestimates(fit_num)$group
  )
  expect_equal(
    loo(fit_txt, second_order = FALSE)$estimates,
    loo(fit_num, second_order = FALSE)$estimates
  )
})

test_that("meanstructure = FALSE on a two-level fit points to the article", {
  # The warning pointed to vignette("meanstructure"), an article of the website
  # that the package does not hold
  dat <- lavaan::Demo.twolevel[lavaan::Demo.twolevel$cluster %in% 1:60, ]
  mod <- "
    level: 1
      fw =~ y1 + y2 + y3
    level: 2
      fb =~ y1 + y2 + y3
  "
  # Not silent = TRUE, which would hide the warning
  expect_warning(
    suppressMessages(asem(
      mod,
      dat,
      cluster = "cluster",
      meanstructure = FALSE,
      test = "none",
      marginal_method = "gaussian",
      vb_correction = FALSE,
      nsamp = 3
    )),
    "articles/meanstructure.html",
    fixed = TRUE
  )
})

test_that("Multilevel predict lv", {
  nsamp <- 5

  # Level 1
  pred1 <- suppressMessages(predict(
    fit_ml,
    type = "lv",
    level = 1L,
    nsamp = nsamp
  ))
  expect_length(pred1, nsamp)
  m1 <- pred1[[1]]
  expect_equal(nrow(m1), 2500)
  expect_true("fw" %in% colnames(m1))
  expect_true(ncol(m1) >= 1)

  # Level 2
  pred2 <- suppressMessages(predict(
    fit_ml,
    type = "lv",
    level = 2L,
    nsamp = nsamp
  ))
  expect_length(pred2, nsamp)
  m2 <- pred2[[1]]
  expect_equal(nrow(m2), 200)
  expect_true("fb" %in% colnames(m2))
  expect_true(ncol(m2) >= 1)
})

test_that("Multilevel predict yhat and ypred", {
  nsamp <- 5

  # yhat
  pred_yhat <- suppressMessages(predict(fit_ml, type = "yhat", nsamp = nsamp))
  expect_length(pred_yhat, nsamp)
  m <- pred_yhat[[1]]
  expect_equal(nrow(m), 2500)
  expect_equal(ncol(m), 8)
  expect_true(all(
    c("y1", "y2", "y3", "x1", "x2", "x3", "w1", "w2") %in% colnames(m)
  ))
  expect_false(any(is.na(m)))

  # ypred
  pred_ypred <- suppressMessages(predict(fit_ml, type = "ypred", nsamp = nsamp))
  expect_length(pred_ypred, nsamp)
  m2 <- pred_ypred[[1]]
  expect_equal(nrow(m2), 2500)
  expect_equal(ncol(m2), 8)
  expect_false(any(is.na(m2)))
})

test_that("Multilevel predict takes newdata with its clusters", {
  dat <- lavaan::Demo.twolevel
  # The fitted data again give the same draws
  set.seed(10)
  p_fit <- suppressMessages(predict(fit_ml, type = "lv", level = 2L, nsamp = 3))
  set.seed(10)
  p_new <- suppressMessages(predict(
    fit_ml,
    type = "lv",
    level = 2L,
    nsamp = 3,
    newdata = dat
  ))
  # Equal to rounding, which another BLAS can change
  expect_equal(p_new, p_fit, tolerance = 1e-8)
  # Three clusters give three rows at level 2, and their rows at level 1
  sub <- dat[dat$cluster %in% c(3, 7, 150), ]
  p2 <- suppressMessages(predict(
    fit_ml,
    type = "lv",
    level = 2L,
    nsamp = 2,
    newdata = sub
  ))
  expect_equal(nrow(p2[[1L]]), 3L)
  p1 <- suppressMessages(predict(
    fit_ml,
    type = "lv",
    level = 1L,
    nsamp = 2,
    newdata = sub
  ))
  expect_equal(nrow(p1[[1L]]), nrow(sub))
  py <- suppressMessages(predict(
    fit_ml,
    type = "yhat",
    nsamp = 2,
    newdata = sub
  ))
  expect_equal(nrow(py[[1L]]), nrow(sub))
  expect_error(
    suppressMessages(predict(
      fit_ml,
      type = "lv",
      nsamp = 2,
      newdata = sub[, -12L]
    )),
    "must have the column"
  )
})

## ----- Missing data (FIML) fit -----------------------------------------------
test_that("Multilevel predict ymis works", {
  skip_on_cran()
  dat <- lavaan::Demo.twolevel
  dat <- dat[dat$cluster <= 10, ]
  set.seed(123)
  dat$y1[sample(nrow(dat), 10)] <- NA

  fit_miss <- asem(
    mod_ml,
    dat,
    cluster = "cluster",
    missing = "ML",
    test = "none",
    marginal_method = "gaussian",
    vb_correction = FALSE,
    silent = TRUE,
    nsamp = 3
  )

  nsamp <- 5

  # Full imputed dataset (default)
  pred <- suppressMessages(predict(fit_miss, type = "ymis", nsamp = nsamp))
  expect_length(pred, nsamp)
  expect_false(any(is.na(pred[[1]])))
  expect_equal(ncol(pred[[1]]), 8L) # 8 model variables (y1-y3, x1-x3, w1-w2)

  # ymis_only: named vector of just the imputed cells
  pred_only <- suppressMessages(predict(
    fit_miss,
    type = "ymis",
    nsamp = nsamp,
    ymis_only = TRUE
  ))
  expect_length(pred_only, nsamp)
  v <- pred_only[[1]]
  expect_true(is.numeric(v))
  expect_length(v, 10L) # exactly the 10 NAs we injected
  expect_true(all(grepl("^y1\\[", names(v)))) # all from y1
})

## ----- Named levels ----------------------------------------------------------
test_that("Named levels give the same results as numbered levels", {
  skip_on_cran()
  mod_num <- "
    level: 1
      f =~ y1 + a*y2 + y3
      f ~ x1
    level: 2
      f =~ y1 + b*y2 + y3
      d := a - b
  "
  mod_named <- sub("level: 1", "level: within", mod_num)
  mod_named <- sub("level: 2", "level: between", mod_named)
  dat <- subset(lavaan::Demo.twolevel, cluster <= 40)
  fit_2l <- function(model) {
    set.seed(1)
    asem(
      model,
      dat,
      cluster = "cluster",
      silent = TRUE,
      test = "none",
      nsamp = 20
    )
  }
  fit_num <- fit_2l(mod_num)
  fit_named <- fit_2l(mod_named)
  to_num <- function(x) sub(".lbetween", ".l2", x, fixed = TRUE)

  # Names follow coef(), which suffixes later-level names with the level name
  fit_lav <- lavaan::sem(mod_named, dat, cluster = "cluster", do.fit = FALSE)
  expect_identical(names(coef(fit_named)), names(lavaan::coef(fit_lav)))
  expect_identical(to_num(names(coef(fit_named))), names(coef(fit_num)))
  expect_equal(unname(coef(fit_named)), unname(coef(fit_num)))
  expect_equal(unname(vcov(fit_named)), unname(vcov(fit_num)))
  summ_named <- get_inlavaan_internal(fit_named)$summary
  summ_num <- get_inlavaan_internal(fit_num)$summary
  expect_identical(to_num(rownames(summ_named)), rownames(summ_num))
  expect_equal(summ_named, summ_num, ignore_attr = TRUE)

  expect_no_error(capture.output(summary(fit_named)))
  pdf(NULL)
  on.exit(dev.off())
  expect_no_error(plot(fit_named, params = c("d", "f~~f.lbetween")))

  # Each method draws from the same seed for both fits
  same_draws <- function(f, seed) {
    set.seed(seed)
    a <- f(fit_named)
    set.seed(seed)
    b <- f(fit_num)
    list(named = a, num = b)
  }
  std <- same_draws(function(x) standardisedsolution(x, nsamp = 10), 2)
  expect_equal(std$named$est.std, std$num$est.std)
  lat <- same_draws(function(x) sampling(x, type = "latent", nsamp = 3), 3)
  expect_true(all(c("f", "f.lbetween") %in% colnames(lat$named)))
  expect_identical(to_num(colnames(lat$named)), colnames(lat$num))
  expect_equal(unname(lat$named), unname(lat$num))
  pred <- same_draws(
    function(x) suppressMessages(predict(x, level = 2L, nsamp = 2)),
    4
  )
  expect_equal(pred$named, pred$num)
  loos <- same_draws(function(x) loo(x, type = "loco")$estimates, 5)
  expect_equal(loos$named, loos$num)
  fms <- same_draws(function(x) fitmeasures(x), 6)
  expect_equal(unclass(fms$named), unclass(fms$num))
})

## ----- Zero residual variances -----------------------------------------------
test_that("Multilevel ypred works with residual variances fixed to zero", {
  mod <- "
    level: 1
      fw =~ y1 + y2 + y3
      y1 ~~ 0*y1
    level: 2
      fb =~ y1 + y2 + y3
      y1 ~~ 0*y1
  "
  fit <- asem(
    mod,
    subset(lavaan::Demo.twolevel, cluster <= 40),
    cluster = "cluster",
    silent = TRUE,
    test = "none",
    marginal_method = "gaussian",
    vb_correction = FALSE,
    nsamp = 3
  )
  # Same seed, same fitted values: y1 gets no noise at either level. The
  # tolerance absorbs rounding differences under alternative BLAS (MKL, BLIS).
  set.seed(1)
  yhat <- suppressMessages(predict(fit, type = "yhat", nsamp = 3))[[1]]
  set.seed(1)
  ypred <- suppressMessages(predict(fit, type = "ypred", nsamp = 3))[[1]]
  expect_equal(ypred[, "y1"], yhat[, "y1"], tolerance = 1e-4)
  expect_true(all(ypred[, c("y2", "y3")] != yhat[, c("y2", "y3")]))
})

## ----- Residual noise in ypred -----------------------------------------------
# Draws of predict() with every posterior draw pinned at the fit's parameters
predict_pinned <- function(fit, type, nsamp) {
  x <- lavaan::lav_model_get_parameters(fit@Model)
  local_mocked_bindings(
    sample_params_posterior = function(int, nsamp, ...) {
      list(x_samp = matrix(x, nsamp, length(x), byrow = TRUE))
    }
  )
  set.seed(1)
  unclass(suppressMessages(predict(fit, type = type, nsamp = nsamp)))
}

predict_pinned_level2 <- function(fit, nsamp) {
  x <- lavaan::lav_model_get_parameters(fit@Model)
  local_mocked_bindings(
    sample_params_posterior = function(int, nsamp, ...) {
      list(x_samp = matrix(x, nsamp, length(x), byrow = TRUE))
    }
  )
  set.seed(1)
  unclass(suppressMessages(predict(
    fit,
    type = "lv",
    level = 2L,
    nsamp = nsamp
  )))
}

# Exact conditional moments, given theta, of the random quantities of cluster
# 1, by conditioning the cluster's full joint Gaussian on its observed data.
# Returns a function giving the mean and variance of a' X + c, where X stacks
# (eta_w, w) for each row and then (eta_b, u).
dense_cluster_1 <- function(fit, x) {
  int <- get_inlavaan_internal(fit)
  lm_x <- lavaan::lav_model_set_parameters(int$lavmodel, x)
  imp <- lavaan::lav_model_implied(lm_x)
  mom <- ml_moments(lm_x, int$lavsamplestats)
  Lp <- int$lavdata@Lp[[1]]
  y <- int$lavdata@X[[1]]
  idx1 <- Lp$ov.idx[[1]]
  idx2 <- Lp$ov.idx[[2]]
  A <- matrix(0, length(idx1), length(idx2))
  sh <- match(idx1, idx2)
  A[cbind(which(!is.na(sh)), sh[!is.na(sh)])] <- 1
  zp <- which(!idx2 %in% idx1)
  rows <- which(Lp$cluster.idx[[2]] == 1)
  Lw <- mom$lambda[[1]]
  Vw <- mom$veta[[1]]
  Lb <- mom$lambda[[2]]
  Vb <- mom$veta[[2]]
  mw <- ncol(Vw)
  kw <- mw + length(idx1)
  K <- length(rows) * kw + ncol(Vb) + length(idx2)
  mu <- numeric(K)
  C <- matrix(0, K, K)
  for (i in seq_along(rows)) {
    s <- (i - 1) * kw + seq_len(kw)
    mu[s] <- c(mom$eeta[[1]], imp$mean[[1]])
    C[s, s] <- rbind(cbind(Vw, Vw %*% t(Lw)), cbind(Lw %*% Vw, imp$cov[[1]]))
  }
  sb <- length(rows) * kw + seq_len(ncol(Vb) + length(idx2))
  mu[sb] <- c(mom$eeta[[2]], imp$mean[[2]])
  C[sb, sb] <- rbind(cbind(Vb, Vb %*% t(Lb)), cbind(Lb %*% Vb, imp$cov[[2]]))
  ui <- length(rows) * kw + ncol(Vb) + seq_along(idx2)
  M <- NULL
  d <- NULL
  for (i in seq_along(rows)) {
    for (k in seq_along(idx1)) {
      if (!is.na(y[rows[i], idx1[k]])) {
        r <- numeric(K)
        r[(i - 1) * kw + mw + k] <- 1
        r[ui] <- A[k, ]
        M <- rbind(M, r)
        d <- c(d, y[rows[i], idx1[k]])
      }
    }
  }
  for (q in zp) {
    r <- numeric(K)
    r[ui[q]] <- 1
    M <- rbind(M, r)
    d <- c(d, y[rows[1], idx2[q]])
  }
  G <- C %*% t(M) %*% solve(M %*% C %*% t(M))
  m <- mu + G %*% (d - M %*% mu)
  V <- C - G %*% M %*% C
  list(
    rows = rows,
    kw = kw,
    mw = mw,
    ui = ui,
    A = A,
    idx1 = idx1,
    Lw = Lw,
    eeta_w = mom$eeta[[1]],
    mean_w = imp$mean[[1]],
    theta_w = imp$cov[[1]] - Lw %*% Vw %*% t(Lw),
    moments = function(a, const = 0) {
      c(mean = sum(a * m) + const, var = as.numeric(t(a) %*% V %*% a))
    },
    K = K
  )
}

test_that("Two-level predict() draws match the exact conditional distribution", {
  skip_on_cran()
  # Missing within values and a between-only indicator in cluster 1
  dat <- subset(lavaan::Demo.twolevel, cluster <= 10)
  dat$y1[c(2, 5)] <- NA
  dat$y3[3] <- NA
  fit <- asem(
    "level: 1\n fw =~ y1 + y2 + y3\n level: 2\n fb =~ y1 + y2 + y3 + w2",
    dat,
    cluster = "cluster",
    missing = "ML",
    silent = TRUE,
    test = "none",
    nsamp = 3
  )
  x <- lavaan::lav_model_get_parameters(fit@Model)
  ex <- dense_cluster_1(fit, x)
  # 1,000 draws: the variance check of 15% is then about 3.4 SDs of the
  # sample variance, and the draws are seeded
  ns <- 1000
  check <- function(draws, target) {
    expect_lt(
      abs(mean(draws) - target[["mean"]]),
      4 * sqrt(target[["var"]] / ns)
    )
    expect_equal(var(draws), target[["var"]], tolerance = 0.15)
  }
  ov <- get_inlavaan_internal(fit)$lavdata@ov.names[[1]]

  # Within factor of the first row, and the between factor of the cluster
  a <- numeric(ex$K)
  a[1] <- 1
  lv1 <- predict_pinned(fit, "lv", ns)
  check(sapply(lv1, function(z) z[1, 1]), ex$moments(a))
  a <- numeric(ex$K)
  a[ex$ui[1] - 1] <- 1
  lv2 <- predict_pinned_level2(fit, ns)
  check(sapply(lv2, function(z) z[1, 1]), ex$moments(a))

  # A missing value: y1 of the second row is its within part plus u
  a <- numeric(ex$K)
  a[ex$kw + ex$mw + 1] <- 1
  a[ex$ui] <- ex$A[1, ]
  ym <- predict_pinned(fit, "ymis", ns)
  check(sapply(ym, function(z) z[ex$rows[2], "y1"]), ex$moments(a))

  # ypred of y2 in the first row: its within prediction, a new within
  # residual, and the cluster's own between value
  k <- which(ov[ex$idx1] == "y2")
  a <- numeric(ex$K)
  a[seq_len(ex$mw)] <- ex$Lw[k, ]
  a[ex$ui] <- ex$A[k, ]
  target <- ex$moments(a, ex$mean_w[k] - sum(ex$Lw[k, ] * ex$eeta_w))
  target[["var"]] <- target[["var"]] + ex$theta_w[k, k]
  yp <- predict_pinned(fit, "ypred", ns)
  check(sapply(yp, function(z) z[ex$rows[1], "y2"]), target)
})

test_that("Two-level ypred keeps covariates and draws outcome residuals", {
  skip_on_cran()
  dat <- subset(lavaan::Demo.twolevel, cluster <= 30)
  fit <- asem(
    "
      level: 1
        fw =~ y1 + y2 + y3
        y4 ~ fw + x1
      level: 2
        fb =~ y1 + y2 + y3
        y4 ~ fb
        w1 ~ fb + w2
    ",
    dat,
    cluster = "cluster",
    silent = TRUE,
    test = "none",
    nsamp = 3
  )
  yhat <- predict_pinned(fit, "yhat", 200)
  ypred <- predict_pinned(fit, "ypred", 200)
  for (v in c("x1", "w2")) {
    for (z in ypred[1:3]) {
      expect_equal(z[, v], dat[[v]], tolerance = 1e-10)
    }
  }
  # A cluster-level outcome takes one value per cluster
  first <- match(dat$cluster, dat$cluster)
  expect_equal(ypred[[1]][, "w1"], ypred[[1]][first, "w1"])
  # The within residual of the observed outcome y4 widens ypred over yhat
  spread <- function(draws, v) {
    mean(apply(sapply(draws, function(z) z[, v]), 1, var))
  }
  theta_w <- lavaan::lavInspect(fit, "theta")$within["y4", "y4"]
  expect_gt(spread(ypred, "y4") - spread(yhat, "y4"), 0.8 * theta_w)
})

test_that("The two-level PPP holds for a covariate with little between variance", {
  skip_on_cran()
  # x1 in Demo.twolevel varies almost only within clusters. As a covariate at
  # both levels it took the old Wishart-based PPP to 0 for a model that fits.
  dat <- lavaan::Demo.twolevel[lavaan::Demo.twolevel$cluster <= 30, ]
  set.seed(4)
  fit <- asem(
    "
    level: 1
      fw =~ y1 + y2 + y3
      fw ~ x1
    level: 2
      fb =~ y1 + y2 + y3
      fb ~ x1
    ",
    dat,
    cluster = "cluster",
    nsamp = 200,
    test = "ppp",
    silent = TRUE
  )
  expect_gt(get_inlavaan_internal(fit, "ppp"), 0.05)
})

test_that("The two-level PPP replicate keeps the covariates and the design", {
  skip_on_cran()
  dat <- lavaan::Demo.twolevel[lavaan::Demo.twolevel$cluster <= 30, ]
  dat$y2[c(3, 40, 77)] <- NA
  fit0 <- suppressWarnings(lavaan::sem(
    "
    level: 1
      fw =~ y1 + y2 + y3
      fw ~ x1
    level: 2
      fb =~ y1 + y2 + y3
      fb ~ w1
    ",
    dat,
    cluster = "cluster",
    missing = "ml"
  ))
  lavdata <- fit0@Data
  set.seed(1)
  rep <- ppp2l_draw(lavdata, lavaan::lav_model_implied(fit0@Model))[[1]]
  X <- lavdata@X[[1]]
  ov <- lavdata@ov.names[[1]]
  # Fixed covariates at their observed values, missing cells where they were
  expect_equal(rep[, ov == "x1"], X[, ov == "x1"])
  expect_equal(rep[, ov == "w1"], X[, ov == "w1"])
  expect_identical(is.na(rep), is.na(X))
  # A between-only covariate is constant within each cluster
  cl <- lavdata@Lp[[1]]$cluster.idx[[2]]
  expect_true(all(tapply(rep[, ov == "w1"], cl, stats::sd) == 0))
  expect_false(isTRUE(all.equal(rep[, ov == "y1"], X[, ov == "y1"])))
})

test_that("The two-level PPP warns about draws that give no replicate", {
  int <- get_inlavaan_internal(fit_ml)
  x <- lavaan::lav_model_get_parameters(int$lavmodel)
  bad <- matrix(NA_real_, 3, length(x))
  expect_warning(
    ppp <- get_ppp_twolevel(bad, int$lavmodel, int$lavsamplestats, int$lavdata),
    "No posterior draw could be scored"
  )
  expect_identical(ppp, NA_real_)
  set.seed(2)
  some <- rbind(bad[1, ], x, x)
  expect_warning(
    ppp <- get_ppp_twolevel(
      some,
      int$lavmodel,
      int$lavsamplestats,
      int$lavdata
    ),
    "1 of 3 posterior draws could not be scored"
  )
  expect_true(ppp %in% c(0, 0.5, 1))
})

## ----- One-step two-level PPP ------------------------------------------------

test_that("The one-step information equals lavaan's expected information", {
  skip_lavaan_internals()
  info_lav <- getFromNamespace("lav_mvn_cl_info_expected", "lavaan")
  kdh_lav <- getFromNamespace("lav_mvn_kron_dup_half", "lavaan")
  A <- crossprod(matrix(stats::rnorm(36), 6))
  expect_equal(ppp2l_kron_dup_half(A), kdh_lav(A), tolerance = 1e-12)
  int <- get_inlavaan_internal(fit_ml)
  lp <- int$lavdata@Lp[[1]]
  x_idx <- int$lavsamplestats@x.idx[[1]]
  imp <- ppp2l_group_moments(lavaan::lav_model_implied(fit_ml@Model), 1L)
  I0 <- info_lav(
    lp = lp,
    mu_w = imp$mean[[1]],
    sigma_w = imp$cov[[1]],
    mu_b = imp$mean[[2]],
    sigma_b = imp$cov[[2]],
    x_idx = x_idx
  )
  keep <- which(diag(I0) != 0)
  info <- ppp2l_info(imp, lp, x_idx)
  expect_identical(info$keep, keep)
  expect_equal(
    info$inv,
    solve(lp$nclusters[[2]] * I0[keep, keep]),
    tolerance = 1e-8
  )
})

test_that("One Fisher-scoring step reproduces the EM likelihood ratio", {
  skip_lavaan_internals()
  int <- get_inlavaan_internal(fit_ml)
  lavdata <- int$lavdata
  lp <- lavdata@Lp[[1]]
  imp_all <- lavaan::lav_model_implied(fit_ml@Model)
  imp <- ppp2l_group_moments(imp_all, 1L)
  info <- ppp2l_info(imp, lp, int$lavsamplestats@x.idx[[1]])
  set.seed(8)
  out <- t(vapply(
    1:20,
    function(r) {
      X <- ppp2l_draw(lavdata, imp_all)[[1]]
      ylp <- ppp2l_cluster_stats(X, lp)
      ll <- ppp2l_loglik(X, 1L, lavdata, imp_all, FALSE, ppp2l_em, ylp = ylp)
      c(-2 * (ll[["fit"]] - ll[["sat"]]), ppp2l_onestep(ylp, imp, lp, info))
    },
    numeric(2)
  ))
  expect_gt(stats::cor(out[, 1], out[, 2]), 0.99)
  expect_lt(max(abs(out[, 1] - out[, 2]) / out[, 1]), 0.1)
})

test_that("The one-step and EM PPPs agree, and ppp_nsamp sets the draws", {
  skip_on_cran()
  dat <- lavaan::Demo.twolevel[lavaan::Demo.twolevel$cluster <= 40, ]
  fit_with <- function(...) {
    asem(
      "
      level: 1
        fw =~ y1 + y2 + y3
        fw ~ x1
      level: 2
        fb =~ y1 + y2 + y3
        fb ~ w1
      ",
      dat,
      cluster = "cluster",
      silent = TRUE,
      marginal_method = "gaussian",
      vb_correction = FALSE,
      ...
    )
  }
  set.seed(5)
  fit_one <- fit_with(test = "ppp", nsamp = 200, ppp_nsamp = 200)
  set.seed(5)
  fit_em <- fit_with(
    test = "ppp",
    nsamp = 200,
    ppp_nsamp = 200,
    ppp_method = "em"
  )
  p_one <- get_inlavaan_internal(fit_one, "ppp")
  p_em <- get_inlavaan_internal(fit_em, "ppp")
  expect_lt(abs(p_one - p_em), 0.06)
  # Seven draws give a PPP in sevenths
  p7 <- get_inlavaan_internal(
    fit_with(test = "ppp", nsamp = 50, ppp_nsamp = 7),
    "ppp"
  )
  expect_equal(p7 * 7, round(p7 * 7))
  # The two-level PPP is in the default test
  rec <- get_inlavaan_internal(fit_with(nsamp = 20, ppp_nsamp = 20), "test")
  expect_true("ppp" %in% rec$computed)
  expect_error(fit_with(ppp_nsamp = 0), "ppp_nsamp")
  # Inf takes every draw
  p_inf <- get_inlavaan_internal(
    fit_with(test = "ppp", nsamp = 9, ppp_nsamp = Inf),
    "ppp"
  )
  expect_equal(p_inf * 9, round(p_inf * 9))
})

test_that("Scoring steps reach the saturated maximum of incomplete data", {
  skip_lavaan_internals()
  # Within-only (x1), between-only (w1, with missing clusters) and both-level
  # variables, and holes in y1 and y2
  dat <- lavaan::Demo.twolevel[lavaan::Demo.twolevel$cluster <= 80, ]
  set.seed(3)
  dat$y1[sample.int(nrow(dat), 60)] <- NA
  dat$y2[sample.int(nrow(dat), 60)] <- NA
  dat$w1[dat$cluster %in% c(4, 17, 33)] <- NA
  fit <- suppressWarnings(lavaan::sem(
    "
    level: 1
      fw =~ y1 + y2 + y3
      fw ~ x1
    level: 2
      fb =~ y1 + y2 + y3
      fb ~ w1
    ",
    dat,
    cluster = "cluster",
    missing = "ml"
  ))
  lavdata <- fit@Data
  lp <- lavdata@Lp[[1]]
  lavimplied <- lavaan::lav_model_implied(fit@Model)
  imp <- ppp2l_group_moments(lavimplied, 1L)
  # The free moments are those of the closed-form information: all but the
  # within means of the variables at both levels, in the order of the pack
  free <- ppp2l_free(imp, lp)
  expect_length(free, length(ppp2l_pack(imp)) - length(lp$both.idx[[2]]))
  expect_identical(ppp2l_info(imp, lp, integer(0))$keep, free)
  tight <- list(tol = 1e-10, max_iter = 5000L, acceleration = "squarem")
  gaps <- vapply(
    1:5,
    function(r) {
      Xr <- ppp2l_draw(lavdata, lavimplied)[[1]]
      y2 <- ppp2l_y2(Xr, lp)
      plan <- twolevel_fiml_plan_raw(lp, lavdata@Mp[[1]], Xr, y2)
      ll0 <- twolevel_fiml_loglik_plan(
        plan,
        imp,
        log2pi = TRUE,
        loglik_x = 0,
        minus_two = FALSE
      )
      sat <- ppp2l_mi_scoring(plan, imp, lp, ll0)
      ref <- ppp2l_mi_em(Xr, y2, 1L, lavdata, tight)$logl
      # Too few steps give no maximum, which sends the replicate to the EM
      expect_identical(
        ppp2l_mi_scoring(plan, imp, lp, ll0, max_iter = 1L),
        NA_real_
      )
      ref - sat
    },
    numeric(1)
  )
  expect_lt(max(abs(gaps)), 1e-4)
})

test_that("The scoring and EM PPPs of incomplete data agree", {
  skip_on_cran()
  dat <- lavaan::Demo.twolevel[lavaan::Demo.twolevel$cluster <= 30, ]
  dat$y2[c(3, 40, 77)] <- NA
  fit_with <- function(...) {
    suppressWarnings(asem(
      "
      level: 1
        fw =~ y1 + y2 + y3
      level: 2
        fb =~ y1 + y2 + y3
      ",
      dat,
      cluster = "cluster",
      missing = "ml",
      test = "ppp",
      silent = TRUE,
      nsamp = 40,
      ppp_nsamp = 40,
      ...
    ))
  }
  # The same seed draws the same replicates, which differ only in how their
  # saturated maximum is found
  set.seed(11)
  p_scoring <- get_inlavaan_internal(fit_with(), "ppp")
  set.seed(11)
  p_em <- get_inlavaan_internal(fit_with(ppp_method = "em"), "ppp")
  expect_true(p_scoring >= 0 && p_scoring <= 1)
  expect_lte(abs(p_scoring - p_em), 1 / 40)
})

test_that("The one-step PPP frees a covariate the replicates draw", {
  skip_on_cran()
  # x1 at both levels is drawn in the replicates, so its moments must be free
  dat <- lavaan::Demo.twolevel[lavaan::Demo.twolevel$cluster <= 60, ]
  fit <- suppressWarnings(asem(
    "
    level: 1
      fw =~ y1 + y2 + y3
      fw ~ x1
    level: 2
      fb =~ y1 + y2 + y3
      fb ~ x1
    ",
    dat,
    cluster = "cluster",
    silent = TRUE,
    test = "none",
    nsamp = 3
  ))
  int <- get_inlavaan_internal(fit)
  set.seed(7)
  xs <- sample_params_posterior(int, 100)$x_samp
  ppp_with <- function(method) {
    set.seed(8)
    get_ppp_twolevel(
      xs,
      int$lavmodel,
      int$lavsamplestats,
      int$lavdata,
      method = method
    )
  }
  expect_lt(abs(ppp_with("onestep") - ppp_with("em")), 0.06)
})

test_that("The one-step PPP falls back to EM at the boundary", {
  skip_on_cran()
  # A small between variance puts the saturated maximum on the boundary of
  # positive semi-definite between covariances
  set.seed(1)
  J <- 40
  dat <- do.call(
    rbind,
    lapply(seq_len(J), function(j) {
      yb <- c(1, 0.9, 0.8) *
        stats::rnorm(1, sd = 0.15) +
        stats::rnorm(3, sd = 0.05)
      fw <- stats::rnorm(8)
      y <- matrix(yb, 8, 3, byrow = TRUE) +
        outer(fw, c(1, 0.9, 0.8)) +
        matrix(stats::rnorm(24, sd = 0.7), 8)
      data.frame(cluster = j, y1 = y[, 1], y2 = y[, 2], y3 = y[, 3])
    })
  )
  fit <- suppressWarnings(asem(
    "
    level: 1
      fw =~ y1 + y2 + y3
    level: 2
      fb =~ y1 + y2 + y3
    ",
    dat,
    cluster = "cluster",
    silent = TRUE,
    test = "none",
    nsamp = 3
  ))
  int <- get_inlavaan_internal(fit)
  lp <- int$lavdata@Lp[[1]]
  set.seed(2)
  xs <- sample_params_posterior(int, 60)$x_samp
  # Some draws step outside the region and are scored by EM instead
  n_out <- sum(vapply(
    seq_len(nrow(xs)),
    function(s) {
      imp_all <- lavaan::lav_model_implied(lavaan::lav_model_set_parameters(
        int$lavmodel,
        xs[s, ]
      ))
      imp <- ppp2l_group_moments(imp_all, 1L)
      X <- ppp2l_draw(int$lavdata, imp_all)[[1]]
      info <- ppp2l_info(imp, lp, integer(0))
      is.na(ppp2l_onestep(ppp2l_cluster_stats(X, lp), imp, lp, info))
    },
    logical(1)
  ))
  expect_gt(n_out, 0)
  ppp_with <- function(method) {
    set.seed(3)
    get_ppp_twolevel(
      xs,
      int$lavmodel,
      int$lavsamplestats,
      int$lavdata,
      method = method
    )
  }
  expect_lt(abs(ppp_with("onestep") - ppp_with("em")), 0.06)
})

test_that("A two-level PPP with no scored draw is recorded as skipped", {
  skip_on_cran()
  local_mocked_bindings(get_ppp_twolevel = function(...) NA_real_)
  fit <- asem(
    "
    level: 1
      fw =~ y1 + y2 + y3
    level: 2
      fb =~ y1 + y2 + y3
    ",
    lavaan::Demo.twolevel[lavaan::Demo.twolevel$cluster <= 30, ],
    cluster = "cluster",
    silent = TRUE,
    nsamp = 5
  )
  rec <- get_inlavaan_internal(fit, "test")
  expect_false("ppp" %in% rec$computed)
  expect_match(rec$skipped[["ppp"]], "could be scored")
})

test_that("A one-step that does not raise the log-likelihood is refused", {
  skip_lavaan_internals()
  int <- get_inlavaan_internal(fit_ml)
  lp <- int$lavdata@Lp[[1]]
  imp <- ppp2l_group_moments(lavaan::lav_model_implied(fit_ml@Model), 1L)
  info <- ppp2l_info(imp, lp, integer(0))
  ylp <- ppp2l_cluster_stats(int$lavdata@X[[1]], lp)
  expect_gt(ppp2l_onestep(ylp, imp, lp, info), 0)
  # -2 loglik at the step (first call) above its value at the start
  calls <- 0
  local_mocked_bindings(ppp2l_m2ll = function(ylp, imp, lp) {
    calls <<- calls + 1
    if (calls == 1) 10 else 5
  })
  expect_true(is.na(ppp2l_onestep(ylp, imp, lp, info)))
})

test_that("A two-level fit leaves the experimental note to summary()", {
  skip_on_cran()
  # The progress lines used to say it, and asked for bug reports on a fit that
  # worked. summary() marks the PPP instead (next test).
  expect_no_message(
    muffle_fit_diagnostics(asem(
      "
      level: 1
        fw =~ y1 + y2 + y3
      level: 2
        fb =~ y1 + y2 + y3
      ",
      lavaan::Demo.twolevel[lavaan::Demo.twolevel$cluster <= 30, ],
      cluster = "cluster",
      test = "standard",
      nsamp = 10,
      ppp_nsamp = 10
    )),
    message = "experimental"
  )
})

test_that("The printed two-level PPP is marked experimental", {
  skip_on_cran()
  fit <- asem(
    "
    level: 1
      fw =~ y1 + y2 + y3
    level: 2
      fb =~ y1 + y2 + y3
    ",
    lavaan::Demo.twolevel[lavaan::Demo.twolevel$cluster <= 30, ],
    cluster = "cluster",
    silent = TRUE,
    nsamp = 10,
    ppp_nsamp = 10
  )
  expect_true(any(grepl(
    "PPP (Chi-square, experimental)",
    capture.output(fit),
    fixed = TRUE
  )))
  expect_true(any(grepl(
    "PPP (Chi-square, experimental)",
    capture.output(summary(fit)),
    fixed = TRUE
  )))
})

test_that("Replicate cluster statistics match those of replicate rows", {
  skip_on_cran()
  int <- get_inlavaan_internal(fit_ml)
  lavdata <- int$lavdata
  lp <- lavdata@Lp[[1]]
  imp <- lavaan::lav_model_implied(fit_ml@Model)
  ylp_obs <- ppp2l_cluster_stats(lavdata@X[[1]], lp)
  des <- ppp2l_design(lavdata, 1L)
  one <- ppp2l_draw_stats(des, imp, 1L, ylp_obs)[[2]]
  # The fixed covariates keep their observed statistics
  x <- lp$ov.x.idx[[1]]
  expect_equal(one$Sigma.W[x, x], ylp_obs[[2]]$Sigma.W[x, x])
  expect_equal(one$loglik.x, ylp_obs[[2]]$loglik.x)
  read <- c("Y1Y1", "Y2", "Sigma.W", "loglik.x", "mean.d", "cov.d")
  expect_true(all(read %in% names(one)))
  # Monte Carlo means of the statistics lavaan reads
  flat <- function(y) {
    c(y[[2]]$Sigma.W, unlist(y[[2]]$mean.d), unlist(y[[2]]$cov.d))
  }
  set.seed(4)
  rows <- replicate(
    300,
    flat(ppp2l_cluster_stats(ppp2l_draw(lavdata, imp)[[1]], lp))
  )
  stats <- replicate(300, flat(ppp2l_draw_stats(des, imp, 1L, ylp_obs)))
  se <- sqrt((apply(rows, 1, stats::var) + apply(stats, 1, stats::var)) / 300)
  ok <- se > 0
  z <- (rowMeans(rows) - rowMeans(stats))[ok] / se[ok]
  expect_lt(max(abs(z)), 4.5)
})

test_that("A single-level PPP is not marked experimental", {
  # A local copy, as utils::data() would load into the global environment
  HolzingerSwineford1939 <- lavaan::HolzingerSwineford1939
  fit <- acfa(
    "visual =~ x1 + x2 + x3",
    HolzingerSwineford1939,
    silent = TRUE,
    nsamp = 20
  )
  out <- capture.output(fit)
  expect_true(any(grepl("PPP (Chi-square)", out, fixed = TRUE)))
  expect_false(any(grepl("experimental", out)))
})

test_that("Replicate statistics split the within cross-products correctly", {
  skip_on_cran()
  # Few within degrees of freedom: 32 singleton clusters and 8 pairs, with
  # three fixed within covariates. The residual of the outcomes given the
  # covariates is Wishart(N - J - k, V), which a wrong split of C and W
  # would miss.
  d <- lavaan::Demo.twolevel[lavaan::Demo.twolevel$cluster <= 40, ]
  d <- d[
    ave(seq_len(nrow(d)), d$cluster, FUN = seq_along) <=
      ifelse(d$cluster <= 8, 2, 1),
  ]
  fit0 <- suppressWarnings(lavaan::sem(
    "
    level: 1
      fw =~ y1 + y2 + y3
      fw ~ x1 + x2 + x3
    level: 2
      fb =~ y1 + y2 + y3
    ",
    d,
    cluster = "cluster",
    do.fit = FALSE
  ))
  lavdata <- fit0@Data
  lp <- lavdata@Lp[[1]]
  imp <- lavaan::lav_model_implied(fit0@Model)
  ylp_obs <- ppp2l_cluster_stats(lavdata@X[[1]], lp)
  des <- ppp2l_design(lavdata, 1L)
  expect_equal(des$N - des$J - length(des$f1), 5)
  f <- des$cols1[des$f1]
  r <- des$cols1[des$r1]
  S <- imp$cov[[1]]
  V <- S[des$r1, des$r1] -
    S[des$r1, des$f1] %*% solve(S[des$f1, des$f1], S[des$f1, des$r1])
  set.seed(6)
  schur <- t(replicate(3000, {
    cp <- ppp2l_draw_stats(des, imp, 1L, ylp_obs)[[2]]$Sigma.W *
      (des$N - des$J)
    rr <- cp[r, r] - cp[r, f] %*% solve(cp[f, f], cp[f, r])
    diag(rr)
  }))
  ratio <- apply(schur, 2, stats::var) / (2 * 5 * diag(V)^2)
  expect_true(all(ratio > 0.8 & ratio < 1.25))
})

test_that("Replicate statistics fall back to rows when D'D is singular", {
  skip_on_cran()
  # w1 is constant within clusters, so as a level-1 covariate it has no
  # within-cluster variation
  dat <- lavaan::Demo.twolevel[lavaan::Demo.twolevel$cluster <= 40, ]
  fit <- suppressWarnings(asem(
    "
    level: 1
      fw =~ y1 + y2 + y3
      fw ~ x1 + w1
    level: 2
      fb =~ y1 + y2 + y3
    ",
    dat,
    cluster = "cluster",
    silent = TRUE,
    test = "none",
    nsamp = 3
  ))
  int <- get_inlavaan_internal(fit)
  des <- ppp2l_design(int$lavdata, 1L)
  expect_false(des$ok)
  imp <- lavaan::lav_model_implied(fit@Model)
  ylp_obs <- ppp2l_cluster_stats(int$lavdata@X[[1]], int$lavdata@Lp[[1]])
  expect_null(ppp2l_draw_stats(des, imp, 1L, ylp_obs))
  set.seed(2)
  xs <- sample_params_posterior(int, 30)$x_samp
  ppp <- suppressWarnings(get_ppp_twolevel(
    xs,
    int$lavmodel,
    int$lavsamplestats,
    int$lavdata
  ))
  expect_false(is.na(ppp))
})

## ----- Cluster effects in yhat -----------------------------------------------
test_that("yhat and ypred keep the intercept and slope of each cluster", {
  set.seed(4)
  g <- rep(1:20, each = 6)
  # A covariate far from zero correlates the intercept and slope of a cluster
  # given its data, so that separate draws of the two spread too widely.
  d <- data.frame(g, x = rnorm(120, 3))
  u <- cbind(rnorm(20), 0.5 * rnorm(20))
  d$y <- 2 + 0.5 * d$x + u[g, 1] + u[g, 2] * d$x + rnorm(120)

  # The means and variances of nu + b * x + Z v given the data of the cluster
  exact <- function(Z, B, mu, v) {
    out <- lapply(1:20, function(j) {
      Zj <- Z[g == j, , drop = FALSE]
      V <- solve(solve(B) + crossprod(Zj) / v)
      m <- V %*% crossprod(Zj, d$y[g == j] - mu[g == j]) / v
      cbind(mu[g == j] + Zj %*% m, rowSums((Zj %*% V) * Zj))
    })
    do.call(rbind, out)
  }
  check <- function(fit, Z, B, x = d$x) {
    k <- coef(fit)
    ref <- exact(Z, B(k), k[["m"]] + k[["b"]] * x, k[["v"]])
    for (type in c("yhat", "ypred")) {
      set.seed(9)
      y <- sapply(predict_pinned(fit, type, 200), function(x) x[, "y"])
      v <- ref[, 2] + (type == "ypred") * k[["v"]]
      z <- (rowMeans(y) - ref[, 1]) / sqrt(v / 200)
      expect_lt(max(abs(z)), 5)
      expect_equal(mean(apply(y, 1, var) / v), 1, tolerance = 0.1)
    }
  }
  fit <- cheap_fit(
    "level: 1
       y ~ b*x
       y ~~ v*y
     level: 2
       y ~ m*1
       y ~~ a*y",
    d,
    fun = asem,
    cluster = "g"
  )
  yhat <- predict_pinned(fit, "yhat", 2)[[1]]
  expect_equal(dim(yhat), c(120L, 2L))
  skip_on_cran()
  check(fit, cbind(rep(1, 120)), function(k) matrix(k[["a"]]))
  slope <- "
    level: 1
      y ~ rv('s')*x
      y ~~ v*y
    level: 2
      y ~ m*1
      s ~ b*1
      y ~~ a*y
      s ~~ t*s
  "
  # The scale of the covariate does not matter
  x <- d$x
  for (scale in c(1, 1e5)) {
    d$x <- scale * x
    fit <- suppressWarnings(cheap_fit(slope, d, fun = asem, cluster = "g"))
    check(fit, cbind(1, d$x), function(k) diag(k[c("a", "t")]), d$x)
  }
})
