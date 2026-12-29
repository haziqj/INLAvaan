## ----- Shared fixture --------------------------------------------------------
# d_rs, mod_rs and the fit come from helper-random-slopes.R
fit_rs <- shared_rs_fit()

## ----- Generator -------------------------------------------------------------

test_that("The generator draws each cluster from its own moments", {
  skip_on_cran()
  spec <- rs_spec(get_inlavaan_internal(fit_rs))
  info <- spec$rs$info
  imp <- rs_implied_pieces(fit_rs@Model, info)
  cl <- rs_cluster_data(fit_rs@Data, spec$rs)[[3L]]
  mom <- rs_cluster_moments(imp, info, cl$X, cl$exo_b)
  rows <- which(fit_rs@Data@Lp[[1]]$cluster.idx[[2]] == 3L)
  n_rep <- 4000
  set.seed(11)
  sim <- t(vapply(
    seq_len(n_rep),
    function(r) {
      X <- rs_draw_outcomes(fit_rs@Model, spec$rs, fit_rs@Data)
      as.numeric(t(X[rows, info$y.data.idx]))
    },
    numeric(length(mom$mean))
  ))
  z_mean <- (colMeans(sim) - mom$mean) / sqrt(diag(mom$cov) / n_rep)
  se_cov <- sqrt((mom$cov^2 + tcrossprod(diag(mom$cov))) / n_rep)
  z_cov <- ((stats::cov(sim) - mom$cov) / se_cov)[upper.tri(mom$cov, TRUE)]
  expect_lt(max(abs(z_mean)), 4.5)
  expect_lt(max(abs(z_cov)), 4.5)
  expect_lt(mean(abs(z_cov) > 2), 0.1)
})

test_that("simulate() keeps the covariates and the clusters", {
  skip_on_cran()
  sims <- simulate(fit_rs, nsim = 2, seed = 1)
  expect_length(sims, 2L)
  expect_equal(sims[[1]]$x1, d_rs$x1)
  expect_equal(sims[[1]]$w1, d_rs$w1)
  expect_equal(
    as.numeric(table(sims[[1]]$cluster)),
    as.numeric(table(d_rs$cluster))
  )
  expect_false(isTRUE(all.equal(sims[[1]]$y1, d_rs$y1)))
  expect_named(attr(sims[[1]], "truth"), names(attr(sims[[2]], "truth")))
  expect_length(simulate(fit_rs, nsim = 1, seed = 2, prior = TRUE), 1L)
  # The clusters keep the labels of the data
  d <- d_rs
  d$cluster <- d$cluster * 10 + 3
  fit <- asem(
    mod_rs,
    d,
    cluster = "cluster",
    silent = TRUE,
    test = "none",
    marginal_method = "gaussian",
    vb_correction = FALSE,
    nsamp = 3
  )
  expect_equal(simulate(fit, nsim = 1, seed = 1)[[1]]$cluster, d$cluster)
  expect_error(
    simulate(fit_rs, sample.nobs = 100),
    class = "inlavaan_rs_simulate"
  )
})

## ----- sampling() ------------------------------------------------------------

test_that("sampling() gives implied, latent and observed draws", {
  skip_lavaan_internals()
  set.seed(3)
  im <- sampling(fit_rs, type = "implied", nsamp = 2)
  expect_named(im[[1]], c("within", "cluster"))
  # The implied draws are the averaged moments at each draw
  set.seed(3)
  x <- sampling(fit_rs, type = "lavaan", nsamp = 2)
  info <- rs_spec(get_inlavaan_internal(fit_rs))$rs$info
  avg <- rs_avg_implied(
    lavaan::lav_model_set_parameters(fit_rs@Model, x[1, ]),
    info
  )
  expect_equal(unname(im[[1]]$within$cov), unname(avg$cov[[1]]))

  la <- sampling(fit_rs, type = "latent", nsamp = 3)
  expect_true(all(c("fw", "fb", "s1") %in% colnames(la)))
  ob <- sampling(fit_rs, type = "observed", nsamp = 3)
  expect_equal(colnames(ob), c("y1", "y2", "y3", "x1", "w1"))
  expect_named(
    sampling(fit_rs, type = "all", nsamp = 2),
    c("lavaan", "theta", "latent", "observed", "implied")
  )
  expect_equal(
    dim(sampling(fit_rs, "observed", nsamp = 2, prior = TRUE)),
    c(2L, 5L)
  )
})

test_that("Observed draws carry the slope variance", {
  skip_on_cran()
  # Every parameter at the posterior mean, so the draws share one model, but
  # with a slope variance large enough for the test to see it.
  int <- get_inlavaan_internal(fit_rs)
  x <- lavaan::lav_model_get_parameters(fit_rs@Model)
  pt <- lavaan::parTable(fit_rs)
  k <- pt$free[pt$lhs == "s1" & pt$op == "~~" & pt$rhs == "s1"]
  x[k] <- 1
  total_at <- function(x) {
    avg <- rs_avg_implied(
      lavaan::lav_model_set_parameters(fit_rs@Model, x),
      rs_info_of(int)
    )
    avg$cov[[1]][1:3, 1:3] + avg$cov[[2]][1:3, 1:3]
  }
  total <- total_at(x)
  x0 <- x
  x0[k] <- 0
  expect_gt(max(abs(total - total_at(x0))), 0.5)
  set.seed(5)
  ob <- t(vapply(
    1:6000,
    function(i) {
      sample_generative_ml(
        x,
        int$lavmodel,
        int$lavdata,
        rs_paths = rs_info_of(int)$path.tab
      )$observed
    },
    numeric(5)
  ))
  expect_lt(max(abs(stats::cov(ob)[1:3, 1:3] - total)), 0.15)
})

## ----- Casewise values -------------------------------------------------------

test_that("Casewise fitted values are the outcomes' means given the covariates", {
  skip_lavaan_internals()
  f <- fitted(fit_rs, type = "casewise")
  expect_equal(colnames(f), c("y1", "y2", "y3", "x1"))
  expect_equal(unname(f[, "x1"]), d_rs$x1)
  # The same means from the stacked moments of each cluster
  spec <- rs_spec(get_inlavaan_internal(fit_rs))
  imp <- rs_implied_pieces(fit_rs@Model, spec$rs$info)
  stacked <- unlist(lapply(rs_cluster_data(fit_rs@Data, spec$rs), function(cl) {
    rs_cluster_moments(imp, spec$rs$info, cl$X, cl$exo_b)$mean
  }))
  expect_equal(as.numeric(t(f[, 1:3])), stacked)
  r <- residuals(fit_rs, type = "casewise")
  expect_equal(r[, "y1"], d_rs$y1 - f[, "y1"])
  expect_equal(unname(r[, "x1"]), rep(0, nrow(d_rs)))
  expect_equal(unname(fitted(fit_rs, type = "ov")), unname(f))
  expect_error(
    fitted(fit_rs, type = "casewise", per_cluster = TRUE),
    class = "inlavaan_per_cluster"
  )
  expect_error(
    residuals(fit_rs, type = "casewise", per_cluster = TRUE),
    class = "inlavaan_per_cluster"
  )
})

test_that("predict() gives cluster-specific yhat and ypred", {
  set.seed(6)
  yhat <- suppressMessages(predict(fit_rs, type = "yhat", nsamp = 40))
  expect_length(yhat, 40L)
  expect_equal(colnames(yhat[[1]]), c("y1", "y2", "y3", "x1", "w1"))
  expect_equal(unname(yhat[[1]][, "w1"]), d_rs$w1)
  # The cluster's own random effects make yhat much closer to y than the
  # population-average fitted values.
  m <- Reduce(`+`, yhat) / length(yhat)
  f <- fitted(fit_rs, type = "casewise")
  expect_gt(cor(m[, "y1"], d_rs$y1), cor(f[, "y1"], d_rs$y1) + 0.3)
  # ypred adds the level-1 residual
  set.seed(6)
  ypred <- suppressMessages(predict(fit_rs, type = "ypred", nsamp = 40))
  spread <- function(draws, v) {
    mean(apply(sapply(draws, function(z) z[, v]), 1, stats::var))
  }
  theta_w <- lavaan::lavInspect(fit_rs, "theta")$within["y1", "y1"]
  expect_gt(spread(ypred, "y1") - spread(yhat, "y1"), 0.6 * theta_w)
  expect_error(
    suppressMessages(predict(fit_rs, type = "ymis")),
    class = "inlavaan_rs_predict"
  )
})

test_that("ypred draws the within residual given the latent values", {
  skip_lavaan_internals()
  int <- get_inlavaan_internal(fit_rs)
  info <- rs_spec(int)$rs$info
  imp <- rs_implied_pieces(fit_rs@Model, info)
  w <- rs_glist_block(fit_rs@Model, fit_rs@Model@GLIST, 1L)$mats
  # With no latent values, the residual is the whole within covariance
  parts <- rs_within_parts(w, info, character(0))
  expect_equal(parts$H, matrix(0, 3, 3))
  # With the factor's values, the residual covariance shrinks by the part
  # that runs through the factor, Lambda psi Lambda'.
  parts <- rs_within_parts(w, info, "fw")
  lam <- w$lambda[info$y.names, "fw"]
  expect_equal(
    unname(parts$H),
    unname(outer(lam, lam) * w$psi["fw", "fw"])
  )
  Y <- fit_rs@Data@X[[1]][, info$y.data.idx]
  Y[1:150, 2] <- NA
  set.seed(3)
  E <- do.call(
    rbind,
    lapply(1:20, function(k) {
      rs_draw_within(Y, imp$sigma_w, parts$H)
    })
  )
  rows <- rep(seq_len(nrow(Y)), 20) > 150
  R <- imp$sigma_w - parts$H %*% solve(imp$sigma_w, parts$H)
  expect_equal(unname(cov(E[rows, ])), unname(R), tolerance = 0.1)
  o <- c(1L, 3L)
  R_o <- imp$sigma_w -
    parts$H[, o] %*% solve(imp$sigma_w[o, o], parts$H[o, ])
  expect_equal(unname(cov(E[!rows, ])), unname(R_o), tolerance = 0.1)
})

test_that("ypred adds the residual of an observed outcome", {
  skip_on_cran()
  # lavaan keeps an observed outcome's residual in Psi, with zero Theta
  fit <- asem(
    "level: 1
       y1 ~ rv('s1')*x1
     level: 2
       y1 ~ w1
       s1 ~ w1",
    d_rs,
    cluster = "cluster",
    silent = TRUE,
    test = "none",
    nsamp = 3
  )
  int <- get_inlavaan_internal(fit)
  x <- lavaan::lav_model_get_parameters(fit@Model)
  xs <- matrix(x, 300, length(x), byrow = TRUE)
  set.seed(4)
  yhat <- rs_predict_y(int, int$lavmodel, int$lavdata, xs, "yhat")
  ypred <- rs_predict_y(int, int$lavmodel, int$lavdata, xs, "ypred")
  spread <- function(draws) {
    mean(apply(sapply(draws, function(z) z[, "y1"]), 1, stats::var))
  }
  psi <- lavaan::lavInspect(fit, "est")$within$psi["y1", "y1"]
  expect_equal(spread(ypred) - spread(yhat), psi, tolerance = 0.1)
})

## ----- B-indices -------------------------------------------------------------

test_that("The B-index reference starts at the fitted model", {
  skip_lavaan_internals()
  # The fixture's posterior means, whose variances are all positive
  fit <- fit_rs
  info <- rs_spec(get_inlavaan_internal(fit))$rs$info
  syn <- rs_baseline_syntax(fit@Model, info)
  b0 <- suppressWarnings(lavaan::sem(
    syn,
    d_rs,
    cluster = "cluster",
    do.fit = FALSE
  ))
  pt <- rs_baseline_start(fit@Model, info, lavaan::parTable(b0))
  # Keep the start exactly at the nested point for this check
  free <- pt$free > 0L
  x <- pt$start[free][order(pt$free[free])]
  ll_ref <- asNamespace("lavaan")$lav_mvn_cl_rs_m2ll(
    lavmodel = lavaan::lav_model_set_parameters(b0@Model, x),
    rs = b0@Cache[[1L]]$rs,
    log2pi = TRUE,
    minus_two = FALSE
  )
  ll_model <- asNamespace("lavaan")$lav_mvn_cl_rs_m2ll(
    lavmodel = fit@Model,
    rs = rs_spec(get_inlavaan_internal(fit))$rs,
    log2pi = TRUE,
    minus_two = FALSE
  )
  expect_equal(as.numeric(ll_ref), as.numeric(ll_model), tolerance = 1e-6)
})

test_that("The B-indices of a random-slope fit", {
  skip_on_cran()
  fit <- asem(
    mod_rs,
    d_rs,
    cluster = "cluster",
    silent = TRUE,
    test = "dic",
    marginal_method = "gaussian",
    vb_correction = FALSE,
    nsamp = 3
  )
  ref <- rs_baseline_fit(fit)
  expect_gt(ref$npar, lavaan::lavInspect(fit, "npar"))
  set.seed(9)
  bf <- bfit_indices(fit, nsamp = 40)
  expect_true(all(
    c("BRMSEA", "BGammaHat", "BMc", "BCFI") %in% names(bf$indices)
  ))
  expect_equal(bf$details$df, ref$npar - bf$details$pD)
  expect_true(all(bf$indices$BRMSEA >= 0))
  expect_true(all(bf$indices$BMc <= 1))
  # The reference fits at least as well as every draw of the model
  expect_true(all(bf$details$chisq > 0))
})

test_that("The B-indices refuse a between-only outcome", {
  skip_on_cran()
  fit <- asem(
    "level: 1
       fw =~ y1 + y2 + y3
       fw ~ rv('s1')*x1
     level: 2
       fb =~ y1 + y2 + y3 + w2",
    d_rs,
    cluster = "cluster",
    silent = TRUE,
    test = "none",
    marginal_method = "gaussian",
    vb_correction = FALSE,
    nsamp = 3
  )
  expect_error(rs_baseline_fit(fit), class = "inlavaan_rs_bfit")
})

test_that("predict() accepts draws whose effects have no valid covariance", {
  S <- diag(c(1, 0.25, 0, 0.09))
  S[1, 2] <- S[2, 1] <- 0.45
  expect_identical(rs_sigma_v_pd(S), S)
  S[1, 4] <- S[4, 1] <- 0.27
  S[2, 4] <- S[4, 2] <- -0.135
  pd <- rs_sigma_v_pd(S)
  expect_gt(min(eigen(pd[-3, -3])$values), 0)
  expect_true(all(pd[3, ] == 0))
  expect_equal(diag(pd), diag(S), tolerance = 0.5)

  skip_on_cran()
  set.seed(1)
  id <- rep(1:40, each = 8)
  u <- matrix(rnorm(120), 40)
  d <- data.frame(id, x1 = rnorm(320), x2 = rnorm(320))
  d$y <- u[id, 1] + 0.5 * u[id, 2] * d$x1 + 0.3 * u[id, 3] * d$x2 + rnorm(320)
  model <- "
    level: 1
      y ~ rv('s1')*x1 + rv('s2')*x2
    level: 2
      y ~ 1
      s1 ~ 1
      s2 ~ 1
      s1 ~~ s2
      y ~~ s1 + s2
  "
  fit <- cheap_fit(model, d, cluster = "id", fun = asem)
  int <- get_inlavaan_internal(fit)
  x <- lavaan::lav_model_get_parameters(int$lavmodel)
  names(x) <- names(coef(fit))
  x[c("s1~~s2.l2", "s1~~y.l2", "s2~~y.l2")] <-
    c(-0.9, 0.9, 0.9) *
    sqrt(x[c("s1~~s1.l2", "s1~~s1.l2", "s2~~s2.l2")]) *
    sqrt(x[c("s2~~s2.l2", "y~~y.l2", "y~~y.l2")])
  draws <- rs_predict_y(int, int$lavmodel, int$lavdata, rbind(x, x), "ypred")
  expect_true(all(is.finite(unlist(draws))))
  m <- lavaan::lav_model_set_parameters(int$lavmodel, x)
  expect_true(all(is.finite(rs_eb(m, int$lavdata, int$lavcache)$l2)))
})
