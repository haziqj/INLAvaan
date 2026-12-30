dat <- lavaan::HolzingerSwineford1939
mod <- "
  visual  =~ x1 + x2 + x3
  textual =~ x4 + x5 + x6
"

# Fit once, reuse (fast defaults)
fit <- acfa(
  mod,
  dat,
  silent = TRUE,
  nsamp = 5,
  vb_correction = FALSE,
  test = "none",
  marginal_method = "gaussian"
)

test_that("sampling() returns matrix for type = 'lavaan'", {
  s <- sampling(fit, type = "lavaan", nsamp = 10)
  expect_true(is.matrix(s))
  expect_equal(nrow(s), 10)
  expect_true(all(!is.na(colnames(s))))
})

test_that("sampling() returns matrix for type = 'theta'", {
  s <- sampling(fit, type = "theta", nsamp = 10)
  expect_true(is.matrix(s))
  expect_equal(nrow(s), 10)
  expect_equal(ncol(s), ncol(sampling(fit, type = "lavaan", nsamp = 10)))
})

test_that("sampling() with the deprecated samp_copula returns the same draws", {
  local_deprecation_warnings()
  set.seed(1)
  s <- suppressWarnings(
    sampling(fit, type = "lavaan", nsamp = 10, samp_copula = FALSE)
  )
  expect_true(is.matrix(s))
  expect_equal(nrow(s), 10)
  # Equal, not identical: some BLAS libraries round a product differently from
  # one call to the next.
  set.seed(1)
  expect_equal(s, sampling(fit, type = "lavaan", nsamp = 10), tolerance = 1e-10)
})

test_that("sampling() type = 'latent' returns nsamp x nlv matrix", {
  s <- sampling(fit, type = "latent", nsamp = 8)
  expect_true(is.matrix(s))
  expect_equal(nrow(s), 8)
  expect_equal(ncol(s), 2) # visual, textual
  expect_equal(colnames(s), c("visual", "textual"))
})

test_that("sampling() type = 'observed' returns nsamp x nobs_vars matrix", {
  s <- sampling(fit, type = "observed", nsamp = 8)
  expect_true(is.matrix(s))
  expect_equal(nrow(s), 8)
  expect_equal(ncol(s), 6) # x1..x6
  expect_equal(colnames(s), paste0("x", 1:6))
})

test_that("sampling() type = 'all' returns named list of matrices", {
  s <- sampling(fit, type = "all", nsamp = 8)
  expect_true(is.list(s))
  expect_named(s, c("lavaan", "theta", "latent", "observed", "implied"))
  expect_equal(nrow(s$lavaan), 8)
  expect_equal(nrow(s$theta), 8)
  expect_equal(nrow(s$latent), 8)
  expect_equal(nrow(s$observed), 8)
  expect_equal(ncol(s$latent), 2)
  expect_equal(ncol(s$observed), 6)
  expect_length(s$implied, 8)
})

test_that("sampling() with prior = TRUE draws from priors", {
  s <- sampling(fit, type = "lavaan", nsamp = 10, prior = TRUE)
  expect_true(is.matrix(s))
  expect_equal(nrow(s), 10)
  sp <- sampling(fit, type = "lavaan", nsamp = 10)
  expect_equal(colnames(s), colnames(sp))
})

test_that("sampling() prior = TRUE with type = 'latent' works", {
  s <- sampling(fit, type = "latent", nsamp = 8, prior = TRUE)
  expect_true(is.matrix(s))
  expect_equal(nrow(s), 8)
  expect_equal(ncol(s), 2)
})

test_that("sampling() prior = TRUE with type = 'observed' works", {
  s <- sampling(fit, type = "observed", nsamp = 8, prior = TRUE)
  expect_true(is.matrix(s))
  expect_equal(nrow(s), 8)
  expect_equal(ncol(s), 6)
})

test_that("sampling() prior = TRUE with type = 'all' works", {
  s <- sampling(fit, type = "all", nsamp = 8, prior = TRUE)
  expect_true(is.list(s))
  expect_named(s, c("lavaan", "theta", "latent", "observed", "implied"))
  expect_equal(nrow(s$lavaan), 8)
  expect_equal(nrow(s$theta), 8)
  expect_equal(nrow(s$latent), 8)
  expect_equal(nrow(s$observed), 8)
  expect_length(s$implied, 8)
})

test_that("the draws of each group have the names of its own variables", {
  skip_on_cran()
  dat <- lavaan::HolzingerSwineford1939
  # The second group lists the factors in another order and has one item more
  fit_o <- acfa(
    "group: Pasteur
     visual =~ x1 + x2 + x3
     textual =~ x4 + x5 + x6
     group: Grant-White
     textual =~ x4 + x5 + x6 + x7
     visual =~ x1 + x2 + x3",
    dat,
    group = "school",
    meanstructure = TRUE,
    silent = TRUE,
    nsamp = 3,
    vb_correction = FALSE,
    test = "none",
    marginal_method = "gaussian"
  )
  items <- list(Pasteur = paste0("x", 1:6), `Grant-White` = paste0("x", 1:7))
  means <- unlist(lapply(1:2, function(g) {
    rows <- dat$school == names(items)[g]
    setNames(colMeans(dat[rows, items[[g]]]), paste0(items[[g]], ".g", g))
  }))
  set.seed(1)
  draws <- sampling(fit_o, type = "all", nsamp = 200)
  expect_setequal(colnames(draws$observed), names(means))
  expect_lt(max(abs(colMeans(draws$observed)[names(means)] - means)), 0.5)
  factors <- c("visual.g1", "textual.g1", "textual.g2", "visual.g2")
  expect_identical(colnames(draws$latent), factors)

  prior <- sampling(fit_o, type = "all", nsamp = 2, prior = TRUE)
  expect_identical(colnames(prior$observed), colnames(draws$observed))
  expect_identical(colnames(prior$latent), factors)
})

test_that("the groups can have different model matrices", {
  skip_on_cran()
  first <- "group: Pasteur
     visual =~ x1 + x2 + x3
     speed =~ x7 + x8 + x9
     speed ~ visual
     group: Grant-White
     speed =~ x7 + x8 + x9\n"
  # Only one group has a regression, or a composite
  second <- c(
    "visual =~ x1 + x2 + x3",
    "index <~ x1 + x2 + x3\n speed ~ index"
  )
  for (block in second) {
    fit_d <- asem(
      paste0(first, block),
      lavaan::HolzingerSwineford1939,
      group = "school",
      meanstructure = TRUE,
      silent = TRUE,
      nsamp = 3,
      vb_correction = FALSE,
      test = "none",
      marginal_method = "gaussian"
    )
    lavmodel <- fit_d@Model
    x <- lavaan::lav_model_get_parameters(lavmodel)
    implied <- compute_implied_moments(x, lavmodel, meanstructure = TRUE)
    target <- lavaan::lav_model_implied(lavmodel)
    for (g in 1:2) {
      expect_equal(
        implied[[g]],
        list(cov = target$cov[[g]], mean = as.numeric(target$mean[[g]])),
        tolerance = 1e-8,
        ignore_attr = TRUE
      )
    }
    draws <- sampling(fit_d, type = "all", nsamp = 2)
    expect_true(all(is.finite(draws$observed)))
    scores <- suppressMessages(predict(fit_d, type = "lv", nsamp = 1))[[1]]
    expect_false(anyNA(scores$speed))
    fitted_y <- suppressMessages(predict(fit_d, type = "yhat", nsamp = 1))[[1]]
    expect_false(anyNA(fitted_y))
  }
})

test_that("a level or a group can have no latent variable", {
  skip_on_cran()
  args <- list(
    silent = TRUE,
    nsamp = 3,
    vb_correction = FALSE,
    test = "none",
    marginal_method = "gaussian"
  )
  latent_and_observed <- function(model, dat, ...) {
    fit_n <- do.call(asem, c(list(model, dat, ...), args))
    draws <- sampling(fit_n, type = "all", nsamp = 2)
    expect_true(all(is.finite(draws$observed)))
    list(colnames(draws$latent), colnames(draws$observed))
  }
  saturated <- "level: 1
    fw =~ y1 + y2 + y3
    level: 2
    y1 ~~ y1 + y2 + y3
    y2 ~~ y2 + y3
    y3 ~~ y3"
  dat_ml <- lavaan::Demo.twolevel[lavaan::Demo.twolevel$cluster %in% 1:60, ]
  expect_equal(
    latent_and_observed(saturated, dat_ml, cluster = "cluster"),
    list("fw", c("y1", "y2", "y3"))
  )
  dat <- lavaan::HolzingerSwineford1939
  one_group <- "group: Pasteur\n x1 ~~ x2
    group: Grant-White\n visual =~ x1 + x2 + x3"
  expect_equal(
    latent_and_observed(one_group, dat, group = "school"),
    list("visual.g2", c("x1.g1", "x2.g1", "x1.g2", "x2.g2", "x3.g2"))
  )
  expect_length(latent_and_observed("x1 ~~ x2", dat)[[1]], 0)
  expect_length(latent_and_observed("x1 ~~ x2", dat, group = "school")[[1]], 0)
})

test_that("sampling() type = 'implied' returns list of covariance matrices", {
  s <- sampling(fit, type = "implied", nsamp = 8)
  expect_true(is.list(s))
  expect_length(s, 8)
  expect_true(is.matrix(s[[1]]$cov))
  expect_equal(nrow(s[[1]]$cov), 6)
  expect_equal(ncol(s[[1]]$cov), 6)
  # Symmetric up to rounding: the implied covariance is a matrix product whose
  # (i, j) and (j, i) entries round differently on some platforms.
  cov1 <- s[[1]]$cov
  expect_equal(cov1, t(cov1), tolerance = 1e-10)
  expect_null(s[[1]]$mean)
})

test_that("sampling() type = 'implied' prior = TRUE works", {
  s <- sampling(fit, type = "implied", nsamp = 8, prior = TRUE)
  expect_true(is.list(s))
  expect_length(s, 8)
  expect_true(is.matrix(s[[1]]$cov))
  expect_equal(nrow(s[[1]]$cov), 6)
})

test_that("sampling.inlavaan_internal S3 dispatch works", {
  int <- INLAvaan:::get_inlavaan_internal(fit)
  s <- INLAvaan:::sampling.inlavaan_internal(int, type = "lavaan", nsamp = 5)
  expect_true(is.matrix(s))
  expect_equal(nrow(s), 5)
})

test_that("sampling() works with a single latent variable (nlv = 1)", {
  # Regression test: with one latent variable the generative draws were built
  # with t(vapply(., numeric(1))), yielding a 1 x nsamp row matrix and a
  # dimnames crash. They must come back as nsamp x 1 / nsamp x nobs matrices.
  fit1 <- acfa(
    "visual =~ x1 + x2 + x3",
    dat,
    silent = TRUE,
    nsamp = 5,
    vb_correction = FALSE,
    test = "none",
    marginal_method = "gaussian"
  )

  lat <- sampling(fit1, type = "latent", nsamp = 8)
  expect_equal(dim(lat), c(8L, 1L))
  expect_equal(colnames(lat), "visual")

  obs <- sampling(fit1, type = "observed", nsamp = 8, silent = TRUE)
  expect_equal(dim(obs), c(8L, 3L))
  expect_equal(colnames(obs), paste0("x", 1:3))

  all_s <- sampling(fit1, type = "all", nsamp = 8, silent = TRUE)
  expect_equal(ncol(all_s$latent), 1L)
  expect_equal(ncol(all_s$observed), 3L)
})

test_that("Observed posterior draws are centred without a mean structure", {
  # Regression test: with meanstructure = FALSE the generative draws were
  # centred at zero; they must live on the data scale (saturated means).
  mod_hs <- "
    visual  =~ x1 + x2 + x3
    textual =~ x4 + x5 + x6
  "
  hs <- lavaan::HolzingerSwineford1939
  fit <- acfa(
    mod_hs,
    hs,
    meanstructure = FALSE,
    silent = TRUE,
    nsamp = 200,
    vb_correction = FALSE,
    test = "none"
  )
  yrep <- sampling(fit, type = "observed", nsamp = 200, silent = TRUE)
  ybar <- colMeans(hs[, colnames(yrep)])
  expect_lt(max(abs(colMeans(yrep) - ybar)), 0.5)
})

test_that("conditional.x fits draw the covariates jointly", {
  skip_on_cran()
  hs <- na.omit(lavaan::HolzingerSwineford1939)
  fit <- suppressWarnings(asem(
    "visual =~ x1 + x2 + x3; visual ~ ageyr + grade",
    hs,
    conditional.x = TRUE,
    silent = TRUE,
    nsamp = 50,
    test = "none"
  ))
  int <- get_inlavaan_internal(fit)
  vars <- c("x1", "x2", "x3", "ageyr", "grade")
  set.seed(1)
  all_s <- sampling(fit, type = "all", nsamp = 200, silent = TRUE)
  expect_setequal(colnames(all_s$observed), vars)
  expect_setequal(colnames(all_s$latent), c("visual", "ageyr", "grade"))
  expect_lt(
    max(abs(colMeans(all_s$observed)[vars] - colMeans(hs[, vars]))),
    0.3
  )

  # The implied moments are the joint ones lavaan's conditional pieces give
  lavimplied <- lavaan::lav_model_implied(
    lavaan::lav_model_set_parameters(int$lavmodel, all_s$lavaan[1, ])
  )
  mom <- implied_block_moments(
    lavimplied,
    1L,
    int$lavmodel,
    int$lavsamplestats
  )
  ov <- lavaan::lavNames(fit, "ov")
  dimnames(mom$cov) <- list(ov, ov)
  names(mom$mean) <- ov
  expect_equal(all_s$implied[[1]]$cov[vars, vars], mom$cov[vars, vars])
  expect_equal(all_s$implied[[1]]$mean[vars], mom$mean[vars])

  prior_s <- sampling(fit, type = "observed", nsamp = 5, prior = TRUE)
  expect_setequal(colnames(prior_s), vars)
})

test_that("Prior observed draws work with an observed outcome", {
  # Regression test: an observed outcome keeps its residual variance in Psi, so
  # its row of Theta is zero, and the strict Cholesky factor of Theta rejected
  # every prior draw. A zero row of Theta no longer rejects a draw.
  fit_y <- asem(
    "visual =~ x1 + x2 + x3\n x4 ~ visual",
    dat,
    silent = TRUE,
    nsamp = 5,
    vb_correction = FALSE,
    test = "none",
    marginal_method = "gaussian"
  )
  set.seed(1)
  expect_no_message(
    s <- sampling(fit_y, type = "all", nsamp = 8, prior = TRUE)
  )
  expect_equal(dim(s$observed), c(8L, 4L))
  expect_equal(colnames(s$observed), paste0("x", 1:4))
  expect_true(all(is.finite(s$observed)))

  int <- get_inlavaan_internal(fit_y)
  x <- coef(fit_y)
  expect_true(implied_cov_is_pd(x, int))
  x[["x1~~x1"]] <- -5
  expect_false(implied_cov_is_pd(x, int))

  # A singular Theta has a root, and only a negative eigenvalue fails
  expect_equal(
    tcrossprod(theta_root(diag(c(2, 0)), strict = TRUE)),
    diag(c(2, 0))
  )
  expect_error(theta_root(diag(c(2, -1)), strict = TRUE))
})

test_that("Composite draws are the weighted sums of their indicators", {
  skip_on_cran()
  # Regression test: the implied moments and the observed draws ignored the
  # composite weights, so the indicators of a composite were uncorrelated with
  # everything else, and w'x of an observed draw did not match its C.
  fit_c <- asem(
    "C <~ x1 + x2 + x3\n x4 ~ C\n x5 ~ C\n x4 ~~ x5",
    dat,
    meanstructure = TRUE,
    silent = TRUE,
    nsamp = 5,
    vb_correction = FALSE,
    test = "none",
    marginal_method = "gaussian"
  )
  int <- get_inlavaan_internal(fit_c)
  for (prior in c(FALSE, TRUE)) {
    s <- sampling(fit_c, type = "all", nsamp = 5, prior = prior, silent = TRUE)
    for (i in 1:5) {
      implied <- lavaan::lav_model_implied(
        lavaan::lav_model_set_parameters(int$lavmodel, s$lavaan[i, ])
      )
      expect_equal(s$implied[[i]]$cov, implied$cov[[1]], ignore_attr = TRUE)
      expect_equal(
        s$implied[[i]]$mean,
        as.numeric(implied$mean[[1]]),
        ignore_attr = TRUE
      )
    }
    w <- cbind(1, s$lavaan[, c("C<~x2", "C<~x3")])
    wx <- rowSums(w * s$observed[, c("x1", "x2", "x3")])
    expect_equal(wx, s$latent[, "C"], tolerance = 1e-8, ignore_attr = TRUE)
  }
})

## ----- Two-level fits --------------------------------------------------------
mod_ml <- "
  level: 1
    fw =~ y1 + y2 + y3
    fw ~ x1
  level: 2
    fb =~ y1 + y2 + y3
    fb ~ w1
"
dat_ml <- subset(lavaan::Demo.twolevel, cluster <= 24)
fit_ml <- asem(
  mod_ml,
  dat_ml,
  cluster = "cluster",
  silent = TRUE,
  test = "none",
  nsamp = 50,
  vb_correction = FALSE,
  marginal_method = "gaussian"
)

test_that("sampling() type = 'implied' returns the within/cluster pair", {
  skip_lavaan_internals()
  s <- sampling(fit_ml, type = "implied", nsamp = 1)
  expect_length(s, 1)
  expect_named(s[[1]], c("within", "cluster"))

  # At the posterior mode the two blocks must reproduce lavaan's own
  # model-implied moments exactly.
  lavmodel_x <- lavaan::lav_model_set_parameters(fit_ml@Model, coef(fit_ml))
  implied <- lavaan::lav_model_implied(lavmodel_x)
  int <- INLAvaan:::get_inlavaan_internal(fit_ml)
  fixed <- INLAvaan:::compute_implied_moments_ml(
    coef(fit_ml),
    int$lavmodel,
    int$lavdata
  )

  expect_named(fixed, c("within", "cluster"))
  expect_equal(
    fixed$within$cov,
    implied$cov[[1]],
    tolerance = 1e-8,
    ignore_attr = TRUE
  )
  expect_equal(
    fixed$cluster$cov,
    implied$cov[[2]],
    tolerance = 1e-8,
    ignore_attr = TRUE
  )
  expect_equal(
    fixed$within$mean,
    as.numeric(implied$mean[[1]]),
    tolerance = 1e-8,
    ignore_attr = TRUE
  )
  expect_equal(
    fixed$cluster$mean,
    as.numeric(implied$mean[[2]]),
    tolerance = 1e-8,
    ignore_attr = TRUE
  )
  expect_equal(colnames(fixed$within$cov), c("y1", "y2", "y3", "x1"))
  expect_equal(colnames(fixed$cluster$cov), c("y1", "y2", "y3", "w1"))
})

test_that("sampling() type = 'latent' covers both levels", {
  s <- sampling(fit_ml, type = "latent", nsamp = 6)
  expect_true(is.matrix(s))
  expect_equal(nrow(s), 6)
  expect_true(all(c("fw", "fb") %in% colnames(s)))
  expect_true(all(is.finite(s)))
})

test_that("sampling() type = 'observed' covers both levels", {
  s <- sampling(fit_ml, type = "observed", nsamp = 6)
  expect_true(is.matrix(s))
  expect_equal(nrow(s), 6)
  expect_setequal(colnames(s), c("y1", "y2", "y3", "x1", "w1"))
  expect_true(all(is.finite(s)))
})

test_that("Two-level observed draws follow the two-level moments", {
  skip_lavaan_internals()
  # Draws at a fixed parameter vector: the marginal covariance of a variable
  # present at both levels is the sum of the within and cluster blocks, and a
  # between-only variable carries the cluster block's variance alone.
  int <- INLAvaan:::get_inlavaan_internal(fit_ml)
  x <- coef(fit_ml)
  implied <- lavaan::lav_model_implied(
    lavaan::lav_model_set_parameters(fit_ml@Model, x)
  )

  set.seed(20240917)
  draws <- t(vapply(
    seq_len(2000),
    function(i) {
      INLAvaan:::sample_generative_ml(x, int$lavmodel, int$lavdata)$observed
    },
    numeric(5)
  ))

  S <- stats::cov(draws)
  target_y <- diag(implied$cov[[1]])[1:3] + diag(implied$cov[[2]])[1:3]
  expect_lt(max(abs(diag(S)[1:3] / target_y - 1)), 0.25)

  var_w1 <- implied$cov[[2]][4, 4]
  expect_lt(abs(S["w1", "w1"] / var_w1 - 1), 0.25)
})

test_that("sampling() type = 'all' works for two-level fits", {
  s <- sampling(fit_ml, type = "all", nsamp = 4)
  expect_named(s, c("lavaan", "theta", "latent", "observed", "implied"))
  expect_equal(nrow(s$lavaan), 4)
  expect_equal(nrow(s$theta), 4)
  expect_equal(nrow(s$latent), 4)
  expect_equal(nrow(s$observed), 4)
  expect_length(s$implied, 4)
  expect_named(s$implied[[1]], c("within", "cluster"))
})

test_that("sampling() prior = TRUE covers both levels", {
  s <- sampling(fit_ml, type = "latent", nsamp = 4, prior = TRUE, silent = TRUE)
  expect_equal(nrow(s), 4)
  expect_true(all(c("fw", "fb") %in% colnames(s)))

  im <- sampling(fit_ml, type = "implied", nsamp = 2, prior = TRUE)
  expect_length(im, 2)
  expect_named(im[[1]], c("within", "cluster"))

  # The within covariate x1 has a zero row in Theta
  obs <- sampling(
    fit_ml,
    type = "observed",
    nsamp = 3,
    prior = TRUE,
    silent = TRUE
  )
  expect_equal(dim(obs), c(3L, 5L))
  expect_true(all(is.finite(obs)))
})

test_that("Single-level draws are unchanged by the two-level path", {
  lat <- sampling(fit, type = "latent", nsamp = 5)
  expect_equal(colnames(lat), c("visual", "textual"))
  obs <- sampling(fit, type = "observed", nsamp = 5, silent = TRUE)
  expect_equal(colnames(obs), paste0("x", 1:6))
  im <- sampling(fit, type = "implied", nsamp = 2)
  expect_equal(colnames(im[[1]]$cov), paste0("x", 1:6))
  expect_null(im[[1]]$mean)
})

test_that("sampling() dispatches on the internal list as on the fit", {
  int <- get_inlavaan_internal(fit)
  set.seed(1)
  from_int <- sampling(int, type = "implied", nsamp = 2)
  set.seed(1)
  from_fit <- sampling(fit, type = "implied", nsamp = 2)
  expect_equal(from_int, from_fit, tolerance = 1e-10)
})

# A skew-normal fit, for the map from normal scores to draws
fit_sn <- acfa(mod, dat, silent = TRUE, nsamp = 5, test = "none")

test_that("Skew-normal copula draws map the normal scores exactly", {
  int <- get_inlavaan_internal(fit_sn)
  m <- length(int$theta_star)
  sn <- int$approx_data[seq_len(m), ]
  set.seed(1)
  th <- sample_params_posterior(int, 200)$theta_samp
  # The same normal scores, from the same seed
  set.seed(1)
  z <- matrix(rnorm(200 * m), 200) %*% chol(cov2cor(int$Omega))
  for (j in seq_len(m)) {
    exact <- qsnorm(
      pnorm(z[, j]),
      xi = sn[j, "xi"],
      omega = sn[j, "omega"],
      alpha = sn[j, "alpha"]
    )
    expect_lt(max(abs(th[, j] - exact)) / sn[j, "omega"], 1e-6)
  }
})

test_that("The draws of theta come from the engine's sn_draws()", {
  int <- get_inlavaan_internal(fit_sn)
  m <- length(int$theta_star)
  set.seed(3)
  th <- sample_params_posterior(int, 50)$theta_samp
  set.seed(3)
  ref <- unname(sn_draws(int$approx_data[seq_len(m), ], int$Omega, 50))
  # Equal, not identical: some BLAS libraries round a product differently from
  # one call to the next.
  expect_equal(th, ref, tolerance = 1e-10)
  # Rows after the first m, such as the fits of sn_fit_sample to the draws
  # of covariances, do not change them
  int_more <- int
  int_more$approx_data <- rbind(
    int$approx_data,
    extra = c(xi = 5, omega = 2, alpha = 3, logC = 0, nmad = 0, gamma1 = 0)
  )
  set.seed(3)
  expect_equal(
    sample_params_posterior(int_more, 50)$theta_samp,
    th,
    tolerance = 1e-10
  )
  # Gaussian marginals draw from the Laplace approximation: marginals at
  # theta_star with alpha = 0. Fits made before 0.4.0 stored them as
  # "marggaus", or as "sampling" for the old sampling method.
  sn_gauss <- cbind(
    xi = int$theta_star,
    omega = sqrt(diag(int$Omega)),
    alpha = 0
  )
  set.seed(3)
  ref_gauss <- unname(sn_draws(sn_gauss, int$Omega, 50))
  for (method in c("gaussian", "marggaus", "sampling")) {
    int_gauss <- int
    int_gauss$marginal_method <- method
    int_gauss$approx_data <- NULL
    set.seed(3)
    th_mg <- sample_params_posterior(int_gauss, 50)$theta_samp
    expect_equal(th_mg, ref_gauss, tolerance = 1e-10, label = method)
  }
})

test_that("observed draws of a model with fixed covariates and no means", {
  fit_x <- cheap_fit(
    "visual =~ x1 + x2 + x3\n visual ~ x7",
    fixed.x = TRUE,
    fun = asem
  )
  expect_no_error(sampling(fit_x, type = "observed", nsamp = 2))
})
