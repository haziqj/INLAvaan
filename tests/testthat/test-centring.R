# A free intercept that a mean far from zero reaches through the coefficients
# is held at the implied mean of its variable inside the approximation (see
# R/centring.R). The tests below check which intercepts move, that the map
# inverts exactly, and that its chain rule matches differences.

centring_setup <- function(model, data, ...) {
  fit0 <- suppressWarnings(lavaan::sem(
    model,
    data,
    do.fit = FALSE,
    ceq.simple = TRUE,
    parser = "old",
    ...
  ))
  pt <- inlavaanify_partable(
    fit0@ParTable,
    priors_for(),
    fit0@Data,
    fit0@Options
  )
  spec <- centring_spec(pt, fit0@Model, fit0@Data)
  pt_raw <- pt
  attr(pt, "centring") <- spec
  list(pt = pt, pt_raw = pt_raw, fit0 = fit0, spec = spec)
}

centring_moved <- function(s) {
  s$pt$names[centring_summary_rows(s$pt)]
}

# A packed theta near the start, with coefficients away from zero
centring_theta <- function(s, seed = 1) {
  set.seed(seed)
  pt <- s$pt
  packed <- pt$free > 0L & !duplicated(pt$free)
  th <- pt$parstart[packed]
  is_coef <- pt$mat[packed] %in% c("lambda", "beta")
  th[is_coef] <- stats::runif(sum(is_coef), 0.3, 1.2)
  th + stats::rnorm(length(th), 0, 0.3)
}

centring_K <- function(s, m) {
  if (isTRUE(s$fit0@Model@ceq.simple.only)) {
    s$fit0@Model@ceq.simple.K
  } else {
    diag(m)
  }
}

hs <- na.omit(lavaan::HolzingerSwineford1939)
mimic <- "visual =~ x1 + x2 + x3; visual ~ ageyr + grade"

set.seed(20261130)
n_c <- 200
x_c <- stats::rnorm(n_c, 20, 2)
m_c <- 5 + 1.5 * x_c + stats::rnorm(n_c, 0, 2)
f_c <- 0.2 * m_c + stats::rnorm(n_c, 0, 0.8)
ind_c <- function(f, l, i) i + l * f + stats::rnorm(length(f), 0, 0.7)
dat_mf <- data.frame(
  x = x_c,
  m = m_c,
  y1 = ind_c(f_c, 1, 1),
  y2 = ind_c(f_c, 0.8, 2),
  y3 = ind_c(f_c, 1.2, 0)
)
mod_mf <- "f =~ y1 + y2 + y3\n f ~ m\n m ~ x"
f1_c <- stats::rnorm(n_c, 10, 1)
f2_c <- 0.6 * f1_c + stats::rnorm(n_c, 0, 0.7)
dat_chain <- data.frame(
  y1 = ind_c(f1_c, 1, 0),
  y2 = ind_c(f1_c, 0.8, 2),
  y3 = ind_c(f1_c, 1.2, 0),
  y4 = ind_c(f2_c, 1, 1),
  y5 = ind_c(f2_c, 0.7, 0.5),
  y6 = ind_c(f2_c, 1.1, 2)
)
mod_chain <- "
  f1 =~ y1 + y2 + y3
  f2 =~ y4 + y5 + y6
  y1 ~ 0*1
  f1 ~ 1
  f2 ~ f1
"
gi_c <- stats::rnorm(n_c, 50, 2)
gs_c <- stats::rnorm(n_c, 2, 0.5)
fd_c <- 0.3 * gi_c + stats::rnorm(n_c, 0, 0.8)
dat_growth <- data.frame(
  t1 = gi_c + stats::rnorm(n_c),
  t2 = gi_c + gs_c + stats::rnorm(n_c),
  t3 = gi_c + 2 * gs_c + stats::rnorm(n_c),
  t4 = gi_c + 3 * gs_c + stats::rnorm(n_c),
  z1 = ind_c(fd_c, 1, 1),
  z2 = ind_c(fd_c, 0.8, 2),
  z3 = ind_c(fd_c, 1.2, 0)
)
mod_growth <- "
  i =~ 1*t1 + 1*t2 + 1*t3 + 1*t4
  s =~ 0*t1 + 1*t2 + 2*t3 + 3*t4
  f =~ z1 + z2 + z3
  f ~ i
  t1 + t2 + t3 + t4 ~ 0*1
  i ~ 1
  s ~ 1
  i ~~ s
"
dat_mg_mf <- rbind(
  transform(dat_mf, g = "a"),
  transform(dat_mf, g = "b", x = x + 3, m = m + 4.5)
)

test_that("The rule moves the intercepts that a far mean reaches", {
  skip_lavaan_internals()
  for (args in list(
    list(meanstructure = TRUE),
    list(meanstructure = TRUE, fixed.x = FALSE),
    list(meanstructure = TRUE, conditional.x = TRUE)
  )) {
    s <- do.call(centring_setup, c(list(mimic, hs), args))
    expect_identical(centring_moved(s), c("x1~1", "x2~1", "x3~1"))
  }
  s <- centring_setup(mod_mf, dat_mf, meanstructure = TRUE)
  expect_setequal(centring_moved(s), c("y1~1", "y2~1", "y3~1", "m~1"))
  s <- centring_setup(mod_chain, dat_chain, meanstructure = TRUE)
  expect_setequal(centring_moved(s), paste0("y", 2:6, "~1"))
  s <- centring_setup(mod_growth, dat_growth, meanstructure = TRUE)
  expect_setequal(centring_moved(s), paste0("z", 1:3, "~1"))
  # A variable on a feedback loop takes the shift but does not pass it on
  s <- centring_setup(
    "x1 ~ x2 + ageyr; x2 ~ x1 + grade; x3 ~ x2",
    hs,
    meanstructure = TRUE
  )
  expect_setequal(centring_moved(s), c("x1~1", "x2~1"))
})

test_that("The rule leaves models without the fault in raw coordinates", {
  skip_lavaan_internals()
  cfa <- "visual =~ x1 + x2 + x3; textual =~ x4 + x5 + x6"
  expect_null(centring_setup(cfa, hs, meanstructure = TRUE)$spec)
  expect_null(
    centring_setup(
      cfa,
      hs,
      group = "school",
      group.equal = c("loadings", "intercepts")
    )$spec
  )
  expect_null(
    centring_setup(
      "level: 1\n fw =~ y1 + y2 + y3\n level: 2\n fb =~ y1 + y2 + y3",
      lavaan::Demo.twolevel,
      cluster = "cluster"
    )$spec
  )
  expect_null(
    centring_setup(
      "visual <~ x1 + x2 + x3; textual =~ x4 + x5 + x6; textual ~ visual",
      hs,
      meanstructure = TRUE
    )$spec
  )
  # Without a mean structure nothing moves
  expect_null(centring_setup(mimic, hs)$spec)
  # A class whose owner a source of the same class reaches would depend on
  # itself. With the rows in the other order the owner is m, and it is valid.
  dat_sl <- data.frame(x = x_c, m = m_c, y = 3 + 0.4 * m_c + stats::rnorm(n_c))
  s <- centring_setup(
    "y ~ a*1\n m ~ a*1\n m ~ x\n y ~ m",
    dat_sl,
    meanstructure = TRUE
  )
  expect_null(s$spec)
  s <- centring_setup(
    "m ~ a*1\n y ~ a*1\n m ~ x\n y ~ m",
    dat_sl,
    meanstructure = TRUE
  )
  expect_identical(centring_moved(s), "a")
})

test_that("centre_theta() inverts the shift in pars_to_x()", {
  skip_lavaan_internals()
  cases <- list(
    list(mimic, hs, list(meanstructure = TRUE)),
    list(mod_mf, dat_mf, list(meanstructure = TRUE)),
    list(
      mod_mf,
      dat_mg_mf,
      list(group = "g", group.equal = c("loadings", "intercepts"))
    )
  )
  for (cs in cases) {
    s <- do.call(centring_setup, c(cs[1:2], cs[[3]]))
    expect_false(is.null(s$spec))
    thp <- centring_theta(s)
    K <- centring_K(s, length(thp))
    th <- as.numeric(K %*% thp)
    th_c <- centre_theta(th, s$pt)
    expect_false(isTRUE(all.equal(th_c, th)))
    expect_equal(
      as.numeric(pars_to_x(th_c, s$pt)),
      as.numeric(pars_to_x(th, s$pt_raw)),
      tolerance = 1e-12
    )
    expect_equal(
      centre_packed(thp, s$pt, if (ncol(K) < nrow(K)) K),
      th_c[!duplicated(s$pt$free[s$pt$free > 0L])]
    )
  }
})

test_that("A centred coordinate is the implied mean of its variable", {
  skip_lavaan_internals()
  for (cs in list(list(mod_mf, dat_mf), list(mod_chain, dat_chain))) {
    s <- centring_setup(cs[[1]], cs[[2]], meanstructure = TRUE)
    th <- centring_theta(s)
    th_c <- centre_theta(th, s$pt)
    x <- as.numeric(pars_to_x(th, s$pt_raw))
    implied <- lavaan::lav_model_implied(
      lavaan::lav_model_set_parameters(s$fit0@Model, x)
    )
    mu <- stats::setNames(
      as.numeric(implied$mean[[1L]]),
      s$fit0@Model@dimNames[[1L]][[1L]]
    )
    rows <- centring_summary_rows(s$pt)
    thidx <- match(rows, which(s$pt$free > 0L))
    expect_equal(
      th_c[thidx],
      unname(mu[s$pt$lhs[rows]]),
      tolerance = 1e-12
    )
  }
})

test_that("The chain rule of the shift matches differences", {
  skip_lavaan_internals()
  airq <- "Ozone ~ Solar.R + Temp + Wind; Temp ~ Wind"
  cases <- list(
    list(mimic, hs, list(meanstructure = TRUE, fixed.x = FALSE)),
    list(
      airq,
      airquality,
      list(meanstructure = TRUE, fixed.x = FALSE, missing = "ml")
    ),
    list(
      mod_mf,
      dat_mg_mf,
      list(group = "g", group.equal = c("loadings", "intercepts"))
    )
  )
  for (cs in cases) {
    s <- do.call(centring_setup, c(cs[1:2], cs[[3]]))
    pt <- s$pt
    map <- pars_to_x_map(pt)
    thp <- centring_theta(s)
    K <- centring_K(s, length(thp))
    set.seed(2)
    w <- stats::rnorm(length(map$free_rows))
    unpack <- pt$free[map$free_rows]
    L <- function(tp) {
      sum(w * as.numeric(pars_to_x(as.numeric(K %*% tp), pt, map))[unpack])
    }
    th <- as.numeric(K %*% thp)
    x <- pars_to_x(th, pt, map)
    grad <- as.numeric(pars_chain_rule(w, th, x, pt, map) %*% K)
    num <- vapply(
      seq_along(thp),
      function(i) {
        e <- replace(numeric(length(thp)), i, 1e-6)
        (L(thp + e) - L(thp - e)) / 2e-6
      },
      numeric(1)
    )
    expect_equal(grad, num, tolerance = 1e-6)

    # The chain rule of the casewise scores of loo()
    cache <- loo_grad_cache(thp, s$fit0@Model, pt)
    if (ncol(K) == nrow(K)) {
      cache$K <- NULL
    }
    expect_equal(
      as.numeric(loo_chain_rule(matrix(w, 1L), cache)),
      num,
      tolerance = 1e-6
    )
  }
  # The covariance rows take the rounds of the chain rule in the first two
  for (cs in cases[1:2]) {
    s <- do.call(centring_setup, c(cs[1:2], cs[[3]]))
    expect_false(is.null(pars_to_x_map(s$pt)$jcb_rounds))
  }
})

test_that("The draw of its own gives the raw intercepts of pars_to_x()", {
  skip_lavaan_internals()
  airq <- "Ozone ~ Solar.R + Temp + Wind; Temp ~ Wind"
  cases <- list(
    list(mimic, hs, list(meanstructure = TRUE)),
    list(mod_mf, dat_mf, list(meanstructure = TRUE)),
    list(mod_chain, dat_chain, list(meanstructure = TRUE)),
    list(mod_growth, dat_growth, list(meanstructure = TRUE)),
    list(
      airq,
      airquality,
      list(meanstructure = TRUE, fixed.x = FALSE, missing = "ml")
    ),
    list(
      mod_mf,
      dat_mg_mf,
      list(group = "g", group.equal = c("loadings", "intercepts"))
    )
  )
  for (cs in cases) {
    s <- do.call(centring_setup, c(cs[1:2], cs[[3]]))
    pt <- s$pt
    spec <- s$spec
    thp <- centring_theta(s)
    m <- length(thp)
    K <- centring_K(s, m)
    cols <- centring_draw_cols(pt)
    set.seed(3)
    sn <- cbind(
      xi = thp,
      omega = stats::runif(m, 0.05, 0.3),
      alpha = stats::runif(m, -3, 3)
    )
    A <- matrix(stats::rnorm(m * m), m)
    corr <- stats::cov2cor(crossprod(A) + diag(m))
    theta <- centring_own_draw(sn, corr, pt, 40)
    expect_identical(dim(theta), c(40L, length(cols)))

    # The other coordinates do not reach the raw intercepts
    full <- matrix(thp, 40L, m, byrow = TRUE)
    full[, cols] <- theta
    x <- apply_rows(tcrossprod(full, K), pars_to_x, pt = pt)
    theta_mean <- sn_moments(sn[, "xi"], sn[, "omega"], sn[, "alpha"])$mean
    own <- centring_draws(theta, theta_mean, pt)
    expect_equal(
      own$draws,
      unname(x[, spec$packed, drop = FALSE]),
      tolerance = 1e-12
    )
    # The control variate has the expectation of the plain mean
    se <- apply(own$draws, 2L, stats::sd) / sqrt(40)
    expect_lt(max(abs(own$means - colMeans(own$draws)) / se), 4)
  }

  # The mean of x1~1, whose loading is fixed, is exact: its shift is linear in
  # the coefficients, with fixed covariate means.
  s <- centring_setup(mimic, hs, meanstructure = TRUE)
  thp <- centring_theta(s)
  m <- length(thp)
  sn <- cbind(xi = thp, omega = 0.1, alpha = 2)
  theta_mean <- sn_moments(sn[, "xi"], sn[, "omega"], sn[, "alpha"])$mean
  x_mean <- pars_to_x(theta_mean, s$pt)
  means <- vapply(
    c(1, 2),
    function(seed) {
      set.seed(seed)
      theta <- centring_own_draw(sn, diag(m), s$pt, 50)
      centring_draws(theta, theta_mean, s$pt)$means[1L]
    },
    numeric(1)
  )
  expect_equal(means[1L], means[2L], tolerance = 1e-12)
  expect_equal(means[1L], x_mean[[s$spec$packed[1L]]], tolerance = 1e-12)
})

test_that("The draw of its own leaves the random stream as it was", {
  set.seed(1)
  a <- with_rng_kept(stats::rnorm(5))
  after <- stats::rnorm(3)
  set.seed(1)
  expect_identical(after, stats::rnorm(3))
  expect_identical(a[1:3], after)
})

## ----- Fits ------------------------------------------------------------------

fit_mimic <- function(...) {
  suppressWarnings(asem(
    mimic,
    hs,
    meanstructure = TRUE,
    verbose = FALSE,
    silent = TRUE,
    nsamp = 300,
    test = "none",
    ...
  ))
}

pe_row <- function(pe, lhs, op) {
  pe[pe$lhs == lhs & pe$op == op & pe$rhs == "", c("ci.lower", "ci.upper")]
}

test_that("A centred fit reports the raw intercepts from its draws", {
  skip_on_cran()
  set.seed(1)
  fit <- fit_mimic(marginal_method = "gaussian")
  int <- get_inlavaan_internal(fit)
  ints <- c("x1~1", "x2~1", "x3~1")
  expect_identical(centring_stamp(int$partable), ints)
  expect_identical(int$centred, ints)
  expect_true(all(ints %in% colnames(int$summary_draws)))
  expect_true(all(ints %in% drawn_row_names(int)))

  # The fit holds x1~1 at the mean of x1, and reports the raw intercept
  j <- match("x1~1", names(coef(fit)))
  expect_lt(abs(int$theta_star[j] - mean(hs$x1)), 0.1)
  ml <- lavaan::coef(lavaan::sem(mimic, hs, meanstructure = TRUE))
  expect_lt(
    abs(coef(fit)[["x1~1"]] - ml[["x1~1"]]),
    0.3 * int$summary["x1~1", "SD"]
  )
  expect_equal(
    coef(fit)[["x1~1"]],
    mean(int$summary_draws[, "x1~1"])
  )

  # The 90% interval is that of the kept draws, inside the 95% one
  pe90 <- pe_row(parameterestimates(fit, level = 0.9), "x1", "~1")
  pe95 <- pe_row(parameterestimates(fit), "x1", "~1")
  expect_equal(
    unlist(pe90, use.names = FALSE),
    unname(stats::quantile(int$summary_draws[, "x1~1"], c(0.05, 0.95)))
  )
  expect_gt(pe90$ci.lower, pe95$ci.lower)
  expect_lt(pe90$ci.upper, pe95$ci.upper)
})

test_that("The means of centred intercepts carry little Monte Carlo error", {
  skip_on_cran()
  fits <- lapply(1:2, function(seed) {
    set.seed(seed)
    fit_mimic(marginal_method = "gaussian")
  })
  cf <- vapply(fits, coef, numeric(length(coef(fits[[1]]))))
  # x1 has the fixed loading, so its shift is linear and its mean exact
  expect_equal(cf["x1~1", 1], cf["x1~1", 2], tolerance = 1e-10)
  # With the plain mean of 300 draws, these differ by about 9% of an SD
  ints <- c("x2~1", "x3~1")
  sds <- get_inlavaan_internal(fits[[1]], "summary")[ints, "SD"]
  expect_lt(max(abs(cf[ints, 1] - cf[ints, 2]) / sds), 0.05)
})

test_that("The quantiles of centred intercepts come from many draws", {
  skip_on_cran()
  ints <- c("x1~1", "x2~1", "x3~1")
  summ <- lapply(1:2, function(seed) {
    set.seed(seed)
    s <- get_inlavaan_internal(fit_mimic(), "summary")
    as.matrix(s[ints, c("SD", "2.5%", "97.5%")])
  })
  # From the 300 draws of the fit, the 2.5% points of these two seeds differed
  # by up to 0.11 SDs. From the draw of their own, by up to 0.04.
  expect_lt(max(abs(summ[[1]] - summ[[2]]) / summ[[1]][, "SD"]), 0.06)
})

test_that("A centred fit keeps its draw of its own with the other draws", {
  skip_on_cran()
  set.seed(1)
  fit <- suppressWarnings(asem(
    paste(mimic, "; x2 ~~ x3"),
    hs,
    meanstructure = TRUE,
    verbose = FALSE,
    silent = TRUE,
    nsamp = 300,
    test = "none",
    marginal_method = "gaussian"
  ))
  draws <- get_inlavaan_internal(fit, "summary_draws")
  expect_identical(nrow(draws), centring_nsamp)
  expect_equal(
    unname(colSums(is.finite(draws[, c("x2~~x3", "x1~1")]))),
    c(300, centring_nsamp)
  )
  pe90 <- parameterestimates(fit, level = 0.9)
  cov90 <- pe90[pe90$lhs == "x2" & pe90$op == "~~" & pe90$rhs == "x3", ]
  expect_equal(
    c(cov90$ci.lower, cov90$ci.upper),
    unname(stats::quantile(draws[1:300, "x2~~x3"], c(0.05, 0.95)))
  )
})

test_that("A centred fit needs none of the nsamp draws", {
  one_draw <- function(model) {
    asem(
      model,
      hs,
      meanstructure = TRUE,
      silent = TRUE,
      nsamp = 1,
      test = "none"
    )
  }
  # The free covariance needs the draws
  err <- expect_error(
    one_draw(paste(mimic, "; x2 ~~ x3")),
    class = "inlavaan_nsamp"
  )
  expect_match(conditionMessage(err), "at least 2", fixed = TRUE)
  skip_on_cran()
  set.seed(1)
  fit <- suppressWarnings(one_draw(mimic))
  summ <- get_inlavaan_internal(fit, "summary")
  expect_true(all(is.finite(as.matrix(summ[c("x1~1", "x2~1", "x3~1"), 1:7]))))
})

test_that("Prior draws of a centred fit hold the raw intercepts", {
  skip_on_cran()
  set.seed(1)
  fit <- fit_mimic(marginal_method = "gaussian")
  set.seed(2)
  draws <- sampling(fit, type = "lavaan", nsamp = 200, prior = TRUE)
  expect_true(all(is.finite(draws)))
  # The prior of x1~1 is normal(0, 32), and its draws do not move with the
  # coefficients.
  expect_lt(abs(mean(draws[, "x1~1"])), 10)
  expect_gt(stats::sd(draws[, "x1~1"]), 22)
  expect_lt(stats::sd(draws[, "x1~1"]), 42)
  # The theta draws hold the centred coordinate of x1~1
  set.seed(2)
  th <- sampling(fit, type = "theta", nsamp = 200, prior = TRUE)
  expect_false(isTRUE(all.equal(th[, "x1~1"], draws[, "x1~1"])))
})

test_that("A centred fit with skew-normal marginals fits its draws", {
  skip_on_cran()
  set.seed(1)
  fit <- fit_mimic()
  int <- get_inlavaan_internal(fit)
  m <- length(int$theta_star)
  expect_true("x1~1" %in% sn_fitted_names(int$approx_data, m))
  expect_false("x1~1" %in% colnames(int$summary_draws))
  ad <- int$approx_data[m + match("x1~1", rownames(int$approx_data)[-(1:m)]), ]
  pe90 <- pe_row(parameterestimates(fit, level = 0.9), "x1", "~1")
  expect_equal(
    unlist(pe90, use.names = FALSE),
    qsnorm(c(0.05, 0.95), xi = ad[["xi"]], omega = ad[["omega"]], ad[["alpha"]])
  )
  # The gradient at the mode is the gradient of the posterior
  expect_lt(diagnostics(fit)[["grad_gap_max"]], 0.1)
})

test_that("Far covariates no longer inflate the implied means", {
  skip_on_cran()
  # With ageyr near 13, the raw intercepts and the path from the covariates
  # are almost collinear. The implied means should be as precise as the
  # sample means, and pD close to the 11 free parameters.
  set.seed(1)
  fit <- suppressWarnings(asem(
    mimic,
    hs,
    conditional.x = TRUE,
    verbose = FALSE,
    silent = TRUE,
    nsamp = 300,
    test = "dic"
  ))
  int <- get_inlavaan_internal(fit)
  set.seed(2)
  xs <- sampling(fit, type = "lavaan", nsamp = 1000)
  mu <- t(apply(xs, 1, function(x) {
    implied <- lavaan::lav_model_implied(
      lavaan::lav_model_set_parameters(int$lavmodel, x)
    )
    implied_block_moments(implied, 1L, int$lavmodel, int$lavsamplestats)$mean[
      1:3
    ]
  }))
  se <- apply(hs[, c("x1", "x2", "x3")], 2, stats::sd) / sqrt(nrow(hs))
  expect_lt(max(abs(apply(mu, 2, stats::sd) / se - 1)), 0.15)
  expect_lt(abs(int$DIC$pD - 11), 2)
})

test_that("centring = FALSE keeps every intercept raw", {
  skip_on_cran()
  set.seed(1)
  fit <- fit_mimic(
    marginal_method = "gaussian",
    control = inlavaan_control(centring = FALSE)
  )
  pt <- get_inlavaan_internal(fit, "partable")
  expect_null(attr(pt, "centring"))
  expect_identical(centring_stamp(pt), character(0))
  expect_identical(get_inlavaan_internal(fit, "centred"), character(0))

  # A model without the fault gives the same fit either way
  cfa_fit <- function(centring) {
    set.seed(1)
    acfa(
      "visual =~ x1 + x2 + x3",
      hs,
      meanstructure = TRUE,
      verbose = FALSE,
      silent = TRUE,
      nsamp = 3,
      test = "none",
      marginal_method = "gaussian",
      control = list(centring = centring)
    )
  }
  on <- cfa_fit(TRUE)
  off <- cfa_fit(FALSE)
  expect_null(attr(get_inlavaan_internal(on, "partable"), "centring"))
  expect_identical(coef(on), coef(off))
  expect_identical(
    get_inlavaan_internal(on, "theta_star"),
    get_inlavaan_internal(off, "theta_star")
  )
})

test_that("The saturated-means fast path is off for a centred fit", {
  skip_lavaan_internals()
  fit0 <- lavaan::cfa(
    "visual =~ x1 + x2 + x3",
    hs,
    meanstructure = TRUE,
    do.fit = FALSE,
    ceq.simple = TRUE
  )
  pt <- inlavaanify_partable(
    fit0@ParTable,
    priors_for(),
    fit0@Data,
    fit0@Options
  )
  args <- list(pt, fit0@Model, fit0@SampleStats, fit0@Data, FALSE)
  expect_false(is.null(do.call(saturated_mean_idx, args)))
  attr(pt, "centring") <- list(int_rows = integer(0))
  args[[1L]] <- pt
  expect_null(do.call(saturated_mean_idx, args))
})

test_that("update() warm-starts only in the same coordinates", {
  skip_on_cran()
  iterations <- function(fit) get_inlavaan_internal(fit, "opt")$iterations
  theta <- function(fit) get_inlavaan_internal(fit, "theta_star_novbc")
  fit <- asem(
    mimic,
    hs,
    meanstructure = TRUE,
    silent = TRUE,
    nsamp = 3,
    test = "none",
    marginal_method = "gaussian"
  )
  cold <- update(fit, start = NULL)
  # A centred fit warm-starts a centred refit
  expect_lt(iterations(update(fit, nsamp = 5)), iterations(cold))

  # A fit whose intercepts were all raw, as one made by INLAvaan 0.4.0
  old <- fit
  attr(old@external$inlavaan_internal$partable, "centring") <- NULL
  expect_identical(theta(update(old)), theta(cold))
  expect_identical(iterations(update(old)), iterations(cold))

  # The switch turned off: the fit of a cold start without centring
  off <- update(fit, control = list(centring = FALSE))
  off_cold <- asem(
    mimic,
    hs,
    meanstructure = TRUE,
    silent = TRUE,
    nsamp = 3,
    test = "none",
    marginal_method = "gaussian",
    control = list(centring = FALSE)
  )
  expect_identical(theta(off), theta(off_cold))
  expect_identical(iterations(off), iterations(off_cold))
})

test_that("The priors and tethers of a wiggle fit read the raw intercepts", {
  skip_on_cran()
  fit_wig <- function(centring) {
    set.seed(1)
    asem(
      "visual =~ x1 + x2 + x3; visual ~ ageyr",
      lavaan::HolzingerSwineford1939,
      group = "school",
      group.equal = c("loadings", "intercepts"),
      wiggle = "intercepts",
      wiggle.sd = 0.05,
      silent = TRUE,
      nsamp = 300,
      test = "none",
      marginal_method = "gaussian",
      control = list(centring = centring)
    )
  }
  fit <- fit_wig(TRUE)
  int <- get_inlavaan_internal(fit)
  pt <- int$partable
  spec <- attr(pt, "centring")
  # The anchors in group 1, and the followers and the latent mean in group 2
  expect_identical(
    spec$stamp,
    c(".p10.", ".p11.", ".p12.", "x1~1.g2", "x2~1.g2", "x3~1.g2", "visual~1.g2")
  )

  # The prior, tethers included, at matching points of the two coordinates
  K <- int$lavmodel@ceq.simple.K
  cache <- prepare_priors_for_optim(pt)
  map <- pars_to_x_map(pt)
  prior_at <- function(th) {
    x <- pars_to_x(as.numeric(K %*% th), pt, map)
    prior_logdens_vectorized(centring_prior_pars(th, x, spec), cache)
  }
  th_raw <- int$theta_star
  th_raw[spec$packed] <- coef(fit)[spec$stamp]
  th <- centre_packed(th_raw, pt, K)
  expect_equal(prior_at(th), prior_logdens_vectorized(th_raw, cache))

  # Its gradient in the centred coordinates matches differences
  x <- pars_to_x(as.numeric(K %*% th), pt, map)
  grad <- centring_prior_grad(
    prior_grad_vectorized(centring_prior_pars(th, x, spec), cache),
    x,
    spec,
    K
  )
  num <- vapply(
    seq_along(th),
    function(i) {
      e <- replace(numeric(length(th)), i, 1e-6)
      (prior_at(th + e) - prior_at(th - e)) / 2e-6
    },
    numeric(1)
  )
  expect_equal(grad, num, tolerance = 1e-6)

  # The fit: the gradient is exact, and the wiggle of x1~1 as without centring
  expect_lt(diagnostics(fit)[["grad_gap_max"]], 0.1)
  wiggle_sd <- function(fit) {
    set.seed(2)
    xs <- sampling(fit, type = "lavaan", nsamp = 1000)
    stats::sd(xs[, "x1~1.g2"] - xs[, ".p10."])
  }
  expect_lt(abs(log(wiggle_sd(fit) / wiggle_sd(fit_wig(FALSE)))), 0.15)
})

test_that("a loading and a regression between one pair turn centring off", {
  fit_dup <- cheap_fit(
    "visual =~ x1 + x2 + x3\n x1 ~ visual",
    meanstructure = TRUE
  )
  expect_s4_class(fit_dup, "INLAvaan")
})
