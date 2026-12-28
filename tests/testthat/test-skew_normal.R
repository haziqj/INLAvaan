test_that("SN fit fixed temp", {
  x_grid <- seq(-2, 5, length.out = 21)
  y_log <- sapply(x_grid, function(x) {
    dsnorm(x, xi = 1, omega = 1, alpha = 5, log = TRUE)
  })
  y_log <- y_log - max(y_log) # normalise to have maximum at zero

  res <- fit_skew_normal(x_grid, y_log, temp = 1)
  expect_equal(res$xi, 1)
  expect_equal(res$omega, 1)
  expect_equal(res$alpha, 5)
})

test_that("fit_skew_normal() fixes the temperature at 1 by default", {
  x_grid <- seq(-2, 5, length.out = 31)
  y_log <- dsnorm(x_grid, xi = 1, omega = 1, alpha = 5, log = TRUE)
  y_log <- y_log - max(y_log)

  res <- fit_skew_normal(x_grid, y_log)
  expect_named(res, c("xi", "omega", "alpha", "logC", "nmad"))
  expect_identical(res, fit_skew_normal(x_grid, y_log, temp = 1))
  expect_equal(c(res$xi, res$omega, res$alpha), c(1, 1, 5))
  expect_lt(res$nmad, 1e-8)
})

test_that("Skew-normal sample fit is scale-equivariant", {
  set.seed(1)
  d <- 4 / sqrt(17)
  y <- d * abs(rnorm(500)) + sqrt(1 - d^2) * rnorm(500)
  ref <- fit_skew_normal_samp(y)
  expect_gt(ref$alpha, 2)
  for (s in c(1e-2, 1e-4)) {
    res <- fit_skew_normal_samp(s * y)
    expect_equal(res$alpha, ref$alpha, tolerance = 1e-5)
    expect_equal(
      c(res$xi, res$omega) / s,
      c(ref$xi, ref$omega),
      tolerance = 1e-5
    )
  }
})

test_that("Skew-normal sample fit does not stall at alpha = 0", {
  # Draws with skewness about 0.3. A single start at alpha = 0 stalled at
  # alpha of about 0.01, with a log-likelihood about 7.5 below the optimum.
  set.seed(288)
  d <- 1.5 / sqrt(1 + 1.5^2)
  y <- d * abs(rnorm(1000)) + sqrt(1 - d^2) * rnorm(1000)
  yc <- y - mean(y)
  expect_equal(mean(yc^3) / mean(yc^2)^1.5, 0.3, tolerance = 0.05)

  loglik <- function(p) sum(dsnorm(y, p$xi, p$omega, p$alpha, log = TRUE))
  res <- fit_skew_normal_samp(y)
  normal <- list(xi = mean(y), omega = sqrt(mean(yc^2)), alpha = 0)
  expect_gt(res$alpha, 1)
  expect_gt(loglik(res) - loglik(normal), 7)

  # Draws with the opposite skew give the mirror image
  neg <- fit_skew_normal_samp(-y)
  expect_equal(
    c(-neg$xi, neg$omega, -neg$alpha),
    unlist(res),
    ignore_attr = TRUE
  )
})

test_that("Skew-normal sample fit is stable under a little noise", {
  # On these draws, noise of 1e-3 SD tipped a single start at alpha = 0
  # between alpha of about 0.01 and the optimum.
  d <- 1 / sqrt(2)
  for (seed in c(18, 37, 217)) {
    set.seed(seed)
    y <- d * abs(rnorm(1000)) + sqrt(1 - d^2) * rnorm(1000)
    y_noisy <- y + 1e-3 * rnorm(1000)
    alpha <- fit_skew_normal_samp(y)$alpha
    alpha_noisy <- fit_skew_normal_samp(y_noisy)$alpha
    expect_gt(min(alpha, alpha_noisy), 0.5)
    expect_equal(alpha_noisy, alpha, tolerance = 0.01)
  }
})

test_that("Skew-normal sample fit keeps the mirrored start when it is better", {
  # Heavy-tailed draws with a sample skewness of about -0.007. The moment-based
  # start, with negative skew, reaches alpha of about -0.63. The mirrored start
  # reaches alpha of about 0.66, with a log-likelihood about 0.006 larger.
  set.seed(306061)
  y <- rt(4000, 8)
  yc <- y - mean(y)
  expect_lt(mean(yc^3) / mean(yc^2)^1.5, 0)

  # The best fit with alpha >= 0 and the best fit with alpha <= 0
  nll <- function(par) -sum(dsnorm(y, par[1], exp(par[2]), par[3], log = TRUE))
  start <- c(mean(y), log(sd(y)), 0)
  pos <- nlminb(start + c(-0.5, 0, 0.5), nll, lower = c(-Inf, -Inf, 0))
  neg <- nlminb(start + c(0.5, 0, -0.5), nll, upper = c(Inf, Inf, 0))
  expect_gt(neg$objective - pos$objective, 0.003)
  expect_lt(neg$par[3], -0.5)

  # The fit returns the larger likelihood, with positive skew
  res <- fit_skew_normal_samp(y)
  loglik <- sum(dsnorm(y, res$xi, res$omega, res$alpha, log = TRUE))
  expect_gt(loglik + neg$objective, 0.003)
  expect_equal(loglik, -pos$objective, tolerance = 1e-8)
  expect_equal(res$alpha, pos$par[3], tolerance = 1e-3)
})

test_that("Skew-normal sample fit has the right gradient and Hessian", {
  skip_if_not_installed("numDeriv")
  set.seed(1)
  z <- rt(200, 5)
  nll <- sn_samp_nll(z)
  ref <- function(par) -sum(dsnorm(z, par[1], exp(par[2]), par[3], log = TRUE))
  pars <- list(c(0.1, -0.2, 0.7), c(-0.3, 0.1, -3), c(0, 0, 0), c(0.5, 0.3, 12))
  for (par in pars) {
    expect_equal(nll$fn(par), ref(par), tolerance = 1e-12)
    expect_equal(nll$gr(par), numDeriv::grad(ref, par), tolerance = 1e-6)
    expect_equal(nll$hs(par), numDeriv::jacobian(nll$gr, par), tolerance = 1e-6)
  }

  # The second differences of the log-likelihood are off by 3e-5 at alpha = 0,
  # close to the tolerance, so this check runs in CI only.
  skip_on_cran()
  for (par in pars) {
    expect_equal(nll$hs(par), numDeriv::hessian(ref, par), tolerance = 1e-4)
  }
})

test_that("Skew-normal sample fit has a stable Hessian when alpha u is very negative", {
  skip_if_not_installed("numDeriv")
  # The gap x + r of the Mills ratio r at x = -t against its asymptotic series
  t <- 10^(2:6)
  expect_equal(
    sn_mills_gap(t),
    1 / t - 2 / t^3 + 10 / t^5 - 74 / t^7,
    tolerance = 1e-12
  )

  # Points where alpha u reaches about -5e4, -8e5 and -4e6. With the direct
  # form -r (alpha u + r) of the derivative of r, which has the wrong sign at
  # alpha u = -1e5, the Hessian is 75% and 100% off at the first two points.
  set.seed(1)
  z <- rt(200, 5)
  nll <- sn_samp_nll(z)
  pars <- list(c(0.1, -0.2, 1e4), c(0.1, -0.2, -1e5), c(0, 0, 1e6))
  # The wrong sign is far outside 1e-6. The differences of the gradient are off
  # by 8e-10 here, which the libm of another platform can move, so the tight
  # check runs in CI only.
  for (par in pars) {
    expect_equal(nll$hs(par), numDeriv::jacobian(nll$gr, par), tolerance = 1e-6)
  }
  skip_on_cran()
  for (par in pars) {
    expect_equal(nll$hs(par), numDeriv::jacobian(nll$gr, par), tolerance = 1e-8)
  }
})

# Record the starts that fit_skew_normal_samp() runs. A function in `fake`, at
# the position of a start, replaces the fit from that start.
local_record_starts <- function(fake = list(), env = parent.frame()) {
  rec <- new.env()
  rec$starts <- list()
  local_mocked_bindings(
    sn_samp_nlminb = function(start, nll) {
      i <- length(rec$starts) + 1
      rec$starts[[i]] <- start
      if (i <= length(fake) && is.function(fake[[i]])) {
        return(fake[[i]](nll))
      }
      stats::nlminb(start, nll$fn, nll$gr, nll$hs)
    },
    .env = env
  )
  rec
}

# The fits from all three starts of fit_skew_normal_samp(), and the result
# from the best of them
all_three_fits <- function(y) {
  m <- stats::median(y)
  s <- stats::sd(y)
  z <- (y - m) / s
  nll <- sn_samp_nll(z)
  zc <- z - mean(z)
  d0 <- sn_delta_from_skew(mean(zc^3) / mean(zc^2)^1.5)
  if (abs(d0) < 0.2) {
    d0 <- 0.5
  }
  starts <- lapply(c(d0, -d0), function(d) {
    om <- 1 / sqrt(1 - 2 * d^2 / pi)
    c(mean(z) - om * d * sqrt(2 / pi), log(om), d / sqrt(1 - d^2))
  })
  fits <- lapply(c(starts, list(c(0, 0, 0))), function(st) {
    stats::nlminb(st, nll$fn, nll$gr, nll$hs)
  })
  to_list <- function(f) {
    list(xi = m + s * f$par[1], omega = s * exp(f$par[2]), alpha = f$par[3])
  }
  best <- fits[[which.min(vapply(fits, `[[`, 0, "objective"))]]
  list(fits = fits, best = to_list(best), to_list = to_list)
}

test_that("Skew-normal sample fit skips the third start on opposite sides", {
  # The fits from the two mirrored starts end at alpha of about -0.63 and 0.66,
  # so the fit from alpha = 0 does not run. It would not improve the result.
  set.seed(306061)
  y <- rt(4000, 8)
  ref <- all_three_fits(y)
  alphas <- vapply(ref$fits, function(f) f$par[3], 0)
  expect_lt(alphas[1] * alphas[2], 0)

  rec <- local_record_starts()
  res <- fit_skew_normal_samp(y)
  expect_length(rec$starts, 2)
  expect_false(any(vapply(rec$starts, function(st) all(st == 0), TRUE)))
  expect_equal(res, ref$best)
})

test_that("Skew-normal sample fit runs the third start on the same side", {
  # The fits from the two mirrored starts both end at alpha of about -1.31, so
  # the fit from alpha = 0 also runs. The result is the best of the three.
  set.seed(17)
  y <- rt(50, 5) + 0.3 * abs(rnorm(50))
  ref <- all_three_fits(y)
  alphas <- vapply(ref$fits, function(f) f$par[3], 0)
  expect_gte(alphas[1] * alphas[2], 0)

  rec <- local_record_starts()
  res <- fit_skew_normal_samp(y)
  expect_length(rec$starts, 3)
  expect_identical(rec$starts[[3]], c(0, 0, 0))
  expect_equal(res, ref$best)
})

test_that("Skew-normal sample fit keeps the third start when it wins", {
  # The fits from the two mirrored starts are replaced by fits that stall near
  # alpha = 0 on the same side, so the fit from alpha = 0 runs and wins.
  set.seed(17)
  y <- rt(50, 5) + 0.3 * abs(rnorm(50))
  ref <- all_three_fits(y)
  stall <- function(alpha) {
    function(nll) {
      par <- c(0, 0, alpha)
      list(par = par, objective = nll$fn(par))
    }
  }
  rec <- local_record_starts(list(stall(0.01), stall(0.02)))
  res <- fit_skew_normal_samp(y)
  expect_length(rec$starts, 3)
  expect_equal(res, ref$to_list(ref$fits[[3]]))
})

test_that("Skew-normal sample fit falls back when a fit is not finite", {
  set.seed(17)
  y <- rt(50, 5) + 0.3 * abs(rnorm(50))
  ref <- all_three_fits(y)
  nan_fit <- function(nll) list(par = rep(NaN, 3), objective = NaN)

  # A non-finite first fit runs the third start, and the best finite fit wins
  rec <- local_record_starts(list(nan_fit))
  res <- fit_skew_normal_samp(y)
  expect_length(rec$starts, 3)
  objs <- vapply(ref$fits[2:3], `[[`, 0, "objective")
  expect_equal(res, ref$to_list(ref$fits[[which.min(objs) + 1]]))

  # With no finite fit, the result is the third start, alpha = 0
  rec <- local_record_starts(list(nan_fit, nan_fit, nan_fit))
  res <- fit_skew_normal_samp(y)
  expect_length(rec$starts, 3)
  expect_equal(
    res,
    list(xi = stats::median(y), omega = stats::sd(y), alpha = 0)
  )
})

test_that("Skew-normal sample fit warns when the draws cannot be fitted", {
  # Draws that do not vary give the point mass, with alpha = 0
  expect_warning(res <- fit_skew_normal_samp(rep(3, 100)), "must vary")
  expect_identical(res, list(xi = 3, omega = 0, alpha = 0))

  # One draw, or draws with NA, give NA, and draws with Inf give NaN
  set.seed(1)
  y <- rnorm(99)
  na <- list(xi = NA_real_, omega = NA_real_, alpha = 0)
  expect_warning(res <- fit_skew_normal_samp(3), "must vary")
  expect_identical(res, na)
  expect_warning(res <- fit_skew_normal_samp(c(y, NA)), "must vary")
  expect_identical(res, na)
  expect_warning(res <- fit_skew_normal_samp(c(y, Inf)), "must vary")
  expect_identical(res, list(xi = NaN, omega = NaN, alpha = 0))
})

test_that("Posterior modes are accurate on a small scale", {
  set.seed(1)
  d <- 4 / sqrt(17)
  y <- d * abs(rnorm(500)) + sqrt(1 - d^2) * rnorm(500)
  ref <- summarise_samples_sn(y)$summary[["Mode"]]
  for (s in c(1e-2, 1e-4)) {
    res <- summarise_samples_sn(s * y)$summary[["Mode"]]
    expect_equal(res / s, ref, tolerance = 1e-5)
  }

  # A log-normal marginal with median 1e-3 has its mode at exp(m - v)
  m <- log(1e-3)
  v <- 0.3^2
  res <- post_marg_marggaus(
    j = 1,
    g = log,
    g_prime = function(x) 1 / x,
    ginv = exp,
    ginv_prime = exp,
    theta_star = m,
    Omega = matrix(v)
  )$summary
  expect_equal(unname(res["Mode"]), exp(m - v), tolerance = 1e-6)
})

test_that("Gaussian marginal moments are taken on the original scale", {
  m <- 0.5
  s <- 0.3
  res <- post_marg_marggaus(
    j = 1,
    g = log,
    g_prime = function(x) 1 / x,
    ginv = exp,
    ginv_prime = exp,
    theta_star = m,
    Omega = matrix(s^2)
  )$summary
  expect_equal(unname(res["Mean"]), exp(m + s^2 / 2))
  expect_equal(unname(res["SD"]), sqrt((exp(s^2) - 1) * exp(2 * m + s^2)))
  expect_equal(unname(res["50%"]), exp(m))
})

test_that("psnorm() reduces to pnorm() when there is no skew", {
  q <- seq(-5, 5, by = 0.25)
  expect_equal(psnorm(q), stats::pnorm(q))
  expect_equal(
    psnorm(q, lower_tail = FALSE),
    stats::pnorm(q, lower.tail = FALSE)
  )
  expect_equal(
    psnorm(q, xi = 1.5, omega = 0.4),
    stats::pnorm(q, mean = 1.5, sd = 0.4)
  )
  expect_equal(
    psnorm(q, xi = 1.5, omega = 0.4, lower_tail = FALSE),
    stats::pnorm(q, mean = 1.5, sd = 0.4, lower.tail = FALSE)
  )
})

test_that("psnorm() upper tail is the reflected lower tail", {
  q <- seq(-5, 5, by = 0.25)
  expect_equal(psnorm(q, 0, 1, 3), 1 - psnorm(-q, 0, 1, -3))
  expect_equal(psnorm(q, 0, 1, 3, lower_tail = FALSE), psnorm(-q, 0, 1, -3))
  # A far tail must not be computed as the difference of two numbers close
  # to one, so the symmetric pair adds up to the Gaussian answer exactly.
  expect_identical(
    psnorm(-4) + psnorm(4, lower_tail = FALSE),
    2 * stats::pnorm(-4)
  )
})

test_that("owen_t() matches its closed form at h = 0", {
  a <- c(-5, -1, -0.3, 0, 0.3, 1, 5)
  expect_equal(owen_t(0, a), atan(a) / (2 * pi))
})

test_that("psnorm() matches sn::psn() to machine precision", {
  skip_if_not_installed("sn")
  q <- seq(-6, 6, by = 0.25)
  for (alpha in c(-6, -1, 0, 1, 6)) {
    ref <- sn::psn(q, xi = 0, omega = 1, alpha = alpha)
    expect_equal(psnorm(q, 0, 1, alpha), ref, tolerance = 1e-12)
    expect_equal(
      psnorm(q, 0, 1, alpha, lower_tail = FALSE),
      1 - ref,
      tolerance = 1e-12
    )
  }
})

test_that("psnorm() returns NA for a degenerate scale", {
  expect_true(is.na(psnorm(1, 0, 0, 1)))
  expect_true(is.na(psnorm(1, 0, NA, 1)))
  expect_true(is.na(psnorm(1, 0, -1, 1)))
  expect_true(is.na(psnorm(NA, 0, 1, 1)))
})

test_that("psnorm() is 0 and 1 at the infinite ends", {
  expect_identical(psnorm(c(-Inf, Inf), 0, 1, 3), c(0, 1))
  expect_identical(psnorm(c(-Inf, Inf), 0, 1, 3, lower_tail = FALSE), c(1, 0))
})

test_that("qsnorm() inverts psnorm(), also far out in the tails", {
  p <- c(1e-10, 1e-4, 0.025, 0.5, 0.975, 1 - 1e-4)
  upper <- p > 0.5
  worst <- numeric(0)
  for (alpha in c(-20, -2, -0.5, 0, 0.5, 2, 20)) {
    q <- qsnorm(p, xi = 1, omega = 2, alpha = alpha)
    # Each smaller tail probability comes back to a small relative error
    tail_p <- ifelse(upper, 1 - p, p)
    tail_q <- ifelse(
      upper,
      psnorm(q, xi = 1, omega = 2, alpha = alpha, lower_tail = FALSE),
      psnorm(q, xi = 1, omega = 2, alpha = alpha)
    )
    worst[[as.character(alpha)]] <- max(abs(tail_q / tail_p - 1))
    expect_lt(worst[[as.character(alpha)]], 1e-5)
  }
  expect_equal(qsnorm(p), stats::qnorm(p))

  # At p = 1e-10 and alpha = 20, psnorm() cancels to a relative error of
  # 8e-8, which the rounding of another platform can move. The tight bound
  # runs in CI only.
  skip_on_cran()
  expect_lt(max(worst), 1e-6)
})

test_that("qsnorm() matches sn::qsn()", {
  skip_if_not_installed("sn")
  p <- c(1e-6, 0.025, 0.5, 0.975, 1 - 1e-6)
  alphas <- c(-6, -1, 1, 6)
  refs <- lapply(alphas, function(alpha) {
    sn::qsn(p, xi = 0.5, omega = 2, alpha = alpha, tol = 1e-12)
  })
  for (i in seq_along(alphas)) {
    expect_equal(qsnorm(p, 0.5, 2, alphas[i]), refs[[i]], tolerance = 1e-7)
  }

  # sn::qsn() itself is off by up to 1e-7 in probability at p = 1e-6, which
  # leaves a gap of 5e-10 here, half the tolerance. The tight check runs in
  # CI only, since the gap depends on the version of sn.
  skip_on_cran()
  for (i in seq_along(alphas)) {
    expect_equal(qsnorm(p, 0.5, 2, alphas[i]), refs[[i]], tolerance = 1e-9)
  }
})

test_that("qsnorm() gives the infinite ends and NA outside [0, 1]", {
  expect_identical(qsnorm(c(0, 1), 0, 1, 2), c(-Inf, Inf))
  expect_true(all(is.na(qsnorm(c(-0.1, NA, 1.1), 0, 1, 2))))
  expect_true(is.na(qsnorm(0.5, 0, 0, 2)))
})

test_that("inlavaan() checks the threshold and the grid of the scans", {
  skip_on_cran()
  local_deprecation_warnings()
  fit_with <- function(...) {
    acfa(
      "visual =~ x1 + x2 + x3",
      lavaan::HolzingerSwineford1939,
      silent = TRUE,
      test = "none",
      nsamp = 3,
      ...
    )
  }
  for (bad in list(0, 2, -Inf, NA, NA_real_, c(-6, -4), "-6")) {
    expect_error(fit_with(control = list(log_threshold = bad)), "log_threshold")
    # The deprecated argument is checked under its own name
    expect_error(fit_with(sn_fit_logthresh = bad), "sn_fit_logthresh")
  }
  for (bad in list(6, 0, Inf, NA, NA_real_, c(21, 31), "21")) {
    expect_error(fit_with(control = list(n_grid = bad)), "n_grid")
    err <- expect_error(fit_with(sn_fit_ngrid = bad), "sn_fit_ngrid")
    expect_false(inherits(err, "inlavanilla_error"))
  }
  expect_no_error(fit_with(control = list(n_grid = 7)))
  expect_no_error(fit_with(sn_fit_ngrid = 7))
  # The temperature is always 1, and sn_fit_temp has no effect
  expect_no_error(fit_with(sn_fit_temp = NA))
})

test_that("Skew-normal marginal quantiles are exact", {
  skip_if_not_installed("sn")
  probs <- c(0.025, 0.25, 0.5, 0.75, 0.975)
  qcols <- c("2.5%", "25%", "50%", "75%", "97.5%")
  for (alpha in c(-6, -2, 0.5, 2, 6)) {
    res <- post_marg_skewnorm(
      j = 1,
      theta_star = 0.2,
      Omega = matrix(0.09),
      sn_params = cbind(xi = 0.2, omega = 0.3, alpha = alpha)
    )$summary
    expect_equal(
      unname(res[qcols]),
      sn::qsn(probs, 0.2, 0.3, alpha, tol = 1e-12),
      tolerance = 1e-8
    )
  }
  # The quantiles of a skew-normal fitted to draws
  set.seed(1)
  y <- stats::rgamma(500, shape = 3)
  res <- summarise_samples_sn(y)
  snp <- res$sn_params
  expect_equal(
    unname(res$summary[qcols]),
    sn::qsn(probs, snp[["xi"]], snp[["omega"]], snp[["alpha"]], tol = 1e-12),
    tolerance = 1e-8
  )
})

# Mean and SD of ginv(theta) for theta ~ SN(xi, omega, alpha) by adaptive
# quadrature. The pieces follow the layer of pnorm(alpha * z) at zero, and the
# moments are taken about ginv(xi), so that the variance does not cancel.
sn_moments_ref <- function(ginv, xi, omega, alpha) {
  breaks <- c(-12, -8, -4, -2, -1, 0, 1, 2, 4, 8, 12)
  if (alpha != 0) {
    breaks <- c(breaks, c(-8.5, -4, -2, -1, 1, 2, 4, 8.5) / abs(alpha))
  }
  breaks <- sort(unique(breaks))
  centre <- ginv(xi)
  moment <- function(k) {
    f <- function(z) {
      2 * dnorm(z) * pnorm(alpha * z) * (ginv(xi + omega * z) - centre)^k
    }
    pieces <- vapply(
      seq_len(length(breaks) - 1),
      function(i) {
        stats::integrate(
          f,
          breaks[i],
          breaks[i + 1],
          rel.tol = 1e-13,
          abs.tol = 0,
          subdivisions = 1000L
        )$value
      },
      numeric(1)
    )
    sum(pieces)
  }
  m1 <- moment(1)
  c(Mean = centre + m1, SD = sqrt(moment(2) - m1^2))
}

sn_marginal_moments <- function(xi, omega, alpha, transform) {
  tf <- switch(
    transform,
    identity = partable_transform_funcs("lambda"),
    log = partable_transform_funcs("psi_var"),
    atanh = partable_transform_funcs("psi_cor")
  )
  post_marg_skewnorm(
    j = 1,
    g = tf$g,
    g_prime = tf$g_prime,
    ginv = tf$ginv,
    ginv_prime = tf$ginv_prime,
    transform = transform,
    theta_star = sn_moments(xi, omega, alpha)$mean,
    Omega = matrix(sn_moments(xi, omega, alpha)$sd^2),
    sn_params = cbind(xi = xi, omega = omega, alpha = alpha)
  )$summary[c("Mean", "SD")]
}

test_that("Skew-normal marginal means and SDs are exact", {
  # exp(theta) for theta ~ SN(0, omega, alpha), from its moment generating
  # function in 80-digit arithmetic
  ref_exp <- rbind(
    c(1, -10, 5.2712615874084393e-1, 2.5756651668205342e-1),
    c(2, -10, 3.4420249774460390e-1, 2.9466870196530277e-1),
    c(3, -50, 2.4350691470517611e-1, 2.6687757176872820e-1),
    c(0.2, 5, 1.1788229916992040, 1.5552755299484347e-1),
    c(1e-3, 3, 1.0007574400216600, 6.5412226584415419e-4),
    c(1e-6, -5, 9.9999921761031824e-1, 6.2278791816450846e-7)
  )
  for (i in seq_len(nrow(ref_exp))) {
    res <- sn_marginal_moments(0, ref_exp[i, 1], ref_exp[i, 2], "log")
    expect_equal(res[["Mean"]], ref_exp[i, 3], tolerance = 1e-8)
    expect_equal(res[["SD"]], ref_exp[i, 4], tolerance = 1e-8)
  }

  # A shape whose square overflows gives the half-normal limit, where delta is
  # the sign of the shape
  for (delta in c(-1, 1)) {
    res <- sn_moments_ginv(0.3, 1, delta * 1e300, "log", exp)
    m1 <- 2 * exp(0.3 + 1 / 2) * pnorm(delta)
    m2 <- 2 * exp(0.6 + 2) * pnorm(2 * delta)
    expect_equal(res$mean, m1, tolerance = 1e-12)
    expect_equal(res$sd, sqrt(m2 - m1^2), tolerance = 1e-12)
  }

  # A map that is not named goes through the quadrature, which agrees with the
  # closed forms of the named maps.
  shapes <- c(-50, -10, -1, 0, 2, 5, 50)
  for (transform in c("identity", "log")) {
    g <- if (transform == "log") exp else identity
    for (alpha in shapes) {
      for (omega in c(0.05, 0.5, 1)) {
        quad <- sn_moments_ginv(0.3, omega, alpha, "other", g)
        named <- sn_moments_ginv(0.3, omega, alpha, transform, g)
        expect_equal(quad$mean, named$mean, tolerance = 1e-8)
        expect_equal(quad$sd, named$sd, tolerance = 1e-8)
      }
    }
  }

  # The references below come from integrate() at rel.tol = 1e-13, which stops
  # with "roundoff error" on about one input in ten once the inputs move by
  # 1e-13. Another platform rounds differently, so these run in CI only.
  skip_on_cran()

  # Each map at ordinary and at extreme shapes. A map that is not named goes
  # through the quadrature, which must agree as well. The mean and the SD are
  # compared one at a time, since expect_equal() averages the differences over
  # a vector, and a mean that is one bit off would hide an error in a small SD.
  maps <- list(identity = identity, log = exp, atanh = tanh)
  for (transform in names(maps)) {
    for (alpha in c(-50, -10, -1, 0, 2, 5, 50)) {
      for (omega in c(0.05, 0.5, 1)) {
        ref <- sn_moments_ref(maps[[transform]], 0.3, omega, alpha)
        res <- sn_marginal_moments(0.3, omega, alpha, transform)
        expect_equal(res[["Mean"]], ref[["Mean"]], tolerance = 1e-8)
        expect_equal(res[["SD"]], ref[["SD"]], tolerance = 1e-8)
        res <- sn_moments_ginv(0.3, omega, alpha, "other", maps[[transform]])
        expect_equal(res$mean, ref[["Mean"]], tolerance = 1e-8)
        expect_equal(res$sd, ref[["SD"]], tolerance = 1e-8)
      }
    }
  }

  # A wide marginal of a correlation, which needs every node of a panel
  for (alpha in c(-50, -1, 0, 2)) {
    ref <- sn_moments_ref(tanh, 0.3, 3, alpha)
    res <- sn_marginal_moments(0.3, 3, alpha, "atanh")
    expect_equal(res[["Mean"]], ref[["Mean"]], tolerance = 1e-8)
    expect_equal(res[["SD"]], ref[["SD"]], tolerance = 1e-8)
  }
})

test_that("Marginal SDs are never negative or NaN", {
  maps <- list(identity = identity, log = exp, atanh = tanh, other = plogis)
  slopes <- list(
    identity = function(x) 1,
    log = exp,
    atanh = function(x) 1 - tanh(x)^2,
    other = function(x) plogis(x) * (1 - plogis(x))
  )
  for (transform in names(maps)) {
    for (alpha in c(-50, -3, 0, 3, 50)) {
      # A point mass has no spread
      res <- sn_moments_ginv(0.3, 0, alpha, transform, maps[[transform]])
      expect_identical(res$sd, 0)
      # The two terms of the variance agree to 16 digits at this scale, where
      # the SD is the SD of theta times the slope of the map. The ratio is
      # compared, since expect_equal() takes a tolerance as absolute for values
      # this small.
      for (omega in c(1e-8, 1e-10)) {
        res <- sn_moments_ginv(0.3, omega, alpha, transform, maps[[transform]])
        mom <- sn_moments(0.3, omega, alpha)
        expect_equal(
          res$sd / (mom$sd * slopes[[transform]](mom$mean)),
          1,
          tolerance = 1e-4
        )
      }
    }
  }
  # Scales and shapes over the whole range
  grid <- expand.grid(
    omega = 10^seq(-6, 0.5, by = 0.5),
    alpha = c(-50, -5, -0.5, 0, 0.5, 5, 50)
  )
  for (transform in c("identity", "log", "atanh")) {
    sds <- mapply(
      function(omega, alpha) {
        sn_moments_ginv(0, omega, alpha, transform, maps[[transform]])$sd
      },
      grid$omega,
      grid$alpha
    )
    expect_true(all(is.finite(sds) & sds > 0))
  }
  expect_true(all(is.na(unlist(sn_moments_ginv(NA, 1, 0, "log", exp)))))
})

test_that("Gaussian marginal moments are exact for a named map", {
  m <- 0.5
  s <- 0.3
  res <- post_marg_marggaus(
    j = 1,
    g = log,
    g_prime = function(x) 1 / x,
    ginv = exp,
    ginv_prime = exp,
    transform = "log",
    theta_star = m,
    Omega = matrix(s^2)
  )$summary
  expect_equal(unname(res["Mean"]), exp(m + s^2 / 2), tolerance = 1e-14)
  expect_equal(
    unname(res["SD"]),
    sqrt(expm1(s^2)) * exp(m + s^2 / 2),
    tolerance = 1e-14
  )
  res <- post_marg_marggaus(
    j = 1,
    transform = "identity",
    theta_star = m,
    Omega = matrix(s^2)
  )$summary
  expect_identical(unname(res[c("Mean", "SD")]), c(m, s))
})

test_that("Summaries of a fit are the moments of its marginals", {
  set.seed(1)
  fit <- acfa(
    "
      visual  =~ x1 + x2 + x3
      textual =~ x4 + x5 + x6
    ",
    lavaan::HolzingerSwineford1939,
    std.lv = TRUE,
    cov_as_cor = TRUE,
    silent = TRUE,
    test = "none",
    nsamp = 3
  )
  int <- get_inlavaan_internal(fit)
  pt <- int$partable
  free <- which(pt$free > 0)
  sn <- int$approx_data
  types <- partable_transform_type(pt$mat[free])
  expect_setequal(types, c("identity", "log", "atanh"))

  # A 61-point Gauss-Hermite rule on the whole line (nodes and weights for a
  # standard normal, by Golub and Welsch) is right to 1e-10 for a shape below
  # 2, and loses accuracy quickly above it.
  jacobi <- matrix(0, 61, 61)
  jacobi[cbind(1:60, 2:61)] <- jacobi[cbind(2:61, 1:60)] <- sqrt(1:60)
  ev <- eigen(jacobi, symmetric = TRUE)
  gh <- list(x = ev$values, w = ev$vectors[1, ]^2)
  for (k in seq_along(free)) {
    par <- pt$names[free[k]]
    ginv <- pt$ginv[[free[k]]]
    res <- unlist(int$summary[par, c("Mean", "SD")])
    if (abs(sn[k, "alpha"]) < 2) {
      x <- ginv(sn[k, "xi"] + sn[k, "omega"] * gh$x)
      w <- 2 * gh$w * pnorm(sn[k, "alpha"] * gh$x)
      gh_mean <- sum(w * x)
      gh_sd <- sqrt(sum(w * x^2) - gh_mean^2)
      expect_equal(res[["Mean"]], gh_mean, tolerance = 1e-9)
      expect_equal(res[["SD"]], gh_sd, tolerance = 1e-9)
    }
  }

  # The adaptive quadrature of sn_moments_ref() can stop with a roundoff
  # error on another platform, so it runs in CI only.
  skip_on_cran()
  for (k in seq_along(free)) {
    par <- pt$names[free[k]]
    ginv <- pt$ginv[[free[k]]]
    res <- unlist(int$summary[par, c("Mean", "SD")])
    ref <- sn_moments_ref(ginv, sn[k, "xi"], sn[k, "omega"], sn[k, "alpha"])
    expect_equal(res[["Mean"]], ref[["Mean"]], tolerance = 1e-8)
    expect_equal(res[["SD"]], ref[["SD"]], tolerance = 1e-8)
  }
})
