# Factor models of binary items (R/binary-kernels.R and R/binary-model.R)

# Binary items with loadings `lam` on each of q factors, and factor
# correlations `rho`
sim_binary <- function(q, n, rho = 0.3, seed = 1, lam = c(0.8, 0.7, 0.6)) {
  set.seed(seed)
  p <- q * length(lam)
  psi <- matrix(rho, q, q)
  diag(psi) <- 1
  eta <- matrix(rnorm(n * q), n) %*% chol(psi)
  lam <- rep(lam, q)
  ystar <- eta[, rep(seq_len(q), each = p / q), drop = FALSE] *
    rep(lam, each = n) +
    matrix(rnorm(n * p), n) * rep(sqrt(1 - lam^2), each = n)
  tau <- rep_len(c(-0.5, 0, 0.4), p)
  out <- as.data.frame(1L * (ystar > rep(tau, each = n)))
  stats::setNames(out, paste0("y", seq_len(p)))
}
mod_binary <- function(q) {
  item <- function(k) paste0("y", 3 * k - 2:0, collapse = " + ")
  paste0("f", seq_len(q), " =~ ", vapply(seq_len(q), item, ""), collapse = "\n")
}
fit_binary <- function(q, data, ...) {
  acfa(
    mod_binary(q),
    data,
    ordered = TRUE,
    std.lv = TRUE,
    silent = TRUE,
    nsamp = 50,
    ...
  )
}
# The kernel of a model, without a fit
kernel_binary <- function(
  q,
  data,
  points = NULL,
  missing = "listwise",
  link = "probit",
  inner = "quadrature"
) {
  setup <- lavaan::cfa(
    mod_binary(q),
    data,
    ordered = TRUE,
    std.lv = TRUE,
    estimator = "PML",
    missing = missing,
    do.fit = FALSE
  )
  binary_setup(setup@Model, setup@Data, points, link, inner)
}
x_binary <- function(q, lam1 = 0.75) {
  c(lam1, rep(c(0.65, 0.5, 0.7), 3)[seq_len(3 * q - 1)])
}

dat1 <- sim_binary(1, 200)
dat2 <- sim_binary(2, 200)
fit1 <- fit_binary(1, dat1)

test_that("a one-factor model of binary items fits", {
  expect_s4_class(fit1, "INLAvaan")
  expect_length(coef(fit1), 6L)
  expect_true(all(abs(coef(fit1)[1:3]) < 1))
  pe <- parameterestimates(fit1)
  lam <- pe[pe$op == "=~", ]
  expect_true(all(lam$ci.lower < lam$est & lam$est < lam$ci.upper))
  expect_true(all(lam$ci.upper < 1))
  int <- get_inlavaan_internal(fit1)
  expect_identical(
    int$binary,
    list(link = "probit", inner = "quadrature", nodes = 121L)
  )
  # Three items on one factor leave M2 no degrees of freedom, so no PPP
  expect_setequal(int$test$computed, "dic")
  expect_identical(unique(int$summary$Prior[1:3]), "beta(1,1)")
})

test_that("the likelihood is the integral over the factors", {
  skip_lavaan_internals()
  # One factor, by integrate() for each pattern
  bin <- kernel_binary(1, dat1)
  lam <- x_binary(1)
  tau <- c(-0.5, 0.1, 0.4)
  val <- binary_integrate(binary_pars(c(lam, tau), bin), bin)$val
  s <- sqrt(1 - lam^2)
  ref <- vapply(
    seq_along(val),
    function(r) {
      sgn <- bin$y1[r, ] - bin$y0[r, ]
      f <- function(eta) {
        vapply(
          eta,
          function(e) prod(pnorm(sgn * (lam * e - tau) / s)) * dnorm(e),
          numeric(1)
        )
      }
      log(stats::integrate(f, -8, 8, rel.tol = 1e-10)$value)
    },
    numeric(1)
  )
  expect_equal(val, ref, tolerance = 1e-5)
})

test_that("with independent factors the likelihood is a product", {
  skip_lavaan_internals()
  for (q in 2:3) {
    dat <- sim_binary(q, 60)
    bin <- kernel_binary(q, dat)
    lam <- x_binary(q)
    tau <- rep(c(-0.4, 0.1, 0.3), q)
    whole <- binary_loglik(c(lam, tau, rep(0, q * (q - 1) / 2)), bin)
    parts <- vapply(
      seq_len(q),
      function(k) {
        j <- 3 * k - 2:0
        one <- kernel_binary(1, stats::setNames(dat[j], paste0("y", 1:3)))
        binary_loglik(c(lam[j], tau[j]), one)
      },
      numeric(1)
    )
    expect_equal(whole, sum(parts), tolerance = 1e-5)
  }
})

test_that("the marginal distribution of two items is bivariate normal", {
  skip_lavaan_internals()
  bin <- kernel_binary(2, dat2)
  lam <- x_binary(2)
  tau <- c(-0.5, 0.1, 0.4, -0.3, 0.2, 0)
  rho <- 0.6
  # Only items 1 and 4, which are on different factors, are observed
  bin$y1 <- matrix(c(0, 0, 0, 0, 0, 0), 1)
  bin$y0 <- matrix(c(1, 0, 0, 1, 0, 0), 1)
  val <- binary_integrate(binary_pars(c(lam, tau, rho), bin), bin)$val
  r <- lam[1] * lam[4] * rho
  # P(a < tau1, b < tau4) for standard normals with correlation r
  f <- function(a) dnorm(a) * pnorm((tau[4] - r * a) / sqrt(1 - r^2))
  ref <- stats::integrate(f, -Inf, tau[1], rel.tol = 1e-10)$value
  expect_equal(val, log(ref), tolerance = 1e-5)
})

test_that("the gradient is that of the log-likelihood", {
  skip_if_not_installed("numDeriv")
  skip_lavaan_internals()
  for (q in 1:3) {
    for (link in c("probit", "logit")) {
      bin <- kernel_binary(q, sim_binary(q, 60), points = 31L, link = link)
      rho <- c(0.5, 0.2, -0.1)[seq_len(q * (q - 1) / 2)]
      x <- c(x_binary(q, 0.97), rep(c(-0.4, 0.1, 0.3), q), rho)
      expect_equal(
        binary_grad(x, bin),
        numDeriv::grad(binary_loglik, x, bin = bin),
        tolerance = 1e-6
      )
    }
  }
})

test_that("the other inner integrals are near the grid, with their gradients", {
  skip_if_not_installed("numDeriv")
  skip_lavaan_internals()
  x <- c(x_binary(2), rep(c(-0.4, 0.1, 0.3), 2), 0.4)
  dat <- sim_binary(2, 60)
  for (link in c("probit", "logit")) {
    exact <- binary_loglik(x, kernel_binary(2, dat, link = link))
    gap <- c()
    for (inner in c("laplace", "mvc", "sn", "esn")) {
      bin <- kernel_binary(2, dat, link = link, inner = inner)
      grad <- binary_grad(x, bin)
      gap[inner] <- binary_loglik(x, bin) - exact
      if (inner != "laplace") {
        binary_freeze(x, bin$alt)
      }
      expect_equal(
        grad,
        numDeriv::grad(
          binary_loglik,
          x,
          bin = bin,
          method.args = list(eps = 1e-3)
        ),
        tolerance = 1e-5
      )
    }
    # The bounds are below the exact value. Each family holds the one before
    # it, so the ESN bound is the tightest and the Gaussian the loosest.
    expect_lt(gap[["mvc"]], 0)
    expect_gt(gap[["sn"]], gap[["mvc"]])
    expect_lt(gap[["sn"]], 0)
    expect_lt(gap[["esn"]], 0)
    expect_gt(gap[["esn"]], gap[["sn"]])
    expect_gt(gap[["sn"]], -0.1)
  }
})

test_that("a fit can use each inner integral", {
  skip_on_cran()
  ref <- coef(fit1)
  esn <- fit_binary(1, dat1, inner_int = "esn")
  expect_equal(coef(esn), ref, tolerance = 0.05)
  # A count of the pattern fits that did not converge, and none for the grid
  not_conv <- diagnostics(esn)[["inner_not_conv"]]
  expect_true(is.finite(not_conv) && not_conv >= 0)
  expect_true(is.na(diagnostics(fit1)[["inner_not_conv"]]))
  expect_identical(get_inlavaan_internal(esn)$binary$inner, "esn")
  mvc <- fit_binary(1, dat1, inner_int = "mvc")
  expect_equal(coef(mvc), ref, tolerance = 0.1)
  expect_identical(get_inlavaan_internal(mvc)$binary$inner, "mvc")
  # loo() and the factor scores use the grid
  expect_identical(suppressWarnings(loo(esn))$n_units, 200L)
  expect_warning(
    suppressMessages(acfa(
      mod_binary(1),
      dat1,
      ordered = TRUE,
      std.lv = TRUE,
      nsamp = 3,
      test = "none",
      inner_int = "laplace"
    )),
    class = "inlavaan_binary_laplace"
  ) |>
    suppressWarnings()
  dat <- dat1
  dat$y1[1:5] <- NA
  expect_error(
    fit_binary(1, dat, inner_int = "esn", missing = "ml"),
    class = "inlavaan_binary_scope"
  )
  expect_error(
    fit_binary(4, sim_binary(4, 60), inner_int = "quadrature"),
    class = "inlavaan_binary_scope"
  )
  expect_error(fit_binary(1, dat1, inner_int = "aghq"), "inner_int")
  expect_error(fit_binary(1, dat1, inner_nodes = 5), "at least 11")
})

test_that("the logit link gives the 2PL model, and irt_parameters() its items", {
  set.seed(2)
  a <- c(1.5, 1, 1.2)
  b <- c(-0.5, 0, 0.8)
  eta <- rnorm(400)
  dat <- as.data.frame(lapply(1:3, function(j) {
    rbinom(400, 1, plogis(a[j] * (eta - b[j])))
  }))
  names(dat) <- paste0("y", 1:3)
  fit <- fit_binary(1, dat, link = "logit")
  expect_identical(get_inlavaan_internal(fit)$binary$link, "logit")
  set.seed(1)
  irt <- irt_parameters(fit)
  expect_identical(dim(irt), c(3L, 8L))
  expect_identical(irt$item, paste0("y", 1:3))
  expect_true(all(irt$a.lower < irt$a & irt$a < irt$a.upper))
  expect_true(all(irt$b.lower < irt$b & irt$b < irt$b.upper))
  expect_output(print(irt), "Posterior medians")
  # The medians are near the parameters at the median loading
  lam <- get_inlavaan_internal(fit)$summary[["50%"]][1:3]
  slope <- pi / sqrt(3) * lam / sqrt(1 - lam^2)
  expect_equal(irt$a, slope, tolerance = 0.1)
  expect_error(irt_parameters(1), "INLAvaan")
  # The model of the kernel at given a and b
  skip_lavaan_internals()
  bin <- kernel_binary(1, dat, link = "logit")
  ratio <- a * sqrt(3) / pi
  lam <- ratio / sqrt(1 + ratio^2)
  val <- binary_integrate(binary_pars(c(lam, lam * b), bin), bin)$val
  ref <- vapply(
    seq_along(val),
    function(r) {
      f <- function(e) {
        vapply(
          e,
          function(z) {
            pr <- plogis(a * (z - b))
            prod(ifelse(bin$y1[r, ] == 1, pr, 1 - pr)) * dnorm(z)
          },
          numeric(1)
        )
      }
      log(stats::integrate(f, -8, 8, rel.tol = 1e-10)$value)
    },
    numeric(1)
  )
  expect_equal(val, ref, tolerance = 1e-5)
})

test_that("the log-likelihood fails outside the admissible region", {
  skip_lavaan_internals()
  bin <- kernel_binary(2, dat2)
  x <- c(x_binary(2), rep(0, 6), 0.3)
  expect_true(is.finite(binary_loglik(x, bin)))
  for (bad in list(c(1, 1), c(2, -1.2), c(13, 1), c(3, NaN))) {
    y <- replace(x, bad[1], bad[2])
    expect_identical(binary_loglik(y, bin), -1e40)
    expect_identical(binary_grad(y, bin), numeric(13))
  }
})

test_that("the likelihood stays bounded as a factor correlation goes to 1", {
  skip_lavaan_internals()
  # Two factors that are one factor
  dat <- sim_binary(2, 100, rho = 0.9)
  x <- c(x_binary(2), rep(0, 6))
  fine <- kernel_binary(2, dat, points = 481L)
  bin <- kernel_binary(2, dat)
  expect_equal(
    binary_loglik(c(x, 0.99), bin),
    binary_loglik(c(x, 0.99), fine),
    tolerance = 1e-4
  )
  near <- vapply(
    c(0.999, 0.99999, 0.9999999),
    function(rho) binary_loglik(c(x, rho), bin),
    numeric(1)
  )
  expect_lt(diff(range(near)), 0.5)
  bin3 <- kernel_binary(3, sim_binary(3, 60))
  x3 <- c(x_binary(3), rep(0, 9))
  far <- binary_loglik(c(x3, 0.95, 0.95, 0.95), bin3)
  expect_lt(binary_loglik(c(x3, rep(0.99999, 3)), bin3), far + 10)
  skip_if_not_installed("numDeriv")
  expect_equal(
    binary_grad(c(x, 0.998), bin),
    numDeriv::grad(
      binary_loglik,
      c(x, 0.998),
      bin = bin,
      method.args = list(d = 1e-5)
    ),
    tolerance = 1e-5
  )
})

test_that("the residual variances are those of the fitted loadings", {
  moved <- acfa(
    "f1 =~ start(0.1)*y1 + y2 + y3",
    dat1,
    ordered = TRUE,
    std.lv = TRUE,
    silent = TRUE,
    nsamp = 50,
    test = "none"
  )
  for (fit in list(fit1, moved)) {
    pe <- parameterestimates(fit)
    res <- pe$est[pe$op == "~~" & pe$lhs %in% names(dat1)]
    lam <- unname(coef(fit)[1:3])
    # The mean of 1 - lambda^2 over the posterior
    sds <- pe$se[pe$op == "=~"]
    expect_equal(res, 1 - lam^2 - sds^2, tolerance = 1e-3)
    expect_true(all(pe$se[pe$op == "~~" & pe$lhs %in% names(dat1)] > 0))
  }
  std <- standardisedsolution(fit1, nsamp = 20)
  expect_true(all(std$se[std$op == "~~" & std$lhs != "f1"] > 0))
  skip_on_cran()
  for (fit in list(fit1, moved)) {
    lam <- unname(coef(fit)[1:3])
    r2 <- as.numeric(lavaan::lavInspect(fit, "r2"))
    expect_equal(r2, lam^2, tolerance = 1e-6)
  }
})

test_that("a fit goes on when the VB correction cannot be computed", {
  stop_vb <- function(..., vb_correction) {
    if (vb_correction != "none") {
      cli_abort(
        "The variational Bayes (VB) correction of the posterior mean cannot be
         computed.",
        class = "inlavanilla_error"
      )
    }
    list(diagnostics = list(marginals = data.frame(ridge_bend = c(Inf, 0.1))))
  }
  local_mocked_bindings(engine_call = stop_vb)
  expect_warning(
    core <- binary_engine_call(vb_correction = "onestep"),
    class = "inlavaan_binary_vb"
  )
  expect_identical(core$diagnostics$marginals$ridge_bend, c(NA, 0.1))
})

test_that("std.lv = FALSE gives the same fit on the scale of the marker", {
  skip_on_cran()
  set.seed(1)
  fit <- acfa(
    mod_binary(2),
    dat2,
    ordered = TRUE,
    std.lv = FALSE,
    silent = TRUE,
    nsamp = 50
  )
  std <- fit_binary(2, dat2)
  i1 <- get_inlavaan_internal(fit)
  i2 <- get_inlavaan_internal(std)
  expect_equal(i1$theta_star_novbc, i2$theta_star_novbc, tolerance = 1e-3)
  expect_setequal(
    names(coef(fit)),
    names(coef(lavaan::cfa(
      mod_binary(2),
      dat2,
      ordered = TRUE,
      do.fit = FALSE
    )))
  )
  pe <- parameterestimates(fit, level = 0.9)
  expect_true(all(pe$ci.lower[pe$se > 0] < pe$ci.upper[pe$se > 0]))
  expect_equal(
    suppressWarnings(loo(fit))$estimates,
    suppressWarnings(loo(std))$estimates,
    tolerance = 1e-3
  )
  p <- suppressMessages(predict(fit, nsamp = 200))
  v <- mean(vapply(p, function(a) var(a[, 1]), numeric(1)))
  expect_equal(v, coef(fit)[["f1~~f1"]], tolerance = 0.3)
  expect_s3_class(standardisedsolution(fit, nsamp = 10), "data.frame")
  expect_length(simulate(fit, nsim = 1), 1L)
  expect_identical(nrow(irt_parameters(fit, nsamp = 100)), 6L)
  expect_equal(i1$mloglik, i2$mloglik, tolerance = 1e-5)
  # The conversion keeps the covariances of the latent responses
  sn <- binary_std(i1)
  x <- sample_params_posterior(sn, 5)$x_samp
  y <- binary_to_marker(x, i1$marker)
  implied <- function(model, v) {
    unclass(lavaan::lav_model_implied(
      lavaan::lav_model_set_parameters(model, v)
    )$cov[[1]])
  }
  for (r in 1:5) {
    expect_equal(
      implied(i1$lavmodel, y[r, ]),
      implied(sn$lavmodel, x[r, ]),
      tolerance = 1e-8
    )
  }
})

test_that("the marginals on the marker scale match converted draws", {
  skip_on_cran()
  fit <- acfa(
    mod_binary(2),
    dat2,
    ordered = TRUE,
    std.lv = FALSE,
    silent = TRUE,
    nsamp = 50
  )
  again <- acfa(
    mod_binary(2),
    dat2,
    ordered = TRUE,
    std.lv = FALSE,
    silent = TRUE,
    nsamp = 50
  )
  int <- get_inlavaan_internal(fit)
  exact <- int$summary
  # No random numbers, but for the covariance of the factors
  same <- setdiff(names(coef(fit)), "f1~~f2")
  expect_equal(coef(again)[same], coef(fit)[same], tolerance = 1e-8)
  set.seed(1)
  x <- sample_params_posterior(int, 1e5)$x_samp
  q <- apply(x, 2, stats::quantile, c(0.025, 0.5, 0.975))
  for (j in seq_len(ncol(x))) {
    gap <- unlist(exact[j, c("2.5%", "50%", "97.5%")]) - q[, j]
    expect_lt(max(abs(gap)), 0.1 * stats::mad(x[, j]))
  }
})

test_that("the theta scale under the logit link has the logit slopes", {
  skip_on_cran()
  fits <- lapply(c(TRUE, FALSE), function(std_lv) {
    suppressWarnings(acfa(
      mod_binary(2),
      dat2,
      ordered = TRUE,
      std.lv = std_lv,
      link = "logit",
      parameterization = "theta",
      silent = TRUE,
      nsamp = 50
    ))
  })
  for (fit in fits) {
    pe <- parameterestimates(fit)
    resid <- pe$est[pe$op == "~~" & grepl("^y", pe$lhs)]
    expect_equal(resid, rep(pi^2 / 3, 6), tolerance = 1e-8)
    # The shares of the data, so loadings, thresholds and residuals agree
    set.seed(1)
    share <- rowMeans(vapply(simulate(fit, nsim = 20), colMeans, numeric(6)))
    expect_equal(unname(share), unname(colMeans(dat2)), tolerance = 0.2)
  }
  set.seed(1)
  irt <- irt_parameters(fits[[1]], nsamp = 50000)
  est <- coef(fits[[1]])
  expect_equal(unname(est[grepl("=~", names(est))]), irt$a, tolerance = 0.02)
  expect_equal(
    unname(est[grepl("|", names(est), fixed = TRUE)]),
    irt$a * irt$b,
    tolerance = 0.05
  )
  # Standardised, the two scales are the same
  std <- lapply(fits, function(fit) {
    out <- standardisedsolution(fit, nsamp = 20000)
    out$est.std[out$op %in% c("=~", "|")]
  })
  delta <- coef(fit_binary(2, dat2, link = "logit"))
  delta <- delta[!grepl("~~", names(delta))]
  expect_equal(std[[1]], unname(delta), tolerance = 0.02)
  expect_equal(std[[2]], unname(delta), tolerance = 0.02)
})

test_that("a report on another scale gives medians and MADs", {
  skip_on_cran()
  report <- function(...) {
    suppressWarnings(acfa(
      mod_binary(2),
      dat2,
      ordered = TRUE,
      silent = TRUE,
      nsamp = 50,
      ...
    ))
  }
  has_note <- function(fit) {
    any(grepl("posterior medians", utils::capture.output(summary(fit))))
  }
  fits <- list(
    report(std.lv = FALSE),
    report(parameterization = "theta"),
    report(std.lv = FALSE, parameterization = "theta")
  )
  for (fit in fits) {
    summ <- get_inlavaan_internal(fit)$summary
    expect_true(all(summ$SD > 0))
    expect_true(has_note(fit))
  }
  expect_false(has_note(fit1))
  # The residual variance of a first item is 1 less the factor variance
  pe <- get_inlavaan_internal(fits[[1]])$summary
  expect_equal(
    pe["y1~~y1", "Mean"] + pe["f1~~f1", "Mean"],
    1,
    tolerance = 1e-3
  )
  for (fit in fits) {
    summ <- get_inlavaan_internal(fit)$summary
    expect_equal(summ$Mean, summ$`50%`, tolerance = 1e-8)
    free <- summ[names(coef(fit)), ]
    expect_equal(as.numeric(coef(fit)), free$Mean, tolerance = 1e-8)
    expect_equal(unname(sqrt(diag(vcov(fit)))), free$SD, tolerance = 1e-6)
  }
})

test_that("std.lv = TRUE is the default, unless the syntax sets the scale", {
  skip_on_cran()
  scale_of <- function(model, ...) {
    binary_default_std_lv(list(...), model, "cfa")$std.lv
  }
  expect_true(scale_of("f =~ y1 + y2 + y3"))
  expect_true(scale_of("f =~ prior('beta(2,2)')*y1 + y2 + y3"))
  expect_false(scale_of("f =~ y1 + y2 + y3", std.lv = FALSE))
  expect_null(scale_of("f =~ y1 + y2 + y3", std_lv = FALSE))
  expect_null(scale_of("f =~ 1*y1 + y2 + y3"))
  expect_null(scale_of("f =~ NA*y1 + y2 + y3\nf ~~ 1*f"))
  fit <- acfa(mod_binary(1), dat1, ordered = TRUE, silent = TRUE, nsamp = 3)
  expect_equal(coef(fit), coef(fit1), tolerance = 1e-4)
  own <- acfa("f1 =~ 1*y1 + y2 + y3", dat1, ordered = TRUE, silent = TRUE)
  expect_true("f1~~f1" %in% names(coef(own)))
  own <- acfa(
    "f1 =~ NA*y1 + y2 + y3\nf1 ~~ 1*f1",
    dat1,
    ordered = TRUE,
    silent = TRUE
  )
  expect_equal(coef(own), coef(fit1), tolerance = 1e-4)
})

test_that("the loading maps have the same posterior", {
  skip_if_not_installed("numDeriv")
  skip_on_cran()
  # The log-posterior on the base scale, and the engine's with its Jacobian
  dat <- sim_binary(1, 2000, lam = c(0.7, 0.6, 0.6))
  fits <- lapply(c("sphere", "delta", "theta"), function(map) {
    fit_binary(1, dat, control = list(loading_map = map))
  })
  for (fit in fits[-1]) {
    expect_equal(coef(fit), coef(fits[[1]]), tolerance = 0.05)
    int <- get_inlavaan_internal(fit)
    lm <- attr(int$partable, "loading_map")
    th <- c(0.7, 0.5, -0.3, 0.2, -0.4, 0.6)
    expect_equal(loading_from_base(loading_to_base(th, lm), lm), th)
    jac <- numDeriv::jacobian(loading_to_base, th, lm = lm)
    expect_equal(
      loading_ldj(th, lm),
      as.numeric(determinant(jac)$modulus),
      tolerance = 1e-6
    )
    expect_equal(
      loading_ldj_grad(th, lm),
      numDeriv::grad(loading_ldj, th, lm = lm),
      tolerance = 1e-6
    )
    g <- c(1, -2, 3, 0.5, 2, -1)
    expect_equal(loading_pull(g, th, lm), drop(g %*% jac), tolerance = 1e-6)
    set.seed(1)
    x <- sampling(fit, nsamp = 20000)
    expect_equal(colMeans(x), coef(fit), tolerance = 0.02)
    expect_true(all(abs(sampling(fit, nsamp = 50, prior = TRUE)[, 1:3]) < 1))
    pe <- parameterestimates(fit, level = 0.95 - 1e-6)
    expect_equal(
      pe$ci.upper,
      parameterestimates(fit)$ci.upper,
      tolerance = 1e-3
    )
  }
  expect_error(
    acfa(
      mod_binary(1),
      dat1,
      std.lv = TRUE,
      control = list(loading_map = "delta")
    ),
    class = "inlavaan_binary_args"
  )
})

test_that("the mean of a loading stays inside its credible interval", {
  # A marginal still rising at pi / 2 is fitted by a skew-normal centred far
  # beyond it. The mean must come from the cut marginal, not from angles where
  # the sine folds back.
  s <- post_marg_angle(12.94, 0.89, -3.95)$summary
  expect_true(s[["2.5%"]] <= s[["Mean"]] && s[["Mean"]] <= s[["97.5%"]])
  expect_lt(s[["SD"]], s[["97.5%"]] - s[["2.5%"]])
  for (a in list(c(0.6, 0.08, 0.9), c(1.5, 0.05, 3), c(-1.4, 0.2, -1))) {
    s <- post_marg_angle(a[1], a[2], a[3])$summary
    lam <- sin(qsnorm_angle((1:20000 - 0.5) / 20000, a[1], a[2], a[3]))
    expect_equal(s[["Mean"]], mean(lam), tolerance = 1e-4)
    expect_equal(s[["SD"]], sd(lam), tolerance = 1e-3)
  }

  skip_on_cran()
  # Laplace pushes the first loading of each factor to the edge
  dat <- sim_binary(2, 500, seed = 14, lam = c(0.8, 0.7, 0.6, 0.5))
  model <- "f1 =~ y1 + y2 + y3 + y4\nf2 =~ y5 + y6 + y7 + y8"
  fit <- suppressWarnings(acfa(
    model,
    dat,
    ordered = TRUE,
    std.lv = TRUE,
    link = "logit",
    inner_int = "laplace",
    silent = TRUE,
    nsamp = 50
  ))
  pe <- parameterestimates(fit)
  lam <- pe[pe$op == "=~", ]
  expect_true(all(lam$ci.lower <= lam$est & lam$est <= lam$ci.upper))
  expect_true(all(lam$est > 0))
})

test_that("parameterization = \"theta\" reports the same fit", {
  skip_on_cran()
  fits <- lapply(c(TRUE, FALSE), function(std_lv) {
    suppressWarnings(acfa(
      mod_binary(1),
      dat1,
      ordered = TRUE,
      std.lv = std_lv,
      parameterization = "theta",
      silent = TRUE,
      nsamp = 50
    ))
  })
  for (fit in fits) {
    pe <- parameterestimates(fit)
    expect_equal(pe$est[pe$op == "~~" & pe$lhs != "f1"], rep(1, 3))
    set.seed(1)
    share <- rowMeans(vapply(simulate(fit, nsim = 20), colMeans, numeric(3)))
    expect_equal(unname(share), unname(colMeans(dat1)), tolerance = 0.2)
  }
  for (fit in fits) {
    int <- get_inlavaan_internal(fit)
    expect_equal(
      int$mloglik,
      get_inlavaan_internal(fit1)$mloglik,
      tolerance = 1e-5
    )
    # The draws have the same latent correlations on both scales
    sn <- binary_std(int)
    x <- sample_params_posterior(sn, 3)$x_samp
    y <- binary_to_marker(x, int$marker)
    implied <- function(model, v) {
      cov <- lavaan::lav_model_implied(
        lavaan::lav_model_set_parameters(model, v)
      )$cov[[1]]
      unname(stats::cov2cor(unclass(cov)))
    }
    for (r in 1:3) {
      expect_equal(
        implied(int$lavmodel, y[r, ]),
        implied(sn$lavmodel, x[r, ]),
        tolerance = 1e-8
      )
    }
  }
})

test_that("summary() leaves out fixed intercepts and scaling factors", {
  out <- utils::capture.output(summary(fit1))
  expect_false(any(grepl("Intercepts|Scaling", out)))
  expect_true(any(grepl("Thresholds", out)))
})

test_that("a missing item leaves its term out", {
  skip_on_cran()
  dat <- dat1
  dat$y1[1:20] <- NA
  dat[21, ] <- NA
  listwise <- fit_binary(1, dat, test = "none")
  expect_equal(lavaan::lavInspect(listwise, "nobs"), 179)
  fit <- fit_binary(1, dat, missing = "ml")
  expect_s4_class(fit, "INLAvaan")
  # The empty row is not scored
  res <- suppressMessages(loo(fit))
  expect_identical(res$n_units, 199L)
  expect_error(
    fit_binary(1, dat, missing = "pairwise"),
    class = "inlavaan_binary_scope"
  )
  skip_lavaan_internals()
  all_rows <- suppressWarnings(
    kernel_binary(1, dat, missing = "available.cases")
  )
  x <- c(x_binary(1), -0.5, 0.1, 0.4)
  # The likelihood of two items is the sum over the third
  part <- binary_integrate(binary_pars(x, all_rows), all_rows)$val
  r <- which(rowSums(all_rows$y1 + all_rows$y0) == 2)[1]
  both <- all_rows
  both$y1 <- rbind(all_rows$y1[r, ], all_rows$y1[r, ])
  both$y0 <- rbind(all_rows$y0[r, ], all_rows$y0[r, ])
  both$y1[1, 1] <- both$y0[2, 1] <- 1
  full <- binary_integrate(binary_pars(x, both), both)$val
  expect_equal(part[r], log(sum(exp(full))), tolerance = 1e-8)
})

test_that("a loading near 1 does not stop the fit", {
  # Three items that agree for almost everyone
  dat <- sim_binary(1, 150, lam = c(0.99, 0.95, 0.9), seed = 3)
  fit <- fit_binary(1, dat)
  expect_true(all(coef(fit)[1:3] < 1))
  draws <- sampling(fit, nsamp = 200)
  expect_true(all(is.finite(draws)))
  expect_true(all(abs(draws[, 1:3]) < 1))
})

test_that("the angle marginals are skew-normals cut at pi / 2", {
  q <- qsnorm_angle(c(0, 0.5, 1), 1.4, 0.3, 0)
  expect_true(all(abs(q) <= pi / 2 + 1e-8))
  s <- post_marg_angle(1.4, 0.3, 0)
  # By integrate()
  f <- function(phi) dnorm(phi, 1.4, 0.3)
  mass <- stats::integrate(f, -pi / 2, pi / 2)$value
  m1 <- stats::integrate(function(v) sin(v) * f(v), -pi / 2, pi / 2)$value
  expect_equal(s$summary[["Mean"]], m1 / mass, tolerance = 1e-4)
  expect_true(all(s$pdf_data$x < 1))
  skip_on_cran()
  # Far from the end the cut does nothing
  expect_equal(qsnorm_angle(0.3, 0.2, 0.1, 2), qsnorm(0.3, 0.2, 0.1, 2))
})

test_that("priors on the loadings are cut to (-1, 1)", {
  fit <- fit_binary(1, dat1, dp = priors_for(lambda = "normal(0.5,0.1)"))
  int <- get_inlavaan_internal(fit)
  expect_identical(unique(int$summary$Prior[1:3]), "normal(0.5,0.1)")
  cache <- prepare_priors_for_optim(int$partable)
  dens <- function(phi) {
    vapply(
      phi,
      function(a) {
        lp <- prior_logdens_vectorized(c(a, 0, 0, 0, 0, 0), cache, debug = TRUE)
        unname(exp(lp$lp[1] + lp$ljcb[1]))
      },
      numeric(1)
    )
  }
  area <- stats::integrate(dens, -1.57, 1.57)$value
  expect_equal(area, 1, tolerance = 1e-3)
  prior <- sampling(fit, nsamp = 100, prior = TRUE)
  expect_true(all(abs(prior[, 1:3]) < 1))
  expect_error(
    fit_binary(1, dat1, dp = priors_for(lambda = "gamma(1,1)")),
    class = "inlavaan_prior_scale"
  )
})

test_that("the log-posterior gradient holds with the angles and the priors", {
  skip_if_not_installed("numDeriv")
  skip_on_cran()
  fit <- fit_binary(1, dat1, dp = priors_for(lambda = "normal(0.5,0.3)"))
  cache <- prepare_priors_for_optim(get_inlavaan_internal(fit)$partable)
  th <- c(1.2, -0.4, 0.9, 0.1, 0, -0.3)
  expect_equal(
    prior_grad_vectorized(th, cache),
    numDeriv::grad(prior_logdens_vectorized, th, cache = cache),
    tolerance = 1e-6
  )
})

test_that("loo() scores each person, with the scores of the fit", {
  res <- suppressWarnings(loo(fit1))
  expect_identical(res$n_units, 200L)
  expect_true(is.finite(res$estimates["elpd_loo", "Estimate"]))
  expect_s3_class(waic(fit1), "inlavaan_waic")
  skip_on_cran()
  int <- get_inlavaan_internal(fit1)
  theta <- int$theta_star
  view <- binary_loo_view(int, theta)
  bin <- binary_of_fit(int)
  x <- pars_to_x(theta, int$partable)
  expect_equal(sum(view$l_star), binary_loglik(x, bin), tolerance = 1e-8)
  skip_if_not_installed("numDeriv")
  total <- function(th) binary_loglik(pars_to_x(th, int$partable), bin)
  expect_equal(
    colSums(view$s_mat),
    numDeriv::grad(total, theta),
    tolerance = 1e-5
  )
})

test_that("loo() under the xcpc map has the scores of the fit", {
  skip_if_not_installed("numDeriv")
  skip_on_cran()
  fit <- fit_binary(
    3,
    sim_binary(3, 200),
    test = "none",
    vb_correction = "none",
    marginal_method = "gaussian",
    inner_nodes = 21,
    control = list(cor_map = "xcpc")
  )
  int <- suppressWarnings(get_inlavaan_internal(fit))
  theta <- int$theta_star
  bin <- binary_of_fit(int)
  total <- function(th) binary_loglik(pars_to_x(th, int$partable), bin)
  expect_equal(
    colSums(binary_loo_view(int, theta)$s_mat),
    numDeriv::grad(total, theta),
    tolerance = 1e-5
  )
})

test_that("predict() gives factor scores", {
  set.seed(1)
  p <- suppressMessages(predict(fit1, nsamp = 100))
  expect_length(p, 100L)
  expect_identical(dim(p[[1]]), c(200L, 1L))
  score <- rowMeans(vapply(p, function(a) a[, 1], numeric(200)))
  total <- rowSums(dat1)
  # More answers in the second category, higher scores
  expect_gt(mean(score[total == 3]), mean(score[total == 0]) + 0.5)
  new <- data.frame(y1 = c(0, 1), y2 = c(NA, 1), y3 = c(0, 1))
  p <- suppressMessages(predict(fit1, newdata = new, nsamp = 5))
  expect_identical(dim(p[[1]]), c(2L, 1L))
  new$y1 <- c(0, 7)
  expect_error(suppressMessages(predict(fit1, newdata = new)), "y1")
})

test_that("factor scores of several factors have the model's covariance", {
  skip_lavaan_internals()
  for (q in 2:3) {
    bin <- kernel_binary(q, sim_binary(q, 100))
    rho <- c(0.6, 0.3, 0.2)[seq_len(q * (q - 1) / 2)]
    # Rows with no observed item have the prior of the factors
    bin$y1 <- bin$y0 <- matrix(0, 1, 3 * q)
    bin$pat_of_row <- rep(1L, 40000)
    set.seed(1)
    eta <- binary_draw_eta(c(x_binary(q), rep(0, 3 * q), rho), bin)
    expect_equal(diag(cov(eta)), rep(1, q), tolerance = 0.03)
    expect_equal(cor(eta)[upper.tri(diag(q))], rho, tolerance = 0.05)
  }
})

test_that("methods with no version for binary items say so", {
  refused <- function(expr) {
    expect_error(suppressMessages(expr), class = "inlavaan_binary_method")
  }
  refused(predict(fit1, type = "ypred"))
  refused(predict(fit1, type = "yhat"))
  refused(sampling(fit1, type = "observed"))
  refused(bfit_indices(fit1))
  refused(fitted(fit1, type = "ov"))
  refused(residuals(fit1, type = "casewise"))
})

## ----- PPP and DIC -----------------------------------------------------------

test_that("binary fits have a PPP and a DIC", {
  skip_on_cran()
  fit <- fit_binary(2, dat2)
  int <- get_inlavaan_internal(fit)
  expect_true(int$ppp >= 0 && int$ppp <= 1)
  expect_identical(dim(int$ppp_pairs), c(15L, 3L))
  # The plug-in deviance is that of the posterior mean
  x_hat <- as.numeric(pars_to_x(int$theta_star, int$partable))
  dic <- int$DIC
  expect_equal(dic$Dhat, -2 * binary_loglik(x_hat, binary_of_fit(int)))
  expect_equal(dic$dic, 2 * dic$Dbar - dic$Dhat)
  fm <- fitMeasures(fit)
  expect_true(all(c("ppp", "dic", "p_dic") %in% names(fm)))
  expect_false(any(c("m2", "m2_pvalue") %in% names(fm)))
  expect_true(is.finite(deviance(fit)))
  expect_s3_class(logLik(fit, type = "plugin"), "logLik")
  expect_output(print(fit), "PPP \\(M2")
})

test_that("a model that fits its margins and pairs exactly has no PPP", {
  # Three items on one factor: 6 moments and 6 parameters
  int <- get_inlavaan_internal(fit1)
  expect_null(int$ppp)
  expect_match(int$test$skipped[["ppp"]], "no degrees of freedom")
  expect_identical(dim(int$ppp_pairs), c(3L, 3L))
  fm <- fitMeasures(fit1)
  expect_false("ppp" %in% names(fm))
  expect_true("dic" %in% names(fm))
  fit <- acfa("f =~ y1 + y2", dat1, ordered = TRUE, silent = TRUE, nsamp = 10)
  expect_identical(nrow(get_inlavaan_internal(fit)$ppp_pairs), 1L)
})

test_that("rare items do not hide misfit from the PPP", {
  skip_on_cran()
  # Two factors, and three items on the second that few persons pass
  set.seed(1)
  n <- 1000
  eta1 <- rnorm(n)
  eta2 <- 0.6 * eta1 + 0.8 * rnorm(n)
  eta <- cbind(eta1, eta2)[, rep(1:2, c(3, 6))]
  ystar <- 0.7 * eta + sqrt(0.51) * matrix(rnorm(9 * n), n)
  tau <- c(-0.5, 0, 0.4, -0.5, 0, 0.4, rep(qnorm(0.995), 3))
  dat <- as.data.frame(1L * (ystar > rep(tau, each = n)))
  names(dat) <- paste0("y", 1:9)
  one <- paste("f =~", paste0("y", 1:9, collapse = " + "))
  fit <- acfa(one, dat, ordered = TRUE, silent = TRUE, nsamp = 300)
  expect_lt(get_inlavaan_internal(fit)$ppp, 0.05)
})

test_that("the DIC of binary items needs at most three factors", {
  expect_length(binary_skip_tests(c("ppp", "dic"), "standard", 3L), 0L)
  expect_named(binary_skip_tests(c("ppp", "dic"), "standard", 4L), "dic")
  expect_warning(
    binary_skip_tests("dic", "dic", 4L),
    class = "inlavaan_binary_test"
  )
})

test_that("draws that are not admissible are left out of the PPP and DIC", {
  skip_lavaan_internals()
  bin <- kernel_binary(3, sim_binary(3, 100))
  setup <- lavaan::cfa(
    mod_binary(3),
    sim_binary(3, 100),
    ordered = TRUE,
    std.lv = TRUE,
    estimator = "PML",
    do.fit = FALSE
  )
  good <- c(x_binary(3), rep(0, 9), 0.3, 0.3, 0.3)
  bad <- c(x_binary(3), rep(0, 9), 0.9, 0.9, -0.9)
  score <- function(n_good) {
    x <- rbind(
      matrix(good, n_good, 21, byrow = TRUE),
      matrix(bad, 20 - n_good, 21, byrow = TRUE)
    )
    binary_score_draws(
      bin,
      setup@Model,
      setup@Data,
      x,
      x,
      good,
      good,
      diag(21),
      dic = FALSE
    )
  }
  expect_warning(some <- score(10), class = "inlavaan_binary_draws")
  expect_false(is.null(some$ppp))
  expect_warning(none <- score(1), class = "inlavaan_binary_draws")
  expect_null(none$ppp)
  expect_named(none$skipped, "ppp")
})

test_that("the residual covariances of item pairs are standard normal", {
  # An exact fit gives 0, also for a cell with no probability
  prob <- rbind(c(0.25, 0.25, 0, 0.5), c(0.5, 0, 0, 0.5))
  expect_equal(binary_pair_z(4 * prob, prob, 4), c(0, 0), tolerance = 1e-8)
  skip_lavaan_internals()
  bin <- kernel_binary(2, dat2)
  par <- binary_pars(c(x_binary(2), seq(-1, 1, length.out = 6), 0.5), bin)
  pairs <- which(upper.tri(diag(6)), arr.ind = TRUE)
  prob <- binary_pair_probs(par, bin, pairs)
  set.seed(1)
  z <- t(replicate(2000, {
    y <- binary_draw_items(binary_draw_prior(par, bin, 500), par, bin$fac)
    binary_pair_z(binary_pair_counts(y, pairs), prob, 500)
  }))
  expect_equal(colMeans(z^2), rep(1, 15), tolerance = 0.15)
})

test_that("the covariance of the moments of M2 is exact", {
  skip_lavaan_internals()
  # Two factors, and four factors, which use draws with a fixed seed
  for (q in c(2L, 4L)) {
    inner <- if (q > 3L) "esn" else "quadrature"
    bin <- kernel_binary(q, sim_binary(q, 100), inner = inner)
    lam <- rep(c(0.75, 0.65, 0.5), q)
    x <- c(lam, seq(-1, 1, length.out = 3 * q), rep(0.4, choose(q, 2)))
    par <- binary_pars(x, bin)
    pairs <- which(upper.tri(diag(3 * q)), arr.ind = TRUE)
    set.seed(1)
    before <- stats::runif(1)
    set.seed(1)
    sigma <- binary_m2_sigma(par, bin, pairs)
    expect_identical(stats::runif(1), before)
    y <- binary_draw_items(binary_draw_prior(par, bin, 2e5), par, bin$fac)
    m <- cbind(y, y[, pairs[, 1]] * y[, pairs[, 2]])
    expect_equal(sigma, stats::cov(m), tolerance = 0.02, ignore_attr = TRUE)
  }
})

test_that("M2 agrees with its formula over all response patterns", {
  skip_lavaan_internals()
  # One factor, five items: pi, Sigma2 and Delta from the 32 pattern
  # probabilities, C2 = S^-1 - S^-1 D (D' S^-1 D)^-1 D' S^-1
  five <- "f =~ y1 + y2 + y3 + y4 + y5"
  kernel5 <- function(data) {
    setup <- lavaan::cfa(
      five,
      data,
      ordered = TRUE,
      std.lv = TRUE,
      estimator = "PML",
      do.fit = FALSE
    )
    binary_setup(setup@Model, setup@Data, NULL, "probit", "quadrature")
  }
  dat <- sim_binary(1, 300, lam = c(0.8, 0.7, 0.6, 0.5, 0.75))
  bin <- kernel5(dat)
  x <- c(0.75, 0.6, 0.55, 0.5, 0.7, -0.5, 0, 0.4, -0.2, 0.3)
  pairs <- which(upper.tri(diag(5)), arr.ind = TRUE)
  grid <- binary_grid(2L, 121L)
  weight <- binary_m2_weight(x, bin, pairs, grid)
  expect_identical(weight$df, 5L)
  y <- as.matrix(expand.grid(rep(list(0:1), 5)))
  all_pat <- stats::setNames(as.data.frame(y), paste0("y", 1:5))
  B <- cbind(y, y[, pairs[, 1]] * y[, pairs[, 2]])
  bin_all <- kernel5(all_pat)
  pat_prob <- function(x) {
    exp(binary_casewise(x, bin_all)$loglik)
  }
  P <- pat_prob(x)
  pi2 <- drop(crossprod(B, P))
  S <- crossprod(B, P * B) - tcrossprod(pi2)
  D <- vapply(
    seq_along(x),
    function(k) {
      h <- replace(numeric(length(x)), k, 1e-5)
      drop(crossprod(B, pat_prob(x + h) - pat_prob(x - h))) / 2e-5
    },
    numeric(15)
  )
  Si <- solve(S)
  C2 <- Si - Si %*% D %*% solve(t(D) %*% Si %*% D, t(D) %*% Si)
  e <- binary_m2_observed(as.matrix(dat), pairs) - pi2
  expect_equal(
    binary_m2_stat(weight, e, 300),
    300 * drop(t(e) %*% C2 %*% e),
    tolerance = 1e-3
  )
  # Exactly chi-square with 5 degrees of freedom at the true parameters
  set.seed(2)
  par <- binary_pars(x, bin)
  stat <- replicate(2000, {
    y_sim <- binary_draw_items(binary_draw_prior(par, bin, 400), par, bin$fac)
    binary_m2_stat(weight, binary_m2_observed(y_sim, pairs) - pi2, 400)
  })
  expect_equal(mean(stat), 5, tolerance = 0.06)
  expect_equal(stats::var(stat), 10, tolerance = 0.15)
})

test_that("the probabilities of item pairs are sums of pattern probabilities", {
  # Two factors with three items each, against the sum of the likelihood of all
  # 64 patterns
  y <- as.matrix(expand.grid(rep(list(0:1), 6)))
  pairs <- which(upper.tri(diag(6)), arr.ind = TRUE)
  counts <- binary_pair_counts(y[-1, ], pairs)
  expect_equal(unname(counts[1, ]), c(16, 16, 16, 15))
  skip_lavaan_internals()
  all_pat <- stats::setNames(as.data.frame(y), paste0("y", 1:6))
  for (link in c("probit", "logit")) {
    bin <- kernel_binary(2, all_pat, link = link)
    x <- c(0.8, -0.65, 0.5, 0.7, 0.8, 0.3, seq(-1, 1, length.out = 6), -0.6)
    prob <- binary_pair_probs(binary_pars(x, bin), bin, pairs)
    lik <- exp(binary_casewise(x, bin)$loglik)
    by_sum <- t(apply(pairs, 1, function(jl) {
      a <- y[, jl[1]]
      b <- y[, jl[2]]
      c(
        sum(lik[a == 1 & b == 1]),
        sum(lik[a == 1 & b == 0]),
        sum(lik[a == 0 & b == 1]),
        sum(lik[a == 0 & b == 0])
      )
    }))
    expect_equal(unname(prob), unname(by_sum), tolerance = 1e-6)
  }
})

test_that("the PPP draws missing items given the answers of the person", {
  skip_lavaan_internals()
  # Persons who passed items 1 to 3 lack items 4 to 6, at one value of the
  # parameters
  dat <- sim_binary(2, 200, rho = 0.2)
  gap <- rowSums(dat[1:3]) == 3
  dat[gap, 4:6] <- NA
  setup <- lavaan::cfa(
    mod_binary(2),
    dat,
    ordered = TRUE,
    std.lv = TRUE,
    estimator = "PML",
    missing = "available.cases",
    do.fit = FALSE
  )
  bin <- binary_setup(setup@Model, setup@Data, NULL, "probit", "quadrature")
  x <- c(x_binary(2), rep(0, 6), 0.6)
  draws <- matrix(x, 100, length(x), byrow = TRUE)
  seen <- list()
  count <- binary_pair_counts
  local_mocked_bindings(
    binary_pair_counts = function(y, pairs) {
      seen[[length(seen) + 1L]] <<- y
      count(y, pairs)
    }
  )
  binary_score_draws(
    bin,
    setup@Model,
    setup@Data,
    draws,
    draws,
    x,
    x,
    diag(13),
    dic = FALSE
  )
  # The completed data of each draw come before its replicate
  y <- simplify2array(seen[seq(1, 200, by = 2)])
  known <- as.matrix(dat[!gap, ])
  expect_equal(apply(y[!gap, , ], 1:2, mean), known, ignore_attr = TRUE)
  # The probability of each missing item given three passes
  all_pat <- stats::setNames(
    as.data.frame(as.matrix(expand.grid(rep(list(0:1), 6)))),
    paste0("y", 1:6)
  )
  lik <- exp(binary_casewise(x, kernel_binary(2, all_pat))$loglik)
  pass <- rowSums(all_pat[1:3]) == 3
  given <- colSums(lik[pass] * all_pat[pass, 4:6]) / sum(lik[pass])
  expect_lt(max(abs(apply(y[gap, 4:6, ], 2, mean) - given)), 0.03)
})

test_that("the mean log-likelihood uses the draws that were not scored", {
  set.seed(1)
  quad <- -stats::rchisq(1000, 10) / 2
  expect_identical(binary_mean_loglik(rep(-1e40, 30), quad), NA_real_)
  skip_on_cran()
  ll <- 5 + quad
  expect_equal(binary_mean_loglik(ll[1:100], quad), mean(ll))
  expect_equal(binary_mean_loglik(ll, quad), mean(ll))
})

test_that("simulate() keeps the order of text categories", {
  dat <- dat1
  dat[] <- lapply(dat, function(v) {
    factor(c("wrong", "right")[v + 1], c("wrong", "right"), ordered = TRUE)
  })
  fit <- acfa(
    mod_binary(1),
    dat,
    std.lv = TRUE,
    silent = TRUE,
    nsamp = 3,
    test = "none"
  )
  sims <- simulate(fit, nsim = 1)
  expect_identical(levels(sims[[1]]$y1), c("wrong", "right"))
  expect_true(is.numeric(simulate(fit1, nsim = 1)[[1]]$y1))
})

test_that("a binary fit is not compared with a continuous one", {
  cont <- acfa(
    mod_binary(1),
    dat1,
    std.lv = TRUE,
    silent = TRUE,
    nsamp = 3,
    test = "none"
  )
  expect_error(compare(fit1, cont), class = "inlavaan_compare_binary")
  expect_error(
    acfa(mod_binary(1), dat1, std.lv = TRUE, inner_int = "esn", silent = TRUE),
    class = "inlavaan_binary_args"
  )
})

test_that("simulate() keeps the thresholds", {
  skip_on_cran()
  set.seed(1)
  sims <- simulate(fit1, nsim = 20)
  # In the codes of the data
  share <- rowMeans(vapply(sims, colMeans, numeric(3)))
  expect_equal(unname(share), unname(colMeans(dat1)), tolerance = 0.1)
})

test_that("models outside the scope are refused with the reason", {
  skip_on_cran()
  refused <- function(model, match, ..., std.lv = TRUE, data = dat2) {
    err <- expect_error(
      acfa(model, data, ordered = TRUE, std.lv = std.lv, silent = TRUE, ...),
      class = "inlavaan_ordinal"
    )
    expect_match(gsub("\\s+", " ", conditionMessage(err)), match)
  }
  m1 <- mod_binary(1)
  m2 <- mod_binary(2)
  refused("f =~ 1*y1 + 1*y2 + y3", "one marker", std.lv = FALSE)
  refused(paste(m2, "+ y1"), "exactly one factor")
  refused(paste(m1, "\ny1 ~~ y2"), "residual covariances")
  refused("f =~ a*y1 + a*y2 + y3", "equality constraints")
  refused(m1, "estimator", estimator = "WLSMV")
  refused(m1, "Leave out", estimator = "MLR")
  refused(m1, "means or intercepts", int.lv.free = TRUE)
  refused(
    "f =~ 0.5*y1 + y2 + y3",
    "fixed loadings",
    parameterization = "theta"
  )
  suppressWarnings(refused(
    paste(m1, "\ny1 ~~ 2*y1"),
    "residual variances",
    parameterization = "theta"
  ))
  refused(paste(m2, "\nf3 =~ 0*y1"), "Each factor needs an item")
  err <- expect_error(
    acfa(paste(m1, "\nf1 ~~ 1*f1"), dat2, ordered = TRUE, silent = TRUE),
    class = "inlavaan_binary_scope"
  )
  expect_match(conditionMessage(err), "is fixed at 1 or more")
  refused("f =~ y1", "at least two items")
  refused(paste(m2, "\nf1 ~~ 1.2*f2"), "positive definite")
  dat <- dat2
  dat$y2[dat$y1 == 0] <- NA
  refused(m1, "`y1` does not have two categories", data = dat)
  dat <- cbind(dat2, g = rep(1:2, 100))
  refused(m1, "groups", data = dat, group = "g")
  refused(paste(m2, "\nf1 ~ f2"), "no regressions")
  dat$y1 <- rep(0:3, 50)
  refused(m1, "`y1` does not have two categories", data = dat)
  err <- expect_error(
    acfa(m1, dat2, ordered = c("y1", "y2"), std.lv = TRUE, silent = TRUE),
    class = "inlavaan_ordinal"
  )
  expect_match(conditionMessage(err), "`y3` is not in `ordered`")
})

test_that("the routes to a binary model give the same fit", {
  skip_on_cran()
  ref <- coef(fit1)
  dat <- dat1
  dat[] <- lapply(dat, ordered)
  by_data <- acfa(mod_binary(1), dat, std.lv = TRUE, silent = TRUE, nsamp = 3)
  expect_equal(coef(by_data), ref, tolerance = 1e-4)
  by_est <- fit_binary(1, dat1, estimator = "MML")
  expect_equal(coef(by_est), ref, tolerance = 1e-4)
})

test_that("a grid that is too coarse gives a warning", {
  skip_lavaan_internals()
  bin <- kernel_binary(1, dat1, points = 11L)
  x <- c(0.98, 0.9, 0.9, 0, 0, 0)
  expect_warning(warn_binary_grid(x, bin), class = "inlavaan_binary_grid")
  fine <- kernel_binary(1, dat1)
  expect_no_warning(warn_binary_grid(x, fine))
})

test_that("other intervals of a theta report are on its scale", {
  skip_on_cran()
  fit <- suppressWarnings(fit_binary(
    1,
    dat1,
    parameterization = "theta",
    control = list(loading_map = "theta")
  ))
  wide <- parameterestimates(fit)
  narrow <- parameterestimates(fit, level = 0.5)
  tau <- wide$op == "|"
  expect_true(all(narrow$ci.lower[tau] < wide$est[tau]))
  expect_true(all(narrow$ci.upper[tau] > wide$est[tau]))
  expect_true(all(narrow$ci.lower[tau] > wide$ci.lower[tau]))
  expect_true(all(narrow$ci.upper[tau] < wide$ci.upper[tau]))
})

test_that("simulate() names the fitted coordinates of a marker report", {
  skip_on_cran()
  fit <- suppressWarnings(acfa(
    mod_binary(1),
    dat1,
    ordered = TRUE,
    std.lv = FALSE,
    silent = TRUE,
    nsamp = 3
  ))
  sim <- simulate(fit, nsim = 1, seed = 1, silent = TRUE)[[1]]
  expect_named(attr(sim, "truth_theta"), names(coef(fit1)))
  expect_named(attr(sim, "truth"), names(coef(fit)))
})

test_that("a model with every loading fixed fits", {
  fit <- acfa(
    "f1 =~ 0.8*y1 + 0.7*y2 + 0.6*y3",
    dat1,
    ordered = TRUE,
    std.lv = TRUE,
    silent = TRUE,
    nsamp = 3
  )
  expect_named(coef(fit), c("y1|t1", "y2|t1", "y3|t1"))
})

test_that("a model that binary items do not identify gives a warning", {
  cond <- function(model, ...) {
    fit <- acfa(
      model,
      dat2,
      ordered = TRUE,
      silent = TRUE,
      test = "none",
      nsamp = 3,
      ...
    )
    get_inlavaan_internal(fit)$model_checks$info_cond
  }
  expect_lt(cond("f =~ y1 + y2 + y3"), 1e4)
  skip_on_cran()
  expect_gt(cond("f =~ y1 + y2"), 1e10)
  two <- "f1 =~ y1 + y2\nf2 =~ y4 + y5"
  expect_gt(cond(paste(two, "\nf1 ~~ 0*f2")), 1e10)
  expect_lt(cond(two), 1e6)
  expect_gt(cond("f1 =~ y1 + y2 + y3\nf2 =~ y4"), 1e10)
  expect_lt(cond(mod_binary(2), control = list(loading_map = "theta")), 1e4)
  suppressWarnings(expect_warning(
    suppressMessages(acfa("f =~ y1 + y2", dat2, ordered = TRUE, nsamp = 3)),
    class = "inlavaan_model_warning"
  ))
})

test_that("compare() warns about fits with different rows", {
  dat <- dat1
  dat$y1[1:40] <- NA
  expect_warning(
    compare(fit1, fit_binary(1, dat)),
    class = "inlavaan_compare_data"
  )
})

test_that("predict() works on the theta scale, and for one person", {
  skip_on_cran()
  fit <- suppressWarnings(fit_binary(1, dat1, parameterization = "theta"))
  one <- suppressMessages(predict(fit, newdata = dat1[1, ], nsamp = 5))
  expect_identical(dim(one[[1]]), c(1L, 1L))
  summ <- summary(one)
  expect_identical(dim(summ$Mean), c(1L, 1L))
  expect_identical(dim(summ$`2.5%`), c(1L, 1L))
})

test_that("a ratio whose denominator can be zero has the right quantiles", {
  # The exact quantiles of a ratio of independent normals with mean 0 are those
  # of a Cauchy distribution
  probs <- c(0.025, 0.25, 0.75, 0.975)
  q <- binary_ratio_quantile(probs, qnorm, qnorm, 0)
  expect_equal(q, stats::qcauchy(probs), tolerance = 0.02)
  # P(X / Y <= r) for X ~ N(0.4, 0.05^2) and Y ~ N(0.05, 0.05^2)
  x <- function(p) qnorm(p, 0.4, 0.05)
  y <- function(p) qnorm(p, 0.05, 0.05)
  r <- binary_ratio_quantile(probs, x, y, 0)
  cdf <- vapply(
    r,
    function(r) {
      f <- function(v) {
        pnorm(sign(v) * (r * v - 0.4) / 0.05) * dnorm(v, 0.05, 0.05)
      }
      stats::integrate(f, -0.4, 0, rel.tol = 1e-8, subdivisions = 1000L)$value +
        stats::integrate(f, 0, 0.5, rel.tol = 1e-8, subdivisions = 1000L)$value
    },
    numeric(1)
  )
  expect_equal(cdf, probs, tolerance = 0.01)
})

test_that("update() to another loading map works on the theta scale", {
  skip_on_cran()
  dat <- sim_binary(1, 300, lam = rep(0.92, 5))
  mod <- "f =~ y1 + y2 + y3 + y4 + y5"
  fit <- suppressWarnings(acfa(
    mod,
    dat,
    ordered = TRUE,
    parameterization = "theta",
    control = list(loading_map = "theta"),
    silent = TRUE,
    test = "none",
    nsamp = 3
  ))
  new <- suppressWarnings(update(fit, control = list(loading_map = "sphere")))
  expect_equal(coef(new), coef(fit), tolerance = 0.2)
})

test_that("loo() numbers the cases by their rows in the data", {
  dat <- dat1
  dat$y1[1] <- NA
  fit <- fit_binary(1, dat, test = "none")
  expect_identical(loo(fit, units = 2:4)$per_unit$unit, 2:4)
  expect_error(loo(fit, units = 1), "case numbers")
  skip_on_cran()
  expect_equal(
    loo(fit, units = 5)$per_unit$l_star,
    loo(fit)$per_unit$l_star[4],
    tolerance = 1e-8
  )
})

test_that("prior draws of a model with one free parameter have one column", {
  fit <- suppressWarnings(acfa(
    "f =~ 0.5*y1 + 0.5*y2 + y3\ny1 | -0.5*t1\ny2 | 0*t1\ny3 | 0.4*t1",
    dat1,
    ordered = TRUE,
    std.lv = TRUE,
    silent = TRUE,
    test = "none",
    nsamp = 3,
    control = list(loading_map = "delta")
  ))
  expect_identical(dim(sampling(fit, nsamp = 4, prior = TRUE)), c(4L, 1L))
})

test_that("standardised residuals of binary items are refused", {
  expect_error(
    residuals(fit1, type = "standardized"),
    class = "inlavaan_binary_method"
  )
})

test_that("the fit warns when fits of a response pattern do not converge", {
  skip_on_cran()
  # The record of a fit whose pattern fits did not all converge
  int <- get_inlavaan_internal(fit_binary(1, dat1))
  int$binary$not_conv <- 7L
  int$binary$grad_max <- 0.02
  dg <- diagnostics_fit(int)$global
  expect_identical(dg[["inner_not_conv"]], 7)
  expect_identical(dg[["inner_grad_max"]], 0.02)
  w <- tryCatch(warn_fit_diagnostics(int), warning = function(w) w)
  expect_s3_class(w, "inlavaan_diagnostics_warning")
  msg <- conditionMessage(w)
  expect_match(msg, "7 fits of a response pattern did not converge")
  expect_match(msg, "inner_int = \"quadrature\"")
})

test_that("the bend warning of a binary fit does not advise a Laplace scan", {
  skip_on_cran()
  fit <- fit_binary(1, dat1)
  int <- get_inlavaan_internal(fit)
  # Force a bend above the level of the warning on the first marginal
  int$engine$diagnostics$marginals$ridge_bend[1L] <- 5
  w <- tryCatch(warn_fit_diagnostics(int), warning = function(w) w)
  expect_s3_class(w, "inlavaan_diagnostics_warning")
  expect_match(conditionMessage(w), "compare with MCMC")
  expect_no_match(conditionMessage(w), "marginal_scan")
})

test_that("a fixed loading sets the scale of a factor whatever OutDec is", {
  std_lv <- function(model) binary_default_std_lv(list(), model, "cfa")$std.lv
  expect_true(std_lv("f =~ y1 + y2 + y3"))
  expect_null(std_lv("f =~ 0.5*y1 + y2 + y3"))
  # The value is read from text. Read as a missing value, it would fix the
  # variance of the factor too, which is another model.
  old <- options(OutDec = ",")
  on.exit(options(old), add = TRUE)
  expect_true(std_lv("f =~ y1 + y2 + y3"))
  expect_null(std_lv("f =~ 0.5*y1 + y2 + y3"))
})
