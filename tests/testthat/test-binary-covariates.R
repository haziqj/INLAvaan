# Covariates of the factors in models of binary items (R/binary-kernels.R and
# R/binary-model.R)

# Binary items with three on each of q factors, whose means depend on age, with
# mean `centre` and SD 10, and on a 0/1 covariate
gamma_cov <- function(q) {
  rbind(c(0.05, 0.4), c(-0.03, 0.5), c(0.06, -0.4))[seq_len(q), , drop = FALSE]
}
sim_cov <- function(q, n, centre = 0, seed = 1, rho = 0.4, gam = gamma_cov(q)) {
  set.seed(seed)
  age <- rnorm(n, 0, 10)
  sex <- rbinom(n, 1, 0.5)
  psi <- matrix(rho, q, q)
  diag(psi) <- 1
  eta <- matrix(rnorm(n * q), n) %*%
    chol(psi) +
    tcrossprod(cbind(age, sex), gam)
  lam <- rep(c(0.8, 0.7, 0.6), q)
  ystar <- eta[, rep(seq_len(q), each = 3L), drop = FALSE] *
    rep(lam, each = n) +
    matrix(rnorm(n * 3 * q), n) * rep(sqrt(1 - lam^2), each = n)
  tau <- rep(c(-0.3, 0.1, 0.5), q)
  out <- as.data.frame(1L * (ystar > rep(tau, each = n)))
  names(out) <- paste0("y", seq_len(3 * q))
  cbind(out, age = age + centre, sex = sex)
}
mod_cov <- function(q, reg = "age + sex") {
  f <- paste0("f", seq_len(q))
  items <- vapply(
    seq_len(q),
    function(k) paste0("y", 3 * k - 2:0, collapse = " + "),
    ""
  )
  paste(
    c(paste(f, "=~", items), if (!is.null(reg)) paste(f, "~", reg)),
    collapse = "\n"
  )
}
fit_cov <- function(q, data, model = mod_cov(q), ...) {
  acfa(
    model,
    data,
    ordered = paste0("y", seq_len(3 * q)),
    silent = TRUE,
    nsamp = 50,
    ...
  )
}
# The kernel of a model and a point in its parameters, without a fit
kernel_cov <- function(
  q,
  data,
  link = "probit",
  half = NULL,
  reg = "age + sex"
) {
  # lavaan can warn about the correlations of a small sample
  setup <- suppressWarnings(lavaan::cfa(
    mod_cov(q, reg),
    data,
    ordered = paste0("y", seq_len(3 * q)),
    std.lv = TRUE,
    estimator = "PML",
    do.fit = FALSE
  ))
  binary_setup(setup@Model, setup@Data, NULL, link, half = half)
}
x_cov <- function(bin, centre = 0) {
  q <- bin$q
  x <- numeric(bin$nx)
  gam <- gamma_cov(q)
  x[bin$lam_x] <- rep(c(0.8, -0.6, 0.7), q)
  x[bin$gam_x] <- gam[bin$gam_m]
  x[bin$tau_x] <- rep(c(-0.3, 0.1, 0.5), q) +
    x[bin$lam_x] * gam[bin$fac, 1] * centre
  x[bin$psi_x] <- c(0.45, -0.3, 0.2)[seq_along(bin$psi_x)]
  x
}

dat_cov <- sim_cov(1, 200)
fit_cov1 <- fit_cov(1, dat_cov)

test_that("a factor of binary items can have covariates", {
  expect_s4_class(fit_cov1, "INLAvaan")
  expect_length(coef(fit_cov1), 8L)
  expect_true(all(c("f1~age", "f1~sex") %in% names(coef(fit_cov1))))
  expect_true(all(is.finite(coef(fit_cov1))))
  pe <- parameterestimates(fit_cov1)
  reg <- pe[pe$op == "~", ]
  expect_true(all(reg$ci.lower < reg$est & reg$est < reg$ci.upper))
  int <- get_inlavaan_internal(fit_cov1)
  expect_gte(int$binary$half, 6)
  expect_identical(
    unique(int$summary[c("f1~age", "f1~sex"), "Prior"]),
    "normal(0,10)"
  )
  expect_output(print(summary(fit_cov1)), "Regressions")
})

test_that("a fit with covariates has a DIC and no PPP", {
  test <- get_inlavaan_internal(fit_cov1)$test
  expect_identical(test$computed, "dic")
  expect_match(test$skipped[["ppp"]], "one distribution of the items")
  expect_warning(
    skipped <- binary_skip_tests(c("ppp", "dic"), "ppp", 1L, has_x = TRUE),
    class = "inlavaan_binary_test"
  )
  expect_named(skipped, "ppp")
})

test_that("predict() and simulate() use the covariates", {
  skip_on_cran()
  scores <- suppressMessages(predict(fit_cov1, nsamp = 3))
  expect_identical(dim(scores[[1]]), c(200L, 1L))
  new <- dat_cov[1:4, ]
  scores <- suppressMessages(predict(fit_cov1, newdata = new, nsamp = 3))
  expect_identical(dim(scores[[1]]), c(4L, 1L))
  expect_error(
    suppressMessages(predict(fit_cov1, newdata = new[names(new) != "age"])),
    "no column"
  )
  new$age[2] <- NA
  expect_error(
    suppressMessages(predict(fit_cov1, newdata = new)),
    "no missing"
  )
  sim <- simulate(fit_cov1, nsim = 1, seed = 1)[[1]]
  expect_identical(dim(sim), dim(dat_cov))
  expect_identical(sim$age, dat_cov$age)
  sim <- simulate(fit_cov1, nsim = 1, sample.nobs = 30)[[1]]
  expect_true(all(sim$age %in% dat_cov$age))
  expect_identical(nrow(sim), 30L)
})

test_that("the methods run on a fit with covariates", {
  units <- loo(fit_cov1)$per_unit
  expect_identical(nrow(units), 200L)
  irt <- irt_parameters(fit_cov1, nsamp = 20)
  expect_identical(irt$item, paste0("y", 1:3))
  expect_type(unclass(diagnostics(fit_cov1)), "double")
})

test_that("models with covariates outside the scope are refused", {
  skip_on_cran()
  refused <- function(model, pattern, data = dat, ...) {
    err <- expect_error(
      fit_cov(2, data, model, ...),
      class = "inlavaan_ordinal"
    )
    expect_match(gsub("\\s+", " ", conditionMessage(err)), pattern)
  }
  dat <- sim_cov(2, 60)
  base <- mod_cov(2, NULL)
  reg <- function(...) paste(c(base, ...), collapse = "\n")
  refused(reg("f1 ~ age", "f2 ~ f1"), "no regressions among the factors")
  refused(reg("f1 ~ age", "y1 ~ age"), "not directly on an item")
  refused(reg("f1 ~ age", "age ~ sex"), "only regressions")
  refused(reg("f1 ~ age + sex", "age ~~ sex"), "covariates are fixed")
  refused(reg("f1 ~ a*age", "f2 ~ a*age"), "equality constraints")
  refused(mod_cov(2), "cannot be `FALSE`", conditional.x = FALSE)
  refused(mod_cov(2), "does not take covariates", std.ov = TRUE)
  refused(mod_cov(2), "does not take covariates", inner_int = "esn")
  refused(mod_cov(2), "does not take covariates", inner_int = "laplace")
  refused(
    reg("f1 ~ 0.5*age", "f2 ~ sex"),
    "cannot be fixed at a value other",
    std.lv = FALSE
  )
  dat$sex <- factor(dat$sex)
  refused(mod_cov(2), "must be numeric")
  dat$sex <- ordered(dat$sex)
  refused(mod_cov(2), "must be numeric")
  dat <- sim_cov(3, 60)
  dat$y10 <- dat$y1
  dat$y11 <- dat$y5
  err <- expect_error(
    acfa(
      paste(mod_cov(3), "f4 =~ y10 + y11", "f4 ~ age", sep = "\n"),
      dat,
      ordered = paste0("y", 1:11),
      silent = TRUE
    ),
    class = "inlavaan_binary_scope"
  )
  expect_match(conditionMessage(err), "covariates takes at most")
})

test_that("the patterns are pairs of answers and covariates", {
  y <- rbind(c(1, 2), c(1, 2), c(1, 2), c(2, NA))
  x <- cbind(c(0, 0, 1, 1))
  pat <- binary_patterns(y, x)
  expect_identical(pat$n_pat, c(2L, 1L, 1L))
  expect_identical(pat$pat_of_row, c(1L, 1L, 2L, 3L))
  expect_identical(pat$x_rows, x[c(1, 3), , drop = FALSE])
  expect_identical(pat$x_of_pat, c(1L, 2L, 2L))
})

test_that("the likelihood with covariates is the integral over the factor", {
  skip_on_cran()
  dat <- sim_cov(1, 40, centre = 50)
  mu <- drop(as.matrix(dat[c("age", "sex")]) %*% t(gamma_cov(1)))
  # The logistic distribution with variance 1
  links <- list(probit = pnorm, logit = function(z) plogis(z * pi / sqrt(3)))
  for (link in names(links)) {
    bin <- kernel_cov(1, dat, link, half = 10)
    x <- x_cov(bin, 50)
    lam <- x[bin$lam_x]
    ref <- vapply(
      seq_len(40),
      function(i) {
        sgn <- 2 * unlist(dat[i, 1:3]) - 1
        f <- function(z) {
          vapply(
            z,
            function(e) {
              arg <- lam * (mu[i] + e) - x[bin$tau_x]
              prod(links[[link]](sgn * arg / sqrt(1 - lam^2))) * dnorm(e)
            },
            numeric(1)
          )
        }
        log(stats::integrate(f, -9, 9, rel.tol = 1e-11)$value)
      },
      numeric(1)
    )
    expect_equal(binary_casewise(x, bin)$loglik, ref, tolerance = 1e-8)
  }
})

test_that("the scores with covariates are those of the log-likelihood", {
  skip_on_cran()
  skip_if_not_installed("numDeriv")
  for (q in 1:3) {
    dat <- sim_cov(q, 25, centre = 50)
    for (link in c("probit", "logit")) {
      bin <- kernel_cov(q, dat, link, half = 8)
      x <- x_cov(bin, 50)
      num <- numDeriv::jacobian(function(z) binary_casewise(z, bin)$loglik, x)
      expect_equal(binary_casewise(x, bin)$scores, num, tolerance = 1e-7)
      expect_equal(
        binary_grad(x, bin),
        numDeriv::grad(binary_loglik, x, bin = bin),
        tolerance = 1e-7
      )
    }
  }
})

test_that("the gradient holds where the grid cuts the factors", {
  skip_on_cran()
  skip_if_not_installed("numDeriv")
  # The means of some persons lie near the end of this grid
  dat <- sim_cov(2, 25)
  dat$age <- 6 * dat$age
  bin <- kernel_cov(2, dat)
  x <- x_cov(bin)
  expect_gt(abs(binary_range_error(x, bin)), 1e-4)
  num <- numDeriv::grad(binary_loglik, x, bin = bin)
  expect_equal(binary_grad(x, bin), num, tolerance = 1e-7)
})

test_that("the origin of a covariate moves the thresholds only", {
  skip_on_cran()
  for (q in 1:3) {
    raw <- kernel_cov(q, sim_cov(q, 40, centre = 50), half = 8)
    centred <- kernel_cov(q, sim_cov(q, 40), half = 8)
    expect_equal(
      binary_loglik(x_cov(raw, 50), raw),
      binary_loglik(x_cov(centred), centred),
      tolerance = 1e-11
    )
  }
})

test_that("with coefficients of 0 the likelihood is that of the factor model", {
  skip_on_cran()
  dat <- sim_cov(2, 100)
  bin <- kernel_cov(2, dat)
  x <- x_cov(bin)
  x[bin$gam_x] <- 0
  x[bin$tau_x] <- 0.1
  plain <- kernel_cov(2, dat, reg = NULL)
  x0 <- numeric(plain$nx)
  x0[plain$lam_x] <- x[bin$lam_x]
  x0[plain$tau_x] <- 0.1
  x0[plain$psi_x] <- x[bin$psi_x]
  expect_equal(binary_loglik(x, bin), binary_loglik(x0, plain))
  # The kernel with no covariates has none of their fields
  expect_null(plain$gamma0)
  expect_null(binary_integrate(binary_pars(x0, plain), plain)$base)
})

# The log-likelihood of each pattern as the sum over the grid with every term
# on the log scale
sum_log <- function(x, bin) {
  par <- binary_pars(x, bin)
  pts <- bin$grid$x
  eta <- as.matrix(expand.grid(rep(list(pts), bin$q)))
  mu <- binary_means(par, bin)
  log_sum <- function(l) max(l) + log(sum(exp(l - max(l))))
  vapply(
    seq_along(bin$n_pat),
    function(r) {
      dev <- eta - rep(mu[bin$x_of_pat[r], ], each = nrow(eta))
      prior <- -rowSums((dev %*% par$prec) * dev) / 2
      items <- 0
      for (j in seq_len(bin$p)) {
        z <- (par$lam[j] * eta[, bin$fac[j]] - par$tau[j]) / par$sig[j]
        way <- bin$y1[r, j] - bin$y0[r, j]
        items <- items + abs(way) * pnorm(way * z, log.p = TRUE)
      }
      log_sum(prior + items) - log_sum(prior)
    },
    numeric(1)
  )
}

test_that("opposed means under a high correlation keep the likelihood right", {
  skip_on_cran()
  skip_if_not_installed("numDeriv")
  at_size <- function(q, size, rho, half) {
    dat <- sim_cov(q, 20)
    dat$age <- seq(-1, 1, length.out = 20)
    bin <- kernel_cov(q, dat, half = half)
    x <- x_cov(bin)
    x[bin$gam_x] <- cbind(c(size, -size, 0)[seq_len(q)], 0)[bin$gam_m]
    x[bin$psi_x] <- rho
    list(bin = bin, x = x)
  }
  # Each of these is beyond the range of doubles for a W centred at 0
  for (case in list(c(4, 0.95), c(6, 0.95), c(3, 0.98), c(2, 0.99))) {
    at <- at_size(2, case[1], case[2], half = 6 + 1.25 * case[1])
    val <- binary_casewise(at$x, at$bin)$loglik
    expect_equal(val, sum_log(at$x, at$bin), tolerance = 1e-11)
    # Small steps in the correlation, which is near its bound
    num <- numDeriv::grad(
      binary_loglik,
      at$x,
      bin = at$bin,
      method.args = list(d = 1e-3, eps = 1e-5)
    )
    expect_equal(binary_grad(at$x, at$bin), num, tolerance = 1e-6)
    expect_no_warning(warn_binary_grid(at$x, at$bin))
  }
  at <- at_size(3, 2.5, 0.95, half = 8)
  val <- binary_casewise(at$x, at$bin)$loglik
  expect_equal(val, sum_log(at$x, at$bin), tolerance = 1e-11)
  num <- numDeriv::grad(
    binary_loglik,
    at$x,
    bin = at$bin,
    method.args = list(d = 1e-3, eps = 1e-5)
  )
  expect_equal(binary_grad(at$x, at$bin), num, tolerance = 1e-6)
})

test_that("answers far from what the covariates imply keep their likelihood", {
  skip_on_cran()
  bin <- kernel_cov(1, sim_cov(1, 40), half = 50)
  x <- x_cov(bin)
  x[bin$lam_x] <- c(0.8, 0.7, 0.6)
  # One ordinary person, and one whose mean is 40 with the lowest answers
  bin$y1 <- rbind(c(1, 0, 1), 0)
  bin$y0 <- 1 - bin$y1
  bin$n_pat <- c(1L, 1L)
  bin$pat_of_row <- bin$x_of_pat <- 1:2
  bin$x_rows <- rbind(0, c(800, 0))
  lam <- x[bin$lam_x]
  tau <- binary_pars(x, bin)$tau
  pts <- bin$grid$x
  l <- dnorm(pts, 40, log = TRUE)
  for (j in 1:3) {
    z <- (lam[j] * pts - tau[j]) / sqrt(1 - lam[j]^2)
    l <- l + pnorm(-z, log.p = TRUE)
  }
  val <- binary_casewise(x, bin)$loglik
  ref <- max(l) + log(sum(exp(l - max(l))) * bin$grid$step)
  expect_lt(ref, -400)
  expect_equal(val[2], ref, tolerance = 1e-10)
  bin1 <- bin
  bin1[c("y1", "y0")] <- list(
    bin$y1[1, , drop = FALSE],
    bin$y0[1, , drop = FALSE]
  )
  bin1$n_pat <- bin1$pat_of_row <- bin1$x_of_pat <- 1L
  bin1$memo <- new.env()
  expect_equal(val[1], binary_casewise(x, bin1)$loglik)
})

# The kernel with the answers and the factor means (less their centre) of some
# persons set by hand
set_persons <- function(bin, x, y1, means) {
  bin$y1 <- y1
  bin$y0 <- 1 - y1
  bin$n_pat <- rep(1L, nrow(y1))
  bin$pat_of_row <- bin$x_of_pat <- seq_len(nrow(y1))
  gam <- diag(bin$q)
  gam[bin$gam_m] <- x[bin$gam_x]
  bin$x_rows <- means %*% t(solve(gam))
  bin$x_bar <- c(0, 0)
  bin$memo <- new.env()
  bin
}

test_that("a sum near the largest double has finite scores", {
  skip_on_cran()
  bin <- kernel_cov(2, sim_cov(2, 40), half = 23.8)
  x <- x_cov(bin)
  x[bin$lam_x] <- c(
    0.83824430409632633,
    0.83722331030434005,
    0.88910301868291575,
    0.81336059283395301,
    0.81735616142814982,
    0.95745823881006797
  )
  x[bin$tau_x] <- c(
    0.10904111612620515,
    0.50854289807904263,
    0.93385882771408135,
    1.29028722522432981,
    1.69809938350792655,
    2.37202775654546816
  )
  x[bin$psi_x] <- 0.9
  # All answers are 1 for a person whose factors have low means
  low <- c(-6.5587361871739596, -5.9271889003419131)
  size <- c(0.99, 1, 1.002, 1.01)
  bin <- set_persons(bin, x, matrix(1, 4, 6), outer(size, low))
  case <- binary_casewise(x, bin)
  expect_equal(case$loglik, sum_log(x, bin), tolerance = 1e-10)
  expect_true(all(is.finite(case$scores)))
  # The derivative in the correlation moves little from person to person
  expect_lt(diff(range(case$scores[, bin$psi_x])), 1)
})

test_that("the likelihood is defined up to a correlation of 1", {
  skip_on_cran()
  for (q in 2:3) {
    dat <- sim_cov(q, 30)
    dat$age <- dat$age / 5
    bin <- kernel_cov(q, dat, half = c(NA, 11, 8)[q])
    x <- x_cov(bin)
    x[bin$gam_x] <- cbind(c(1.2, -1.2, 0.5)[seq_len(q)], 0)[bin$gam_m]
    val <- vapply(
      c(0.9998, 0.9999, 0.99999, 0.999999),
      function(rho) {
        x[bin$psi_x] <- rho
        expect_true(all(is.finite(binary_grad(x, bin))))
        binary_loglik(x, bin)
      },
      numeric(1)
    )
    expect_lt(diff(range(val)), 2)
  }
})

test_that("persons far from the fit keep no tables of the grid", {
  skip_on_cran()
  # Every person has the answers that its means make unlikely
  bin <- kernel_cov(2, sim_cov(2, 40), half = 17)
  x <- x_cov(bin)
  x[bin$lam_x] <- 0.8
  means <- cbind(seq(9, 11, length.out = 60), 10)
  bin <- set_persons(bin, x, matrix(0, 60, 6), means)
  int <- binary_integrate(binary_pars(x, bin), bin)
  tables <- function(parts) sum(lengths(lapply(parts, `[[`, "w")) > 0)
  expect_identical(tables(int$parts), 0L)
  expect_lte(tables(int$base$parts), 20L)
  expect_lt(as.numeric(object.size(int$parts)), 1e6)
  # The sum of their log-likelihoods is that of the persons one by one
  one <- vapply(
    c(1, 30, 60),
    function(i) {
      alone <- set_persons(bin, x, matrix(0, 1, 6), means[i, , drop = FALSE])
      binary_loglik(x, alone)
    },
    numeric(1)
  )
  expect_equal(int$val[c(1, 30, 60)], one, tolerance = 1e-10)
})

test_that("the grid is wide enough for the covariates, or the fit warns", {
  skip_on_cran()
  bin <- kernel_cov(1, dat_cov, half = 8)
  x <- x_cov(bin)
  expect_no_warning(warn_binary_grid(x, bin))
  expect_null(binary_wider_half(x, bin))
  x[bin$gam_x[1]] <- 0.4
  expect_gt(binary_wider_half(x, bin), 13)
  w <- expect_warning(warn_binary_grid(x, bin), class = "inlavaan_binary_grid")
  expect_match(conditionMessage(w), "too narrow for the covariates")
  # A fit that starts on a narrow grid widens it
  set.seed(4)
  dat <- data.frame(age = rnorm(200))
  eta <- 3 * dat$age + rnorm(200)
  for (j in 1:3) {
    dat[[paste0("y", j)]] <- 1L * (0.8 * eta + 0.6 * rnorm(200) > 0)
  }
  wide <- fit_cov(1, dat, mod_cov(1, "age"), test = "none")
  local_mocked_bindings(binary_start_half = function(...) 6)
  again <- fit_cov(1, dat, mod_cov(1, "age"), test = "none")
  expect_gt(get_inlavaan_internal(again)$binary$half, 10)
  expect_equal(coef(again), coef(wide), tolerance = 1e-3)
})

test_that("the blocks of the grid check add up to the log-likelihood", {
  skip_on_cran()
  bin <- kernel_cov(3, sim_cov(3, 30))
  x <- x_cov(bin)
  expect_equal(binary_loglik_blocks(x, bin, size = 7L), binary_loglik(x, bin))
})

test_that("the start values are near the estimates", {
  skip_on_cran()
  fit <- suppressWarnings(fit_cov(
    2,
    sim_cov(2, 400, centre = 20),
    test = "none"
  ))
  pt <- get_inlavaan_internal(fit)$partable
  start <- pt$parstart[pt$mat %in% c("beta", "tau")]
  est <- coef(fit)[pt$names[pt$mat %in% c("beta", "tau")]]
  expect_equal(start, unname(est), tolerance = 0.3)
})

test_that("the fit warns when the prior of the thresholds moves a coefficient", {
  skip_on_cran()
  fit <- function(centre, ...) {
    int <- NULL
    w <- capture_warnings(
      int <- get_inlavaan_internal(acfa(
        mod_cov(1),
        sim_cov(1, 400, centre = centre),
        ordered = paste0("y", 1:3),
        verbose = FALSE,
        test = "none",
        nsamp = 3,
        control = list(threshold_prior = "zero"),
        ...
      ))
    )
    far <- grepl("prior of the thresholds", w)
    age <- int$summary["f1~age", c("Mean", "SD")]
    pull <- binary_prior_pull(int$theta_star_novbc, int$Omega, int$partable)
    list(text = w[far], age = age, pull = pull[pull$covariate == "age", ])
  }
  ref <- fit(0)
  expect_length(ref$text, 0L)
  raw <- fit(60)
  text <- gsub("\\s+", " ", raw$text)
  expect_match(text, "large effect on the regression coefficients of `age`")
  expect_match(text, "moves a coefficient of `age` by more than half")
  expect_no_match(text, "smaller by a fifth")
  expect_match(text, "Leave `threshold_prior = \"zero\"` out of `control`")
  expect_match(text, "subtract the mean of `age`")
  # What the rule says of the prior is what the prior does
  moved <- (ref$age$Mean - raw$age$Mean) / raw$age$SD
  expect_gt(moved, 0.5)
  expect_equal(raw$pull$shift, moved, tolerance = 0.2)
  expect_equal(raw$pull$width, ref$age$SD / raw$age$SD, tolerance = 0.05)
  # A wide prior does not move it, however far the mean
  wide <- fit(60, dp = priors_for(tau = "normal(0,100)"))
  expect_length(wide$text, 0L)
  expect_equal(wide$age$Mean, ref$age$Mean, tolerance = 0.01)
  # A year, where the prior leaves nothing of the effect
  year <- fit(2020)
  expect_length(year$text, 1L)
  expect_match(gsub("\\s+", " ", year$text), "`age` smaller by a fifth")
  expect_lt(abs(year$age$Mean), 0.2 * ref$age$Mean)
})

test_that("the warning does not say that the prior shrinks a coefficient", {
  skip_on_cran()
  # Rare items and no effect of age. The prior pulls the thresholds down to 0,
  # which takes the coefficient of a raw age away from 0.
  set.seed(3)
  age <- rnorm(500, 0, 10)
  lam <- c(0.8, 0.75, 0.7, 0.8, 0.7)
  ystar <- outer(rnorm(500), lam) +
    matrix(rnorm(2500), 500) * rep(sqrt(1 - lam^2), each = 500)
  dat <- as.data.frame(1L * (ystar > 1.5))
  names(dat) <- paste0("y", 1:5)
  est <- function(centre, prior = "zero") {
    dat$age <- age - mean(age) + centre
    fit <- acfa(
      "f =~ y1 + y2 + y3 + y4 + y5\n f ~ age",
      dat,
      ordered = paste0("y", 1:5),
      verbose = FALSE,
      test = "none",
      nsamp = 3,
      control = list(threshold_prior = prior)
    )
    coef(fit)[["f~age"]]
  }
  expect_no_warning(ref <- est(0), class = "inlavaan_binary_centre")
  w <- expect_warning(raw <- est(50), class = "inlavaan_binary_centre")
  expect_gt(abs(raw), 1.3 * abs(ref))
  expect_match(gsub("\\s+", " ", conditionMessage(w)), "or away from it")
  # The default prior does not see the origin, so it has no warning
  expect_no_warning(
    mean <- est(50, "mean"),
    class = "inlavaan_binary_centre"
  )
  expect_equal(mean, ref, tolerance = 1e-4)
})

test_that("the check of the prior takes a covariate on any scale", {
  skip_on_cran()
  pull <- function(scale) {
    dat <- dat_cov
    dat$age <- (dat$age + 50) * scale
    set.seed(1)
    # Its own warning is not the question here
    int <- suppressWarnings(get_inlavaan_internal(
      fit_cov(1, dat, control = list(threshold_prior = "zero"))
    ))
    out <- binary_prior_pull(int$theta_star_novbc, int$Omega, int$partable)
    list(pull = out, dic = int$DIC$dic)
  }
  ref <- pull(1)
  # Such as a time in seconds
  big <- pull(1e8)
  expect_equal(big$pull, ref$pull, tolerance = 0.01)
  expect_equal(big$dic, ref$dic, tolerance = 1e-4)
  # No inverse, no statement about the prior
  int <- get_inlavaan_internal(fit_cov1)
  expect_null(binary_prior_pull(
    int$theta_star_novbc,
    0 * int$Omega,
    int$partable
  ))
})

test_that("the DIC of two factors takes a covariate on any scale", {
  skip_on_cran()
  # With more draws than binary_dic_draws, the deviance is also taken from the
  # quadratic at every draw, which needs the inverse of Omega. The cap on the VB
  # correction counts the steps of the mode search, which the scale changes, so
  # it is lifted here.
  dic <- function(scale) {
    dat <- sim_cov(2, 80)
    dat$age <- dat$age * scale
    set.seed(1)
    fit <- acfa(
      mod_cov(2, "age"),
      dat,
      ordered = paste0("y", 1:6),
      silent = TRUE,
      nsamp = binary_dic_draws + 50L,
      test = "dic",
      control = list(vb_budget = Inf)
    )
    get_inlavaan_internal(fit)$DIC
  }
  ref <- dic(1)
  expect_length(ref$loglik_samp, binary_dic_draws)
  big <- dic(1e8)
  expect_equal(big$dic, ref$dic, tolerance = 1e-4)
  expect_equal(big$pD, ref$pD, tolerance = 1e-2)
})

test_that("collinear covariates are found", {
  skip_on_cran()
  # Whether a Cholesky factor of their cross-products fails is up to rounding
  for (k in list(c(2, 1), c(-3, 2), c(1, 5), c(-1, 1), c(0.3, 7))) {
    dat <- dat_cov
    dat$copy <- k[1] * dat$age + k[2]
    fit <- suppressWarnings(fit_cov(
      1,
      dat,
      mod_cov(1, "age + copy"),
      test = "none",
      vb_correction = FALSE
    ))
    int <- get_inlavaan_internal(fit)
    expect_gt(int$model_checks$info_cond, 1e10)
    expect_match(paste(int$warnings, collapse = " "), "do not identify")
  }
})

test_that("a fit with covariates is identified when the items are", {
  skip_on_cran()
  int <- get_inlavaan_internal(fit_cov1)
  info <- binary_information(int$theta_star_novbc, int)
  expect_lt(info_condition(info)$cond, 1e4)
  # The origin of the covariates does not change the information
  raw <- int
  raw$lavdata@eXo[[1]][, 1] <- raw$lavdata@eXo[[1]][, 1] + 1000
  expect_equal(binary_information(int$theta_star_novbc, raw), info)
  expect_false(isTRUE(int$model_checks$info_cond > 1e10))
})

test_that("the loo() scores with covariates are those of the likelihood", {
  skip_on_cran()
  int <- get_inlavaan_internal(fit_cov1)
  theta <- int$theta_star
  view <- binary_loo_view(int, theta)
  num <- vapply(
    seq_along(theta),
    function(j) {
      up <- down <- theta
      up[j] <- up[j] + 1e-5
      down[j] <- down[j] - 1e-5
      (binary_loo_view(int, up)$l_star - binary_loo_view(int, down)$l_star) /
        2e-5
    },
    numeric(200)
  )
  expect_equal(unname(view$s_mat), unname(num), tolerance = 1e-5)
})

test_that("fits with and without covariates can be compared", {
  skip_on_cran()
  plain <- fit_cov(1, dat_cov, mod_cov(1, NULL))
  tab <- suppressMessages(compare(fit_cov1, plain, loo = TRUE))
  expect_setequal(tab$Model, c("fit_cov1", "plain"))
  expect_false(is.unsorted(-tab$ELPD))
  expect_true(all(is.finite(tab$elpd_diff)))
})

test_that("factor scores have the means that the covariates give", {
  skip_on_cran()
  int <- get_inlavaan_internal(fit_cov1)
  x <- sample_params_posterior(int, 200)$x_samp
  new <- dat_cov[1:3, ]
  new[paste0("y", 1:3)] <- NA
  new$age <- c(0, 40, -40)
  new$sex <- 0
  set.seed(1)
  draws <- suppressMessages(binary_predict_lv(int, x[rep(1:200, 20), ], new))
  eta <- rowMeans(vapply(draws, drop, numeric(3)))
  expect_equal(
    unname(eta),
    c(0, 40, -40) * mean(x[, 4]),
    tolerance = 0.05
  )
})

test_that("a person far from the fit has no factor scores, and only that one", {
  skip_on_cran()
  int <- get_inlavaan_internal(fit_cov1)
  x <- sample_params_posterior(int, 20)$x_samp
  new <- dat_cov[1:3, ]
  new$age <- c(0, 5000, 10)
  w <- expect_warning(
    draws <- suppressMessages(binary_predict_lv(int, x, new)),
    class = "inlavaan_binary_far"
  )
  expect_match(conditionMessage(w), "row 2 of the new data", fixed = TRUE)
  eta <- vapply(draws, drop, numeric(3))
  expect_true(all(is.na(eta[2, ])))
  expect_true(all(is.finite(eta[c(1, 3), ])))
  class(draws) <- "predict.inlavaan_internal"
  expect_identical(is.na(summary(draws)$Mode[, 1]), c(FALSE, TRUE, FALSE))
  expect_identical(is.na(summary(draws)[["2.5%"]][, 1]), c(FALSE, TRUE, FALSE))
  # Far from the fit, but on the grid
  new$age <- c(0, 600, 10)
  eta <- vapply(
    suppressMessages(binary_predict_lv(int, x, new)),
    drop,
    numeric(3)
  )
  expect_true(all(is.finite(eta)))
})

test_that("single draws beyond the widest grid keep their factor scores", {
  skip_on_cran()
  int <- get_inlavaan_internal(fit_cov1)
  bin <- binary_of_fit(int)
  x <- sample_params_posterior(int, 2)$x_samp
  # The mean of the factor is 25 above its centre in one draw and 80 in the
  # other. Their average is inside the widest grid, which ends at 60.
  x[, bin$gam_x] <- rbind(c(0.25, 0), c(0.8, 0))
  new <- dat_cov[rep(1, 2000), ]
  new[paste0("y", 1:3)] <- NA
  new$age <- bin$x_bar[1] + 100
  set.seed(1)
  eta <- vapply(
    suppressMessages(binary_predict_lv(int, x, new)),
    drop,
    numeric(2000)
  )
  expect_equal(
    colMeans(eta),
    c(0.25, 0.8) * new$age[1],
    tolerance = 0.002,
    ignore_attr = TRUE
  )
  expect_equal(unname(apply(eta, 2L, sd)), c(1, 1), tolerance = 0.1)
})

test_that("answers against the covariates keep their scores beyond the grid", {
  skip_on_cran()
  # The covariates put the mean of a factor beyond the widest grid. Case 1 has
  # the first category for every item, case 2 the second, and case 3 has both
  # and a missing answer. Two loadings of three are positive, so the answers of
  # at least one case are against the mean. The reference is a sum over a grid
  # around the mode.
  exact <- function(x, bin, r, sign) {
    par <- binary_pars(x, bin)
    mu <- drop(par$gamma %*% bin$x_rows[r, ])
    logd <- function(e) {
      z <- sign * par$scale * (par$lam * e[bin$fac] - par$tau) / par$sig
      sum(binary_item_lp(z, par$link)) -
        sum((e - mu) * (par$prec %*% (e - mu))) / 2
    }
    opt <- list(par = mu)
    for (i in 1:3) {
      opt <- optim(
        opt$par,
        function(e) -logd(e),
        method = "BFGS",
        hessian = TRUE,
        control = list(reltol = 1e-14)
      )
    }
    root <- t(chol(solve(opt$hessian)))
    z <- seq(-7, 7, length.out = c(401, 81, 29)[bin$q])
    pts <- as.matrix(expand.grid(rep(list(z), bin$q))) %*% t(root)
    pts <- pts + rep(opt$par, each = nrow(pts))
    w <- apply(pts, 1L, logd)
    w <- exp(w - max(w))
    mean <- colSums(w * pts) / sum(w)
    sd <- sqrt(colSums(w * pts^2) / sum(w) - mean^2)
    rbind(mean + par$centre, sd)
  }
  n <- 4000
  for (q in 1:3) {
    for (link in c("probit", "logit")) {
      dat <- sim_cov(q, 60, centre = 5)
      bin <- kernel_cov(q, dat, link)
      x <- x_cov(bin, 5)
      ans <- rbind(1, 2, rep(c(2, 1, NA), q))[rep(1:3, each = n), ]
      # Means of the factor of 1.1 to 1.3 times the widest half-width
      age <- c(1.3, 1.3, 1.1)[q] * binary_max_half[q] / 0.05
      new <- binary_patterns(ans, cbind(rep(age, 3 * n), 0))
      bin[names(new)] <- new
      set.seed(1)
      eta <- binary_draw_far(x, bin, 1L)
      for (i in 1:3) {
        rows <- (i - 1) * n + seq_len(n)
        sign <- bin$y1[i, ] - bin$y0[i, ]
        ref <- exact(x, bin, 1L, sign)
        got <- eta[rows, , drop = FALSE]
        info <- paste("factors", q, link, "case", i)
        z <- (colMeans(got) - ref[1L, ]) / (ref[2L, ] / sqrt(n))
        expect_lt(max(abs(z)), 4.5, label = info)
        # The uniform step within a cell adds step^2 / 12
        sd <- sqrt(ref[2L, ]^2 + bin$grid$step^2 / 12)
        expect_equal(
          apply(got, 2L, sd),
          sd,
          tolerance = 0.05,
          label = info,
          ignore_attr = TRUE
        )
      }
    }
  }
})

test_that("the search of a far score finds the mode for steep items", {
  # One factor, all answers against its mean. The slopes times the distance go
  # up to 1e9, where the probit loses the digits of its derivatives.
  cases <- expand.grid(
    lam = c(0.5, 0.95, 0.999, 0.999999),
    mu = c(-1, 1) * rep(c(60, 1e3, 1e4, 1e6), each = 2)
  )
  mode_at <- function(i, reference = FALSE) {
    lam <- cases$lam[i]
    mu <- cases$mu[i]
    par <- list(
      lam = rep(lam, 3),
      tau = c(-0.3, 0.1, 0.5),
      sig = rep(sqrt(1 - lam^2), 3),
      link = "probit",
      scale = 1,
      prec = matrix(1)
    )
    sign <- rep(-sign(mu), 3)
    if (!reference) {
      return(binary_score_mode(mu, sign, par, c(1L, 1L, 1L)))
    }
    slope <- sign * par$lam / par$sig
    cut <- sign * par$tau / par$sig
    # The derivative of log F, by its expansion where z is very negative
    ratio <- function(z) {
      ifelse(
        z < -50,
        -z - 1 / z + 2 / z^3,
        exp(dnorm(z, log = TRUE) - pnorm(z, log.p = TRUE))
      )
    }
    uniroot(
      function(e) sum(slope * ratio(slope * e - cut)) - (e - mu),
      sort(c(mu, -5 * sign(mu))),
      tol = 1e-9
    )$root
  }
  got <- vapply(seq_len(nrow(cases)), mode_at, numeric(1))
  expect_true(all(is.finite(got)))

  skip_on_cran()
  for (i in seq_along(got)) {
    ref <- mode_at(i, reference = TRUE)
    expect_lt(
      abs(got[i] - ref),
      0.01,
      label = paste("error at", cases$lam[i], cases$mu[i])
    )
  }
})

test_that("a factor that another one pulls past the grid keeps its scores", {
  skip_on_cran()
  fit <- fit_cov(
    2,
    sim_cov(2, 400, rho = 0.85, gam = rbind(c(0.05, 0), c(-0.05, 0))),
    mod_cov(2, "age"),
    test = "none"
  )
  # The covariate puts the first factor 22 above its centre, with the widest
  # grid ending at 30, and the second as far below it. The first half of the
  # persons has no answers. The others have none to the items of the first
  # factor, and their answers to the items of the second go against its mean.
  n <- 1000
  new <- as.data.frame(matrix(NA_real_, 2 * n, 6))
  names(new) <- paste0("y", 1:6)
  new[n + seq_len(n), 4:6] <- 1
  new$age <- 22 / coef(fit)[["f1~age"]]
  set.seed(1)
  draws <- suppressMessages(predict(fit, newdata = new, nsamp = 20))
  # In every draw the regression of the first factor on the second is the same
  # line for both halves
  gap <- vapply(
    draws,
    function(eta) {
      eta <- unclass(eta)
      free <- eta[seq_len(n), ]
      pulled <- colMeans(eta[n + seq_len(n), ]) - colMeans(free)
      pulled[[1]] - cor(free)[1, 2] * pulled[[2]]
    },
    numeric(1)
  )
  expect_lt(abs(mean(gap)), 0.2)
  expect_lt(max(abs(gap)), 1)
})

test_that("modes that the answers pull to the end of the grid are found", {
  skip_on_cran()
  # Against a search of every mode, with strong correlations, steep items and
  # large thresholds
  found <- 0
  for (q in 2:3) {
    bin <- kernel_cov(q, sim_cov(q, 60))
    x <- x_cov(bin)
    set.seed(q)
    n <- 300
    for (i in 1:20) {
      x[bin$lam_x] <- runif(3 * q, 0.4, 0.97)
      x[bin$tau_x] <- rnorm(3 * q)
      x[bin$psi_x] <- if (q == 2) runif(1, -0.95, 0.95) else c(0.6, 0.6, -0.2)
      # The covariates are the means of the first two factors
      gam <- rbind(c(1, 0), c(0, 1), c(1, -1) / 2)[seq_len(q), ]
      x[bin$gam_x] <- gam[bin$gam_m]
      top <- c(26, 10)[q - 1]
      sign <- matrix(sample(c(-1, 1), n * q, TRUE), n)[, bin$fac]
      bin[c("y1", "y0")] <- list(1 * (sign > 0), 1 * (sign < 0))
      bin$x_rows <- matrix(runif(2 * n, -top, top), n)
      bin$x_of_pat <- seq_len(n)
      bin$grid <- binary_grid(q, half = binary_max_half[q])
      par <- binary_pars(x, bin)
      mu <- binary_means(par, bin)
      mode <- vapply(
        seq_len(n),
        function(p) {
          max(abs(binary_score_mode(mu[p, ], sign[p, ], par, bin$fac)))
        },
        numeric(1)
      )
      out <- which(mode + 4 > bin$grid$half)
      expect_identical(binary_pulled_out(x, bin, seq_len(n)), out)
      found <- found + length(out)
    }
  }
  expect_gt(found, 100)
})

test_that("a bent ridge from a covariate that is not centred has its advice", {
  skip_on_cran()
  w <- capture_warnings(acfa(
    mod_cov(1, "age"),
    sim_cov(1, 200, centre = 200),
    ordered = paste0("y", 1:3),
    verbose = FALSE,
    test = "none",
    nsamp = 3,
    control = list(centring = FALSE)
  ))
  text <- gsub("\\s+", " ", paste(w, collapse = " "))
  expect_match(text, "ridge bend")
  expect_match(text, "Subtract the means of the covariates")
  expect_match(text, "centring = FALSE")
  expect_no_match(text, "does not improve")
})

test_that("predict() builds the interactions of the model syntax", {
  skip_on_cran()
  fit <- fit_cov(1, dat_cov, mod_cov(1, "age + sex + age:sex"), test = "none")
  x <- as.numeric(binary_newdata_x(
    dat_cov,
    get_inlavaan_internal(fit)$lavdata,
    c(0, 0, 0)
  ))
  expect_equal(x, c(dat_cov$age, dat_cov$sex, dat_cov$age * dat_cov$sex))
  scores <- suppressMessages(predict(fit, newdata = dat_cov[1:5, ], nsamp = 2))
  expect_true(all(is.finite(scores[[1]])))
})

test_that("a prior on a regression needs factors that are not scaled", {
  skip_on_cran()
  mod <- "f1 =~ 1*y1 + y2 + y3\nf1 ~ prior(\"normal(0.05,0.001)\")*age"
  err <- expect_error(
    fit_cov(1, dat_cov, mod, test = "none"),
    class = "inlavaan_prior_scale"
  )
  expect_match(conditionMessage(err), "free a loading")
  fit <- fit_cov(1, dat_cov, sub("1*y1", "y1", mod, fixed = TRUE))
  expect_equal(coef(fit)[["f1~age"]], 0.05, tolerance = 0.01)
})

test_that("compare() notices fits to other rows of the same number", {
  skip_on_cran()
  drop_rows <- function(rows) {
    dat <- dat_cov
    dat$age[rows] <- NA
    fit_cov(1, dat, test = "none")
  }
  first <- drop_rows(1:20)
  last <- drop_rows(181:200)
  expect_warning(
    compare(first, last),
    "same rows",
    class = "inlavaan_compare_data"
  )
  # The same persons, under other row numbers and in another order
  plain <- fit_cov(1, dat_cov[200:21, ], mod_cov(1, NULL), test = "none")
  expect_no_warning(compare(first, plain))
})

test_that("compare() does not blame the rows for outcomes on another scale", {
  skip_on_cran()
  dat <- lavaan::HolzingerSwineford1939
  fit <- function(...) {
    acfa("f =~ x1 + x2 + x3", dat, silent = TRUE, test = "none", nsamp = 3, ...)
  }
  raw <- fit()
  scaled <- fit(std.ov = TRUE)
  w <- expect_warning(compare(raw, scaled), class = "inlavaan_compare_data")
  text <- gsub("\\s+", " ", conditionMessage(w))
  expect_no_match(text, "different rows")
  expect_match(text, "std.ov = TRUE")
})

test_that("draws of the last factor use the covariates once", {
  skip_on_cran()
  # With no answers, the scores are draws from the model of the factors
  for (q in 2:3) {
    dat <- sim_cov(q, 4)
    dat$age <- c(-30, 0, 20, 30)
    bin <- kernel_cov(q, sim_cov(q, 40, centre = 10), half = 9)
    bin[c("y1", "y0")] <- list(matrix(0, 4, 3 * q), matrix(0, 4, 3 * q))
    bin$x_rows <- cbind(dat$age, dat$sex) - rep(bin$x_bar, each = 4)
    bin$x_of_pat <- 1:4
    bin$pat_of_row <- rep(1:4, each = 5000)
    x <- x_cov(bin, 10)
    set.seed(2)
    eta <- binary_draw_eta(x, bin)
    mu <- cbind(dat$age, dat$sex) %*% t(gamma_cov(q))
    for (r in 1:4) {
      rows <- bin$pat_of_row == r
      expect_lt(max(abs(colMeans(eta[rows, ]) - mu[r, ])), 0.06)
      psi <- diag(q)
      psi[bin$psi_m] <- x[bin$psi_x]
      psi <- pmax(psi, t(psi)) + pmin(psi, t(psi))
      expect_lt(max(abs(cov(eta[rows, ]) - psi + diag(q))), 0.08)
    }
  }
})

test_that("binary_simulate() gives items with the margins of the covariates", {
  skip_on_cran()
  # Many data sets at one value of the parameters, whose margins are known
  lam <- c(0.8, 0.7, 0.6)
  gam <- c(0.05, 0.4)
  tau <- c(-0.3, 0.1, 0.5)
  int <- get_inlavaan_internal(fit_cov1)
  n <- nrow(dat_cov)
  set.seed(1)
  sims <- replicate(
    200,
    as.matrix(binary_simulate(c(lam, gam, tau), int, n)[paste0("y", 1:3)])
  )
  mu <- drop(as.matrix(dat_cov[c("age", "sex")]) %*% gam)
  gap <- apply(sims, 1:2, mean) - pnorm(outer(mu, lam) - rep(tau, each = n))
  old <- dat_cov$age > 5
  expect_lt(max(abs(colMeans(gap[old, ]))), 0.02)
  expect_lt(max(abs(colMeans(gap[!old, ]))), 0.02)
})

test_that("the marker and theta scales convert the coefficients", {
  skip_on_cran()
  marker <- fit_cov(1, dat_cov, std.lv = FALSE)
  theta <- fit_cov(1, dat_cov, parameterization = "theta")
  int <- get_inlavaan_internal(marker)
  expect_equal(
    int$mloglik,
    get_inlavaan_internal(fit_cov1)$mloglik,
    tolerance = 1e-6
  )
  x <- sample_params_posterior(binary_std(int), 5)$x_samp
  out <- binary_to_marker(x, int$marker)
  # The loadings y1 to y3, age, sex and the thresholds
  expect_equal(out[, 3], x[, 4] * x[, 1])
  expect_equal(out[, 4], x[, 5] * x[, 1])
  expect_equal(
    coef(theta)[["f1~age"]],
    coef(fit_cov1)[["f1~age"]],
    tolerance = 0.05
  )
  # A theta report keeps the variances of the covariates
  pe <- parameterestimates(theta)
  expect_gt(pe$est[pe$lhs == "age" & pe$op == "~~" & pe$rhs == "age"], 50)
})

test_that("persons with missing covariates are left out", {
  skip_on_cran()
  dat <- dat_cov
  dat$age[1:4] <- NA
  dat$y1[3:10] <- NA
  ml <- fit_cov(1, dat, missing = "ml")
  expect_identical(lavaan::lavInspect(ml, "ntotal"), 196L)
  listwise <- fit_cov(1, dat)
  expect_identical(lavaan::lavInspect(listwise, "ntotal"), 190L)
  expect_identical(nrow(loo(ml)$per_unit), 196L)
})

test_that("a factor with no covariates next to one with them gives a message", {
  skip_on_cran()
  dat <- sim_cov(2, 100)
  fit <- function(...) {
    acfa(
      paste(c(mod_cov(2, NULL), "f1 ~ age", ...), collapse = "\n"),
      dat,
      ordered = paste0("y", 1:6),
      test = "none",
      nsamp = 3,
      vb_correction = FALSE,
      verbose = FALSE
    )
  }
  keep <- function(cnd) {
    if (!inherits(cnd, "inlavaan_binary_fixed_psi")) {
      invokeRestart("muffleMessage")
    }
  }
  expect_message(
    withCallingHandlers(fit(), message = keep),
    class = "inlavaan_binary_fixed_psi"
  )
  expect_no_message(withCallingHandlers(fit("f1 ~~ f2"), message = keep))
})

test_that("two and three factors with covariates fit", {
  skip_on_cran()
  fit <- fit_cov(2, sim_cov(2, 400), link = "logit")
  expect_true(all(is.finite(coef(fit))))
  expect_true("f1~~f2" %in% names(coef(fit)))
  fit <- fit_cov(3, sim_cov(3, 60), test = "none")
  expect_true(all(is.finite(coef(fit))))
})

test_that("two factors with two covariates agree with MCMC", {
  skip_on_cran()
  # Posterior means and SDs from Stan on these data, with the same model and
  # priors: 8 chains of 6,000 draws, largest Monte Carlo error 0.011 SD.
  # fmt: skip
  ref <- data.frame(matrix(
    c(
      0.7275, 0.0475,  0.6616, 0.0473,  0.5882, 0.0526,  0.7113, 0.0458,
      0.6461, 0.0478,  0.9052, 0.0388,  0.3934, 0.0652,  0.7134, 0.0453,
      0.5874, 0.0526,  0.7446, 0.0461, -0.4478, 0.0603,  0.2215, 0.0587,
      0.6302, 0.0621, -0.0407, 0.0585,  0.3458, 0.0590, -0.2540, 0.0574,
      0.7536, 0.0620, -0.1657, 0.0564,  0.3172, 0.0574, -0.6300, 0.0610,
      0.5991, 0.0664, -0.3009, 0.0584, -0.6769, 0.1167,  0.2816, 0.1099,
      0.2549, 0.0659
    ),
    ncol = 2,
    byrow = TRUE,
    dimnames = list(
      c(
        paste0(rep(c("f1=~y", "f2=~y"), each = 5), 1:10),
        paste0("y", 1:10, "|t1"),
        c("f1~x1", "f2~x1", "f1~x2", "f2~x2", "f1~~f2")
      ),
      c("mean", "sd")
    )
  ))
  set.seed(101)
  n <- 500
  x <- cbind(x1 = rnorm(n), x2 = rbinom(n, 1, 0.5))
  x <- x - rep(colMeans(x), each = n)
  gam <- cbind(c(0.5, -0.3), c(-0.4, 0.5))
  psi <- matrix(c(1, 0.3, 0.3, 1), 2)
  eta <- tcrossprod(x, gam) + matrix(rnorm(2 * n), n) %*% chol(psi)
  lam <- c(0.8, 0.7, 0.6, 0.75, 0.65, 0.8, 0.5, 0.7, 0.6, 0.75)
  tau <- c(-0.5, 0.2, 0.6, 0, 0.4, -0.3, 0.8, -0.1, 0.3, -0.6)
  noise <- matrix(rnorm(10 * n), n) * rep(sqrt(1 - lam^2), each = n)
  ystar <- eta[, rep(1:2, each = 5)] * rep(lam, each = n) + noise
  y <- 1L * (ystar > rep(tau, each = n))
  colnames(y) <- paste0("y", 1:10)
  # The references are for these data only
  counts <- c(328, 210, 140, 258, 188, 300, 114, 283, 190, 365)
  expect_equal(unname(colSums(y)), counts)
  fit <- asem(
    "f1 =~ y1 + y2 + y3 + y4 + y5
     f2 =~ y6 + y7 + y8 + y9 + y10
     f1 ~ x1 + x2
     f2 ~ x1 + x2
     f1 ~~ f2",
    data.frame(y, x),
    ordered = colnames(y),
    test = "none",
    silent = TRUE
  )
  est <- parameterestimates(fit)
  est <- est[
    match(rownames(ref), paste0(est$lhs, est$op, est$rhs)),
  ]
  expect_lt(max(abs(est$est - ref$mean) / ref$sd), 0.1)
  expect_lt(max(abs(est$se / ref$sd - 1)), 0.05)
})

## ----- Centred thresholds ----------------------------------------------------

# The log posterior of a fit and its gradient, in the coordinates of the engine
posterior_cov <- function(int) {
  pt <- int$partable
  map <- pars_to_x_map(pt)
  bin <- binary_of_fit(int)
  cache <- prepare_priors_for_optim(pt)
  spec <- centring_prior_spec(pt)
  prior_at <- function(theta, x) {
    centring_prior_pars(loading_to_base(theta, map$loading), x, spec)
  }
  list(
    lp = function(theta) {
      x <- pars_to_x(theta, pt, map)
      binary_loglik(x, bin) +
        prior_logdens_vectorized(prior_at(theta, x), cache, debug = FALSE) +
        loading_ldj(theta, map$loading)
    },
    gr = function(theta) {
      x <- pars_to_x(theta, pt, map)
      prior <- centring_prior_grad(
        prior_grad_vectorized(prior_at(theta, x), cache),
        x,
        spec
      )
      pars_chain_rule(binary_grad(x, bin), theta, x, pt, map) +
        loading_pull(prior, theta, map$loading) +
        loading_ldj_grad(theta, map$loading)
    }
  )
}

test_that("centred thresholds keep the exact posterior", {
  skip_on_cran()
  skip_if_not_installed("numDeriv")
  check <- function(q, data, ..., control = list()) {
    fit <- fit_cov(
      q,
      data,
      ...,
      test = "none",
      vb_correction = FALSE,
      marginal_method = "gaussian",
      control = control
    )
    on <- off <- binary_std(get_inlavaan_internal(fit))
    expect_length(on$centred, 3L * q)
    attr(off$partable, "centring") <- NULL
    loading <- attr(on$partable, "loading_map")
    set.seed(1)
    raw <- on$partable$parstart[on$partable$free > 0L]
    raw <- raw + 0.02 * rnorm(length(raw)) * abs(raw)
    theta_on <- loading_from_base(centre_theta(raw, on$partable), loading)
    theta_off <- loading_from_base(raw, loading)
    expect_gt(max(abs(theta_on - theta_off)), 1)
    at_on <- posterior_cov(on)
    expect_equal(
      at_on$lp(theta_on),
      posterior_cov(off)$lp(theta_off),
      tolerance = 1e-12
    )
    expect_equal(
      at_on$gr(theta_on),
      numDeriv::grad(at_on$lp, theta_on),
      tolerance = 1e-6
    )
  }
  for (q in 1:3) {
    check(q, sim_cov(q, 80, centre = 50, seed = q))
  }
  dat <- sim_cov(2, 80, centre = 50)
  check(2, dat, link = "logit", control = list(loading_map = "theta"))
  check(2, dat, control = list(loading_map = "delta"))
  check(2, dat, std.lv = FALSE)
  check(2, dat, sub("y1", "0.7*y1", mod_cov(2)), std.lv = TRUE)
  dat$y1[1:10] <- NA
  dat$y5[5:15] <- NA
  check(2, dat, missing = "ml")
})

test_that("a covariate that is not centred does not narrow the posterior", {
  skip_on_cran()
  # Under a flat prior on the thresholds the origin of a covariate does not
  # change the posterior of the loadings and the coefficients
  sds <- function(data, ...) {
    fit <- fit_cov(
      1,
      data,
      mod_cov(1, "age"),
      test = "none",
      dp = priors_for(tau = "normal(0,1000)"),
      ...
    )
    get_inlavaan_internal(fit)$summary[1:4, "SD"]
  }
  ref <- sds(sim_cov(1, 400))
  raw <- sim_cov(1, 400, centre = 50)
  expect_equal(sds(raw), ref, tolerance = 0.01)
  expect_lt(min(sds(raw, control = list(centring = FALSE)) / ref), 0.97)
})

test_that("covariates centred in the data leave the thresholds alone", {
  skip_on_cran()
  dat <- dat_cov
  dat$age <- dat$age - mean(dat$age)
  dat$sex <- dat$sex - mean(dat$sex)
  set.seed(1)
  on <- get_inlavaan_internal(fit_cov(1, dat))
  set.seed(1)
  off <- fit_cov(1, dat, control = list(centring = FALSE))
  expect_length(on$centred, 0L)
  expect_identical(on$summary, get_inlavaan_internal(off)$summary)
})

test_that("prior draws of centred thresholds are on the raw scale", {
  skip_on_cran()
  # The loading map of the fit starts from centred thresholds, so the draws are
  # centred first. The wrong order gives a prior SD of 30 or more.
  dat <- sim_cov(1, 200, centre = 50)
  for (map in c("sphere", "theta", "delta")) {
    fit <- suppressWarnings(fit_cov(
      1,
      dat,
      test = "none",
      control = list(loading_map = map, threshold_prior = "zero")
    ))
    set.seed(1)
    x <- sampling(fit, prior = TRUE, nsamp = 4000)
    tau <- grepl("|", colnames(x), fixed = TRUE)
    expect_equal(sum(tau), 3L, info = map)
    expect_equal(
      unname(apply(x[, tau], 2L, sd)),
      rep(1.5, 3),
      tolerance = 0.06,
      info = map
    )
  }
})

test_that("every report of a centred threshold is of its raw value", {
  skip_on_cran()
  dat <- sim_cov(1, 400, centre = 50)
  items <- paste0("y", 1:3)
  tau <- paste0(items, "|t1")
  for (args in list(
    list(),
    list(control = list(loading_map = "theta")),
    list(std.lv = FALSE),
    list(parameterization = "theta")
  )) {
    fit <- do.call(fit_cov, c(list(1, dat, mod_cov(1, "age")), args))
    int <- get_inlavaan_internal(fit)
    set.seed(1)
    draws <- sampling(fit, nsamp = 20000)[, tau]
    med <- apply(draws, 2L, stats::median)
    sds <- apply(draws, 2L, stats::sd)
    gap <- abs(int$summary[tau, "50%"] - med) / sds
    expect_lt(max(gap), 0.05)
    expect_equal(
      unname(apply(draws, 2L, stats::quantile, 0.95)),
      parameterestimates(fit, level = 0.9)[
        parameterestimates(fit)$op == "|",
        "ci.upper"
      ],
      tolerance = 0.05
    )
  }
  fit <- acfa(
    "f1 =~ y1 + y2 + y3\nf1 ~ age",
    dat,
    ordered = items,
    silent = TRUE,
    control = list(threshold_prior = "zero")
  )
  int <- get_inlavaan_internal(fit)
  # The difficulties, the prior draws and a refit from the mode
  irt <- irt_parameters(fit, nsamp = 4000)
  est <- coef(fit)
  expect_equal(irt$b, unname(est[tau] / est[1:3]), tolerance = 0.1)
  prior <- sampling(fit, prior = TRUE, nsamp = 4000)
  expect_equal(
    unname(apply(prior[, tau], 2L, sd)),
    rep(1.5, 3),
    tolerance = 0.1
  )
  again <- get_inlavaan_internal(update(fit, test = "none"))
  expect_lt(again$opt$iterations, int$opt$iterations)
  # The scores of the cases are in the centred coordinates
  view <- binary_loo_view(int, int$theta_star)
  h <- 1e-5
  num <- vapply(
    seq_along(int$theta_star),
    function(j) {
      e <- replace(numeric(length(int$theta_star)), j, h)
      (binary_loo_view(int, int$theta_star + e)$l_star -
        binary_loo_view(int, int$theta_star - e)$l_star) /
        (2 * h)
    },
    numeric(400)
  )
  expect_equal(unname(view$s_mat), num, tolerance = 1e-5)
})

## ----- Where the prior of the thresholds is ----------------------------------

# The log posterior and the gradient that inlavaan() gives to the engine, and
# its parameter table, without a fit
engine_cov <- function(...) {
  local_mocked_bindings(engine_fns = function(joint_lp, joint_lp_grad) {
    stop(structure(
      list(
        message = "",
        lp = joint_lp,
        gr = joint_lp_grad,
        pt = environment(joint_lp)$pt
      ),
      class = c("captured", "error", "condition")
    ))
  })
  tryCatch(fit_cov(...), captured = identity)
}
# The coordinates of the engine at the raw parameters, with angles as loadings
engine_at <- function(fns, raw) {
  loading_from_base(centre_packed(raw, fns$pt), attr(fns$pt, "loading_map"))
}

test_that("the prior of the thresholds is where threshold_prior says", {
  skip_on_cran()
  skip_if_not_installed("numDeriv")
  dat <- sim_cov(2, 60, centre = 50)
  mod <- "f1 =~ y1 + y2 + y3\nf2 =~ y4 + y5 + y6\nf1 ~ age + sex\nf2 ~ age"
  lam <- c(0.7, 0.5, -0.4, 0.6, 0.8, 0.3)
  gam <- c(0.04, 0.5, -0.02)
  tau <- c(1.2, 0.8, -0.9, -0.5, -0.6, 0.4)
  raw <- c(asin(lam), gam, atanh(0.3), tau)
  names(raw) <- c(
    paste0(rep(c("f1=~y", "f2=~y"), each = 3), 1:6),
    c("f1~age", "f1~sex", "f2~age", "f1~~f2"),
    paste0("y", 1:6, "|t1")
  )
  # The thresholds at the means of the covariates
  mean_f1 <- sum(gam[1:2] * colMeans(dat[c("age", "sex")]))
  mean_f2 <- gam[3] * mean(dat$age)
  t <- tau - lam * rep(c(mean_f1, mean_f2), each = 3)
  expect_gt(max(abs(t - tau)), 1)
  # The default prior, and one from the syntax
  mod <- paste0(mod, "\ny2 | prior('normal(0.5,0.3)')*t1\nf1 ~~ f2")
  log_prior <- function(th) {
    sum(dnorm(th, c(0, 0.5, 0, 0, 0, 0), c(1.5, 0.3, 1.5, 1.5, 1.5, 1.5), TRUE))
  }
  for (map in c("sphere", "delta", "theta")) {
    lp <- list()
    for (prior in c("mean", "zero")) {
      for (centring in c(TRUE, FALSE)) {
        fns <- engine_cov(
          2,
          dat,
          mod,
          control = list(
            loading_map = map,
            threshold_prior = prior,
            centring = centring
          )
        )
        info <- paste(map, prior, centring)
        theta <- engine_at(fns, unname(raw[fns$pt$names[fns$pt$free > 0L]]))
        expect_equal(
          fns$gr(theta),
          numDeriv::grad(fns$lp, theta),
          tolerance = 1e-6,
          info = info
        )
        lp[[prior]] <- c(lp[[prior]], fns$lp(theta))
      }
      # The centring is a change of coordinates only
      expect_equal(lp[[prior]][1], lp[[prior]][2], tolerance = 1e-12)
    }
    expect_equal(
      lp$mean[1] - lp$zero[1],
      log_prior(t) - log_prior(tau),
      tolerance = 1e-9
    )
  }
})

test_that("the origin of a covariate changes the raw thresholds only", {
  skip_on_cran()
  fit <- function(shift, ...) {
    dat <- dat_cov
    dat$age <- dat$age - mean(dat$age) + shift
    dat$sex <- dat$sex - mean(dat$sex)
    set.seed(1)
    fit_cov(1, dat, test = "none", ...)
  }
  same <- c(paste0("f1=~y", 1:3), "f1~age", "f1~sex")
  ref <- get_inlavaan_internal(fit(0))
  # The two placements are one when the covariates are centred
  zero <- fit(0, control = list(threshold_prior = "zero"))
  expect_identical(ref$summary, get_inlavaan_internal(zero)$summary)
  expect_length(ref$centred, 0L)
  for (shift in c(50, 2020)) {
    int <- get_inlavaan_internal(fit(shift))
    expect_length(int$centred, 3L)
    expect_equal(int$mloglik, ref$mloglik, tolerance = 1e-6)
    expect_equal(
      int$theta_star_novbc,
      ref$theta_star_novbc,
      tolerance = 1e-4
    )
    expect_equal(
      int$summary[same, c("Mean", "SD")],
      ref$summary[same, c("Mean", "SD")],
      tolerance = 1e-3
    )
    # tau = t + lambda Gamma xbar
    x <- sampling(fit(shift), nsamp = 2000)
    t <- x[, 6:8] - x[, 1:3] * x[, "f1~age"] * shift
    expect_equal(
      unname(colMeans(t)),
      ref$summary[paste0("y", 1:3, "|t1"), "Mean"],
      tolerance = 0.05
    )
  }
})

test_that("persons with no answers do not move the prior", {
  skip_on_cran()
  dat <- sim_cov(1, 200, centre = 50)
  extra <- dat[1:60, ]
  extra[paste0("y", 1:3)] <- NA
  extra$age <- extra$age + 20
  fit <- function(dat, ...) {
    fit_cov(1, dat, mod_cov(1, "age"), test = "none", missing = "ml", ...)
  }
  ref <- fit(dat)
  more <- fit(rbind(dat, extra))
  expect_equal(
    get_inlavaan_internal(more)$mloglik,
    get_inlavaan_internal(ref)$mloglik,
    tolerance = 1e-6
  )
  expect_equal(coef(more), coef(ref), tolerance = 1e-3)
})

test_that("prior draws follow the prior of the thresholds", {
  skip_on_cran()
  dat <- sim_cov(1, 100, centre = 50)
  x_bar <- colMeans(dat[c("age", "sex")])
  dp <- priors_for(tau = "normal(1,0.2)", beta = "normal(0,0.5)")
  for (args in list(
    list(),
    list(centring = FALSE),
    list(loading_map = "theta"),
    list(loading_map = "delta", centring = FALSE),
    list(threshold_prior = "zero"),
    list(threshold_prior = "zero", centring = FALSE)
  )) {
    info <- paste(names(args), unlist(args), collapse = " ")
    fit <- suppressWarnings(
      fit_cov(1, dat, test = "none", dp = dp, control = args)
    )
    set.seed(1)
    x <- sampling(fit, prior = TRUE, nsamp = 4000)
    tau <- x[, paste0("y", 1:3, "|t1")]
    t <- tau - x[, 1:3] * drop(x[, c("f1~age", "f1~sex")] %*% x_bar)
    zero <- identical(args$threshold_prior, "zero")
    on <- if (zero) tau else t
    off <- if (zero) t else tau
    expect_lt(max(abs(colMeans(on) - 1)), 0.02, label = info)
    expect_lt(max(abs(apply(on, 2L, sd) / 0.2 - 1)), 0.05, label = info)
    expect_gt(min(apply(off, 2L, sd)), 5, label = info)
  }
  # The parameters that simulate() draws from the prior
  fit <- suppressWarnings(fit_cov(1, dat, test = "none", dp = dp))
  sims <- simulate(fit, nsim = 50, prior = TRUE, seed = 1, silent = TRUE)
  x <- t(vapply(sims, attr, numeric(8), "truth"))
  t <- x[, 6:8] - x[, 1:3] * drop(x[, 4:5] %*% x_bar)
  expect_lt(max(abs(t - 1)), 1)
})

test_that("a prior that the user writes follows threshold_prior", {
  skip_on_cran()
  dat <- sim_cov(1, 200, centre = 50)
  mod <- paste0(mod_cov(1), "\ny2 | prior('normal(1,0.001)')*t1")
  at <- function(prior) {
    est <- coef(suppressWarnings(
      fit_cov(
        1,
        dat,
        mod,
        test = "none",
        control = list(threshold_prior = prior)
      )
    ))
    reg <- est[["f1~age"]] * mean(dat$age) + est[["f1~sex"]] * mean(dat$sex)
    tau <- est[["y2|t1"]]
    c(zero = tau, mean = tau - est[["f1=~y2"]] * reg)
  }
  expect_equal(at("mean")[["mean"]], 1, tolerance = 0.02)
  expect_gt(abs(at("mean")[["zero"]] - 1), 0.5)
  expect_equal(at("zero")[["zero"]], 1, tolerance = 0.02)
})

test_that("threshold_prior is for models of binary items only", {
  dat <- lavaan::HolzingerSwineford1939
  expect_error(
    acfa(
      "f =~ x1 + x2 + x3",
      dat,
      silent = TRUE,
      control = list(threshold_prior = "zero")
    ),
    class = "inlavaan_binary_args"
  )
})
