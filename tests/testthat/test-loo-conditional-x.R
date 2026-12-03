# loo() and waic() on single-level fits with conditional.x = TRUE. Each row is
# scored by the density of its outcomes given its covariates, from the implied
# intercepts, slopes and residual covariance of the outcomes. The same model
# fitted with fixed.x = TRUE, conditional.x = FALSE and meanstructure = TRUE has
# the same free parameters and the same conditional likelihood, so at the same
# posterior the two fits must give the same scores. These identities pin the
# new route to the fixed.x route, which test-loo-fixedx.R pins to reference
# values.

# conditional.x forces a mean structure, and covariates far from 0 then make the
# posterior hard to approximate, so the covariates are centred.
cx_dat <- na.omit(lavaan::HolzingerSwineford1939[
  c(paste0("x", 1:6), "ageyr", "grade", "school")
])
cx_dat$ageyr <- cx_dat$ageyr - mean(cx_dat$ageyr)
cx_dat$grade <- cx_dat$grade - mean(cx_dat$grade)
set.seed(11)
cx_dat <- cx_dat[sort(sample(nrow(cx_dat), 80)), ]
rownames(cx_dat) <- NULL
cx_mod <- "
  f =~ x1 + x2 + x3 + x4
  f ~ ageyr + grade
  x4 ~ grade
"
fit_quick <- function(data, ...) {
  suppressWarnings(asem(
    cx_mod,
    data,
    silent = TRUE,
    nsamp = 3,
    test = "none",
    marginal_method = "gaussian",
    ...
  ))
}
fit_c <- fit_quick(cx_dat, conditional.x = TRUE)

# The log-likelihood of a fit at its posterior summary
ll_at_summary <- function(fit) {
  int <- get_inlavaan_internal(fit)
  K <- if (isTRUE(int$lavmodel@ceq.simple.only)) int$lavmodel@ceq.simple.K
  theta <- if (is.null(K)) {
    int$theta_star
  } else {
    as.numeric(K %*% int$theta_star)
  }
  opts <- fit@Options
  opts$estimator <- "ML"
  inlav_model_loglik(
    pars_to_x(theta, int$partable),
    int$lavmodel,
    int$lavsamplestats,
    int$lavdata,
    opts
  )
}

# The per-unit terms of two fits at the posterior summary of the second
expect_same_scores <- function(fit_a, fit_b, tol = 1e-8) {
  int_b <- get_inlavaan_internal(fit_b)
  at_b <- function(fit) {
    suppressWarnings(loo(fit, theta = int_b$theta_star, Omega = int_b$Omega))
  }
  ra <- at_b(fit_a)
  rb <- at_b(fit_b)
  idx <- match(ra$per_unit$unit, rb$per_unit$unit)
  expect_false(anyNA(idx))
  cols <- c("l_star", "log_cpo_1", "log_cpo_2", "lpd_2", "k_max", "k_ssq")
  for (col in cols) {
    expect_equal(ra$per_unit[[col]], rb$per_unit[[col]][idx], tolerance = tol)
  }
  invisible(list(a = ra, b = rb))
}

test_that("conditional.x rows are scored given their covariates", {
  skip_lavaan_internals()
  res <- loo(fit_c)
  expect_identical(res$flavour, "conditional")
  expect_identical(res$type, "loso")
  expect_identical(res$n_units, 80L)
  expect_true(res$use_second)
  expect_equal(
    sum(res$per_unit$l_star),
    ll_at_summary(fit_c),
    tolerance = 1e-8
  )
  w <- waic(fit_c)
  expect_s3_class(w, "inlavaan_waic")
  expect_identical(w$flavour, "conditional")
})

test_that("the row scores match numerical derivatives", {
  skip_lavaan_internals()
  int <- get_inlavaan_internal(fit_c)
  th <- int$theta_star
  rows <- c(1L, 80L)
  Y <- int$lavdata@X[[1L]][rows, , drop = FALSE]
  X <- int$lavdata@eXo[[1L]][rows, , drop = FALSE]
  s_an <- loso_scores_theta(th, Y, int$lavmodel, int$partable, X = X)
  row_ll <- function(t) {
    cache <- loo_grad_cache(t, int$lavmodel, int$partable)
    rr <- loso_cond_rows(Y, X, cache$mom[[1L]])
    loso_loglik_all(rr$Y, rr$mom)
  }
  h <- 1e-6
  s_num <- vapply(
    seq_along(th),
    function(k) {
      tp <- tm <- th
      tp[k] <- tp[k] + h
      tm[k] <- tm[k] - h
      (row_ll(tp) - row_ll(tm)) / (2 * h)
    },
    numeric(length(rows))
  )
  expect_equal(s_an, s_num, tolerance = 1e-5)
})

test_that("a fixed.x fit of the same model gives the same scores", {
  skip_on_cran()
  fit_j <- fit_quick(cx_dat, fixed.x = TRUE, meanstructure = TRUE)
  expect_identical(loo(fit_j)$flavour, "conditional")
  expect_same_scores(fit_c, fit_j)
  # One flavour, the same outcomes and the same units, so the two fits compare
  expect_no_error(suppressWarnings(compare(fit_c, fit_j, loo = TRUE)))
})

test_that("compare() says that a conditional.x fit is scored conditionally", {
  fit_jx <- fit_quick(cx_dat, fixed.x = FALSE)
  expect_error(
    suppressWarnings(compare(fit_c, fit_jx, loo = TRUE)),
    "is scored conditionally"
  )
})

test_that("two groups with missing outcomes", {
  skip_on_cran()
  dat <- cx_dat
  set.seed(5)
  for (v in paste0("x", 1:4)) {
    dat[sample(nrow(dat), 8), v] <- NA
  }
  # Rows that miss 3 of 4 outcomes take the direct route of the trace term
  dat[1:2, c("x1", "x2", "x3")] <- NA
  args <- list(
    data = dat,
    group = "school",
    group.equal = "loadings",
    missing = "ml"
  )
  fit_cm <- do.call(fit_quick, c(args, conditional.x = TRUE))
  fit_jm <- do.call(fit_quick, c(args, fixed.x = TRUE, meanstructure = TRUE))
  res <- expect_same_scores(fit_cm, fit_jm)$a
  expect_identical(res$n_units, 80L)
  expect_true("group" %in% names(res$per_unit))
  expect_equal(
    sum(loo(fit_cm)$per_unit$l_star),
    ll_at_summary(fit_cm),
    tolerance = 1e-8
  )
})

test_that("the LOO tracks refits without the unit", {
  skip_on_cran()
  res <- loo(fit_c)
  units <- c(1L, 40L, 80L)
  pu <- res$per_unit[match(units, res$per_unit$unit), ]
  # The predictive density of the left-out row under the posterior of a refit
  # on the other rows, to second order around the refit's own centre.
  refit <- vapply(
    units,
    function(i) {
      int_i <- get_inlavaan_internal(
        fit_quick(cx_dat[-i, ], conditional.x = TRUE)
      )
      loo(
        fit_c,
        units = i,
        theta = int_i$theta_star,
        Omega = int_i$Omega
      )$per_unit$lpd_2
    },
    numeric(1)
  )
  expect_lt(max(abs(pu$log_cpo_2 - refit)), 0.03)
  expect_true(all(abs(pu$log_cpo_2 - refit) < abs(pu$log_cpo_1 - refit)))
})
