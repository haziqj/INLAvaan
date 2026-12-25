# The two-level kernels of R/twolevel-kernels.R: the log-likelihood and its
# gradient against lavaan's two-level code and a numerical gradient.

# Every test here runs INLAvaan's kernels on lavaan's internal objects
skip_lavaan_internals()

tlk_data <- lavaan::Demo.twolevel[lavaan::Demo.twolevel$cluster %in% 1:40, ]
tlk_data$g <- ifelse(tlk_data$cluster %% 2 == 0, "a", "b")

# Two groups, with the within loadings held equal across them
tlk_model_mg <- "
  group: a
  level: 1
    fw =~ y1 + l2*y2 + l3*y3
    fw ~ x1
  level: 2
    fb =~ y1 + y2 + y3
  group: b
  level: 1
    fw =~ y1 + l2*y2 + l3*y3
    fw ~ x1
  level: 2
    fb =~ y1 + y2 + y3
"

tlk_models <- list(
  # One factor at each level
  cfa = "
    level: 1
      fw =~ y1 + y2 + y3
    level: 2
      fb =~ y1 + y2 + y3
  ",
  # Covariates at both levels, one of them between-only
  covariates = "
    level: 1
      fw =~ y1 + y2 + y3
      fw ~ x1 + x2
    level: 2
      fb =~ y1 + y2 + y3
      fb ~ w1
  ",
  # A between-only outcome, and loadings held equal across the levels
  between_outcome = "
    level: 1
      fw =~ y1 + a*y2 + b*y3
    level: 2
      fb =~ y1 + a*y2 + b*y3
      w2 ~ fb + w1
  "
)

tlk_fits <- lapply(tlk_models, function(m) {
  suppressWarnings(lavaan::sem(
    m,
    data = tlk_data,
    cluster = "cluster",
    ceq.simple = TRUE,
    se = "none"
  ))
})

tlk_fits$multigroup <- suppressWarnings(lavaan::sem(
  tlk_model_mg,
  data = tlk_data,
  cluster = "cluster",
  group = "g",
  ceq.simple = TRUE,
  se = "none"
))

tlk_lavaan <- list(rs = NULL, twolevel = FALSE, twolevel_fiml = NULL)

tlk_loglik <- function(fit, x, multilevel = NULL) {
  inlav_model_loglik(
    x,
    fit@Model,
    fit@SampleStats,
    fit@Data,
    fit@Options,
    fit@Cache,
    multilevel = multilevel
  )
}

tlk_grad <- function(fit, x, multilevel = NULL) {
  inlav_model_grad(
    x,
    fit@Model,
    fit@SampleStats,
    fit@Data,
    fit@Cache,
    multilevel = multilevel
  )
}

# A point away from the estimates, in lavaan's packed parameters, with every
# variance at least 0.1
tlk_point <- function(fit, seed) {
  set.seed(seed)
  x <- lavaan::lav_model_get_parameters(fit@Model)
  x <- x + 0.05 * stats::rnorm(length(x))
  pt <- lavaan::parTable(fit)
  var_idx <- unique(pt$free[pt$op == "~~" & pt$lhs == pt$rhs & pt$free > 0])
  x[var_idx] <- pmax(abs(x[var_idx]), 0.1)
  x
}

tlk_k <- function(fit) {
  K <- fit@Model@ceq.simple.K
  if (length(K) == 0L) diag(fit@Model@nx.free) else K
}

test_that("the kernels take two-level models with complete data only", {
  for (fit in tlk_fits) {
    expect_true(twolevel_kernel_ok(fit@Model, fit@SampleStats, fit@Data))
  }
  dat_na <- tlk_data
  dat_na$y1[c(3, 40, 77)] <- NA
  fit_na <- suppressWarnings(lavaan::sem(
    tlk_models$cfa,
    data = dat_na,
    cluster = "cluster",
    missing = "ml",
    se = "none"
  ))
  expect_false(twolevel_kernel_ok(
    fit_na@Model,
    fit_na@SampleStats,
    fit_na@Data
  ))
  single <- lavaan::cfa("f =~ x1 + x2 + x3", lavaan::HolzingerSwineford1939)
  expect_false(twolevel_kernel_ok(
    single@Model,
    single@SampleStats,
    single@Data
  ))
})

test_that("the log-likelihood equals lavaan's", {
  for (fit in tlk_fits) {
    x <- lavaan::lav_model_get_parameters(fit@Model)
    expect_equal(tlk_loglik(fit, x), as.numeric(lavaan::logLik(fit)))
    for (seed in 1:3) {
      x <- tlk_point(fit, seed)
      expect_equal(
        tlk_loglik(fit, x),
        tlk_loglik(fit, x, multilevel = tlk_lavaan),
        tolerance = 1e-12
      )
    }
  }
})

test_that("the gradient equals lavaan's and a numerical gradient", {
  skip_if_not_installed("numDeriv")
  for (fit in tlk_fits) {
    for (seed in 1:2) {
      x <- tlk_point(fit, seed)
      g <- tlk_grad(fit, x)
      expect_length(g, fit@Model@nx.unco)
      expect_equal(
        g,
        tlk_grad(fit, x, multilevel = tlk_lavaan),
        tolerance = 1e-10
      )
      g_num <- numDeriv::grad(function(z) tlk_loglik(fit, z), x)
      expect_equal(as.numeric(g %*% tlk_k(fit)), g_num, tolerance = 1e-6)
    }
  }
})

test_that("a matrix with no Cholesky factor gives NA, as lavaan does", {
  fit <- tlk_fits$cfa
  implied <- lavaan::lav_model_implied(fit@Model)
  implied$cov[[1L]][] <- -1
  expect_identical(
    twolevel_kernel_loglik(fit@SampleStats, fit@Data, implied),
    NA_real_
  )
  expect_null(twolevel_dmoments(fit@SampleStats, fit@Data, implied))
  # The fit's log-likelihood is then -1e40 and its gradient zero
  x <- lavaan::lav_model_get_parameters(fit@Model)
  pt <- lavaan::parTable(fit)
  x[unique(pt$free[
    pt$op == "~~" & pt$lhs == pt$rhs & pt$level == 1L & pt$free > 0
  ])] <- -1
  expect_identical(tlk_loglik(fit, x), -1e40)
})

test_that("the per-cluster forms equal lavaan's with its flags", {
  lav_ns <- asNamespace("lavaan")
  fit <- tlk_fits$between_outcome
  imp <- lavaan::lav_model_implied(fit@Model)
  args <- list(
    ylp = fit@SampleStats@YLp[[1L]],
    lp = fit@Data@Lp[[1L]],
    mu_w = imp$mean[[1L]],
    sigma_w = imp$cov[[1L]],
    mu_b = imp$mean[[2L]],
    sigma_b = imp$cov[[2L]]
  )
  for (flags in list(c(FALSE, TRUE), c(TRUE, TRUE), c(TRUE, FALSE))) {
    expect_equal(
      do.call(
        twolevel_loglik_samp,
        c(args, log2pi = flags[1L], minus_two = flags[2L])
      ),
      do.call(
        lav_ns$lav_mvn_cl_loglik_samp_2l,
        c(args, log2pi = flags[1L], minus_two = flags[2L])
      ),
      tolerance = 1e-12
    )
  }
  expect_equal(
    do.call(twolevel_dlogl_samp, args),
    do.call(lav_ns$lav_mvn_cl_dlogl_2l_samp, args),
    tolerance = 1e-12
  )
  # From lavaan 0.7-3.3410 on, lav_model_delta() adds the within-level mean
  # rows of shared variables to their between-level rows (fold_means = TRUE).
  # The score of each cluster gives both rows the same value, so the product
  # is the same. twolevel_delta() keeps the rows apart, as lavaan 0.7-3 does.
  lav_delta <- function(lm) {
    if ("fold_means" %in% names(formals(lav_ns$lav_model_delta))) {
      lav_ns$lav_model_delta(lm, fold_means = FALSE)
    } else {
      lav_ns$lav_model_delta(lm)
    }
  }
  lm <- fit@Model
  expect_equal(
    twolevel_delta(lm),
    lav_delta(lm)[[1L]],
    tolerance = 1e-12,
    ignore_attr = TRUE
  )
  # The second group of a multigroup model
  lm <- tlk_fits$multigroup@Model
  expect_equal(
    twolevel_delta(lm, g = 2L),
    lav_delta(lm)[[2L]],
    tolerance = 1e-12,
    ignore_attr = TRUE
  )
  # Free covariances, which lavaan lists at both of their positions, a free mean
  # of a covariate above a regression, and no simple equality constraint.
  fit_cov <- suppressWarnings(lavaan::sem(
    "
      level: 1
        fw =~ y1 + y2 + y3
        fw ~ x1 + x2
        y1 ~~ y2
      level: 2
        fb =~ y1 + y2 + y3
        fb ~ w1
    ",
    data = tlk_data,
    cluster = "cluster",
    fixed.x = FALSE,
    se = "none"
  ))
  lm <- fit_cov@Model
  expect_false(lm@ceq.simple.only)
  expect_equal(
    twolevel_delta(lm),
    lav_delta(lm)[[1L]],
    tolerance = 1e-12,
    ignore_attr = TRUE
  )
  # A block with a matrix that the closed forms do not know, such as the weights
  # of a composite, stops and names the matrix.
  fit_comp <- suppressWarnings(lavaan::sem(
    "
      level: 1
        Cw <~ y1 + y2 + y3
        y4 ~ Cw
      level: 2
        Cb <~ y1 + y2 + y3
        y4 ~ Cb
    ",
    data = tlk_data,
    cluster = "cluster",
    do.fit = FALSE
  ))
  expect_error(twolevel_delta(fit_comp@Model), "wmat")
})

## ----- Missing data (R/twolevel-fiml-kernels.R) ------------------------------

tlk_data_na <- local({
  dat <- tlk_data
  set.seed(27)
  for (v in c("y1", "y2", "y3", "x1")) {
    dat[[v]][stats::runif(nrow(dat)) < 0.12] <- NA
  }
  # One case that misses every level-1 variable of the model
  dat[5L, c("y1", "y2", "y3")] <- NA
  # A between-only variable missing in three clusters
  dat$w2[dat$cluster %in% c(4, 9, 17)] <- NA
  dat
})

tlk_fits_na <- lapply(
  list(
    cfa = tlk_models$cfa,
    # A within-only variable and loadings held equal across the levels
    within_only = "
      level: 1
        fw =~ y1 + a*y2 + b*y3 + x1
      level: 2
        fb =~ y1 + a*y2 + b*y3
    ",
    # Between-only variables, one of them missing in some clusters
    between = tlk_models$between_outcome
  ),
  function(m) {
    suppressWarnings(lavaan::sem(
      m,
      data = tlk_data_na,
      cluster = "cluster",
      missing = "ml",
      ceq.simple = TRUE,
      se = "none"
    ))
  }
)

tlk_fits_na$multigroup <- suppressWarnings(lavaan::sem(
  tlk_model_mg,
  data = tlk_data_na,
  cluster = "cluster",
  group = "g",
  missing = "ml",
  ceq.simple = TRUE,
  se = "none"
))

test_that("the FIML kernels take two-level models with missing data", {
  for (fit in tlk_fits_na) {
    expect_true(twolevel_fiml_ok(fit@Model, fit@SampleStats, fit@Data))
    expect_false(twolevel_kernel_ok(fit@Model, fit@SampleStats, fit@Data))
  }
  zp <- tlk_fits_na$between@Data@Mp[[1L]]$Zp
  expect_gt(zp$npatterns, 1L)
})

test_that("the FIML log-likelihood equals lavaan's", {
  for (fit in tlk_fits_na) {
    x <- lavaan::lav_model_get_parameters(fit@Model)
    expect_equal(tlk_loglik(fit, x), as.numeric(lavaan::logLik(fit)))
    for (seed in 1:3) {
      x <- tlk_point(fit, seed)
      expect_equal(
        tlk_loglik(fit, x),
        tlk_loglik(fit, x, multilevel = tlk_lavaan),
        tolerance = 1e-12
      )
    }
  }
})

test_that("the FIML gradient equals lavaan's and a numerical gradient", {
  skip_if_not_installed("numDeriv")
  for (fit in tlk_fits_na) {
    for (seed in 1:2) {
      x <- tlk_point(fit, seed)
      g <- tlk_grad(fit, x)
      expect_length(g, fit@Model@nx.unco)
      expect_equal(
        g,
        tlk_grad(fit, x, multilevel = tlk_lavaan),
        tolerance = 1e-10
      )
      g_num <- numDeriv::grad(function(z) tlk_loglik(fit, z), x)
      expect_equal(as.numeric(g %*% tlk_k(fit)), g_num, tolerance = 1e-6)
    }
  }
})

test_that("the FIML kernels give +Inf where lavaan does", {
  fit <- tlk_fits_na$cfa
  plan <- twolevel_fiml_plan(fit@Data, fit@SampleStats)
  implied <- lavaan::lav_model_implied(fit@Model)
  bad_b <- implied
  diag(bad_b$cov[[2L]]) <- -1
  expect_identical(twolevel_fiml_loglik(plan, fit@SampleStats, bad_b), Inf)
  expect_null(twolevel_fiml_dmoments(plan, bad_b))
  bad_w <- implied
  bad_w$cov[[1L]][] <- 1
  expect_identical(twolevel_fiml_loglik(plan, fit@SampleStats, bad_w), Inf)
})

test_that("the per-cluster FIML forms equal lavaan's with its flags", {
  lav_ns <- asNamespace("lavaan")
  for (fit in tlk_fits_na) {
    imp <- lavaan::lav_model_implied(fit@Model)
    args <- list(
      y1 = fit@Data@X[[1L]],
      y2 = fit@SampleStats@YLp[[1L]][[2L]]$Y2,
      lp = fit@Data@Lp[[1L]],
      mp = fit@Data@Mp[[1L]],
      mu_w = imp$mean[[1L]],
      sigma_w = imp$cov[[1L]],
      mu_b = imp$mean[[2L]],
      sigma_b = imp$cov[[2L]]
    )
    for (flags in list(c(FALSE, TRUE), c(TRUE, FALSE))) {
      expect_equal(
        do.call(
          twolevel_mi_loglik_samp,
          c(args, log2pi = flags[1L], minus_two = flags[2L])
        ),
        do.call(
          lav_ns$lav_mvn_cl_mi_loglik_samp_2l,
          c(args, log2pi = flags[1L], minus_two = flags[2L])
        ),
        tolerance = 1e-12
      )
    }
    # At the estimates the derivative is near zero, so the tolerance is on
    # its scale
    expect_equal(
      do.call(twolevel_mi_dlogl_samp, args),
      do.call(lav_ns$lav_mvn_cl_mi_dlogl_2l_samp, args),
      tolerance = 1e-8
    )
  }
})
