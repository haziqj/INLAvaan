# The random-slope kernels of R/random-slope-kernels.R: the log-likelihood and
# its gradient against lavaan's random-slope code and a numerical gradient.

rsk_data <- lavaan::Demo.twolevel[lavaan::Demo.twolevel$cluster %in% 1:30, ]

rsk_models <- list(
  # A random intercept and a random slope of an observed outcome
  lmm = "
    level: 1
      y1 ~ rv('s1')*x1
    level: 2
      y1 ~~ y1
      s1 ~~ s1
      s1 ~~ y1
  ",
  # A random slope of a within factor, regressed on a cluster covariate
  factor = "
    level: 1
      fw =~ y1 + y2 + y3
      fw ~ rv('s1')*x1
    level: 2
      fb =~ y1 + y2 + y3
      fb ~ w1
      s1 ~ w1
  ",
  # Equal loadings at level 1, and a cluster covariate on both random effects
  equal_loadings = "
    level: 1
      fw =~ y1 + a*y2 + a*y3
      fw ~ rv('s1')*x1
    level: 2
      fb =~ y1 + y2 + y3
      fb + s1 ~ w1
      fb ~~ s1
  "
)

rsk_fits <- lapply(rsk_models, function(m) {
  suppressWarnings(lavaan::sem(
    m,
    data = rsk_data,
    cluster = "cluster",
    ceq.simple = TRUE,
    se = "none"
  ))
})

rsk_loglik <- function(fit, x, multilevel = NULL) {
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

rsk_grad <- function(fit, x, multilevel = NULL) {
  inlav_model_grad(
    x,
    fit@Model,
    fit@SampleStats,
    fit@Data,
    fit@Cache,
    multilevel = multilevel
  )
}

# A point away from the estimates, in lavaan's packed parameters (one per
# equality group), which is what inlav_model_loglik() takes. The estimates of some level-2 variances are at or below
# zero on this small subset, so every variance is moved to at least 0.1.
rsk_point <- function(fit, seed) {
  set.seed(seed)
  x <- lavaan::lav_model_get_parameters(fit@Model)
  x <- x + 0.05 * stats::rnorm(length(x))
  pt <- lavaan::parTable(fit)
  var_idx <- unique(pt$free[pt$op == "~~" & pt$lhs == pt$rhs & pt$free > 0])
  x[var_idx] <- pmax(abs(x[var_idx]), 0.1)
  x
}
# The matrix that unpacks the parameters: lavaan leaves it empty when the
# model has no equality constraints
rsk_k <- function(fit) {
  K <- fit@Model@ceq.simple.K
  if (length(K) == 0L) diag(fit@Model@nx.free) else K
}

# The smallest eigenvalue of Z_j = I + A_j Sigma_v over all clusters, computed
# as lavaan computes it, for the route-A problem with pieces `imp`.
rsk_z_min <- function(plan, imp) {
  ct <- rs_cluster_terms(plan, imp)
  pv <- imp$pv
  z_min <- vapply(
    seq_len(plan$n_cl),
    function(j) {
      z_j <- diag(pv) + matrix(ct$a[j, ], pv, pv) %*% imp$sigma.v
      min(Re(eigen(z_j, only.values = TRUE)$values))
    },
    numeric(1)
  )
  min(z_min)
}

test_that("the kernels take route A and the quadrature route", {
  skip_lavaan_internals()
  for (fit in rsk_fits) {
    expect_true(rs_kernel_ok(fit@Model, fit@Data, fit@Cache))
  }
  split <- suppressWarnings(lavaan::sem(
    "
    level: 1
      y1 ~ rv('s1')*x1
    level: 2
      y1 ~ x1
      s1 ~~ s1
    ",
    data = rsk_data,
    cluster = "cluster"
  ))
  expect_true(rs_kernel_ok(split@Model, split@Data, split@Cache))
  expect_false(is.null(
    multilevel_setup(
      split@Model,
      split@SampleStats,
      split@Data,
      split@Cache
    )$rs$quad
  ))
})

test_that("the log-likelihood equals lavaan's", {
  skip_lavaan_internals()
  for (fit in rsk_fits) {
    x <- lavaan::lav_model_get_parameters(fit@Model)
    expect_equal(rsk_loglik(fit, x), as.numeric(lavaan::logLik(fit)))
    for (seed in 1:3) {
      x <- rsk_point(fit, seed)
      expect_equal(
        rsk_loglik(fit, x),
        rsk_loglik(
          fit,
          x,
          multilevel = list(rs = NULL, twolevel = FALSE, twolevel_fiml = NULL)
        ),
        tolerance = 1e-12
      )
    }
  }
})

test_that("the gradient equals lavaan's and a numerical gradient", {
  skip_lavaan_internals()
  skip_if_not_installed("numDeriv")
  for (fit in rsk_fits) {
    for (seed in 1:2) {
      x <- rsk_point(fit, seed)
      g <- rsk_grad(fit, x)
      expect_length(g, fit@Model@nx.unco)
      expect_equal(
        g,
        rsk_grad(
          fit,
          x,
          multilevel = list(rs = NULL, twolevel = FALSE, twolevel_fiml = NULL)
        ),
        tolerance = 1e-10
      )
      # The gradient comes back with one entry per free row, the packed
      # derivative on the first row of each equality group, so its sum over
      # each group is the derivative in the packed parameters.
      g_num <- numDeriv::grad(function(z) rsk_loglik(fit, z), x)
      expect_equal(as.numeric(g %*% rsk_k(fit)), g_num, tolerance = 1e-6)
    }
  }
})

test_that("the kernels return -Inf, or NULL to fall back to lavaan", {
  skip_lavaan_internals()
  fit <- rsk_fits$lmm
  plan <- multilevel_setup(
    fit@Model,
    fit@SampleStats,
    fit@Data,
    fit@Cache
  )$rs
  imp <- rs_implied(fit@Model, plan$info)
  bad_w <- imp
  bad_w$sigma_w[] <- -1
  expect_identical(rs_kernel_loglik(plan, bad_w), -Inf)
  expect_null(rs_kernel_dphi(plan, bad_w))
  bad_v <- imp
  bad_v$sigma.v <- -diag(nrow(imp$sigma.v))
  expect_identical(rs_kernel_loglik(plan, bad_v), -Inf)
  expect_null(rs_kernel_dphi(plan, bad_v))
  expect_identical(rs_kernel_loglik(plan, NULL), -Inf)
})

test_that("an indefinite level-2 covariance is scored as lavaan scores it", {
  skip_lavaan_internals()
  # A covariance of the random intercept and slope beyond their SDs makes
  # Sigma_v indefinite, while every Z_j keeps positive eigenvalues
  for (fit in rsk_fits[c("lmm", "factor")]) {
    plan <- multilevel_setup(
      fit@Model,
      fit@SampleStats,
      fit@Data,
      fit@Cache
    )$rs
    imp <- rs_implied(fit@Model, plan$info)
    sv <- diag(c(0.05, 0.3, rep(0.5, imp$pv - 2L)), imp$pv)
    sv[1, 2] <- sv[2, 1] <- 0.2
    imp$sigma.v <- sv
    expect_lt(min(eigen(sv, symmetric = TRUE)$values), 0)
    m2ll <- lavaan:::lav_mvn_cl_rs_loglik(
      rs_stats = plan_stats <- fit@Cache[[1L]]$rs$stats,
      imp = imp,
      rs_info = plan$info
    )
    expect_true(is.finite(m2ll))
    expect_equal(
      rs_kernel_loglik(plan, imp),
      -m2ll / 2,
      tolerance = 1e-12
    )
    expect_equal(
      rs_dphi_vec(rs_kernel_dphi(plan, imp)),
      colSums(lavaan:::lav_mvn_cl_rs_dfphi(
        rs_stats = plan_stats,
        imp = imp,
        rs_info = plan$info
      )),
      tolerance = 1e-10
    )
  }
})

test_that("an eigenvalue of Z_j below sqrt(eps) is undefined, as in lavaan", {
  skip_lavaan_internals()
  # Where Sigma_v is indefinite, lavaan leaves the log-likelihood undefined
  # when some Z_j has an eigenvalue below sqrt(.Machine$double.eps). The
  # variance of the random intercept sets the smallest eigenvalue.
  fit <- rsk_fits$lmm
  plan <- multilevel_setup(
    fit@Model,
    fit@SampleStats,
    fit@Data,
    fit@Cache
  )$rs
  rs_stats <- fit@Cache[[1L]]$rs$stats
  imp0 <- rs_implied(fit@Model, plan$info)
  imp_at <- function(v) {
    imp <- imp0
    imp$sigma.v <- matrix(c(v, 0.2, 0.2, 0.3), 2L, 2L)
    imp
  }
  imp_with_z_min <- function(z) {
    v <- stats::uniroot(
      function(v) rsk_z_min(plan, imp_at(v)) - z,
      c(0, 0.05),
      tol = 1e-15
    )$root
    imp_at(v)
  }
  post_at <- function(imp, tol) {
    ct <- rs_cluster_terms(plan, imp)
    p_tilde <- ct$p - rs_batch_mv(ct$a, ct$d, imp$pv)
    rs_cluster_posterior(ct$a, p_tilde, imp$sigma.v, imp$pv, TRUE, tol)
  }

  # Below the tolerance
  imp <- imp_with_z_min(1e-9)
  expect_lt(min(eigen(imp$sigma.v, symmetric = TRUE)$values), 0)
  expect_gt(rsk_z_min(plan, imp), 0)
  expect_lt(rsk_z_min(plan, imp), rs_z_tol)
  m2ll <- lavaan:::lav_mvn_cl_rs_loglik(
    rs_stats = rs_stats,
    imp = imp,
    rs_info = plan$info
  )
  expect_identical(m2ll, Inf)
  expect_identical(rs_kernel_loglik(plan, imp), -Inf)
  expect_null(rs_kernel_dphi(plan, imp))
  expect_identical(post_at(imp, rs_z_tol)$status, "undefined")
  # The two-level FIML kernels and the empirical Bayes values follow lavaan's
  # code for them, which asks only for positive eigenvalues.
  expect_identical(post_at(imp, 0)$status, "ok")

  # Above the tolerance the two agree, as far as a Z_j this close to singular
  # allows, and the rule changes nothing.
  imp <- imp_with_z_min(1e-6)
  m2ll <- lavaan:::lav_mvn_cl_rs_loglik(
    rs_stats = rs_stats,
    imp = imp,
    rs_info = plan$info
  )
  expect_true(is.finite(m2ll))
  expect_equal(rs_kernel_loglik(plan, imp), -m2ll / 2, tolerance = 1e-8)
  expect_identical(post_at(imp, rs_z_tol), post_at(imp, 0))
  # So does a positive definite Sigma_v
  imp <- imp_at(0.5)
  expect_gt(min(eigen(imp$sigma.v, symmetric = TRUE)$values), 0)
  expect_identical(post_at(imp, rs_z_tol), post_at(imp, 0))
})

## ----- Missing data -------------------------------------------------------------

rsk_data_na <- local({
  dat <- rsk_data
  set.seed(28)
  for (v in c("y1", "y2", "y3")) {
    dat[[v]][stats::runif(nrow(dat)) < 0.12] <- NA
  }
  dat
})

rsk_fits_na <- lapply(
  rsk_models[c("lmm", "factor", "equal_loadings")],
  function(m) {
    suppressWarnings(lavaan::sem(
      m,
      data = rsk_data_na,
      cluster = "cluster",
      missing = "ml",
      ceq.simple = TRUE,
      se = "none"
    ))
  }
)

test_that("the kernels take random slopes with missing data", {
  skip_lavaan_internals()
  for (fit in rsk_fits_na) {
    expect_false(is.null(fit@Cache[[1L]]$rs$stats$mp))
    expect_true(rs_kernel_ok(fit@Model, fit@Data, fit@Cache))
  }
})

test_that("with missing data the log-likelihood equals lavaan's", {
  skip_lavaan_internals()
  for (fit in rsk_fits_na) {
    x <- lavaan::lav_model_get_parameters(fit@Model)
    expect_equal(rsk_loglik(fit, x), as.numeric(lavaan::logLik(fit)))
    for (seed in 1:3) {
      x <- rsk_point(fit, seed)
      expect_equal(
        rsk_loglik(fit, x),
        rsk_loglik(
          fit,
          x,
          multilevel = list(rs = NULL, twolevel = FALSE, twolevel_fiml = NULL)
        ),
        tolerance = 1e-12
      )
    }
  }
})

test_that("with missing data the gradient equals lavaan's and a numerical one", {
  skip_lavaan_internals()
  skip_if_not_installed("numDeriv")
  for (fit in rsk_fits_na) {
    for (seed in 1:2) {
      x <- rsk_point(fit, seed)
      g <- rsk_grad(fit, x)
      expect_equal(
        g,
        rsk_grad(
          fit,
          x,
          multilevel = list(rs = NULL, twolevel = FALSE, twolevel_fiml = NULL)
        ),
        tolerance = 1e-10
      )
      g_num <- numDeriv::grad(function(z) rsk_loglik(fit, z), x)
      expect_equal(as.numeric(g %*% rsk_k(fit)), g_num, tolerance = 1e-6)
    }
  }
})

test_that("a missing-data pattern with one cell is scored as lavaan scores it", {
  skip_lavaan_internals()
  dat <- rsk_data_na
  # A pattern that only one case has
  same <- is.na(dat$y1) & is.na(dat$y2) & !is.na(dat$y3)
  dat$y1[same] <- 0.1
  dat[2L, c("y1", "y2", "y3")] <- c(NA, NA, 0.5)
  fit <- suppressWarnings(lavaan::sem(
    rsk_models$factor,
    data = dat,
    cluster = "cluster",
    missing = "ml",
    se = "none"
  ))
  n_cells <- vapply(
    fit@Cache[[1L]]$rs$stats$mp$pattern,
    function(cell) length(cell$j1),
    integer(1)
  )
  expect_true(any(n_cells == 1L))
  x <- rsk_point(fit, 1)
  lavaan_route <- list(rs = NULL, twolevel = FALSE, twolevel_fiml = NULL)
  expect_equal(
    rsk_loglik(fit, x),
    rsk_loglik(fit, x, multilevel = lavaan_route),
    tolerance = 1e-12
  )
  expect_equal(
    rsk_grad(fit, x),
    rsk_grad(fit, x, multilevel = lavaan_route),
    tolerance = 1e-10
  )
})

test_that("the implied pieces equal lavaan's with a between-only response", {
  skip_lavaan_internals()
  fit <- suppressWarnings(lavaan::sem(
    "
    level: 1
      fw =~ y1 + y2 + y3
      fw ~ rv('s1')*x1
    level: 2
      fb =~ y1 + y2 + y3 + w2
      fb ~ w1
    ",
    data = rsk_data,
    cluster = "cluster",
    se = "none"
  ))
  info <- fit@Cache[[1L]]$rs$info
  expect_gt(info$kz, 0L)
  expect_identical(
    rs_implied(fit@Model, info),
    asNamespace("lavaan")$lav_mvn_cl_rs_implied(
      lavmodel = fit@Model,
      rs_info = info
    )
  )
})

test_that("the implied pieces equal lavaan's and their chain rule is exact", {
  skip_lavaan_internals()
  lav_ns <- asNamespace("lavaan")
  for (fit in c(rsk_fits, rsk_fits_na["factor"])) {
    info <- fit@Cache[[1L]]$rs$info
    x <- rsk_point(fit, 3)
    lm <- lavaan::lav_model_set_parameters(fit@Model, x)
    imp <- rs_implied(lm, info)
    expect_identical(
      imp,
      lav_ns$lav_mvn_cl_rs_implied(lavmodel = lm, rs_info = info)
    )
    # A linear function of the pieces, F = sum(w * phi), has dF/dphi = w
    set.seed(4)
    w <- stats::rnorm(length(rs_dphi_vec(imp)))
    shapes <- list(
      sigma_w = dim(imp$sigma_w),
      mu_y = NULL,
      P = dim(imp$P),
      lmat = dim(imp$lmat),
      q0 = dim(imp$q0),
      sigma.v = dim(imp$sigma.v),
      mu.v = NULL,
      cc = dim(imp$cc),
      mu.exo = NULL
    )
    sizes <- vapply(
      names(shapes),
      function(nm) length(as.numeric(imp[[nm]])),
      numeric(1)
    )
    off <- cumsum(c(0, sizes))
    g <- lapply(seq_along(shapes), function(k) {
      v <- w[off[k] + seq_len(sizes[k])]
      if (is.null(shapes[[k]])) {
        v
      } else {
        matrix(v, shapes[[k]][1L], shapes[[k]][2L])
      }
    })
    names(g) <- names(shapes)
    an <- rs_implied_back(lm, rs_implied_steps(lm, info), g)
    num <- numDeriv::grad(
      function(z) {
        sum(
          w *
            rs_dphi_vec(rs_implied(
              lavaan::lav_model_set_parameters(fit@Model, z),
              info
            ))
        )
      },
      x
    )
    expect_equal(an, num, tolerance = 1e-7)
  }
})

## ----- Between-only responses -----------------------------------------------------

test_that("between-only responses are scored as lavaan scores them", {
  skip_lavaan_internals()
  skip_if_not_installed("numDeriv")
  model <- "
    level: 1
      fw =~ y1 + y2 + y3
      fw ~ rv('s1')*x1
    level: 2
      fb =~ y1 + y2 + y3 + w2
      fb ~ w1
  "
  lavaan_route <- list(rs = NULL, twolevel = FALSE, twolevel_fiml = NULL)
  for (dat in list(rsk_data, rsk_data_na)) {
    fit <- suppressWarnings(lavaan::sem(
      model,
      data = dat,
      cluster = "cluster",
      missing = if (anyNA(dat$y1)) "ml" else "listwise",
      se = "none"
    ))
    expect_gt(fit@Cache[[1L]]$rs$info$kz, 0L)
    expect_true(rs_kernel_ok(fit@Model, fit@Data, fit@Cache))
    x <- lavaan::lav_model_get_parameters(fit@Model)
    expect_equal(rsk_loglik(fit, x), as.numeric(lavaan::logLik(fit)))
    x <- rsk_point(fit, 2)
    expect_equal(
      rsk_loglik(fit, x),
      rsk_loglik(fit, x, multilevel = lavaan_route),
      tolerance = 1e-12
    )
    g <- rsk_grad(fit, x)
    expect_equal(
      g,
      rsk_grad(fit, x, multilevel = lavaan_route),
      tolerance = 1e-8
    )
    g_num <- numDeriv::grad(function(z) rsk_loglik(fit, z), x)
    expect_equal(as.numeric(g %*% rsk_k(fit)), g_num, tolerance = 1e-6)
  }
})

test_that("per-cluster log-likelihoods and weighted gradients equal lavaan's", {
  skip_lavaan_internals()
  lav_ns <- asNamespace("lavaan")
  for (fit in c(rsk_fits, rsk_fits_na["factor"])) {
    rs <- fit@Cache[[1L]]$rs
    plan <- rs_kernel_plan(rs, fit@SampleStats@ntotal)
    lm <- lavaan::lav_model_set_parameters(fit@Model, rsk_point(fit, 5))
    imp <- rs_implied(lm, rs$info)
    expect_equal(
      rs_kernel_loglik(plan, imp, per_cluster = TRUE),
      attr(
        lav_ns$lav_mvn_cl_rs_m2ll(
          lavmodel = lm,
          rs = rs,
          log2pi = TRUE,
          minus_two = FALSE,
          per_cluster = TRUE
        ),
        "loglik.cluster"
      ),
      tolerance = 1e-12
    )
    set.seed(6)
    w <- stats::runif(rs$stats$nclusters)
    expect_equal(
      rs_dphi_vec(rs_kernel_dphi(plan, imp, weights = w)),
      colSums(
        w *
          lav_ns$lav_mvn_cl_rs_dfphi(
            rs_stats = rs$stats,
            imp = imp,
            rs_info = rs$info
          )
      ),
      tolerance = 1e-10
    )
  }
})

## ----- Quadrature route (R/random-slope-quadrature.R) -------------------------

test_that("the quadrature route is scored as lavaan scores it", {
  skip_lavaan_internals()
  skip_if_not_installed("numDeriv")
  lav_ns <- asNamespace("lavaan")
  gh <- rs_gh_nodes(11L)
  ref <- lav_ns$lav_integration_gauss_hermite(n = 11L, dnorm = TRUE)
  expect_equal(gh$x, as.numeric(ref$x))
  expect_equal(gh$w, as.numeric(ref$w))
  lavaan_route <- list(rs = NULL, twolevel = FALSE, twolevel_fiml = NULL)
  models <- list(
    # A slope on the within part of a split covariate
    split = "
      level: 1
        y1 ~ rv('s1')*x1
      level: 2
        y1 ~ x1
        s1 ~~ s1
    ",
    # A slope on a latent covariate, with a between-level covariate
    latent = "
      level: 1
        fw =~ y1 + y2 + y3
        y4 ~ rv('s1')*fw
      level: 2
        fb =~ y1 + y2 + y3
        y4 ~ w1
        s1 ~ w1
    "
  )
  for (m in models) {
    fit <- suppressWarnings(lavaan::sem(
      m,
      data = rsk_data,
      cluster = "cluster",
      se = "none",
      integration.ngh = 11L
    ))
    expect_true(isTRUE(fit@Cache[[1L]]$rs$info$nl.flag))
    x <- rsk_point(fit, 1)
    expect_equal(
      rsk_loglik(fit, x),
      rsk_loglik(fit, x, multilevel = lavaan_route),
      tolerance = 1e-12
    )
    g <- rsk_grad(fit, x)
    expect_equal(
      g,
      rsk_grad(fit, x, multilevel = lavaan_route),
      tolerance = 1e-8
    )
    g_num <- numDeriv::grad(function(z) rsk_loglik(fit, z), x)
    expect_equal(as.numeric(g %*% rsk_k(fit)), g_num, tolerance = 1e-6)
  }
})

# A slope on the within part of a split covariate, not fitted. At a negative
# variance `psi` of the random intercept of y1, Sigma_v is indefinite, and the
# smallest eigenvalue of Z_j = I + A_j Sigma_v changes from node to node, so
# that lavaan leaves out some nodes and keeps the others.
rsk_split <- lavaan::sem(
  "
  level: 1
    y1 ~ rv('s1')*x1
  level: 2
    y1 ~ x1
    s1 ~~ s1
  ",
  data = rsk_data,
  cluster = "cluster",
  integration.ngh = 11L,
  do.fit = FALSE
)
rsk_split_x <- function(psi) {
  x <- lavaan::lav_model_get_parameters(rsk_split@Model)
  nm <- names(lavaan::coef(rsk_split))
  x[nm == "s1~~s1.l2"] <- 0.3
  x[nm == "y1~~y1.l2"] <- psi
  x
}

# The smallest eigenvalue of the Z_j at every node of the quadrature route
rsk_node_z_min <- function(plan, lavmodel_x) {
  cond <- rs_cond(lavmodel_x, plan$quad$info, plan$quad$exo_b)
  vapply(cond$imp, function(imp) rsk_z_min(plan, imp), numeric(1))
}

test_that("the quadrature gradient leaves out the nodes lavaan leaves out", {
  skip_lavaan_internals()
  skip_if_not_installed("numDeriv")
  plan <- rs_any_plan(rsk_split@Cache[[1L]]$rs)
  x <- rsk_split_x(-0.1)
  lm <- lavaan::lav_model_set_parameters(rsk_split@Model, x)
  z_min <- rsk_node_z_min(plan, lm)
  # Some nodes have a Z_j with a negative eigenvalue, the others none, and
  # every node is well clear of zero.
  expect_true(any(z_min < 0) && any(z_min > 0))
  expect_gt(min(abs(z_min)), 0.05)
  hmat <- rs_quad_hmat(plan, rs_cond(lm, plan$quad$info, plan$quad$exo_b))
  expect_identical(colSums(is.finite(hmat)) == 0L, z_min < 0)
  lavaan_route <- list(rs = NULL, twolevel = FALSE, twolevel_fiml = NULL)
  expect_equal(
    rsk_loglik(rsk_split, x),
    rsk_loglik(rsk_split, x, multilevel = lavaan_route),
    tolerance = 1e-12
  )
  # The gradient of the nodes that are kept, not zero
  g <- rsk_grad(rsk_split, x)
  g_num <- numDeriv::grad(function(z) rsk_loglik(rsk_split, z), x)
  expect_gt(max(abs(g_num)), 1)
  expect_equal(g, g_num, tolerance = 1e-6)
})

test_that("the quadrature route leaves out a nearly singular node, as lavaan", {
  skip_lavaan_internals()
  plan <- rs_any_plan(rsk_split@Cache[[1L]]$rs)
  lm_at <- function(psi) {
    lavaan::lav_model_set_parameters(rsk_split@Model, rsk_split_x(psi))
  }
  # The variance at which the smallest eigenvalue of Z_j over all nodes is
  # 1e-9, between zero and lavaan's tolerance.
  psi <- stats::uniroot(
    function(p) min(rsk_node_z_min(plan, lm_at(p))) - 1e-9,
    c(-0.08, -0.07),
    tol = 1e-15
  )$root
  lm <- lm_at(psi)
  z_min <- rsk_node_z_min(plan, lm)
  out <- z_min < rs_z_tol
  expect_identical(sum(out), 1L)
  expect_gt(min(z_min), 0)
  expect_gt(min(z_min[!out]), 1e-3)
  hmat <- rs_quad_hmat(plan, rs_cond(lm, plan$quad$info, plan$quad$exo_b))
  expect_identical(colSums(is.finite(hmat)) == 0L, out)
  x <- rsk_split_x(psi)
  lavaan_route <- list(rs = NULL, twolevel = FALSE, twolevel_fiml = NULL)
  expect_equal(
    rsk_loglik(rsk_split, x),
    rsk_loglik(rsk_split, x, multilevel = lavaan_route),
    tolerance = 1e-12
  )
})

test_that("per-cluster log-likelihoods and scores equal lavaan's on both routes", {
  skip_lavaan_internals()
  lav_ns <- asNamespace("lavaan")
  split <- suppressWarnings(lavaan::sem(
    "
    level: 1
      y1 ~ rv('s1')*x1
    level: 2
      y1 ~ x1
      s1 ~~ s1
    ",
    data = rsk_data,
    cluster = "cluster",
    se = "none",
    integration.ngh = 11L
  ))
  for (fit in list(rsk_fits$factor, rsk_fits_na$lmm, split)) {
    rs <- fit@Cache[[1L]]$rs
    lm <- lavaan::lav_model_set_parameters(fit@Model, rsk_point(fit, 7))
    plan <- rs_any_plan(rs)
    expect_equal(
      rs_cluster_loglik(plan, lm),
      as.numeric(attr(
        lav_ns$lav_mvn_cl_rs_m2ll(
          lavmodel = lm,
          rs = rs,
          log2pi = TRUE,
          minus_two = FALSE,
          per_cluster = TRUE
        ),
        "loglik.cluster"
      )),
      tolerance = 1e-12
    )
    expect_equal(
      rs_cluster_scores(plan, lm),
      lav_ns$lav_mvn_cl_rs_scores(lavmodel = lm, rs = rs),
      tolerance = 1e-6,
      ignore_attr = TRUE
    )
  }
})

test_that("empirical Bayes values equal lavaan's on both routes", {
  skip_lavaan_internals()
  lav_ns <- asNamespace("lavaan")
  latent <- suppressWarnings(lavaan::sem(
    "
    level: 1
      fw =~ y1 + y2 + y3
      y4 ~ rv('s1')*fw
    level: 2
      fb =~ y1 + y2 + y3
      y4 ~ w1
      s1 ~ w1
    ",
    data = rsk_data,
    cluster = "cluster",
    se = "none",
    integration.ngh = 11L
  ))
  for (fit in list(rsk_fits$factor, rsk_fits_na$factor, latent)) {
    ref <- lav_ns$lav_mvn_cl_rs_eb(
      lavmodel = fit@Model,
      lavdata = fit@Data,
      lavcache = fit@Cache,
      se = TRUE
    )
    out <- rs_eb(fit@Model, fit@Data, fit@Cache, se = TRUE)
    expect_equal(out$l2, ref$l2, tolerance = 1e-10)
    expect_equal(out$se2, ref$se2, tolerance = 1e-10)
    expect_equal(out$l1, ref$l1, tolerance = 1e-10)
    expect_identical(out$cluster.idx, ref$cluster.idx)
  }
})

## ----- Covariates under fixed.x = FALSE (R/random-slope-covariates.R) -------

rsk_fit_x <- suppressWarnings(lavaan::sem(
  "
  level: 1
    fw =~ y1 + y2 + y3
    fw ~ rv('s1')*x1 + x2
  level: 2
    fb =~ y1 + y2 + y3
    s1 ~ w1
    fb ~ w1 + w2
  ",
  data = rsk_data,
  cluster = "cluster",
  fixed.x = FALSE,
  se = "none"
))

# The log-density of the covariates `cols` of rsk_fit_x at x, summed over the
# clusters with the frozen-density code of the LOO, a separate route
rsk_x_ref <- function(x, cols) {
  fit <- rsk_fit_x
  lm <- lavaan::lav_model_set_parameters(fit@Model, x)
  int <- list(lavdata = fit@Data, lavsamplestats = fit@SampleStats)
  int$lavsamplestats@x.idx[[1L]] <- match(cols, fit@Data@ov.names[[1L]])
  lp <- fit@Data@Lp[[1L]]
  info <- loo_fixedx_info_loco(
    int,
    list(Lp = lp),
    loo_implied_moments(lm, TRUE),
    g = 1L
  )
  X <- fit@Data@X[[1L]]
  cl <- lp$cluster.idx[[2L]]
  y2 <- fit@SampleStats@YLp[[1L]][[2L]]$Y2
  sum(vapply(
    seq_len(lp$nclusters[[2L]]),
    function(j) {
      loo_fixedx_const_raw(
        X[cl == j, , drop = FALSE],
        y2[j, , drop = FALSE],
        info
      )
    },
    numeric(1)
  ))
}

test_that("the kernel scores the covariates without a slope on their own", {
  skip_lavaan_internals()
  fit <- rsk_fit_x
  ml0 <- multilevel_setup(fit@Model, fit@SampleStats, fit@Data, fit@Cache)
  # x1 (the slope) and w1, w2 are conditioned on, x2 is a response
  expect_equal(c(ml0$rs_x$all$qv, ml0$rs_x$all$qz), c(2L, 2L))
  expect_equal(c(ml0$rs_x$resp$qv, ml0$rs_x$resp$qz), c(1L, 0L))
  ml0$rs_x <- NULL
  x <- rsk_point(fit, 1)
  pt <- lavaan::parTable(fit)
  part <- function(z) rsk_loglik(fit, z, ml0) - rsk_x_ref(z, "x2")
  for (nm in c("x2~~x2", "x2~1", "x1~~x2", "x1~~x1")) {
    z <- x
    i <- pt$free[paste0(pt$lhs, pt$op, pt$rhs) == nm & pt$free > 0]
    z[i] <- z[i] + 0.05
    expect_equal(part(z), part(x), tolerance = 1e-10)
  }
})

test_that("the covariate term, its gradient and its cluster terms are exact", {
  skip_lavaan_internals()
  skip_if_not_installed("numDeriv")
  fit <- rsk_fit_x
  ml <- multilevel_setup(fit@Model, fit@SampleStats, fit@Data, fit@Cache)
  ml0 <- ml
  ml0$rs_x <- NULL
  x <- rsk_point(fit, 2)
  expect_equal(
    rsk_loglik(fit, x, ml) - rsk_loglik(fit, x, ml0),
    rsk_x_ref(x, c("x1", "x2", "w1", "w2")) - rsk_x_ref(x, "x2"),
    tolerance = 1e-10
  )
  g <- rsk_grad(fit, x, ml)
  g_num <- numDeriv::grad(function(z) rsk_loglik(fit, z, ml), x)
  expect_equal(as.numeric(g), g_num, tolerance = 1e-6)
  lm <- lavaan::lav_model_set_parameters(fit@Model, x)
  units <- c(1L, 7L, 30L)
  ct <- rs_x_cluster_term(ml$rs_x, lm, units, grad = TRUE)
  all_ct <- rs_x_cluster_term(ml$rs_x, lm, seq_len(30L))
  expect_equal(
    sum(all_ct$loglik),
    rs_x_term(ml$rs_x, lavaan::lav_model_implied(lm)),
    tolerance = 1e-10
  )
  ct_num <- numDeriv::jacobian(
    function(z) {
      rs_x_cluster_term(
        ml$rs_x,
        lavaan::lav_model_set_parameters(fit@Model, z),
        units
      )$loglik
    },
    x
  )
  expect_equal(ct$grad, ct_num, tolerance = 1e-6, ignore_attr = TRUE)
})
