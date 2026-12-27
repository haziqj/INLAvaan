# Two-level random-intercept kernels: the log-likelihood of a two-level model
# with complete data and no random slopes (twolevel_kernel_ok()), and its
# gradient.
#
# lavaan groups the clusters by size, so its loops run over the distinct
# cluster sizes, not over the clusters. Each size needs the inverse of
# Sigma_j = Sigma_w + n_j Sigma_b, which lavaan takes from an eigen
# decomposition. Here it comes from a Cholesky factor, with the same
# arithmetic otherwise. A matrix with no Cholesky factor sends the call back
# to lavaan.
#
# lavaan's gradient takes the derivative of -2 log L with respect to the
# implied moments of each level, and then multiplies it by the matrix of
# derivatives of the implied moments with respect to the free parameters
# (lav_model_delta()), which it builds on every call. Here the derivative with
# respect to the moments of each level goes to the model matrices of that
# level directly, as lavaan's single-level ML gradient does
# (lav_lisrel_df_dmlist()), with no Delta matrix.

# The models these kernels take. Everything else keeps lavaan's code.
twolevel_kernel_ok <- function(lavmodel, lavsamplestats, lavdata) {
  lavmodel@estimator == "ML" &&
    lavdata@nlevels == 2L &&
    !isTRUE(lavsamplestats@missing.flag) &&
    !isTRUE(lavmodel@conditional.x) &&
    !has_random_slopes(lavmodel) &&
    lavmodel@representation == "LISREL" &&
    isTRUE(lavmodel@meanstructure) &&
    !isTRUE(lavmodel@composites) &&
    !isTRUE(lavmodel@correlation) &&
    !isTRUE(lavmodel@group.w.free) &&
    all(vapply(lavdata@weights, is.null, logical(1)))
}

# Inverse and log-determinant from a Cholesky factor, or NULL
twolevel_chol_inv <- function(s) {
  # nocov start
  if (length(s) == 0L) {
    return(list(inv = s, logdet = 0))
  }
  # nocov end
  ch <- tryCatch(chol(s), error = function(e) NULL)
  if (is.null(ch)) {
    return(NULL)
  }
  list(inv = chol2inv(ch), logdet = 2 * sum(log(diag(ch))))
}

# The pieces of the two-level likelihood that do not depend on the cluster
# size: the moments in lavaan's two-level form (twolevel_implied22l()) and
# the inverses of Sigma_w and of Sigma_zz, the covariance of the between-only
# variables. NULL when an inverse does not exist.
twolevel_parts <- function(lp, mu_w, sigma_w, mu_b, sigma_b, out = NULL) {
  if (is.null(out)) {
    out <- twolevel_implied22l(lp, mu_w, mu_b, sigma_w, sigma_b)
  }
  w <- twolevel_chol_inv(out$sigma_w)
  if (is.null(w)) {
    return(NULL)
  }
  out$w_inv <- w$inv
  out$w_logdet <- w$logdet
  out$between <- length(lp$between.idx[[2L]]) > 0L
  if (out$between) {
    zz <- twolevel_chol_inv(out$sigma_zz)
    # nocov start
    if (is.null(zz)) {
      return(NULL)
    }
    # nocov end
    out$zz_inv <- zz$inv
    out$zz_logdet <- zz$logdet
    out$yz_zi <- out$sigma_yz %*% zz$inv
    out$sigma_b_z <- out$sigma_b - out$yz_zi %*% t(out$sigma_yz)
  } else {
    out$zz_logdet <- 0
    out$sigma_b_z <- out$sigma_b
  }
  out
}

# The second moments of the cluster means of size class `clz` about the
# implied means, split into the between-only (z) and the other (y) blocks
twolevel_y2yc <- function(ylp, parts, clz, b_idx) {
  zyc <- ylp[[2L]]$mean.d[[clz]] - c(parts$mu_z, parts$mu_y)
  y2yc <- ylp[[2L]]$cov.d[[clz]] + tcrossprod(zyc)
  if (length(b_idx) == 0L) {
    return(list(yc = zyc, zc = numeric(0), yy = y2yc))
  }
  list(
    yc = zyc[-b_idx],
    zc = zyc[b_idx],
    zz = y2yc[b_idx, b_idx, drop = FALSE],
    yz = y2yc[-b_idx, b_idx, drop = FALSE],
    yy = y2yc[-b_idx, -b_idx, drop = FALSE]
  )
}

# The pooled within-cluster covariance of the variables that are not
# between-only
twolevel_s_pw <- function(ylp, lp) {
  between_idx <- lp$between.idx[[2L]]
  if (length(between_idx) > 0L) {
    ylp[[2L]]$Sigma.W[-between_idx, -between_idx, drop = FALSE]
  } else {
    ylp[[2L]]$Sigma.W
  }
}

# lavaan's lav_mvn_cl_loglik_samp_2l(), with its arguments and flags: minus
# twice the log-likelihood by default, the log-likelihood with
# `minus_two = FALSE`, the 2 pi terms with `log2pi = TRUE` (lavaan adds them on
# the scale it returns), and less the saturated log-likelihood of the
# covariates when both are set as lavaan does. +Inf (or NA with
# `minus_two = FALSE`) where a Cholesky factor does not exist. `out` may give
# the moments in the y-and-z form of twolevel_implied22l() instead.
twolevel_loglik_samp <- function(
  ylp,
  lp,
  mu_w = NULL,
  sigma_w = NULL,
  mu_b = NULL,
  sigma_b = NULL,
  log2pi = FALSE,
  minus_two = TRUE,
  out = NULL
) {
  parts <- twolevel_parts(lp, mu_w, sigma_w, mu_b, sigma_b, out)
  undefined <- if (minus_two) Inf else NA_real_
  if (is.null(parts)) {
    return(undefined)
  }
  cluster_sizes <- lp$cluster.sizes[[2L]]
  cluster_size_ns <- lp$cluster.size.ns[[2L]]
  b_idx <- seq_along(lp$between.idx[[2L]])
  l <- m_b <- numeric(length(cluster_sizes))
  for (clz in seq_along(cluster_sizes)) {
    nj <- cluster_sizes[clz]
    sj <- twolevel_chol_inv(nj * parts$sigma_b_z + parts$sigma_w)
    if (is.null(sj)) {
      return(undefined)
    }
    y2 <- twolevel_y2yc(ylp, parts, clz, b_idx)
    l[clz] <- parts$zz_logdet + sj$logdet
    q_zz <- q_yz <- 0
    if (parts$between) {
      sji_yz_zi <- sj$inv %*% parts$yz_zi
      vinv_11 <- parts$zz_inv + nj * (t(parts$yz_zi) %*% sji_yz_zi)
      q_zz <- sum(vinv_11 * y2$zz)
      q_yz <- -nj * sum(sji_yz_zi * y2$yz)
    }
    q_yyc <- -nj * sum(sj$inv * y2$yy)
    m_b[clz] <- q_zz + 2 * q_yz - q_yyc
  }
  n_within <- sum(lp$cluster.size[[2L]] - 1)
  out <- sum(l * cluster_size_ns) +
    sum(m_b * cluster_size_ns) +
    n_within * sum(parts$w_inv * twolevel_s_pw(ylp, lp)) +
    n_within * parts$w_logdet
  if (!minus_two) {
    out <- out / (-2)
  }
  if (log2pi) {
    p_within <- length(c(lp$both.idx[[2L]], lp$within.idx[[2L]]))
    p_between <- length(lp$between.idx[[2L]])
    n_obs <- lp$nclusters[[1L]] * p_within + lp$nclusters[[2L]] * p_between
    out <- out - n_obs * log(2 * pi) / 2
  }
  if (length(unlist(lp$ov.x.idx)) > 0L && log2pi && !minus_two) {
    out <- out - ylp[[2L]]$loglik.x
  }
  out
}

# The implied moments of group g of a two-level model: lavaan stores level l
# of group g as block 2 (g - 1) + l
twolevel_group_implied <- function(implied, g) {
  b <- c(2L * g - 1L, 2L * g)
  list(mean = implied$mean[b], cov = implied$cov[b])
}

# The log-likelihood with the 2 pi terms of a fit's data, as lavaan's
# lav_model_loglik() returns it for a two-level model with complete data. The
# groups are independent, so their log-likelihoods add.
twolevel_kernel_loglik <- function(lavsamplestats, lavdata, implied) {
  out <- 0
  for (g in seq_len(lavdata@ngroups)) {
    imp_g <- twolevel_group_implied(implied, g)
    out <- out +
      twolevel_loglik_samp(
        lavsamplestats@YLp[[g]],
        lavdata@Lp[[g]],
        imp_g$mean[[1L]],
        imp_g$cov[[1L]],
        imp_g$mean[[2L]],
        imp_g$cov[[2L]],
        log2pi = TRUE,
        minus_two = FALSE
      )
  }
  out
}

# The derivative of -2 log L with respect to the implied moments of each
# level, as lavaan's lav_mvn_cl_dlogl_2l_samp() returns it: a list with
# `return_list = TRUE`, else the vector c(Mu.W, vech(Sigma.W), Mu.B,
# vech(Sigma.B)). NULL when a Cholesky factor does not exist.
twolevel_dlogl_samp <- function(
  ylp,
  lp,
  mu_w,
  sigma_w,
  mu_b,
  sigma_b,
  return_list = FALSE
) {
  parts <- twolevel_parts(lp, mu_w, sigma_w, mu_b, sigma_b)
  if (is.null(parts)) {
    return(NULL)
  }
  cluster_sizes <- lp$cluster.sizes[[2L]]
  cluster_size_ns <- lp$cluster.size.ns[[2L]]
  b_idx <- seq_along(lp$between.idx[[2L]])
  w_inv <- parts$w_inv
  sigma_yz <- parts$sigma_yz
  # Off-diagonal entries count twice: lavaan's derivatives are with respect
  # to the unique elements of each symmetric matrix.
  dd <- function(m) m + t(m) - diag(diag(m), nrow(m))
  d_muy <- numeric(length(parts$mu_y))
  d_muz <- numeric(length(parts$mu_z))
  d_sw <- d_sb <- matrix(0, nrow(parts$sigma_w), ncol(parts$sigma_w))
  d_szz <- matrix(0, length(b_idx), length(b_idx))
  d_syz <- matrix(0, nrow(parts$sigma_w), length(b_idx))
  for (clz in seq_along(cluster_sizes)) {
    nj <- cluster_sizes[clz]
    ns <- cluster_size_ns[clz]
    sj <- twolevel_chol_inv(nj * parts$sigma_b_z + parts$sigma_w)
    # nocov start
    if (is.null(sj)) {
      return(NULL)
    }
    # nocov end
    sji <- sj$inv
    y2 <- twolevel_y2yc(ylp, parts, clz, b_idx)
    if (parts$between) {
      yz_zi <- parts$yz_zi
      zz_inv <- parts$zz_inv
      sji_yz_zi <- sji %*% yz_zi
      zi_zy_ji <- t(sji_yz_zi)
      yz_zt <- y2$yz %*% t(yz_zi)
      j_yzj <- nj *
        (sji %*%
          (yz_zi %*% y2$zz %*% t(yz_zi) - yz_zt - t(yz_zt) + y2$yy) %*%
          sji)
      z1 <- y2$zz %*% t(sji_yz_zi) %*% sigma_yz
      yz1 <- t(y2$yz) %*% sji %*% sigma_yz
      d_muz <- d_muz -
        ns *
          2 *
          as.numeric(
            (zz_inv + nj * (zi_zy_ji %*% yz_zi)) %*%
              y2$zc -
              nj * zi_zy_ji %*% y2$yc
          )
      d_muy <- d_muy +
        ns * 2 * nj * as.numeric(y2$zc %*% zi_zy_ji - y2$yc %*% sji)
      g_szz <- zz_inv +
        nj *
          zz_inv %*%
            (t(sigma_yz) %*%
              (sji - j_yzj) %*%
              sigma_yz -
              (1 / nj * y2$zz + t(z1) + z1 - t(yz1) - yz1)) %*%
            zz_inv
      d_szz <- d_szz + ns * dd(g_szz)
      g_syz <- 2 *
        nj *
        ((sji %*% (yz_zi %*% y2$zz - sigma_yz - y2$yz) + j_yzj %*% sigma_yz) %*%
          zz_inv)
      d_syz <- d_syz + ns * g_syz
    } else {
      j_yzj <- nj * sji %*% y2$yy %*% sji
      d_muy <- d_muy - ns * 2 * nj * as.numeric(y2$yc %*% sji)
    }
    d_sw <- d_sw + ns * dd(sji - j_yzj)
    d_sb <- d_sb + ns * dd(nj * (sji - j_yzj))
  }
  s_pw <- twolevel_s_pw(ylp, lp)
  d_sw2 <- (lp$nclusters[[1L]] - lp$nclusters[[2L]]) *
    (w_inv - w_inv %*% s_pw %*% w_inv)
  d_sw <- d_sw + dd(d_sw2)
  if (!parts$between) {
    d_szz <- matrix(0, 0L, 0L)
    d_syz <- matrix(0, 0L, 0L)
  }
  dout <- twolevel_2l2implied(
    lp = lp,
    sigma_w = d_sw,
    sigma_b = d_sb,
    sigma_yz = d_syz,
    sigma_zz = d_szz,
    mu_y = d_muy,
    mu_z = d_muz
  )
  if (return_list) dout else twolevel_dmoments_vec(dout)
}

# The derivative of the data of group g of a fit, as a list
twolevel_dmoments <- function(lavsamplestats, lavdata, implied, g = 1L) {
  imp_g <- twolevel_group_implied(implied, g)
  twolevel_dlogl_samp(
    lavsamplestats@YLp[[g]],
    lavdata@Lp[[g]],
    imp_g$mean[[1L]],
    imp_g$cov[[1L]],
    imp_g$mean[[2L]],
    imp_g$cov[[2L]],
    return_list = TRUE
  )
}

# lavaan's vector form of a derivative with respect to the two-level moments
twolevel_dmoments_vec <- function(dmom) {
  vech <- function(m) m[lower.tri(m, diag = TRUE)]
  c(dmom$Mu.W, vech(dmom$Sigma.W), dmom$Mu.B, vech(dmom$Sigma.B))
}

# A derivative with respect to the unique elements of a symmetric matrix, as
# lavaan stores it (each off-diagonal entry holds the derivative for the pair),
# turned into the derivative with every element taken on its own
twolevel_sym_halve <- function(d) {
  out <- d / 2
  diag(out) <- diag(d)
  out
}

# The derivative of a function F of the two-level moments with respect to the
# free parameters (unpacked under ceq.simple), from its derivative `dmom`
# with respect to the moments (lavaan's list form, unique elements): the
# product dF/dmoments %*% Delta, with no Delta matrix built
twolevel_moments_to_x <- function(lavmodel_x, dmom, g = 1L) {
  d_sigma <- list(dmom$Sigma.W, dmom$Sigma.B)
  d_mu <- list(dmom$Mu.W, dmom$Mu.B)
  glist <- lavmodel_x@GLIST
  nmat <- lavmodel_x@nmat
  unco <- isTRUE(lavmodel_x@ceq.simple.only)
  dx <- numeric(if (unco) lavmodel_x@nx.unco else lavmodel_x@nx.free)
  for (l in 1:2) {
    b <- 2L * (g - 1L) + l
    mm_in_block <- seq_len(nmat[b]) + cumsum(c(0, nmat))[b]
    # lavaan's omega is -2 dF/dSigma and its omega_mu is -dF/dmu
    dx_block <- lisrel_df_dmlist(
      glist[mm_in_block],
      -2 * twolevel_sym_halve(d_sigma[[l]]),
      matrix(-as.numeric(d_mu[[l]]), ncol = 1L)
    )
    dx_block <- dx_block[names(glist[mm_in_block])]
    for (k in seq_along(mm_in_block)) {
      mm <- mm_in_block[k]
      x_idx <- if (unco) {
        lavmodel_x@x.unco.idx[[mm]]
      } else {
        lavmodel_x@x.free.idx[[mm]]
      }
      dx[x_idx] <- dx[x_idx] + dx_block[[k]][lavmodel_x@m.free.idx[[mm]]]
    }
  }
  dx
}

# lavaan's Delta of group g of a two-level model (lav_model_delta()): the
# derivative of each unique moment, in the order c(Mu.W, vech(Sigma.W), Mu.B,
# vech(Sigma.B)), with respect to each free parameter, one row per moment
twolevel_delta <- function(lavmodel_x, g = 1L) {
  unco <- isTRUE(lavmodel_x@ceq.simple.only)
  nx <- if (unco) lavmodel_x@nx.unco else lavmodel_x@nx.free
  x_idx <- if (unco) lavmodel_x@x.unco.idx else lavmodel_x@x.free.idx
  nmat <- lavmodel_x@nmat
  level_delta <- function(l) {
    b <- 2L * (g - 1L) + l
    mm_in_block <- seq_len(nmat[b]) + cumsum(c(0, nmat))[b]
    mlist <- lavmodel_x@GLIST[mm_in_block]
    # The closed forms below are those of the six LISREL matrices. A block with
    # another matrix, such as the weights of a composite, has moments of another
    # form, so the function stops.
    known <- c("lambda", "theta", "psi", "beta", "nu", "alpha")
    other <- setdiff(names(mlist), known)
    if (length(other) > 0L) {
      cli_abort(
        "{.fn twolevel_delta} has no derivative for the model
         {cli::qty(other)}matri{?x/ces} {.val {other}}.",
        .internal = TRUE
      )
    }
    ib_inv <- lisrel_ibinv(mlist)
    lambda_ib_inv <- mlist$lambda %*% ib_inv
    cov_y_eta <- lambda_ib_inv %*% mlist$psi %*% t(ib_inv)
    mean_eta <- ib_inv %*% mlist$alpha
    p <- nrow(mlist$lambda)
    id <- diag(p)
    # Each free entry (r, s) of a model matrix moves mu by w u and Sigma by
    # u v' + v u'. `uvw` holds one column for each free entry: u in rows 1 to p,
    # v in rows p + 1 to 2 p and w in the last row. lavaan lists a covariance of
    # psi or theta at both of its positions, on one column of Delta, so each
    # listed entry of these two matrices takes half.
    uvw <- lapply(seq_along(mlist), function(k) {
      nm <- names(mlist)[k]
      el <- lavmodel_x@m.free.idx[[mm_in_block[k]]] - 1L
      r <- el %% nrow(mlist[[k]]) + 1L
      s <- el %/% nrow(mlist[[k]]) + 1L
      u <- if (nm %in% c("lambda", "theta", "nu")) id else lambda_ib_inv
      vw <- switch(
        nm,
        lambda = ,
        beta = rbind(cov_y_eta, t(mean_eta)),
        psi = rbind(lambda_ib_inv / 2, 0 * t(mean_eta)),
        theta = rbind(id / 2, 0),
        nu = ,
        alpha = matrix(rep(0:1, c(p, 1L)))
      )
      rbind(u[, r, drop = FALSE], vw[, s, drop = FALSE])
    })
    uvw <- do.call(cbind, uvw)
    u <- uvw[seq_len(p), , drop = FALSE]
    v <- uvw[p + seq_len(p), , drop = FALSE]
    i <- row(id)[lower.tri(id, diag = TRUE)]
    j <- col(id)[lower.tri(id, diag = TRUE)]
    d <- rbind(
      u * rep(uvw[2L * p + 1L, ], each = p),
      u[i, , drop = FALSE] *
        v[j, , drop = FALSE] +
        u[j, , drop = FALSE] * v[i, , drop = FALSE]
    )
    delta <- matrix(0, nrow(d), nx)
    x <- unlist(x_idx[mm_in_block])
    delta[, x] <- d
    # entries that share a parameter add up
    for (n in which(duplicated(x, fromLast = TRUE))) {
      delta[, x[n]] <- delta[, x[n]] + d[, n]
    }
    delta
  }
  rbind(level_delta(1L), level_delta(2L))
}

# The gradient of lavaan's fit function with respect to the free parameters
# (unpacked under ceq.simple), as lav_model_grad() returns it for a two-level
# model, or NULL when it is not defined. With `fiml_plan` (from
# twolevel_fiml_plans(), one plan per group) the derivative with respect to the
# moments is that of the FIML kernels. The groups add.
twolevel_kernel_grad <- function(
  lavmodel_x,
  lavsamplestats,
  lavdata,
  fiml_plans = NULL,
  panel = NULL
) {
  implied <- lavaan::lav_model_implied(lavmodel_x)
  if (!is.null(panel)) {
    implied <- latent_panel_moments(lavmodel_x, implied, panel)
    if (is.null(implied)) {
      return(NULL)
    }
  }
  dx <- 0
  for (g in seq_len(lavdata@ngroups)) {
    dmom <- if (is.null(fiml_plans)) {
      twolevel_dmoments(lavsamplestats, lavdata, implied, g)
    } else {
      twolevel_fiml_dmoments(
        fiml_plans[[g]],
        twolevel_group_implied(implied, g)
      )
    }
    # nocov start
    if (is.null(dmom) || anyNA(unlist(dmom))) {
      return(NULL)
    }
    # nocov end
    if (!is.null(panel)) {
      dx <- latent_panel_grad(lavmodel_x, dmom, implied$panel, panel)
    } else {
      dx <- dx + twolevel_moments_to_x(lavmodel_x, dmom, g)
    }
  }
  dx / (2 * lavsamplestats@ntotal)
}
