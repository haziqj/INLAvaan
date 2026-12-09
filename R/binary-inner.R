# The other inner integrals of binary factor models: Laplace's approximation,
# and the variational bounds with Gaussian ("mvc"), skew-normal ("sn") and
# extended skew-normal ("esn") marginals (R/binary-copula.R). The default for
# one to three factors is the grid of R/binary-kernels.R, which also describes
# the model. Here the model of a pattern with signs s_j is
#   p(y) = int prod_j F(s_j (a_j' eta + b_j)) N(eta; 0, Psi) d eta,
# with F the link (pnorm or plogis), a_j = k lambda_j / sigma_j,
# b_j = -k tau_j / sigma_j and k the scale of the link (binary_link_scale()).
# The kernels return the value of each pattern and the weighted sums over the
# patterns of the derivatives in a, b and Psi: dA, db and G. All patterns are
# worked together: a quantity of one pattern is a row of a matrix, and the
# small matrices of a pattern are held in arrays.

## ----- Set-up and evaluation -------------------------------------------------

# The state of these kernels, an environment, because a fit of a pattern starts
# at an earlier one. `bin` is the output of binary_setup().
binary_alt_setup <- function(bin, inner, nodes = NULL, cores = NULL) {
  alt <- new.env(parent = emptyenv())
  alt$base <- bin
  alt$s <- bin$y1 - bin$y0
  alt$n_pat <- bin$n_pat
  alt$q <- bin$q
  alt$fac <- bin$items
  alt$inner <- inner
  alt$nodes <- as.integer(nodes %||% 81L)
  alt$cores <- as.integer(cores %||% 1L)
  alt$eta <- matrix(0, nrow(alt$s), bin$q)
  alt
}

# The model matrices that these kernels use, or NULL outside the admissible
# region
binary_alt_pars <- function(x, alt) {
  bin <- alt$base
  par <- binary_pars(x, bin)
  if (is.null(par)) {
    return(NULL)
  }
  a <- matrix(0, bin$p, bin$q)
  a[cbind(seq_len(bin$p), bin$fac)] <- par$scale * par$lam / par$sig
  c(
    par,
    list(
      A = a,
      b = -par$scale * par$tau / par$sig,
      Q = par$prec,
      ldet = 2 * par$half_ldet
    )
  )
}

# The log-likelihood and its gradient at lavaan's free parameters x. The last
# evaluation is kept.
binary_alt_eval <- function(x, alt) {
  x <- as.numeric(x)
  if (identical(x, alt$last$x)) {
    return(alt$last)
  }
  bin <- alt$base
  par <- binary_alt_pars(x, alt)
  alt$x_now <- x
  out <- list(x = x, loglik = -1e40, grad = numeric(bin$nx), ok = FALSE)
  if (!is.null(par)) {
    res <- if (alt$inner == "laplace") {
      binary_laplace(par, alt$s, alt$n_pat, alt$eta)
    } else {
      binary_copula(par, alt)
    }
    loglik <- sum(alt$n_pat * res$val)
    if (is.finite(loglik)) {
      if (!is.null(res$eta) && all(is.finite(res$eta))) {
        alt$eta <- res$eta
      }
      v <- par$scale * res$dA[cbind(seq_len(bin$p), bin$fac)]
      u <- par$scale * res$db
      item <- binary_item_chain(rbind(u), rbind(v), par)
      grad <- numeric(bin$nx)
      grad[bin$lam_x] <- item$lam[1L, bin$lam_j]
      grad[bin$tau_x] <- item$tau[1L, bin$tau_j]
      grad[bin$psi_x] <- (res$G + t(res$G))[bin$psi_m]
      out <- list(x = x, loglik = loglik, grad = grad, ok = TRUE)
    }
  }
  alt$last <- out
  out
}

# Evaluate at x, and from now on start the pattern fits of the variational
# bounds at the fits of x (see binary_copula())
binary_freeze <- function(x, alt) {
  x <- as.numeric(x)
  alt$frozen <- FALSE
  alt$last <- NULL
  alt$anchor_jac <- NULL
  if (!binary_alt_eval(x, alt)$ok) {
    cli_abort(
      "The log-likelihood is not defined at the posterior mode.",
      .internal = TRUE
    ) # nocov
  }
  alt$anchor <- alt$fits
  alt$anchor_x <- x
  alt$anchor_jac <- copula_jacobian(x, alt)
  alt$frozen <- TRUE
  alt$last <- NULL
  invisible(alt)
}

## ----- Many small matrices at once -------------------------------------------

# The lower Cholesky factors of the symmetric matrices m[i, , ]. A matrix that
# is not positive definite gives NaN in its factor.
bchol <- function(m) {
  q <- dim(m)[2L]
  l <- array(0, dim(m))
  for (j in seq_len(q)) {
    s <- m[, j, j]
    for (k in seq_len(j - 1L)) {
      s <- s - l[, j, k]^2
    }
    l[, j, j] <- sqrt(s)
    for (i in seq_len(q)[-seq_len(j)]) {
      s <- m[, i, j]
      for (k in seq_len(j - 1L)) {
        s <- s - l[, i, k] * l[, j, k]
      }
      l[, i, j] <- s / l[, j, j]
    }
  }
  l
}

# The inverses of the lower triangular matrices l[i, , ]
btri_inv <- function(l) {
  q <- dim(l)[2L]
  inv <- array(0, dim(l))
  for (j in seq_len(q)) {
    inv[, j, j] <- 1 / l[, j, j]
    for (i in seq_len(q)[-seq_len(j)]) {
      s <- 0
      for (k in j:(i - 1L)) {
        s <- s + l[, i, k] * inv[, k, j]
      }
      inv[, i, j] <- -s / l[, i, i]
    }
  }
  inv
}

# The inverses of the matrices with lower Cholesky factors L, from linv = L^-1:
# t(linv) %*% linv
bsym_inv <- function(linv) {
  q <- dim(linv)[2L]
  out <- array(0, dim(linv))
  for (k in seq_len(q)) {
    for (l in seq_len(k)) {
      s <- 0
      for (m in k:q) {
        s <- s + linv[, m, k] * linv[, m, l]
      }
      out[, k, l] <- out[, l, k] <- s
    }
  }
  out
}

# The products m[i, , ] %*% v[i, ] as the rows of a matrix
bmat_vec <- function(m, v) {
  q <- dim(m)[2L]
  out <- matrix(0, nrow(v), q)
  for (k in seq_len(q)) {
    for (l in seq_len(q)) {
      out[, k] <- out[, k] + m[, k, l] * v[, l]
    }
  }
  out
}

# The sum over i of wts[i] m[i, , ]
bsum <- function(m, wts) {
  q <- dim(m)[2L]
  matrix(colSums(matrix(m, nrow = dim(m)[1L]) * wts), q, q)
}

## ----- The mode of the integrand of each pattern -----------------------------

# With z_j = s_j (a_j' eta + b_j), the log integrand is
#   l(eta) = sum_j log F(z_j) - eta' Q eta / 2 + constants,  Q = Psi^-1.
# with F the link. Its derivatives use d1, the derivative of log F, and w > 0,
# minus its second derivative (binary_item()):
#   gradient      sum_j s_j d1_j a_j - Q eta
#   N = -Hessian  Q + sum_j w_j a_j a_j'.
# l is strictly concave, so a Newton iteration with step halving finds the one
# mode. All patterns move together, each from its row of `eta`. Once the
# largest gradient is below `tol` the iteration takes one more step and stops:
# Newton steps square the error, so the mode is then exact to rounding. This
# matters for the Laplace value, which depends on the mode to first order
# through log|N|. The output has the modes, the pieces z, lp = log F(z), d1
# and w at the modes, and the array N.
binary_mode <- function(par, s, eta, tol = 1e-7, max_iter = 100L) {
  a <- par$A
  b <- par$b
  q_mat <- par$Q
  n_p <- nrow(s)
  q <- ncol(a)
  pair <- which(lower.tri(q_mat, diag = TRUE), arr.ind = TRUE)
  aa <- a[, pair[, 1L], drop = FALSE] * a[, pair[, 2L], drop = FALSE]
  at <- function(eta) {
    z <- s * (tcrossprod(eta, a) + rep(b, each = n_p))
    lp <- binary_item_lp(z, par$link)
    list(
      z = z,
      lp = lp,
      obj = rowSums(lp) - rowSums((eta %*% q_mat) * eta) / 2
    )
  }
  cur <- at(eta)
  conv <- FALSE
  last_step <- FALSE
  for (iter in seq_len(max_iter)) {
    item <- binary_item(cur$z, cur$lp, par$link)
    d1 <- item$d1
    w <- item$w
    g <- (s * d1) %*% a - eta %*% q_mat
    wa <- w %*% aa
    n_arr <- array(0, c(n_p, q, q))
    for (i in seq_len(nrow(pair))) {
      k <- pair[i, 1L]
      l <- pair[i, 2L]
      n_arr[, k, l] <- n_arr[, l, k] <- wa[, i] + q_mat[k, l]
    }
    if (last_step) {
      conv <- TRUE
      break
    }
    last_step <- max(abs(g)) < tol
    step <- bmat_vec(bsym_inv(btri_inv(bchol(n_arr))), g)
    len <- rep(1, n_p)
    repeat {
      new <- at(eta + len * step)
      bad <- !(new$obj >= cur$obj - 1e-12 * (1 + abs(cur$obj)))
      if (!any(bad) || all(len[bad] < 1e-8)) {
        break
      }
      len[bad] <- len[bad] / 2
    }
    eta <- eta + len * step
    cur <- new
  }
  list(
    eta = eta,
    z = cur$z,
    lp = cur$lp,
    d1 = d1,
    w = w,
    n_arr = n_arr,
    conv = conv,
    iter = iter
  )
}

## ----- Laplace ---------------------------------------------------------------

# The Laplace approximation of log p(y) for each pattern,
#   V = sum_j log F(z_j) - eta' Q eta / 2 - log|Psi| / 2 - log|N| / 2
# at the mode, and the weighted sums of its derivatives. The mode moves with
# the parameters, and V depends on the mode through log|N|, so the derivative
# has three parts: the direct one of l, the direct one of log|N|, and the one
# through the mode,
#   -(1 / 2) (d log|N| / d eta)' N^-1 (d gradient / d parameter).
# With B = N^-1, t_j = a_j' B a_j, d3 the third derivative of log F, u =
# d log|N| / d eta = -sum_j t_j d3_j s_j a_j and v = B u:
#   dV / db_j  = s_j d1_j + t_j d3_j s_j / 2 + w_j (v' a_j) / 2
#   dV / da_j  = (dV / db_j) eta - w_j B a_j - s_j d1_j v / 2
#   dV / dPsi  = (Q eta eta' Q - Q + Q B Q - (Q v)(Q eta)') / 2.
binary_laplace <- function(par, s, wts, eta0, grad = TRUE) {
  mo <- binary_mode(par, s, eta0)
  a <- par$A
  q_mat <- par$Q
  q <- ncol(a)
  eta <- mo$eta
  l <- bchol(mo$n_arr)
  half_logdet <- 0
  for (k in seq_len(q)) {
    half_logdet <- half_logdet + log(l[, k, k])
  }
  val <- rowSums(mo$lp) -
    rowSums((eta %*% q_mat) * eta) / 2 -
    par$ldet / 2 -
    half_logdet
  out <- list(val = val, eta = eta, conv = mo$conv, iter = mo$iter)
  if (!grad) {
    return(out)
  }
  b_arr <- bsym_inv(btri_inv(l))
  d1 <- mo$d1
  w <- mo$w
  d3 <- binary_item(mo$z, mo$lp, par$link)$d3
  t_mat <- matrix(0, nrow(s), nrow(a))
  for (k in seq_len(q)) {
    for (m in seq_len(q)) {
      ak <- a[, k] * a[, m]
      if (any(ak != 0)) {
        t_mat <- t_mat + outer(b_arr[, k, m], ak)
      }
    }
  }
  sd1 <- s * d1
  td3 <- t_mat * d3 * s
  v <- bmat_vec(b_arr, -td3 %*% a)
  d_b <- sd1 + td3 / 2 + w * tcrossprod(v, a) / 2
  nw <- wts * w
  d_a <- crossprod(wts * d_b, eta) - crossprod(wts * sd1, v) / 2
  for (k in seq_len(q)) {
    for (m in seq_len(q)) {
      d_a[, k] <- d_a[, k] - colSums(nw * b_arr[, k, m]) * a[, m]
    }
  }
  weta <- wts * eta
  g_psi <- (q_mat %*%
    (crossprod(weta, eta) + bsum(b_arr, wts) - crossprod(wts * v, eta)) %*%
    q_mat -
    sum(wts) * q_mat) /
    2
  c(out, list(dA = d_a, db = colSums(wts * d_b), G = g_psi))
}
