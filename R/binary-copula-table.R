# The extended skew normal (ESN) on the scale of normal scores, and the lookup
# table of its standardised quantile, for the variational bounds of binary
# factor models (R/binary-copula.R).
#
# The standard ESN has the density dnorm(z) pnorm(tau sqrt(1 + alpha^2) +
# alpha z) / pnorm(tau). tau = 0 is the skew normal. A variable with this law
# is z = h(x; alpha, tau) for a standard normal x, where h is the quantile
# function of the ESN at pnorm(x). h has no closed form. What the bounds need
# is the standardised quantile
#   zs(x; rho, tau) = (h(x; alpha, tau) - mean) / SD,
# at a fixed set of normal scores x (the nodes), where sinh(rho) = alpha
# s_T(tau) and s_T(tau) is the standard deviation of a standard normal cut
# below at -tau. zs depends on the two shapes only, so it is computed once on a
# grid of (rho, tau) and read by a spline.
#
# The table holds g(x; rho, tau) = (zs - x) / tanh(rho)^3. zs - x is of order
# rho^3, so g is analytic in rho, also at rho = 0, where g = gmax(tau) (x^2 -
# 1) / 6 with gmax the largest skewness at this tau. The symmetry g(x; -rho,
# tau) = g(-x; rho, tau) halves the table: it holds rho >= 0, and a negative
# rho reads the nodes in the reverse order.
#
# The interpolant is one tensor B-spline of degree 5 on the uniform grid, with
# not-a-knot ends, and the grid goes `margin` points beyond the box on the
# three open sides. In rho the data are mirrored at zero, so there is no end at
# rho = 0. The value and the derivatives come from the same coefficients, so
# the gradient of a bound on the table is the exact gradient of that bound.
#
# The table is built at the first fit of a session that needs it and kept in
# memory (esn_tab_get()). It is not shipped: with 81 nodes it has 6 MB.

## ----- Constants -------------------------------------------------------------

# The first derivative of log pnorm
esn_zeta1 <- function(t) {
  exp(dnorm(t, log = TRUE) - pnorm(t, log.p = TRUE))
}

# The first four derivatives of log pnorm at tau
esn_zetas <- function(tau) {
  z1 <- esn_zeta1(tau)
  z2 <- -z1 * (tau + z1)
  z3 <- -z2 * (tau + z1) - z1 * (1 + z2)
  list(
    z1 = z1,
    z2 = z2,
    z3 = z3,
    z4 = -z3 * (tau + 2 * z1) - 2 * z2 * (1 + z2)
  )
}

# The largest skewness of the ESN at tau
esn_skew_max <- function(tau) {
  zt <- esn_zetas(tau)
  zt$z3 / (1 + zt$z2)^1.5
}

# The box of the shapes: |alpha| <= 25 at tau = 0 gives the largest rho, and
# |tau| <= 6
esn_tau_max <- 6
esn_rho_max <- asinh(25 * sqrt(1 - 2 / pi))
esn_c_max <- tanh(esn_rho_max)^3
# The tau at which the fourth derivative of log pnorm is zero, so that the
# ESN has no excess kurtosis at any skewness
esn_tau0 <- 1.002369342268371

# Gauss-Legendre rule with n nodes on [0, 1]
esn_gl_rule <- function(n) {
  i <- seq_len(n - 1L)
  jac <- matrix(0, n, n)
  jac[cbind(i, i + 1L)] <- jac[cbind(i + 1L, i)] <- i / sqrt(4 * i^2 - 1)
  eig <- eigen(jac, symmetric = TRUE)
  ord <- order(eig$values)
  list(x = (eig$values[ord] + 1) / 2, w = eig$vectors[1L, ord]^2)
}

## ----- The exact quantile ----------------------------------------------------

# The mesh of panels for alpha = a > 0, and the mass of the density on each
# panel. The support that matters is [t_lo, t_hi]: the mass outside is below
# pnorm(-lim), with lim at least 4 above the largest normal score. Where the
# wall pnorm(a0 + a t) is below 1 - 1e-17 (t < t_r) the density changes on the
# scale 1 / sqrt(1 + a^2). To the right of t_r it is the normal density. A
# panel is at most 0.6 local scales long, and with 12 Gauss-Legendre nodes the
# relative error of a tail probability is near 1e-14.
esn_mesh <- function(a, tau, x_max, gl) {
  sa <- sqrt(1 + a^2)
  a0 <- tau * sa
  lpt <- pnorm(tau, log.p = TRUE)
  lim <- max(12, x_max + 4)
  t_hi <- -qnorm(pnorm(-lim, log.p = TRUE) + lpt, log.p = TRUE)
  t_lo <- max(-lim, (-t_hi - a0) / a)
  t_r <- (8.5 - a0) / a
  cuts <- function(from, to, scale) {
    seq(from, to, length.out = ceiling((to - from) * scale / 0.6) + 1)
  }
  brk <- if (t_r >= t_hi) {
    cuts(t_lo, t_hi, sa)
  } else if (t_r <= t_lo) {
    cuts(t_lo, t_hi, 1)
  } else {
    c(cuts(t_lo, t_r, sa), cuts(t_r, t_hi, 1)[-1L])
  }
  nb <- length(brk) - 1L
  len <- diff(brk)
  n_gl <- length(gl$x)
  tt <- rep(brk[-(nb + 1L)], each = n_gl) + as.vector(outer(gl$x, len))
  lf <- dnorm(tt, log = TRUE) + pnorm(a0 + a * tt, log.p = TRUE) - lpt
  pan <- colSums(matrix(exp(lf) * gl$w, n_gl)) * len
  list(
    brk = brk,
    nb = nb,
    low = c(0, cumsum(pan)),
    upp = c(rev(cumsum(rev(pan))), 0),
    a = a,
    a0 = a0,
    lpt = lpt
  )
}

# The smaller tail probability of the ESN at each z, for the mesh `ms`. A
# lower tail is the mass of the panels to the left plus the mass from the
# breakpoint below z up to z. An upper tail is the mirror image. Every term is
# positive, so a small tail keeps its relative accuracy.
esn_tails <- function(z, ms, gl) {
  j <- pmin(pmax(findInterval(z, ms$brk), 1L), ms$nb)
  lower <- ms$low[j + 1L] <= 0.5 | ms$upp[j] > 0.5
  base <- ifelse(lower, ms$brk[j], ms$brk[j + 1L])
  len <- z - base
  tt <- outer(len, gl$x) + base
  lf <- dnorm(tt, log = TRUE) +
    pnorm(ms$a0 + ms$a * tt, log.p = TRUE) -
    ms$lpt
  part <- drop(exp(lf) %*% gl$w) * len
  list(
    lower = lower,
    p = ifelse(lower, ms$low[j] + part, ms$upp[j + 1L] - part)
  )
}

# The ESN variable at the normal scores x: z solves F(z; alpha, tau) =
# pnorm(x), by Newton steps on the probit scale. The solver works for alpha >
# 0, and a negative alpha uses the mirror image z(x, alpha) = -z(-x, -alpha).
# For alpha > 0 the ESN is stochastically larger than the standard normal, and
# its upper tail is at most pnorm(-z) / pnorm(tau). These two facts give a
# bracket of every root. The start is the inverse interpolation of the scores
# of the breakpoints of the mesh. `wts` weights the second stopping rule, which
# only matters if rounding error keeps the far nodes from the first rule.
esn_quant <- function(x, alpha, tau, wts, gl) {
  if (alpha == 0) {
    return(x)
  }
  a <- abs(alpha)
  xx <- if (alpha < 0) -x else x
  ms <- esn_mesh(a, tau, max(abs(xx)), gl)
  lo <- xx
  hi <- -qnorm(pnorm(-xx, log.p = TRUE) + ms$lpt, log.p = TRUE)
  sc <- suppressWarnings(ifelse(
    ms$low <= 0.5,
    qnorm(log(ms$low), log.p = TRUE),
    -qnorm(log(ms$upp), log.p = TRUE)
  ))
  keep <- which(is.finite(sc))
  keep <- keep[c(TRUE, diff(sc[keep]) > 0)]
  z <- if (length(keep) >= 3L) {
    stats::splinefun(sc[keep], ms$brk[keep], method = "monoH.FC")(xx)
  } else {
    (lo + hi) / 2
  }
  z <- pmin(pmax(z, lo), hi)
  for (it in 1:80) {
    tl <- esn_tails(z, ms, gl)
    score <- suppressWarnings(ifelse(
      tl$lower,
      qnorm(log(tl$p), log.p = TRUE),
      -qnorm(log(tl$p), log.p = TRUE)
    ))
    # A tail value that is not positive means that z is beyond that tail
    fail <- !is.finite(score)
    score[fail] <- ifelse(tl$lower[fail], -Inf, Inf)
    lo <- ifelse(score < xx, pmax(lo, z), lo)
    hi <- ifelse(score > xx, pmin(hi, z), hi)
    lf <- dnorm(z, log = TRUE) + pnorm(ms$a0 + a * z, log.p = TRUE) - ms$lpt
    step <- (score - xx) * exp(dnorm(score, log = TRUE) - lf)
    z_new <- z - step
    # A step that leaves the bracket by more than rounding error becomes a
    # bisection step
    bad <- !is.finite(z_new) | z_new < lo - 1e-9 | z_new > hi + 1e-9
    z_new[bad] <- (lo[bad] + hi[bad]) / 2
    moved <- abs(z_new - z)
    z <- z_new
    # The convergence is quadratic, so after a largest step of 1e-9 the error
    # is at rounding level
    if (max(moved) < 1e-9 || (it >= 6L && sum(wts * moved) < 1e-15)) {
      break
    }
  }
  if (alpha < 0) -z else z
}

## ----- Uniform B-splines -----------------------------------------------------

# The d + 1 pieces of the cardinal B-spline of degree d on one cell, as
# polynomials in t in [0, 1): row j has the coefficients of t^0, ..., t^d of
# the j-th basis function that is not zero on the cell, from the left. The
# function with support [0, d + 1] is sum_i (-1)^i choose(d + 1, i) (x -
# i)_+^d / d!.
esn_tab_pieces <- function(d) {
  out <- matrix(0, d + 1L, d + 1L)
  pw <- 0:d
  for (m in 0:d) {
    for (i in 0:m) {
      out[d + 1L - m, ] <- out[d + 1L - m, ] +
        (-1)^i * choose(d + 1L, i) * choose(d, pw) * (m - i)^(d - pw)
    }
  }
  out / factorial(d)
}

# The matrix that maps the data at n_pts grid points to the n_pts + d - 1
# coefficients of the interpolating spline with not-a-knot ends: the d-th
# derivative has no jump at the first and the last (d - 1) / 2 inner knots,
# which is a zero difference of order d + 1 of the coefficients there.
esn_tab_solver <- function(n_pts, d) {
  k <- (d - 1L) / 2L
  n_c <- n_pts + d - 1L
  at_knot <- esn_tab_pieces(d)[1:d, 1L]
  dif <- (-1)^(0:(d + 1L)) * choose(d + 1L, 0:(d + 1L))
  a <- matrix(0, n_c, n_c)
  for (i in seq_len(k)) {
    a[i, i + 0:(d + 1L)] <- dif
    a[n_c + 1L - i, n_c + 1L - i - 0:(d + 1L)] <- dif
  }
  for (i in seq_len(n_pts)) {
    a[k + i, i + 0:(d - 1L)] <- at_knot
  }
  solve(a)[, k + seq_len(n_pts), drop = FALSE]
}

## ----- The table -------------------------------------------------------------

# The exact g at the nodes for every rho of the grid at one tau: a matrix,
# nodes by rho
esn_tab_raw_col <- function(rho, tau, x, w, gl) {
  zt <- esn_zetas(tau)
  s_t <- sqrt(1 + zt$z2)
  gmax <- zt$z3 / s_t^3
  g <- matrix(0, length(x), length(rho))
  for (a in seq_along(rho)) {
    if (rho[a] == 0) {
      g[, a] <- gmax * (x^2 - 1) / 6
      next
    }
    al <- sinh(rho[a]) / s_t
    del <- al / sqrt(1 + al^2)
    z <- esn_quant(x, al, tau, w, gl)
    g[, a] <- ((z - del * zt$z1) / sqrt(1 + del^2 * zt$z2) - x) /
      tanh(rho[a])^3
  }
  g
}

# The table at the nodes x with weights w: n_rho cells over [0, esn_rho_max]
# and n_tau cells over [-esn_tau_max, esn_tau_max], `margin` more grid points
# on each open side, and a spline of odd degree `degree`. In rho the data are
# mirrored at zero with g(x; -rho) = g(-x; rho), the spline is fitted on the
# whole grid, and the table keeps the coefficients that the cells with rho >=
# 0 use. In the output, g is a matrix with one row for each node and one
# column for each pair of a coefficient index in rho (fastest) and in tau, and
# `block` has the columns of the (degree + 1)^2 coefficients of the first
# cell, less 1.
esn_tab_build <- function(
  x,
  w,
  n_rho = 68L,
  n_tau = 120L,
  cores = 1L,
  degree = 5L,
  margin = 4L
) {
  d <- degree
  gl <- esn_gl_rule(12L)
  h_rho <- esn_rho_max / n_rho
  h_tau <- 2 * esn_tau_max / n_tau
  rho <- h_rho * 0:(n_rho + margin)
  tau <- -esn_tau_max + h_tau * (-margin):(n_tau + margin)
  col_of <- function(tv) esn_tab_raw_col(rho, tv, x, w, gl)
  cols <- if (cores > 1L && .Platform$OS.type != "windows") {
    parallel::mclapply(tau, col_of, mc.cores = cores)
  } else {
    lapply(tau, col_of)
  }
  if (!all(vapply(cols, is.matrix, logical(1)))) {
    cli_abort("The table of the extended skew normal could not be built.") # nocov
  }
  n_x <- length(x)
  n_r <- length(rho)
  n_t <- length(tau)
  raw <- array(unlist(cols), c(n_x, n_r, n_t))
  n_side <- n_r - 1L
  sol_r <- esn_tab_solver(2L * n_side + 1L, d)[n_side + seq_len(n_side + d), ]
  sol_t <- esn_tab_solver(n_t, d)
  k_plus <- sol_r[, n_side + 1L + 0:n_side, drop = FALSE]
  k_minus <- cbind(0, sol_r[, n_side + 1L - seq_len(n_side), drop = FALSE])
  n_rc <- nrow(sol_r)
  n_tc <- nrow(sol_t)
  by_rho <- function(arr) matrix(aperm(arr, c(2L, 1L, 3L)), n_r)
  co <- k_plus %*%
    by_rho(raw) +
    k_minus %*% by_rho(raw[n_x:1, , , drop = FALSE])
  co <- matrix(co, n_rc * n_x, n_t) %*% t(sol_t)
  pieces <- esn_tab_pieces(d)
  pw <- 0:d
  # Rows 1 to d + 1 give the basis values from the powers of t, the next d +
  # 1 rows the first derivative in t and the last the second
  d1 <- cbind(pieces[, -1L, drop = FALSE] %*% diag(pw[-1L], d), 0)
  d2 <- cbind(d1[, -1L, drop = FALSE] %*% diag(pw[-1L], d), 0)
  list(
    g = matrix(aperm(array(co, c(n_rc, n_x, n_tc)), c(2L, 1L, 3L)), n_x),
    basis = rbind(pieces, d1, d2),
    block = as.vector(outer(seq_len(d + 1L), n_rc * 0:d, "+")),
    n_rc = n_rc,
    degree = d,
    x = x,
    w = w,
    h_rho = h_rho,
    h_tau = h_tau,
    tau_lo = tau[1L],
    cells_rho = n_r - 1L,
    cells_tau = n_t - 1L
  )
}

# The nodes of the bounds: a uniform grid of n normal scores on [-8, 8] with
# the weights dnorm(x) times the step, the trapezoid rule. The integrands are
# analytic near the real line, so the rule converges fast in the step. On the
# models of 5 to 15 items tried, 41 nodes give the log-likelihood of 321
# nodes to 1e-10, and 81 nodes do so up to a standardised loading of 0.99.
# A loading of 0.999 needs 161.
esn_nodes <- function(n) {
  x <- seq(-8, 8, length.out = n)
  list(x = x, w = dnorm(x) * (x[2L] - x[1L]))
}

# The tables of the session, one for each number of nodes
esn_tab_store <- new.env(parent = emptyenv())

esn_tab_get <- function(n_nodes = 81L, cores = 1L) {
  key <- paste0("n", n_nodes)
  if (is.null(esn_tab_store[[key]])) {
    rule <- esn_nodes(n_nodes)
    esn_tab_store[[key]] <- esn_tab_build(rule$x, rule$w, cores = cores)
  }
  esn_tab_store[[key]]
}

## ----- Reading the table -----------------------------------------------------

# The standardised quantile at the nodes for vectors rho and tau, one entry
# for each pattern, with its first and second derivatives: a list of six
# matrices, patterns by nodes, named z, z_r, z_t, z_rr, z_rt and z_tt (r is
# rho and t is tau). With deriv = 1 the three second derivatives are left
# out, which halves the work. An entry with rho = 0 is the Gaussian, zs = x,
# and all its derivatives are zero, so it is not read.
#
# The patterns of one cell of the grid share the columns of the table, so
# they are read with one matrix product.
esn_tab_read <- function(tab, rho, tau, deriv = 2L) {
  n_p <- length(rho)
  n_x <- length(tab$x)
  d <- tab$degree
  n_b <- d + 1L
  n_d <- if (deriv == 2L) 6L else 3L
  out <- array(0, c(n_x, n_d, n_p))
  live <- which(rho != 0)
  if (length(live) > 0L) {
    pr <- abs(rho[live]) / tab$h_rho
    pt <- (tau[live] - tab$tau_lo) / tab$h_tau
    if (any(pr > tab$cells_rho | pt < 0 | pt > tab$cells_tau)) {
      cli_abort("A shape is outside the table of the extended skew normal.") # nocov
    }
    ia <- pmin(floor(pr), tab$cells_rho - 1L)
    ib <- pmin(floor(pt), tab$cells_tau - 1L)
    sg <- ifelse(rho[live] < 0, -1, 1)
    # Basis values and their first two derivatives: rows are patterns
    tb <- t(tab$basis)
    br <- outer(pr - ia, 0:d, "^") %*% tb
    bt <- outer(pt - ib, 0:d, "^") %*% tb
    i0 <- seq_len(n_b)
    r0 <- br[, i0, drop = FALSE]
    r1 <- br[, n_b + i0, drop = FALSE] * (sg / tab$h_rho)
    r2 <- br[, 2L * n_b + i0, drop = FALSE] / tab$h_rho^2
    t0 <- bt[, i0, drop = FALSE]
    t1 <- bt[, n_b + i0, drop = FALSE] / tab$h_tau
    t2 <- bt[, 2L * n_b + i0, drop = FALSE] / tab$h_tau^2
    # The weights of the (d + 1)^2 coefficients of a cell, with the index in
    # rho fastest: an array, coefficients by derivatives by patterns
    ir <- rep(i0, n_b)
    it <- rep(i0, each = n_b)
    kron <- function(r, t) r[, ir, drop = FALSE] * t[, it, drop = FALSE]
    wt <- c(kron(r0, t0), kron(r1, t0), kron(r0, t1))
    if (deriv == 2L) {
      wt <- c(wt, kron(r2, t0), kron(r1, t1), kron(r0, t2))
    }
    wt <- aperm(array(wt, c(length(live), n_b^2, n_d)), c(2L, 3L, 1L))
    cell <- ia + tab$n_rc * ib
    for (rows in split(seq_along(live), cell)) {
      cols <- cell[rows[1L]] + tab$block
      out[,, live[rows]] <- tab$g[, cols] %*%
        matrix(wt[, , rows], n_b^2)
    }
    neg <- live[sg < 0]
    if (length(neg) > 0L) {
      out[,, neg] <- out[n_x:1, , neg]
    }
  }
  # From g to zs = x + tanh(rho)^3 g
  th <- tanh(rho)
  c3 <- th^3
  d3 <- 3 * th^2 * (1 - th^2)
  dd3 <- 6 * th * (1 - th^2)^2 - 6 * th^3 * (1 - th^2)
  g <- lapply(seq_len(n_d), function(i) t(matrix(out[, i, ], n_x)))
  zl <- list(
    z = matrix(tab$x, n_p, n_x, byrow = TRUE) + c3 * g[[1L]],
    z_r = d3 * g[[1L]] + c3 * g[[2L]],
    z_t = c3 * g[[3L]]
  )
  if (deriv == 2L) {
    zl$z_rr <- dd3 * g[[1L]] + 2 * d3 * g[[2L]] + c3 * g[[4L]]
    zl$z_rt <- d3 * g[[3L]] + c3 * g[[5L]]
    zl$z_tt <- c3 * g[[6L]]
  }
  zl
}

# The table on every second node, with the weights doubled: the same rule
# with twice the step. A fit can run on it and finish on the full table.
esn_tab_coarse <- function(tab) {
  keep <- seq(1L, length(tab$x), by = 2L)
  tab$g <- tab$g[keep, , drop = FALSE]
  tab$x <- tab$x[keep]
  tab$w <- 2 * tab$w[keep]
  tab
}
