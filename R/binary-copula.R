# Variational lower bounds of the factor integral of binary factor models with
# skewed marginals (inner_int = "sn" and "esn"). See R/binary-inner.R for the
# model. The text below writes the probit link, and the logit link has plogis()
# in its place.
#
# For one response pattern, log p(y) is replaced by the largest value of
#   E_q sum_j log pnorm(s_j (a_j eta_k(j) + b_j)) + E_q log N(eta; 0, Psi)
#     - E_q log q(eta)
# over a family of densities q. The family: x ~ N(0, R) with a correlation
# matrix R (a Gaussian copula), and eta_k = m_k + sd_k zs(x_k; rho_k, tau_k),
# where zs is the standardised quantile of the extended skew normal (ESN) at
# the normal score x_k (R/binary-copula-table.R). So m_k and sd_k are the mean
# and the standard deviation of eta_k under q, and each factor has two shapes.
# "sn" holds tau at zero, which is the skew normal. Each item must load on one
# factor, so that its term is a sum over the nodes of one normal score.
#
# The parts of the bound, with P = Psi^-1 and cz_kl the correlation of zs_k
# and zs_l:
#   items    sum over the nodes of w log pnorm(.)
#   prior    -m' P m / 2 - sum_kl P_kl sd_k sd_l cz_kl / 2 - log|Psi| / 2.
#            cz_kl is a Mehler series, sum_n r_kl^n h_kn h_ln, with h_kn the
#            coefficient of zs_k on the n-th Hermite polynomial.
#   entropy  q / 2 + sum_k log sd_k + log|R| / 2 + sum_k E log (d zs_k / d x),
#            and the last term is F - sum over the nodes of w log pnorm(pp +
#            qq zs_k), with F, pp and qq functions of the shapes
#            (copula_fpq()).
#
# Coordinates. A fit is a row of numbers for each pattern, in the order c(m,
# log_sd, zc, c, tau): the correlations of R are tanh(zc), and c =
# tanh(rho)^3. The bound is smooth in rho, but the Gaussian (rho = 0) is a
# stationary point in rho, and it is not one in c. So the search runs in c.
# A factor with c exactly zero is held Gaussian.
#
# The fit of a pattern is one fixed sequence of Newton runs with second
# derivatives in closed form: the Gaussian fit, then (ESN) a run with tau
# held at esn_tau0 from one formula start for c, then one run in all numbers.
# A later call starts the last run at the fit of the call before (a warm
# start). All patterns are worked together.
#
# The derivatives of the bound in the model matrices at the fitted q are the
# derivatives of the fitted value (the envelope theorem), so the gradient of
# the log-likelihood needs no derivative of q.

## ----- The rule over a normal score ------------------------------------------

# The nodes and weights of the table, and for n = 1, ..., 16 the weighted
# Hermite polynomial w He_n(x) / sqrt(n!) at the nodes (the Mehler series is
# cut at 16 terms). he1 has the coefficients of zs = x, and wx, wx2 and wsk
# are the weights times x, x^2 and x^2 - 1.
copula_rule <- function(tab) {
  x <- tab$x
  w <- tab$w
  n_h <- 16L
  he <- matrix(0, length(x), n_h + 1L)
  he[, 1L] <- 1
  he[, 2L] <- x
  for (n in 2:n_h) {
    he[, n + 1L] <- x * he[, n] - (n - 1) * he[, n - 1L]
  }
  herm <- sweep(he, 2L, sqrt(factorial(0:n_h)), "/")[, -1L] * w
  list(
    x = x,
    w = w,
    herm = herm,
    he1 = drop(x %*% herm),
    wx = w * x,
    wx2 = w * x^2,
    wsk = w * (x^2 - 1)
  )
}

## ----- The entropy coefficients ----------------------------------------------

# The entropy term of one factor is F(rho, tau) - sum_n w_n log pnorm(pp + qq
# zs_n), with alpha = sinh(rho) / s_T(tau), delta = alpha / sqrt(1 + alpha^2),
# vz = 1 + delta^2 zeta2(tau) and
#   F  = -delta^2 tau zeta1 / 2 + log pnorm(tau) - log(vz) / 2
#   pp = tau sqrt(1 + alpha^2) + alpha delta zeta1
#   qq = alpha sqrt(vz).
# copula_fpq() gives the three for vectors rho and tau: a list f, pp, qq of
# matrices with one row for each entry and the columns val, d_rho, d_tau,
# d_rho_rho, d_rho_tau, d_tau_tau. The derivatives are those in (alpha, tau)
# with the chain rule through alpha(rho, tau). zeta_r is the r-th derivative
# of log pnorm.
copula_fpq <- function(rho, tau) {
  zt <- esn_zetas(tau)
  z1 <- zt$z1
  z2 <- zt$z2
  z3 <- zt$z3
  z4 <- zt$z4
  # alpha and its derivatives. s2 is s_T(tau)^2, with the derivatives z3, z4.
  s2 <- 1 + z2
  a <- sinh(rho) / sqrt(s2)
  a_r <- cosh(rho) / sqrt(s2)
  a_t <- -a * z3 / (2 * s2)
  a_rt <- -a_r * z3 / (2 * s2)
  a_tt <- a * (3 * z3^2 - 2 * z4 * s2) / (4 * s2^2)
  chain <- function(g, g_a, g_t, g_aa, g_at, g_tt) {
    cbind(
      g,
      g_a * a_r,
      g_a * a_t + g_t,
      g_aa * a_r^2 + g_a * a,
      g_aa * a_r * a_t + g_at * a_r + g_a * a_rt,
      g_aa * a_t^2 + 2 * g_at * a_t + g_a * a_tt + g_tt,
      deparse.level = 0
    )
  }
  # dl is delta^2, and vz = 1 + dl z2
  sa <- sqrt(1 + a^2)
  dl <- a^2 / sa^2
  dl_a <- 2 * a / sa^4
  dl_aa <- (2 - 6 * a^2) / sa^6
  vz <- 1 + dl * z2
  vz_a <- dl_a * z2
  vz_t <- dl * z3
  vz_aa <- dl_aa * z2
  vz_at <- dl_a * z3
  vz_tt <- dl * z4
  tz <- tau * z1
  tz_t <- z1 + tau * z2
  f <- chain(
    -dl * tz / 2 + pnorm(tau, log.p = TRUE) - log(vz) / 2,
    -dl_a * tz / 2 - vz_a / (2 * vz),
    -dl * tz_t / 2 + z1 - vz_t / (2 * vz),
    -dl_aa * tz / 2 - vz_aa / (2 * vz) + vz_a^2 / (2 * vz^2),
    -dl_a * tz_t / 2 - vz_at / (2 * vz) + vz_a * vz_t / (2 * vz^2),
    -dl * (2 * z2 + tau * z3) / 2 + z2 - vz_tt / (2 * vz) + vz_t^2 / (2 * vz^2)
  )
  # e is alpha delta = alpha^2 / sqrt(1 + alpha^2)
  e <- a^2 / sa
  e_a <- (2 * a + a^3) / sa^3
  e_aa <- (2 - a^2) / sa^5
  pp <- chain(
    tau * sa + e * z1,
    tau * a / sa + e_a * z1,
    sa + e * z2,
    tau / sa^3 + e_aa * z1,
    a / sa + e_a * z2,
    e * z3
  )
  # v is sqrt(vz)
  v <- sqrt(vz)
  v_a <- vz_a / (2 * v)
  v_t <- vz_t / (2 * v)
  v_aa <- vz_aa / (2 * v) - vz_a^2 / (4 * v^3)
  v_at <- vz_at / (2 * v) - vz_a * vz_t / (4 * v^3)
  v_tt <- vz_tt / (2 * v) - vz_t^2 / (4 * v^3)
  qq <- chain(
    a * v,
    v + a * v_a,
    a * v_t,
    2 * v_a + a * v_aa,
    v_t + a * v_at,
    a * v_tt
  )
  list(f = f, pp = pp, qq = qq)
}

## ----- The bound of every pattern --------------------------------------------

# The bound at the rows of `xm`, one row for each pattern (rows of `s`), with
# its gradient and its matrix of second derivatives in the coordinates of the
# search. With shape = FALSE the family is the Gaussian and a row is c(m,
# log_sd, zc). `fac` lists the items of each factor. With `wts` the output
# also has the weighted sums over the patterns of the derivatives in the
# model matrices: dA, db and G (see R/binary-inner.R). In the Gaussian case
# `skew1` is, for each factor, six times the gradient in the skewness over the
# largest skewness, which gives the first c of a skewed fit.
#
# Second derivatives are written on and above the diagonal of each matrix and
# mirrored at the end. Until then the entries of zc and of c hold the
# derivatives in the correlations and in rho.
copula_eval <- function(
  xm,
  s,
  par,
  fac,
  rule,
  tab,
  shape = TRUE,
  hess = TRUE,
  wts = NULL
) {
  n_p <- nrow(xm)
  q <- length(fac)
  i_q <- seq_len(q)
  n_cor <- q * (q - 1L) / 2L
  n_g <- 2L * q + n_cor
  d <- n_g + if (shape) 2L * q else 0L
  a <- par$A
  b <- par$b
  q_mat <- par$Q
  wq <- rule$w
  n_x <- length(wq)
  m <- xm[, i_q, drop = FALSE]
  lsd <- xm[, q + i_q, drop = FALSE]
  sd <- exp(lsd)
  model <- !is.null(wts)
  val <- numeric(n_p)
  grad <- matrix(0, n_p, d)
  hs <- if (hess) array(0, c(n_p, d, d))
  g_rho <- d1c <- d2c <- skew1 <- matrix(0, n_p, q)
  herm_co <- vector("list", q)
  if (model) {
    d_a <- matrix(0, nrow(a), q)
    d_b <- numeric(nrow(a))
  }

  ## ----- Items, and the entropy of the shapes --------------------------------
  for (k in i_q) {
    i_m <- k
    i_s <- q + k
    i_c <- n_g + k
    i_t <- n_g + q + k
    sdk <- sd[, k]
    if (shape) {
      cc <- xm[, i_c]
      th <- sign(cc) * abs(cc)^(1 / 3)
      flat <- th == 0
      # d rho / d c and its derivative. Both are infinite at c = 0, where the
      # factor is held, and its derivatives in c are given as zero.
      d1c[, k] <- ifelse(flat, 0, 1 / (3 * th^2 * (1 - th^2)))
      d2c[, k] <- ifelse(
        flat,
        0,
        2 * (2 * th^2 - 1) / (9 * th^5 * (1 - th^2)^2)
      )
      rho <- atanh(th)
      zl <- esn_tab_read(tab, rho, xm[, i_t], if (hess) 2L else 1L)
      z <- zl$z
      fp <- copula_fpq(rho, xm[, i_t])
      qq <- fp$qq[, 1L]
      wk <- fp$pp[, 1L] + qq * z
      lpw <- pnorm(wk, log.p = TRUE)
      lam <- exp(dnorm(wk, log = TRUE) - lpw)
      val <- val + fp$f[, 1L] - drop(lpw %*% wq)
      s_1 <- drop(lam %*% wq)
      s_z <- drop((lam * z) %*% wq)
      s_r <- drop((lam * zl$z_r) %*% wq)
      s_t <- drop((lam * zl$z_t) %*% wq)
      g_rho[, k] <- fp$f[, 2L] -
        s_1 * fp$pp[, 2L] -
        s_z * fp$qq[, 2L] -
        qq * s_r
      grad[, i_t] <- fp$f[, 3L] -
        s_1 * fp$pp[, 3L] -
        s_z * fp$qq[, 3L] -
        qq * s_t
      if (hess) {
        # The derivatives of wk in rho and in tau
        w_r <- fp$pp[, 2L] + fp$qq[, 2L] * z + qq * zl$z_r
        w_t <- fp$pp[, 3L] + fp$qq[, 3L] * z + qq * zl$z_t
        kap <- lam * (wk + lam)
        kr <- kap * w_r
        hs[, i_c, i_c] <- drop((kr * w_r) %*% wq) -
          2 * fp$qq[, 2L] * s_r +
          fp$f[, 4L] -
          s_1 * fp$pp[, 4L] -
          s_z * fp$qq[, 4L] -
          qq * drop((lam * zl$z_rr) %*% wq)
        hs[, i_c, i_t] <- drop((kr * w_t) %*% wq) -
          fp$qq[, 2L] * s_t -
          fp$qq[, 3L] * s_r +
          fp$f[, 5L] -
          s_1 * fp$pp[, 5L] -
          s_z * fp$qq[, 5L] -
          qq * drop((lam * zl$z_rt) %*% wq)
        hs[, i_t, i_t] <- drop((kap * w_t * w_t) %*% wq) -
          2 * fp$qq[, 3L] * s_t +
          fp$f[, 6L] -
          s_1 * fp$pp[, 6L] -
          s_z * fp$qq[, 6L] -
          qq * drop((lam * zl$z_tt) %*% wq)
      }
    } else {
      z <- matrix(rule$x, n_p, n_x, byrow = TRUE)
    }
    eta <- xm[, i_m] + sdk * z
    f1 <- f2 <- matrix(0, n_p, n_x)
    for (j in fac[[k]]) {
      sa <- s[, j] * a[j, k]
      arg <- sa * eta + s[, j] * b[j]
      lp <- binary_item_lp(arg, par$link)
      if (par$link == "probit") {
        dd <- exp(-0.5 * arg * arg - 0.918938533204672742 - lp)
        curv <- if (hess) dd * (arg + dd)
      } else {
        dd <- stats::plogis(-arg)
        curv <- if (hess) dd * (1 - dd)
      }
      val <- val + drop(lp %*% wq)
      f1 <- f1 + sa * dd
      if (hess) {
        f2 <- f2 - a[j, k]^2 * curv
      }
      if (model) {
        e1 <- drop(dd %*% wq)
        e2 <- if (shape) drop((dd * z) %*% wq) else drop(dd %*% rule$wx)
        d_b[j] <- sum(wts * s[, j] * e1)
        d_a[j, k] <- sum(wts * s[, j] * (e1 * xm[, i_m] + e2 * sdk))
      }
    }
    # Sums over the nodes of w f1 and w f2 times zs and its derivatives. For
    # the Gaussian zs = x, and the sums are products with fixed vectors.
    if (shape) {
      g_z <- drop((f1 * z) %*% wq)
      g_r <- drop((f1 * zl$z_r) %*% wq)
      g_t <- drop((f1 * zl$z_t) %*% wq)
      g_rho[, k] <- g_rho[, k] + sdk * g_r
      grad[, i_t] <- grad[, i_t] + sdk * g_t
    } else {
      g_z <- drop(f1 %*% rule$wx)
      skew1[, k] <- sdk * drop(f1 %*% rule$wsk)
    }
    grad[, i_m] <- drop(f1 %*% wq)
    grad[, i_s] <- sdk * g_z
    if (hess && !shape) {
      hs[, i_m, i_m] <- drop(f2 %*% wq)
      hs[, i_m, i_s] <- sdk * drop(f2 %*% rule$wx)
      hs[, i_s, i_s] <- sdk^2 * drop(f2 %*% rule$wx2) + sdk * g_z
    }
    if (hess && shape) {
      f2z <- f2 * z
      f2r <- f2 * zl$z_r
      f2t <- f2 * zl$z_t
      hs[, i_m, i_m] <- drop(f2 %*% wq)
      hs[, i_m, i_s] <- sdk * drop(f2z %*% wq)
      hs[, i_s, i_s] <- sdk^2 * drop((f2z * z) %*% wq) + sdk * g_z
      hs[, i_m, i_c] <- sdk * drop(f2r %*% wq)
      hs[, i_m, i_t] <- sdk * drop(f2t %*% wq)
      hs[, i_s, i_c] <- sdk^2 * drop((f2z * zl$z_r) %*% wq) + sdk * g_r
      hs[, i_s, i_t] <- sdk^2 * drop((f2z * zl$z_t) %*% wq) + sdk * g_t
      hs[, i_c, i_c] <- hs[, i_c, i_c] +
        sdk^2 * drop((f2r * zl$z_r) %*% wq) +
        sdk * drop((f1 * zl$z_rr) %*% wq)
      hs[, i_c, i_t] <- hs[, i_c, i_t] +
        sdk^2 * drop((f2r * zl$z_t) %*% wq) +
        sdk * drop((f1 * zl$z_rt) %*% wq)
      hs[, i_t, i_t] <- hs[, i_t, i_t] +
        sdk^2 * drop((f2t * zl$z_t) %*% wq) +
        sdk * drop((f1 * zl$z_tt) %*% wq)
    }
    if (q > 1L) {
      # Hermite coefficients of zs and of its derivatives
      herm_co[[k]] <- if (shape) {
        lapply(zl, function(zz) zz %*% rule$herm)
      } else {
        list(matrix(rule$he1, n_p, length(rule$he1), byrow = TRUE))
      }
    }
  }

  ## ----- The prior term, and the rest of the entropy -------------------------
  pm <- m %*% q_mat
  val <- val - rowSums(m * pm) / 2 - par$ldet / 2 + q / 2 + rowSums(lsd)
  grad[, i_q] <- grad[, i_q] - pm
  for (k in i_q) {
    pkk <- q_mat[k, k] * sd[, k]^2
    val <- val - pkk / 2
    grad[, q + k] <- grad[, q + k] - pkk + 1
    if (hess) {
      hs[, q + k, q + k] <- hs[, q + k, q + k] - 2 * pkk
      for (l in seq_len(k)) {
        hs[, l, k] <- hs[, l, k] - q_mat[k, l]
      }
    }
  }
  cz_all <- matrix(0, n_p, n_cor)
  if (q > 1L) {
    r <- tanh(xm[, 2L * q + seq_len(n_cor), drop = FALSE])
    g_r <- matrix(0, n_p, n_cor)
    n_h <- seq_along(rule$he1)
    for (k in i_q[-1L]) {
      for (l in seq_len(k - 1L)) {
        pr <- (k - 1L) * (k - 2L) / 2L + l
        i_z <- 2L * q + pr
        sk <- q + k
        sl <- q + l
        rr <- r[, pr]
        rn <- outer(rr, n_h, "^")
        rn1 <- outer(rr, n_h - 1, "^") * rep(n_h, each = n_p)
        ckl <- q_mat[k, l] * sd[, k] * sd[, l]
        hk <- herm_co[[k]]
        hl <- herm_co[[l]]
        with_l <- rn * hl[[1L]]
        with_k <- rn * hk[[1L]]
        cz <- rowSums(hk[[1L]] * with_l)
        cz_all[, pr] <- cz
        m1 <- rowSums(rn1 * hk[[1L]] * hl[[1L]])
        val <- val - ckl * cz
        grad[, sk] <- grad[, sk] - ckl * cz
        grad[, sl] <- grad[, sl] - ckl * cz
        g_r[, pr] <- -ckl * m1
        if (shape) {
          ck <- n_g + k
          tk <- n_g + q + k
          cl <- n_g + l
          tl <- n_g + q + l
          mk_r <- rowSums(hk[[2L]] * with_l)
          mk_t <- rowSums(hk[[3L]] * with_l)
          ml_r <- rowSums(with_k * hl[[2L]])
          ml_t <- rowSums(with_k * hl[[3L]])
          g_rho[, k] <- g_rho[, k] - ckl * mk_r
          grad[, tk] <- grad[, tk] - ckl * mk_t
          g_rho[, l] <- g_rho[, l] - ckl * ml_r
          grad[, tl] <- grad[, tl] - ckl * ml_t
        }
        if (hess) {
          rn2 <- outer(rr, pmax(n_h - 2, 0), "^") *
            rep(n_h * (n_h - 1), each = n_p)
          hs[, sk, sk] <- hs[, sk, sk] - ckl * cz
          hs[, sl, sl] <- hs[, sl, sl] - ckl * cz
          hs[, sl, sk] <- hs[, sl, sk] - ckl * cz
          hs[, sk, i_z] <- hs[, sk, i_z] - ckl * m1
          hs[, sl, i_z] <- hs[, sl, i_z] - ckl * m1
          hs[, i_z, i_z] <- hs[, i_z, i_z] -
            ckl * rowSums(rn2 * hk[[1L]] * hl[[1L]])
        }
        if (hess && shape) {
          # The shapes of k, with zs of l
          hs[, sk, ck] <- hs[, sk, ck] - ckl * mk_r
          hs[, sk, tk] <- hs[, sk, tk] - ckl * mk_t
          hs[, ck, ck] <- hs[, ck, ck] - ckl * rowSums(hk[[4L]] * with_l)
          hs[, ck, tk] <- hs[, ck, tk] - ckl * rowSums(hk[[5L]] * with_l)
          hs[, tk, tk] <- hs[, tk, tk] - ckl * rowSums(hk[[6L]] * with_l)
          # The shapes of l, with zs of k
          hs[, sl, cl] <- hs[, sl, cl] - ckl * ml_r
          hs[, sl, tl] <- hs[, sl, tl] - ckl * ml_t
          hs[, cl, cl] <- hs[, cl, cl] - ckl * rowSums(with_k * hl[[4L]])
          hs[, cl, tl] <- hs[, cl, tl] - ckl * rowSums(with_k * hl[[5L]])
          hs[, tl, tl] <- hs[, tl, tl] - ckl * rowSums(with_k * hl[[6L]])
          # One number of k and one of l. In the order of the coordinates sl <
          # sk < cl < ck < tl < tk.
          hs[, sk, cl] <- hs[, sk, cl] - ckl * ml_r
          hs[, sk, tl] <- hs[, sk, tl] - ckl * ml_t
          hs[, sl, ck] <- hs[, sl, ck] - ckl * mk_r
          hs[, sl, tk] <- hs[, sl, tk] - ckl * mk_t
          hs[, cl, ck] <- hs[, cl, ck] -
            ckl * rowSums(rn * hk[[2L]] * hl[[2L]])
          hs[, ck, tl] <- hs[, ck, tl] -
            ckl * rowSums(rn * hk[[2L]] * hl[[3L]])
          hs[, cl, tk] <- hs[, cl, tk] -
            ckl * rowSums(rn * hk[[3L]] * hl[[2L]])
          hs[, tl, tk] <- hs[, tl, tk] -
            ckl * rowSums(rn * hk[[3L]] * hl[[3L]])
          # One shape and the correlation
          hs[, i_z, ck] <- hs[, i_z, ck] -
            ckl * rowSums(rn1 * hk[[2L]] * hl[[1L]])
          hs[, i_z, tk] <- hs[, i_z, tk] -
            ckl * rowSums(rn1 * hk[[3L]] * hl[[1L]])
          hs[, i_z, cl] <- hs[, i_z, cl] -
            ckl * rowSums(rn1 * hk[[1L]] * hl[[2L]])
          hs[, i_z, tl] <- hs[, i_z, tl] -
            ckl * rowSums(rn1 * hk[[1L]] * hl[[3L]])
        }
      }
    }
    # log|R| / 2 and its derivatives in the correlations: the first is the
    # entry of R^-1, and the second in the pairs (a, b) and (c, e) is
    # -(R^-1_ac R^-1_be + R^-1_ae R^-1_bc). A matrix R that is not positive
    # definite gives a value that is not finite.
    r_arr <- array(0, c(n_p, q, q))
    row_of <- rep(i_q[-1L], seq_len(q - 1L))
    col_of <- sequence(seq_len(q - 1L))
    for (k in i_q) {
      r_arr[, k, k] <- 1
    }
    for (pr in seq_len(n_cor)) {
      r_arr[, row_of[pr], col_of[pr]] <- r[, pr]
      r_arr[, col_of[pr], row_of[pr]] <- r[, pr]
    }
    lc <- suppressWarnings(bchol(r_arr))
    for (k in i_q) {
      val <- val + log(lc[, k, k])
    }
    r_inv <- bsym_inv(btri_inv(lc))
    for (p1 in seq_len(n_cor)) {
      a1 <- row_of[p1]
      b1 <- col_of[p1]
      g_r[, p1] <- g_r[, p1] + r_inv[, a1, b1]
      if (hess) {
        for (p2 in p1:n_cor) {
          a2 <- row_of[p2]
          b2 <- col_of[p2]
          hs[, 2L * q + p1, 2L * q + p2] <- hs[, 2L * q + p1, 2L * q + p2] -
            r_inv[, a1, a2] * r_inv[, b1, b2] -
            r_inv[, a1, b2] * r_inv[, b1, a2]
        }
      }
    }
  }

  ## ----- To the coordinates of the search ------------------------------------
  if (hess) {
    for (i in seq_len(d - 1L)) {
      for (j in (i + 1L):d) {
        hs[, j, i] <- hs[, i, j]
      }
    }
  }
  for (pr in seq_len(n_cor)) {
    i_z <- 2L * q + pr
    dr <- 1 - r[, pr]^2
    grad[, i_z] <- g_r[, pr] * dr
    if (hess) {
      hs[, i_z, ] <- hs[, i_z, ] * dr
      hs[,, i_z] <- hs[,, i_z] * dr
      hs[, i_z, i_z] <- hs[, i_z, i_z] - 2 * r[, pr] * dr * g_r[, pr]
    }
  }
  if (shape) {
    for (k in i_q) {
      i_c <- n_g + k
      grad[, i_c] <- g_rho[, k] * d1c[, k]
      if (hess) {
        hs[, i_c, ] <- hs[, i_c, ] * d1c[, k]
        hs[,, i_c] <- hs[,, i_c] * d1c[, k]
        hs[, i_c, i_c] <- hs[, i_c, i_c] + g_rho[, k] * d2c[, k]
      }
    }
  }
  out <- list(val = val, grad = grad, hess = hs, skew1 = skew1)
  if (model) {
    # E(eta eta') summed over the patterns
    m2 <- crossprod(wts * m, m)
    for (k in i_q) {
      m2[k, k] <- m2[k, k] + sum(wts * sd[, k]^2)
      for (l in seq_len(k - 1L)) {
        pr <- (k - 1L) * (k - 2L) / 2L + l
        add <- sum(wts * sd[, k] * sd[, l] * cz_all[, pr])
        m2[k, l] <- m2[k, l] + add
        m2[l, k] <- m2[l, k] + add
      }
    }
    out$dA <- d_a
    out$db <- d_b
    out$G <- (q_mat %*% m2 %*% q_mat - sum(wts) * q_mat) / 2
  }
  out
}

## ----- Newton runs of every pattern ------------------------------------------

# The solutions of the systems with the lower Cholesky factors l[i, , ] and
# the right-hand sides g[i, ]
bchol_solve <- function(l, g) {
  d <- ncol(g)
  for (j in seq_len(d)) {
    for (k in seq_len(j - 1L)) {
      g[, j] <- g[, j] - l[, j, k] * g[, k]
    }
    g[, j] <- g[, j] / l[, j, j]
  }
  for (j in rev(seq_len(d))) {
    for (k in seq_len(d)[-seq_len(j)]) {
      g[, j] <- g[, j] - l[, k, j] * g[, k]
    }
    g[, j] <- g[, j] / l[, j, j]
  }
  g
}

# The Newton step of each row: minus the inverse of the matrix of second
# derivatives times the gradient, over the entries in `free`, with each
# eigenvalue of the matrix replaced by minus its absolute value, so that the
# step goes uphill. Where the matrix is negative definite this is one
# Cholesky solve, done for all rows at once. The other rows get an
# eigendecomposition each.
copula_direction <- function(hess, grad, free) {
  d <- ncol(grad)
  neg <- -hess
  for (j in seq_len(d)) {
    held <- !free[, j]
    if (any(held)) {
      neg[held, j, ] <- 0
      neg[held, , j] <- 0
      neg[held, j, j] <- 1
    }
  }
  g <- grad * free
  l <- suppressWarnings(bchol(neg))
  step <- bchol_solve(l, g)
  bad <- which(rowSums(!is.finite(step)) > 0)
  for (i in bad) {
    fr <- free[i, ]
    one <- numeric(d)
    h <- hess[i, fr, fr, drop = TRUE]
    if (any(fr) && all(is.finite(h))) {
      eig <- eigen(matrix(h, sum(fr)), symmetric = TRUE)
      curv <- pmax(abs(eig$values), 1e-12)
      one[fr] <- eig$vectors %*% (crossprod(eig$vectors, grad[i, fr]) / curv)
    }
    step[i, ] <- one
  }
  step
}

row_max_abs <- function(m, mask = NULL) {
  if (ncol(m) == 0L) {
    return(numeric(nrow(m)))
  }
  m <- abs(m)
  if (!is.null(mask)) {
    m[!mask] <- 0
  }
  bad <- rowSums(!is.finite(m)) > 0
  m[!is.finite(m)] <- 0
  out <- m[cbind(seq_len(nrow(m)), max.col(m, ties.method = "first"))]
  out[bad] <- Inf
  out
}

# Maximise fun over a box, for every row of `x` at once. fun(x, rows) gives
# val, grad and hess for the rows `rows`. One fixed rule for each row:
#   - the entries on the box with a gradient that points out are held, and so
#     are those with a box of zero width
#   - the step is the Newton step of copula_direction(), scaled so that no
#     entry moves by more than the radius of the row, and an entry that would
#     leave the box stops on the box
#   - a step is taken if the value rises, or if it stays within val_tol and
#     the largest free gradient falls. If not, the radius becomes half the
#     largest move of the failed step. After a step that the radius cut, the
#     radius doubles, up to radius_max.
# A row stops when its largest free gradient is below `tol` (conv 0), when no
# step can be taken (conv 1), or after max_iter evaluations (conv 2). A row
# whose largest free gradient is below `tol_last` takes one more step and
# stops with no evaluation there (conv 0), if that step is shorter than 1e-4
# in every entry: Newton steps square the error, so the caller, who evaluates
# the bound at the end in any case, finds a small gradient there. That
# gradient is not checked here: copula_fit() checks it against 1e-8.
# The limit on the step keeps out the rows where the bound is almost flat in
# one direction, whose step is long at a small gradient.
copula_newton <- function(
  fun,
  x,
  lower,
  upper,
  tol = 1e-10,
  tol_last = 0,
  max_iter = 100L,
  radius = 1,
  radius_max = 4,
  val_tol = 1e-12,
  step_min = 1e-14
) {
  n_p <- nrow(x)
  x <- pmin(pmax(x, lower), upper)
  at <- fun(x, seq_len(n_p))
  val <- at$val
  grad <- at$grad
  hess <- at$hess
  rad <- rep(radius, n_p)
  n_eval <- rep(1L, n_p)
  conv <- rep(2L, n_p)
  live <- is.finite(val)
  conv[!live] <- 1L
  free_of <- function(x, g, lo, up) {
    lo < up & !((x <= lo & g < 0) | (x >= up & g > 0))
  }
  repeat {
    rows <- which(live)
    if (length(rows) == 0L) {
      break
    }
    free <- free_of(
      x[rows, , drop = FALSE],
      grad[rows, , drop = FALSE],
      lower[rows, , drop = FALSE],
      upper[rows, , drop = FALSE]
    )
    g_now <- row_max_abs(grad[rows, , drop = FALSE], free)
    done <- g_now < tol
    over <- !done & n_eval[rows] >= max_iter
    conv[rows[done]] <- 0L
    live[rows[done | over]] <- FALSE
    go <- !(done | over)
    rows <- rows[go]
    if (length(rows) == 0L) {
      break
    }
    free <- free[go, , drop = FALSE]
    g_now <- g_now[go]
    full <- copula_direction(
      hess[rows, , , drop = FALSE],
      grad[rows, , drop = FALSE],
      free
    )
    big <- row_max_abs(full)
    last <- g_now < tol_last & big < 1e-4
    if (any(last)) {
      rw <- rows[last]
      x[rw, ] <- pmin(
        pmax(
          x[rw, , drop = FALSE] +
            full[last, , drop = FALSE] * pmin(1, rad[rw] / big[last]),
          lower[rw, , drop = FALSE]
        ),
        upper[rw, , drop = FALSE]
      )
      conv[rw] <- 0L
      live[rw] <- FALSE
    }
    pend <- which(!last)
    while (length(pend) > 0L) {
      rw <- rows[pend]
      len <- pmin(1, rad[rw] / big[pend])
      x_new <- pmin(
        pmax(
          x[rw, , drop = FALSE] + full[pend, , drop = FALSE] * len,
          lower[rw, , drop = FALSE]
        ),
        upper[rw, , drop = FALSE]
      )
      move <- row_max_abs(x_new - x[rw, , drop = FALSE])
      stuck <- !(move >= step_min) | n_eval[rw] >= max_iter
      conv[rw[stuck]] <- ifelse(n_eval[rw[stuck]] >= max_iter, 2L, 1L)
      live[rw[stuck]] <- FALSE
      pend <- pend[!stuck]
      if (length(pend) == 0L) {
        break
      }
      rw <- rows[pend]
      x_new <- x_new[!stuck, , drop = FALSE]
      move <- move[!stuck]
      new <- fun(x_new, rw)
      n_eval[rw] <- n_eval[rw] + 1L
      g_new <- row_max_abs(
        new$grad,
        free_of(
          x_new,
          new$grad,
          lower[rw, , drop = FALSE],
          upper[rw, , drop = FALSE]
        )
      )
      ok <- is.finite(new$val) &
        (new$val > val[rw] |
          (new$val >= val[rw] - val_tol & g_new < g_now[pend]))
      ok[is.na(ok)] <- FALSE
      acc <- rw[ok]
      x[acc, ] <- x_new[ok, , drop = FALSE]
      val[acc] <- new$val[ok]
      grad[acc, ] <- new$grad[ok, , drop = FALSE]
      hess[acc, , ] <- new$hess[ok, , , drop = FALSE]
      grow <- ok & big[pend] > rad[rw]
      rad[rw[grow]] <- pmin(2 * rad[rw[grow]], radius_max)
      rad[rw[!ok]] <- move[!ok] / 2
      pend <- pend[!ok]
    }
  }
  list(x = x, val = val, conv = conv, n_eval = n_eval)
}

## ----- The fit of every pattern ----------------------------------------------

# The Gaussian bound of inner_int = "mvc": the mean and the covariance of a
# Gaussian q of each pattern are both fitted (a VB mean and variance
# correction of the Laplace Gaussian). It is the family of copula_fit() with
# every factor held Gaussian, so it is never above the "sn" bound, but each
# evaluation needs no table read. Its bound is concave in the mean and in the
# Cholesky factor of the covariance (the log link terms are concave), so the
# fit of a pattern is unique and does not depend on its start. A start row of
# copula_fit()'s layout is used when it is finite, and zero otherwise. The fit
# is a Newton run on the coarse rule (if there is one), then the check on the
# full rule of copula_fit(): a row whose gradient is above 1e-8 gets a Newton
# run in which every step is checked. The output has the layout of
# copula_fit(), with c and tau of every factor 0.
gauss_fit <- function(
  par,
  s,
  wts,
  fac,
  tab,
  rule,
  start,
  tol,
  tol_last,
  tab_c,
  rule_c
) {
  n_p <- nrow(s)
  q <- length(fac)
  n_g <- 2L * q + q * (q - 1L) / 2L
  has_c <- !is.null(tab_c)
  inf <- matrix(Inf, n_p, n_g)
  w <- matrix(0, n_p, n_g)
  if (!is.null(start)) {
    ok <- rowSums(!is.finite(start[, seq_len(n_g), drop = FALSE])) == 0
    w[ok, ] <- start[ok, seq_len(n_g)]
  }
  eval_on <- function(rows_all, rule, tab) {
    function(x, rows) {
      at <- rows_all[rows]
      copula_eval(x, s[at, , drop = FALSE], par, fac, rule, tab, FALSE)
    }
  }
  full_at <- function(rows, w) {
    at <- copula_eval(
      w,
      s[rows, , drop = FALSE],
      par,
      fac,
      rule,
      tab,
      shape = FALSE,
      hess = FALSE,
      wts = wts[rows]
    )
    at$grad_max <- row_max_abs(at$grad)
    at
  }
  all_rows <- seq_len(n_p)
  n_coarse <- numeric(n_p)
  n_eval <- numeric(n_p)
  if (has_c) {
    run <- copula_newton(
      eval_on(all_rows, rule_c, tab_c),
      w,
      -inf,
      inf,
      1e-7,
      1e-5
    )
    n_coarse <- run$n_eval
  } else {
    run <- copula_newton(
      eval_on(all_rows, rule, tab),
      w,
      -inf,
      inf,
      tol,
      tol_last
    )
    n_eval <- run$n_eval
  }
  w <- run$x
  at <- full_at(all_rows, w)
  redo <- which(!(at$grad_max <= 1e-8))
  if (length(redo) > 0L) {
    old <- full_at(redo, w[redo, , drop = FALSE])
    run <- copula_newton(
      eval_on(redo, rule, tab),
      w[redo, , drop = FALSE],
      -inf[redo, , drop = FALSE],
      inf[redo, , drop = FALSE],
      tol,
      0
    )
    w[redo, ] <- run$x
    n_eval[redo] <- n_eval[redo] + run$n_eval
    new <- full_at(redo, w[redo, , drop = FALSE])
    at$val[redo] <- new$val
    at$grad_max[redo] <- new$grad_max
    at$dA <- at$dA - old$dA + new$dA
    at$db <- at$db - old$db + new$db
    at$G <- at$G - old$G + new$G
  }
  conv <- rep(0L, n_p)
  conv[!(at$grad_max <= 1e-8)] <- 3L
  list(
    w = cbind(w, matrix(0, n_p, 2L * q), deparse.level = 0),
    grad_max = at$grad_max,
    val = at$val,
    dA = at$dA,
    db = at$db,
    G = at$G,
    conv = conv,
    n_eval = mean(n_eval),
    n_coarse = mean(n_coarse),
    n_cold = 0L,
    n_redo = length(redo)
  )
}

# The best q of each pattern, and the bound there with its derivatives in the
# model matrices. `start` has the fits of an earlier call, one row for each
# pattern in the order c(m, log_sd, zc, c, tau), or is NULL. A row of `start`
# goes straight to the last Newton run. A row with no start, or whose warm run
# fails, gets the whole sequence:
#   1. the Gaussian fit, from zero
#   2. the first c of each factor from the gradient in the skewness at the
#      Gaussian fit. A factor whose first skewness predicts a gain at the
#      level of rounding (skewness^2 / 12 <= 1e-15) gets c = 0 and stays
#      Gaussian. For the ESN, a Newton run with tau held at esn_tau0.
#   3. one Newton run in all numbers (for the skew normal tau stays at zero)
# The output has the fits `w`, the value `val` of each pattern, the weighted
# sums dA, db and G, `conv` (0 where the gradient of the fit on the full rule
# is at most 1e-8), `grad_max`, that gradient, and `n_eval` and `n_coarse`,
# the mean numbers of evaluations on the full and on the coarse rule.
copula_fit <- function(
  par,
  s,
  wts,
  fac,
  tab,
  rule,
  family,
  start = NULL,
  tol = 1e-10,
  tol_last = 1e-7,
  tab_c = NULL,
  rule_c = NULL
) {
  n_p <- nrow(s)
  q <- length(fac)
  n_g <- 2L * q + q * (q - 1L) / 2L
  d <- n_g + 2L * q
  i_c <- n_g + seq_len(q)
  i_t <- n_g + q + seq_len(q)
  if (family == "mvc") {
    return(gauss_fit(
      par,
      s,
      wts,
      fac,
      tab,
      rule,
      start,
      tol,
      tol_last,
      tab_c,
      rule_c
    ))
  }
  esn <- family == "esn"
  keep <- seq_len(if (esn) d else n_g + q)
  has_c <- !is.null(tab_c)
  # The first stages only give the start of the last one, so they run on the
  # coarse rule, when there is one, and to a tolerance of 1e-6
  tol_c <- if (has_c) 1e-6 else tol
  eval_rows <- function(rows_all, tau_held = NULL, coarse = FALSE) {
    rule <- if (coarse) rule_c else rule
    tab <- if (coarse) tab_c else tab
    function(x, rows) {
      at <- rows_all[rows]
      xx <- if (is.null(tau_held)) {
        x
      } else {
        cbind(x, matrix(tau_held, length(rows), q), deparse.level = 0)
      }
      res <- copula_eval(xx, s[at, , drop = FALSE], par, fac, rule, tab)
      if (!is.null(tau_held)) {
        i <- seq_len(n_g + q)
        res$grad <- res$grad[, i, drop = FALSE]
        res$hess <- res$hess[, i, i, drop = FALSE]
      }
      res
    }
  }
  cold_fit <- function(rows) {
    n_c <- length(rows)
    sr <- s[rows, , drop = FALSE]
    inf <- matrix(Inf, n_c, n_g)
    rule <- if (has_c) rule_c else rule
    tab <- if (has_c) tab_c else tab
    gfit <- copula_newton(
      function(x, r) {
        copula_eval(x, sr[r, , drop = FALSE], par, fac, rule, tab, FALSE)
      },
      matrix(0, n_c, n_g),
      -inf,
      inf,
      tol_c
    )
    tau_h <- if (esn) esn_tau0 else 0
    gmax <- esn_skew_max(tau_h)
    at <- copula_eval(gfit$x, sr, par, fac, rule, tab, FALSE, hess = FALSE)
    c1 <- pmin(pmax(at$skew1 / gmax, -esn_c_max), esn_c_max)
    c1[(c1 * gmax)^2 / 12 <= 1e-15] <- 0
    w <- cbind(gfit$x, c1, matrix(tau_h, n_c, q), deparse.level = 0)
    if (esn && any(c1 != 0)) {
      top <- cbind(inf, esn_c_max * (c1 != 0))
      run <- copula_newton(
        eval_rows(rows, tau_h, has_c),
        w[, seq_len(n_g + q), drop = FALSE],
        -top,
        top,
        tol_c
      )
      w[, seq_len(n_g + q)] <- run$x
    }
    w
  }
  # The last stage on one rule: a Newton run in all numbers over the box. A
  # factor with c = 0 is held Gaussian, with its tau.
  joint_fit <- function(rows, w, coarse, checked = FALSE) {
    flat <- w[, i_c, drop = FALSE] == 0
    lower <- cbind(
      matrix(-Inf, length(rows), n_g),
      -esn_c_max * !flat,
      ifelse(flat, w[, i_t, drop = FALSE], -esn_tau_max)
    )
    upper <- cbind(
      matrix(Inf, length(rows), n_g),
      esn_c_max * !flat,
      ifelse(flat, w[, i_t, drop = FALSE], esn_tau_max)
    )
    run <- copula_newton(
      eval_rows(rows, if (esn) NULL else 0, coarse),
      w[, keep, drop = FALSE],
      lower[, keep, drop = FALSE],
      upper[, keep, drop = FALSE],
      if (coarse) 1e-7 else tol,
      if (checked) {
        0
      } else if (coarse) {
        1e-5
      } else {
        tol_last
      }
    )
    w[, keep] <- run$x
    list(w = w, conv = run$conv, n_eval = run$n_eval)
  }
  # The bound on the full rule at the fits `w` of the rows, with its gradient
  # and, weighted, its derivatives in the model matrices. grad_max is the
  # largest gradient of each row over the numbers inside their box.
  lim <- c(rep(Inf, n_g), rep(esn_c_max, q), rep(esn_tau_max, q))
  full_at <- function(rows, w) {
    at <- copula_eval(
      w,
      s[rows, , drop = FALSE],
      par,
      fac,
      rule,
      tab,
      hess = FALSE,
      wts = wts[rows]
    )
    # The numbers that could still move: not those of a factor held
    # Gaussian, not tau of the skew normal, and not a shape on its box with a
    # gradient that points out of it (the rule of copula_newton())
    held <- w[, c(seq_len(n_g), i_c, i_c), drop = FALSE] == 0
    held[, seq_len(n_g)] <- FALSE
    if (!esn) {
      held[, i_t] <- TRUE
    }
    top <- rep(lim, each = length(rows))
    free <- !held &
      !((w <= -top & at$grad < 0) | (w >= top & at$grad > 0))
    at$grad_max <- row_max_abs(at$grad, free)
    at
  }
  w <- matrix(NA_real_, n_p, d)
  conv <- rep(NA_integer_, n_p)
  n_eval <- n_coarse <- numeric(n_p)
  warm <- integer(0)
  if (!is.null(start)) {
    # A warm row has a full fit with no factor held Gaussian
    warm <- which(
      rowSums(!is.finite(start)) == 0 &
        rowSums(start[, i_c, drop = FALSE] == 0) == 0
    )
  }
  if (length(warm) > 0L) {
    run <- joint_fit(warm, start[warm, , drop = FALSE], has_c)
    good <- run$conv == 0L
    w[warm[good], ] <- run$w[good, , drop = FALSE]
    conv[warm[good]] <- 0L
    n_coarse[warm[good]] <- run$n_eval[good]
  }
  cold <- which(is.na(conv))
  if (length(cold) > 0L) {
    run <- joint_fit(cold, cold_fit(cold), has_c)
    w[cold, ] <- run$w
    conv[cold] <- run$conv
    n_coarse[cold] <- run$n_eval
  }
  if (!has_c) {
    n_eval <- n_coarse
    n_coarse <- numeric(n_p)
  }
  # One evaluation on the full rule. With a coarse rule the fits are those of
  # the coarse rule. The two rules have maxima that are close, so most rows
  # have a small gradient here and are done. A row with a gradient above 1e-8
  # gets a Newton run on the full rule in which every step is checked, and its
  # part of the sums is replaced. A row is reported as converged (conv 0) only
  # if its gradient on the full rule is then at most 1e-8: the Newton runs
  # before this point can end on a step that was not checked.
  at <- full_at(seq_len(n_p), w)
  redo <- which(!(at$grad_max <= 1e-8))
  if (length(redo) > 0L) {
    old <- full_at(redo, w[redo, , drop = FALSE])
    run <- joint_fit(redo, w[redo, , drop = FALSE], FALSE, checked = TRUE)
    w[redo, ] <- run$w
    n_eval[redo] <- n_eval[redo] + run$n_eval
    new <- full_at(redo, w[redo, , drop = FALSE])
    at$val[redo] <- new$val
    at$grad_max[redo] <- new$grad_max
    at$dA <- at$dA - old$dA + new$dA
    at$db <- at$db - old$db + new$db
    at$G <- at$G - old$G + new$G
  }
  conv[!(at$grad_max <= 1e-8)] <- 3L
  list(
    w = w,
    grad_max = at$grad_max,
    val = at$val,
    dA = at$dA,
    db = at$db,
    G = at$G,
    conv = conv,
    n_eval = mean(n_eval),
    n_coarse = mean(n_coarse),
    n_cold = length(cold),
    n_redo = length(redo)
  )
}

# The inner integral of binary_alt_eval() for inner = "mvc", "sn" and "esn".
# The table, the rule and the items of each factor are made at the first call.
#
# Warm starts. Until binary_freeze() is called, a call starts each pattern at
# its fit of the call before, which suits the search for the mode. After it,
# every call starts at the fits of the frozen point (the posterior mode). The
# bound of a pattern can have two maxima that are almost equal, when the
# posterior of a factor is almost symmetric. Which one a fit reaches depends
# on its start, and the two give values within about 1e-6 but different
# gradients. With the start fixed, the log-likelihood is one function of the
# parameters, whatever the order of the calls. With the start at the call
# before, second differences of the gradient (the third-derivative term of
# the marginal scans) were wrong on a model with 8 items.
binary_copula <- function(par, bin) {
  if (is.null(bin$tab)) {
    t0 <- proc.time()[["elapsed"]]
    bin$tab <- esn_tab_get(bin$nodes, bin$cores)
    bin$secs_table <- proc.time()[["elapsed"]] - t0
    bin$rule <- copula_rule(bin$tab)
    # A rule on every second node for the first part of each fit, if that
    # leaves 41 nodes or more
    if (bin$nodes >= 81L && bin$nodes %% 2L == 1L) {
      bin$tab_c <- esn_tab_coarse(bin$tab)
      bin$rule_c <- copula_rule(bin$tab_c)
    }
  }
  start <- if (isTRUE(bin$frozen)) {
    copula_predict(bin, par)
  } else {
    bin$fits
  }
  fit_rows <- function(rows) {
    copula_fit(
      par,
      bin$s[rows, , drop = FALSE],
      bin$n_pat[rows],
      bin$fac,
      bin$tab,
      bin$rule,
      bin$inner,
      if (!is.null(start)) start[rows, , drop = FALSE],
      tab_c = bin$tab_c,
      rule_c = bin$rule_c
    )
  }
  n_p <- nrow(bin$s)
  # The patterns go to the cores in blocks, by forking, where the system can
  # fork and this process is not a fork itself
  n_block <- if (
    bin$cores > 1L &&
      .Platform$OS.type != "windows" &&
      !isTRUE(parallel_is_child()) &&
      n_p >= 32L * bin$cores
  ) {
    bin$cores
  } else {
    1L
  }
  if (n_block == 1L) {
    fit <- fit_rows(seq_len(n_p))
  } else {
    blocks <- split(seq_len(n_p), rep_len(seq_len(n_block), n_p))
    parts <- parallel::mclapply(blocks, fit_rows, mc.cores = n_block)
    if (!all(vapply(parts, is.list, logical(1)))) {
      cli_abort("A block of pattern fits failed on its core.") # nocov
    }
    size <- lengths(blocks)
    fit <- list(
      w = matrix(NA_real_, n_p, ncol(parts[[1L]]$w)),
      val = numeric(n_p),
      grad_max = numeric(n_p),
      conv = integer(n_p),
      dA = Reduce(`+`, lapply(parts, `[[`, "dA")),
      db = Reduce(`+`, lapply(parts, `[[`, "db")),
      G = Reduce(`+`, lapply(parts, `[[`, "G")),
      n_eval = sum(size * vapply(parts, `[[`, 0, "n_eval")) / n_p,
      n_coarse = sum(size * vapply(parts, `[[`, 0, "n_coarse")) / n_p,
      n_cold = sum(vapply(parts, `[[`, 0L, "n_cold")),
      n_redo = sum(vapply(parts, `[[`, 0L, "n_redo"))
    )
    for (i in seq_along(blocks)) {
      fit$w[blocks[[i]], ] <- parts[[i]]$w
      fit$val[blocks[[i]]] <- parts[[i]]$val
      fit$grad_max[blocks[[i]]] <- parts[[i]]$grad_max
      fit$conv[blocks[[i]]] <- parts[[i]]$conv
    }
  }
  if (!isTRUE(bin$frozen) && all(is.finite(fit$val))) {
    bin$fits <- fit$w
  }
  bin$n_cold <- (bin$n_cold %||% 0L) + fit$n_cold
  bin$not_conv <- (bin$not_conv %||% 0L) + sum(fit$conv != 0L)
  bin$grad_max <- max(bin$grad_max %||% 0, fit$grad_max)
  bin$n_eval <- (bin$n_eval %||% 0) + fit$n_eval
  bin$n_coarse <- (bin$n_coarse %||% 0) + fit$n_coarse
  bin$n_redo <- (bin$n_redo %||% 0) + (fit$n_redo %||% 0)
  fit
}

# TRUE in a process that parallel forked
parallel_is_child <- function() {
  get0("isChild", envir = asNamespace("parallel"), mode = "function")()
}

## ----- The fits as the parameters move ---------------------------------------

# At the frozen point the fit w of a pattern solves gradient(w, x) = 0, so it
# moves with the parameters x as
#   dw / dx = (-Hessian)^-1 d gradient / dx,
# with the Hessian in w. copula_jacobian() finds d gradient / dx by central
# differences of the gradient at the fits, one pair of evaluations for each
# parameter, with no Newton run, and solves with the Hessian over the numbers
# of each pattern that are inside their box. The result is an array, patterns
# by numbers of a fit by parameters. It is found once, on the coarse rule if
# there is one, because it only moves the start of a fit.
copula_jacobian <- function(x, bin, h = 1e-4) {
  tab <- bin$tab_c %||% bin$tab
  rule <- bin$rule_c %||% bin$rule
  w <- bin$anchor
  n_p <- nrow(w)
  d <- ncol(w)
  q <- bin$q
  i_c <- d - 2L * q + seq_len(q)
  i_t <- d - q + seq_len(q)
  at <- copula_eval(w, bin$s, binary_alt_pars(x, bin), bin$fac, rule, tab)
  free <- matrix(TRUE, n_p, d)
  free[, i_c] <- abs(w[, i_c]) < esn_c_max & w[, i_c] != 0
  free[, i_t] <- if (bin$inner == "esn") {
    abs(w[, i_t]) < esn_tau_max & w[, i_c] != 0
  } else {
    FALSE
  }
  jac <- array(0, c(n_p, d, length(x)))
  for (j in seq_along(x)) {
    grad_at <- function(step) {
      par <- binary_alt_pars(replace(x, j, x[j] + step), bin)
      if (is.null(par)) {
        return(NULL)
      }
      copula_eval(w, bin$s, par, bin$fac, rule, tab, hess = FALSE)$grad
    }
    up <- grad_at(h)
    down <- grad_at(-h)
    if (is.null(up) || is.null(down)) {
      next
    }
    step <- copula_direction(at$hess, (up - down) / (2 * h), free)
    step[!is.finite(step)] <- 0
    jac[,, j] <- step
  }
  jac
}

# The start of each fit at the parameters of `par`: the fit of the frozen
# point plus its first-order change, kept inside the box. A number that the
# frozen fit holds (a Gaussian factor, a shape on its box) does not move.
copula_predict <- function(bin, par) {
  w <- bin$anchor
  if (is.null(bin$anchor_jac)) {
    return(w)
  }
  dx <- bin$x_now - bin$anchor_x
  move <- which(dx != 0)
  for (j in move) {
    w <- w + bin$anchor_jac[,, j] * dx[j]
  }
  d <- ncol(w)
  q <- bin$q
  i_c <- d - 2L * q + seq_len(q)
  i_t <- d - q + seq_len(q)
  w[, i_c] <- pmin(pmax(w[, i_c], -esn_c_max), esn_c_max)
  w[, i_t] <- pmin(pmax(w[, i_t], -esn_tau_max), esn_tau_max)
  # A shape that the frozen fit has away from zero stays away from zero, so
  # that the factor is not taken as held Gaussian
  flip <- w[, i_c] == 0 & bin$anchor[, i_c] != 0
  w[, i_c][flip] <- bin$anchor[, i_c][flip]
  w
}
