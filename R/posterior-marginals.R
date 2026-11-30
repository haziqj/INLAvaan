# All functions here compute summaries and also table of (x, f(x)) values for
# plotting of the jth component parameter's posterior marginal

## ----- Mean and SD on the reported scale -------------------------------------
# Gauss-Legendre quadrature nodes and weights on [-1, 1]
.gauss_legendre <- function(n) {
  i <- seq_len(n - 1)
  b <- i / sqrt(4 * i^2 - 1)
  cm <- diag(0, n)
  cm[cbind(i, i + 1)] <- b
  cm[cbind(i + 1, i)] <- b
  ev <- eigen(cm, symmetric = TRUE)
  ord <- order(ev$values)
  list(nodes = ev$values[ord], weights = 2 * ev$vectors[1, ord]^2)
}

# log(2 * pnorm(t)). For |t| < 1 it is log1p() of the error function, whose
# absolute error shrinks with |t|. A difference of these values that cancels to
# the order t^2 then keeps its accuracy, which pnorm(log.p = TRUE) loses.
log_2pnorm <- function(t) {
  out <- log(2) + pnorm(t, log.p = TRUE)
  small <- which(abs(t) < 1)
  out[small] <- log1p(sign(t[small]) * stats::pchisq(t[small]^2, df = 1))
  out
}

# Nodes z and weights w with E[f(Z)] = sum(w * f(z)) for Z ~ SN(0, 1, alpha): a
# Gauss-Legendre rule in panels on |z| <= 10. pnorm(alpha * z) is close to a
# step at zero when |alpha| is large, and one rule over the whole line converges
# slowly there. The panels follow that layer instead. With a = 8.5 / |alpha|,
# they cover [-a, 0], [0, a] and the rest of the heavy side. The light side
# beyond a is left out, where pnorm(alpha * z) is below 1e-17. A panel is at
# most 2.5 wide and holds 24 nodes, which gives 144 to 216 nodes.
sn_quadrature <- function(alpha, n = 24L, zmax = 10, layer = 8.5, width = 2.5) {
  a <- min(zmax, layer / abs(alpha))
  k_layer <- max(2, ceiling(a / width))
  k_outer <- ceiling((zmax - a) / width)
  breaks <- unique(c(
    seq(-a, a, length.out = 2 * k_layer + 1),
    seq(a, zmax, length.out = k_outer + 1)[-1]
  ))
  gl <- .gauss_legendre(n)
  half <- diff(breaks) / 2
  mid <- breaks[-length(breaks)] + half
  z <- rep(mid, each = n) + rep(half, each = n) * gl$nodes
  w <- rep(half, each = n) * gl$weights * 2 * dnorm(z) * pnorm(abs(alpha) * z)
  list(z = if (alpha < 0) -z else z, w = w)
}

# Mean and SD of x = ginv(theta) for theta ~ SN(xi, omega, alpha). `transform`
# names the map from x to theta. "identity" and "log" (where ginv is exp) have
# closed forms, and any other map is integrated by sn_quadrature().
sn_moments_ginv <- function(
  xi,
  omega,
  alpha,
  transform = "other",
  ginv = identity
) {
  if (!all(is.finite(c(xi, omega, alpha)))) {
    return(list(mean = NA_real_, sd = NA_real_))
  }
  if (transform == "identity") {
    return(sn_moments(xi, omega, alpha))
  }
  if (transform == "log") {
    # The moment generating function of theta gives the moments of exp(theta):
    # E[exp(t * theta)] = 2 * exp(xi * t + omega^2 * t^2 / 2) * pnorm(delta *
    # omega * t). The SD is the mean times sqrt(E[x^2] / E[x]^2 - 1), with the
    # ratio on the log scale, since E[x^2] - E[x]^2 cancels for a small omega.
    # delta is alpha / sqrt(1 + alpha^2), in a form where alpha^2 cannot
    # overflow.
    delta <- sign(alpha) / sqrt(1 + 1 / alpha^2)
    s <- delta * omega
    x_mean <- exp(xi + omega^2 / 2 + log_2pnorm(s))
    log_ratio <- omega^2 + log_2pnorm(2 * s) - 2 * log_2pnorm(s)
    return(list(mean = x_mean, sd = x_mean * sqrt(expm1(max(log_ratio, 0)))))
  }

  # The moments are taken about ginv() at the mean of theta, so that the
  # variance does not cancel for a small omega.
  quad <- sn_quadrature(alpha)
  centre <- ginv(sn_moments(xi, omega, alpha)$mean)
  dev <- ginv(xi + omega * quad$z) - centre
  dev_mean <- sum(quad$w * dev)
  list(
    mean = centre + dev_mean,
    sd = sqrt(max(sum(quad$w * dev^2) - dev_mean^2, 0))
  )
}

## ----- Rows of approx_data ---------------------------------------------------
# One row per skew-normal marginal: the fit (xi, omega, alpha, logC), its
# normalised maximum absolute deviation from the scan (nmad) and the third-order
# correction of the scan (gamma1). Each row is built by name, so a fit that
# returns other fields cannot shift a column, and a field a writer lacks is NA.
approx_data_cols <- c("xi", "omega", "alpha", "logC", "nmad", "gamma1")

approx_data_row <- function(fit) {
  vapply(
    approx_data_cols,
    function(nm) if (nm %in% names(fit)) as.numeric(fit[[nm]]) else NA_real_,
    numeric(1)
  )
}

# Stack named fits into rows. The names of `fits` become the row names.
approx_data_rows <- function(fits) {
  do.call(rbind, lapply(fits, approx_data_row))
}

# The names of the rows of approx_data after the m free parameters that hold a
# skew-normal fitted to posterior draws. A row of NA (draws that do not vary, or
# fewer than two) is not a fit.
sn_fitted_names <- function(approx_data, m) {
  if (NROW(approx_data) <= m) {
    return(character(0))
  }
  extra <- approx_data[-seq_len(m), , drop = FALSE]
  rownames(extra)[is.finite(extra[, "xi"])]
}

# Skew normal approximations
post_marg_skewnorm <- function(
  j = 1,
  g = identity,
  g_prime = function(x) 1,
  ginv = identity,
  ginv_prime = function(x) 1,
  transform = "other",
  theta_star,
  Omega,
  sn_params
) {
  # Skew normal parameters
  xi <- sn_params[j, "xi"]
  omega <- sn_params[j, "omega"]
  alpha <- sn_params[j, "alpha"]

  # Build the density by pdf transform
  tt <- theta_star[j] + seq(-4, 4, length = 100) * sqrt(Omega[j, j])
  fj <- function(par) dsnorm(par, xi, omega, alpha, log = FALSE)
  transform_density <- function(.fj, hinv, hinv_prime) {
    function(y) .fj(hinv(y)) * abs(hinv_prime(y))
  }
  fj_orig <- transform_density(.fj = fj, hinv = g, hinv_prime = g_prime)
  x <- ginv(tt)
  dx <- diff(x)
  fx <- fj_orig(x)
  fmid <- (utils::head(fx, -1) + utils::tail(fx, -1)) / 2
  ymid <- (utils::head(x, -1) + utils::tail(x, -1)) / 2
  C <- sum(fmid * dx)
  fx <- fx / C

  # Compute mean and SD in original space
  mom <- sn_moments_ginv(xi, omega, alpha, transform, ginv)
  Ex <- mom$mean
  SDx <- mom$sd

  # Compute quantiles
  qq <- ginv(qsnorm(
    c(0.025, 0.25, 0.5, 0.75, 0.975),
    xi = xi,
    omega = omega,
    alpha = alpha
  ))

  # Compute mode
  xmax <- density_mode(fj_orig, range(x))

  # Combine results
  res <- c(Ex, SDx, qq, xmax)
  names(res) <- c("Mean", "SD", "2.5%", "25%", "50%", "75%", "97.5%", "Mode")

  list(
    summary = res,
    pdf_data = data.frame(x = x, y = fx)
  )
}

# Marginal Gaussian approximation
post_marg_marggaus <- function(
  j = 1,
  g = identity,
  g_prime = function(x) 1,
  ginv = identity,
  ginv_prime = function(x) 1,
  transform = "other",
  theta_star,
  Omega
) {
  # Posterior mean and SD in theta space
  thetaj_mean <- theta_star[j]
  thetaj_sd <- sqrt(Omega[j, j])

  # Mean and SD in original space, since ginv(thetaj_mean) is the median of x,
  # not its mean, whenever ginv is nonlinear
  mom <- sn_moments_ginv(thetaj_mean, thetaj_sd, 0, transform, ginv)
  x_mean <- mom$mean
  x_sd <- mom$sd

  # Compute quantiles
  qq <- ginv(qnorm(
    c(0.025, 0.25, 0.5, 0.75, 0.975),
    mean = thetaj_mean,
    sd = thetaj_sd
  ))

  # Build PDF data
  tt <- theta_star[j] + seq(-4, 4, length = 100) * sqrt(Omega[j, j])
  fj <- function(par) dnorm(par, mean = thetaj_mean, sd = thetaj_sd)
  transform_density <- function(.fj, hinv, hinv_prime) {
    function(y) .fj(hinv(y)) * abs(hinv_prime(y))
  }
  fj_orig <- transform_density(.fj = fj, hinv = g, hinv_prime = g_prime)
  x <- ginv(tt)
  dx <- diff(x)
  fx <- fj_orig(x)
  fmid <- (utils::head(fx, -1) + utils::tail(fx, -1)) / 2
  C <- sum(fmid * dx)
  fx <- fx / C

  # Compute mode
  xmax <- density_mode(fj_orig, range(x))

  # Combine results
  res <- c(x_mean, x_sd, qq, xmax)
  names(res) <- c("Mean", "SD", "2.5%", "25%", "50%", "75%", "97.5%", "Mode")

  list(
    summary = res,
    pdf_data = data.frame(x = x, y = fx)
  )
}
