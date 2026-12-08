# The coordinates in which the loadings of binary items are fitted, the control
# entry `loading_map`. The default is the angle phi of R/binary-model.R, with
# lambda = sin(phi) ("sphere"). The two others are for comparison:
#   "delta"  the standardised loading lambda itself, which must stay within
#            (-1, 1), and the threshold tau
#   "theta"  the slope a = lambda / sigma and the threshold t = tau / sigma, with
#            sigma = sqrt(1 - lambda^2), the parameters of lavaan's theta
#            parameterisation
# The rest of the package works in the angles (the base coordinates). Here the
# coordinates of the engine are taken to them and back. The log-posterior takes
# the log Jacobian, so that the three have the same posterior, and differ only
# in how well the approximation works.

# The map of a parameter table, or NULL for "sphere": the free indices of the
# loadings, and those of the thresholds of the same items
binary_loading_map <- function(pt, map) {
  if (map == "sphere") {
    return(NULL)
  }
  rows <- which(pt$mat %in% "lambda_std" & pt$free > 0L)
  tau <- match(paste(pt$rhs[rows], "|"), paste(pt$lhs, pt$op))
  list(map = map, lam = pt$free[rows], tau = pt$free[tau])
}

loading_map_name <- function(pt) attr(pt, "loading_map")$map %||% "sphere"

# Coordinates of the engine to base coordinates. NaN for a loading beyond 1.
loading_to_base <- function(theta, lm) {
  if (is.null(lm)) {
    return(theta)
  }
  u <- theta[lm$lam]
  if (lm$map == "delta") {
    u[abs(u) >= 1] <- NaN
    theta[lm$lam] <- asin(u)
  } else {
    theta[lm$lam] <- atan(u)
    k <- which(lm$tau > 0L)
    theta[lm$tau[k]] <- theta[lm$tau[k]] / sqrt(1 + u[k]^2)
  }
  theta
}

# Base coordinates to those of the engine
loading_from_base <- function(theta, lm) {
  if (is.null(lm)) {
    return(theta)
  }
  phi <- theta[lm$lam]
  if (lm$map == "delta") {
    theta[lm$lam] <- sin(phi)
  } else {
    theta[lm$lam] <- tan(phi)
    k <- which(lm$tau > 0L)
    theta[lm$tau[k]] <- theta[lm$tau[k]] / cos(phi[k])
  }
  theta
}

# A gradient in base coordinates (a vector, or a matrix with a row for each
# gradient) to the coordinates `theta` of the engine
loading_pull <- function(grad, theta, lm) {
  if (is.null(lm)) {
    return(grad)
  }
  g <- if (is.matrix(grad)) grad else matrix(grad, 1L)
  by_col <- function(m, v) m * rep(v, each = nrow(m))
  u <- theta[lm$lam]
  g_lam <- g[, lm$lam, drop = FALSE]
  if (lm$map == "delta") {
    g[, lm$lam] <- by_col(g_lam, 1 / sqrt(1 - u^2))
  } else {
    g_lam <- by_col(g_lam, 1 / (1 + u^2))
    k <- which(lm$tau > 0L)
    t_k <- theta[lm$tau[k]]
    g_tau <- g[, lm$tau[k], drop = FALSE]
    g_lam[, k] <- g_lam[, k, drop = FALSE] -
      by_col(g_tau, t_k * u[k] / (1 + u[k]^2)^1.5)
    g[, lm$lam] <- g_lam
    g[, lm$tau[k]] <- by_col(g_tau, 1 / sqrt(1 + u[k]^2))
  }
  if (is.matrix(grad)) g else drop(g)
}

# The log Jacobian of loading_to_base(), and its gradient in theta
loading_ldj <- function(theta, lm) {
  if (is.null(lm)) {
    return(0)
  }
  u <- theta[lm$lam]
  if (lm$map == "delta") {
    if (any(abs(u) >= 1)) -1e40 else -sum(log1p(-u^2)) / 2
  } else {
    -sum((1 + (lm$tau > 0L) / 2) * log1p(u^2))
  }
}

loading_ldj_grad <- function(theta, lm) {
  out <- numeric(length(theta))
  if (!is.null(lm)) {
    u <- theta[lm$lam]
    out[lm$lam] <- if (lm$map == "delta") {
      u / (1 - u^2)
    } else {
      -(2 + (lm$tau > 0L)) * u / (1 + u^2)
    }
  }
  out
}
