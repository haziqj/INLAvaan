# Two-level Gaussian AR(1) and VAR(1) models. lavaan has already made
# pairs (x, y) = (y[t-1], y[t]) within each id, respecting the time grid.
# The level-2 intercept now describes the person's mean m, so the
# transition mean is (1 - phi) m + phi x. An rv() slope and m have a
# joint Gaussian distribution, including the covariance when requested.
latent_ar_plan <- function(fit) {
  data <- fit@Data
  pt <- fit@ParTable
  pt$level <- partable_level_index(pt)
  bad_model <- function() {
    cli_abort(
      c(
        "{.code latent_centring = TRUE} requires a two-level Gaussian AR(1)
         or bivariate VAR(1) with a common innovation covariance.",
        "i" = "Use the lagged outcomes as the only predictors at level 1
               and model their person means at level 2."
      ),
      class = "inlavaan_latent_centring_model"
    )
  }
  lag <- which(pt$op == "~" & pt$lag == 1L)
  y <- unique(pt$lhs[lag])
  if (
    data@nlevels != 2L ||
      data@ngroups != 1L ||
      !length(y) ||
      length(y) > 2L ||
      any(pt$level[lag] != 1L) ||
      fit@Model@estimator != "ML"
  ) {
    bad_model()
  }
  if (!isTRUE(fit@Model@fixed.x)) {
    cli_abort(
      "Latent centring conditions on the lag. Use {.code fixed.x = TRUE}."
    )
  }
  if (isTRUE(fit@Options$std.ov)) {
    cli_abort(
      "Standardise the series before fitting. {.code std.ov = TRUE} can
       put the outcome and its lag on different scales."
    )
  }
  x <- paste0(y, ".lag1")
  ov <- data@ov.names[[1L]]
  if (!setequal(pt$rhs[lag], x) || !setequal(ov, c(y, x))) {
    bad_model()
  }
  if (length(y) == 2L) {
    return(latent_var_plan(data, pt, lag, y, x, bad_model))
  }
  if (length(lag) != 1L) {
    bad_model()
  }
  slope <- pt$rv[lag] %||% ""
  random <- nzchar(slope)

  # In order, the six entries are innovation variance, person mean,
  # variance of the mean, slope mean, variance of the slope and covariance
  # of the mean and slope. A variance or covariance omitted from the
  # shared-slope model is zero. Fixed values come from the parameter table.
  row <- function(level, lhs, op, rhs = "") {
    which(pt$level == level & pt$lhs == lhs & pt$op == op & pt$rhs == rhs)
  }
  rows <- c(row(1, y, "~~", y), row(2, y, "~1"), row(2, y, "~~", y))
  if (length(rows) != 3L) {
    bad_model()
  }
  allowed <- c(rows, lag)
  if (random) {
    rows <- c(rows, row(2, slope, "~1"), row(2, slope, "~~", slope))
    if (length(rows) != 5L) {
      bad_model()
    }
    rows <- c(rows, row(2, y, "~~", slope), row(2, slope, "~~", y))
    allowed <- c(allowed, rows, row(2, slope, "=~", slope))
  } else {
    rows <- c(rows, lag)
  }
  within_mean <- row(1, y, "~1")
  allowed <- c(allowed, within_mean, row(1, x, "~1"), row(1, x, "~~", x))
  if (
    length(rows) > 6L ||
      any(pt$start[within_mean] != 0) ||
      length(setdiff(which(pt$level > 0L), allowed)) ||
      length(setdiff(which(pt$free > 0L), rows))
  ) {
    bad_model()
  }
  active <- match(which(pt$free > 0L), rows)
  par <- numeric(6L)
  par[seq_along(rows)] <- pt$start[rows]
  if (random && pt$free[rows[5]] == 0L && par[5] <= 0) {
    cli_abort(
      "Use a shared slope instead of fixing the random slope variance to zero."
    )
  }

  # Orthogonal decomposition into the mean and n - 1 contrasts. The
  # empirical means below are sufficient statistics, never substituted for m.
  stats <- latent_panel_stats(data, c(x, y))
  n <- stats$n
  z <- stats$z
  id <- stats$id
  means <- stats$means
  ss <- rowsum(cbind(z^2, z[, 1] * z[, 2]), id)
  list(
    par = par,
    active = active,
    free = pt$free[pt$free > 0L],
    gh = if (random) rs_gh_nodes(fit@Options$integration.ngh),
    n = n,
    x = means[, 1],
    y = means[, 2],
    xx = ss[, 1],
    yy = ss[, 2],
    xy = ss[, 3]
  )
}

# The same ordering of the lagged and current variables, whatever order
# lavaan chose for the data columns.
latent_panel_stats <- function(data, vars) {
  xy <- data@X[[1L]][, match(vars, data@ov.names[[1L]]), drop = FALSE]
  id <- data@Lp[[1L]]$cluster.idx[[2L]]
  ncl <- data@Lp[[1L]]$nclusters[[2L]]
  keep <- stats::complete.cases(xy)
  xy <- xy[keep, , drop = FALSE]
  id <- id[keep]
  n <- tabulate(id, nbins = ncl)
  if (any(n == 0L)) {
    cli_abort(
      "Each person needs at least one observed transition for latent centring."
    )
  }
  means <- rowsum(xy, id) / n
  z <- xy - means[id, , drop = FALSE]
  list(n = n, means = means, z = z, id = id)
}

# Conditional log likelihood and its scores, one row per person. Let
# (m, phi) have means (mu, p), variances (a, b) and covariance k, with
# innovation variance v. The contrasts eliminate m. Completing the square
# in their Gaussian likelihood gives a log density lc and a normal law for
# phi with mean p + b*d/h and variance b*v/h. Using this law for quadrature
# keeps the nodes near the mass even for long series. Only the density of
# the mean coordinate, sqrt(n) * ybar, remains to be integrated.
latent_ar_terms <- function(x, plan, score = FALSE) {
  par <- plan$par
  par[plan$active] <- x[plan$free]
  if (isTRUE(plan$bivariate)) {
    return(latent_var_terms(par, plan, score))
  }
  v <- par[1L]
  mu <- par[2L]
  a <- par[3L]
  p <- par[4L]
  b <- par[5L]
  k <- par[6L]
  n <- plan$n
  random <- !is.null(plan$gh)
  if (
    any(!is.finite(par)) ||
      v <= 0 ||
      a < 0 ||
      (random && (b <= 0 || k^2 > a * b))
  ) {
    if (score) {
      return(matrix(0, length(n), length(plan$active)))
    }
    return(rep(-Inf, length(n)))
  }
  h <- v + b * plan$xx
  d <- plan$xy - p * plan$xx
  r <- plan$yy - 2 * p * plan$xy + p^2 * plan$xx
  lc <- -0.5 * ((n - 1) * log(2 * pi * v) + log(h / v) + (r - b * d^2 / h) / v)

  # At a node phi = p + b*z, m | phi has mean mu + k*z and variance
  # a - k^2/b. Its integral is Gaussian. With a shared slope there is just
  # one evaluation, and the whole likelihood is analytic.
  if (random) {
    offset <- outer(sqrt(v / (b * h)), plan$gh$x)
    z <- d / h + offset
    phi <- p + b * z
    m <- mu + k * z
    u <- a - k^2 / b
  } else {
    phi <- p
    m <- mu
    u <- a
  }
  w <- 1 - phi
  e <- plan$y - phi * plan$x - w * m
  s <- v + n * w^2 * u
  lm <- -0.5 * (log(2 * pi * s) + n * e^2 / s)
  if (random) {
    lw <- sweep(lm, 2L, log(plan$gh$w), "+")
    lm <- rs_quad_lse(lw)
  }
  if (!score) {
    return(lc + lm)
  }

  # Differentiate the log density of the mean at each node, including the
  # dependence of the quadrature nodes on the parameters. Its log integral
  # has the posterior-weighted average of these derivatives.
  de <- n * e / s
  ds <- (de * e - 1) / (2 * s)
  dm <- w * de
  du <- n * w^2 * ds
  dp <- (plan$x - m) * de - 2 * n * w * u * ds
  gv <- ((r - b * d^2 / h) / v + b * plan$xx / h - (n - 1) - b * d^2 / h^2) /
    (2 * v)
  if (random) {
    weights <- exp(lw - lm)
    avg <- function(g) rowSums(weights * g)
    dz <- b * dp + k * dm
    zv <- -d / h^2 + offset * (1 / v - 1 / h) / 2
    zb <- -d * plan$xx / h^2 - offset * (1 / b + plan$xx / h) / 2
    grad <- cbind(
      gv + avg(ds + dz * zv),
      avg(dm),
      avg(du),
      d / h + avg(dp - dz * plan$xx / h),
      (d^2 / h^2 - plan$xx / h) / 2 + avg(z * dp + (k / b)^2 * du + dz * zb),
      avg(z * dm - 2 * (k / b) * du)
    )
  } else {
    grad <- cbind(gv + ds, dm, du, d / h + dp)
  }
  grad[, plan$active, drop = FALSE]
}

latent_ar_loglik <- function(x, plan) {
  ll <- sum(latent_ar_terms(x, plan))
  if (is.finite(ll)) ll else -1e40
}

# The plan stays in the fit's cache for DIC and leave-one-person-out scores.
latent_ar_spec <- function(int) {
  attr(int$lavcache, "latent_centring")
}

# The lavaan object contains a regression on an observed lag. Methods that
# use its moments would treat the person's mean as a regression intercept.
check_lag_moments <- function(int, what, hint = NULL) {
  if (!is.null(latent_ar_spec(int))) {
    cli_abort(
      c(
        "{what} is unavailable for a model with latent centring.",
        "i" = "This calculation would use the uncentred lag.",
        "i" = hint
      ),
      class = "inlavaan_latent_centring_method",
      call = NULL
    )
  }
  invisible(NULL)
}
