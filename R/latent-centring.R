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
  if (!any(nzchar(pt$rv[lag] %||% ""))) {
    return(list(shared = latent_panel_plan(fit, pt, lag, y, x, bad_model)))
  }
  if (length(y) == 2L) {
    cli_abort(
      c(
        "A bivariate VAR(1) with latent centring requires shared slopes.",
        "i" = "Remove {.code rv()} from the lagged paths. Random slopes on
               raw lags model person-specific regression intercepts."
      ),
      class = "inlavaan_latent_centring_model"
    )
  }
  if (length(lag) != 1L) {
    bad_model()
  }
  latent_ar_quad_plan(fit, pt, lag, y, x, bad_model)
}

# With shared slopes Phi, the random intercept on the raw lags is A m_i,
# A = I - Phi. Only the implied between moments change. Keep the original
# model parameters for priors, equality constraints and defined parameters.
latent_panel_plan <- function(fit, pt, lag, y, x, bad_model) {
  data <- fit@Data
  between <- data@ov.names.l[[1L]][[2L]]
  within <- which(pt$level == 1L & pt$op == "~1" & pt$lhs %in% y)
  exo <- which(pt$level == 1L & pt$lhs %in% x & pt$exo == 1L)
  covs <- which(pt$op == "~~" & pt$lhs %in% y & pt$rhs %in% y)
  means <- which(pt$level == 2L & pt$op == "~1" & pt$lhs %in% y)
  allowed <- c(lag, covs, means)
  if (
    !setequal(between, y) ||
      !setequal(pt$lhs[means], y) ||
      any(pt$start[within] != 0) ||
      length(setdiff(which(pt$level > 0L), c(allowed, within, exo))) ||
      length(setdiff(which(pt$free > 0L), allowed)) ||
      !(twolevel_kernel_ok(fit@Model, fit@SampleStats, data) ||
        twolevel_fiml_ok(fit@Model, fit@SampleStats, data))
  ) {
    bad_model()
  }
  # A partial response pair would change which transitions enter the fit.
  obs <- rowSums(
    !is.na(data@X[[1L]][, match(y, data@ov.names[[1L]]), drop = FALSE])
  )
  if (any(obs > 0L & obs < length(y))) {
    cli_abort(
      "Latent-centred VAR(1) needs both responses at each retained occasion.
       Use {.code missing = 'listwise'} for complete transitions."
    )
  }

  if (anyNA(data@X[[1L]])) {
    lp <- data@Lp[[1L]]
    id <- lp$cluster.idx[[2L]][stats::complete.cases(data@X[[1L]])]
    if (any(tabulate(id, lp$nclusters[[2L]]) == 0L)) {
      cli_abort(
        "Each person needs at least one observed transition for latent centring."
      )
    }
  }

  # Put both axes of Phi in the between block's variable order. The values
  # are read from lavaan's packed x, the derivative columns are unpacked.
  q <- length(between)
  at <- rs_at(
    match(pt$lhs[lag], between),
    match(pt$rhs[lag], paste0(between, ".lag1")),
    q
  )
  free <- pt$free[lag] > 0L
  phi <- matrix(0, q, q)
  phi[at[!free]] <- pt$start[lag[!free]]
  list(
    phi = phi,
    at = at[free],
    free = pt$free[lag[free]],
    column = match(lag[free], which(pt$free > 0L))
  )
}

# The ordinary two-level Gaussian likelihood, DIC and LOCO all use this map.
# Transform the full moments, even when some entries of mu or B are fixed:
# a diagonal B can produce a non-diagonal intercept covariance.
latent_panel_moments <- function(lavmodel_x, implied, plan) {
  phi <- plan$phi
  phi[plan$at] <- lavaan::lav_model_get_parameters(lavmodel_x)[plan$free]
  q <- nrow(phi)
  A <- diag(q) - phi
  mu <- implied$mean[[2L]]
  B <- implied$cov[[2L]]
  # Check B before the map, which can be singular at a unit root.
  if (
    any(!is.finite(c(A, mu, B))) ||
      any(diag(B) < 0) ||
      (q == 2L && B[1, 2]^2 > B[1, 1] * B[2, 2])
  ) {
    return(NULL)
  }
  implied$mean[[2L]] <- A %*% mu
  implied$cov[[2L]] <- A %*% B %*% t(A)
  # Treat A as the loading matrix of the latent person means. This is the
  # ordinary LISREL measurement map, with no measurement error.
  implied$panel <- list(lambda = A, alpha = mu, psi = B)
  implied
}

# During fitting, pass the between score through the same LISREL derivatives
# as a measurement model. The lag paths affect both levels through dA = -dPhi.
latent_panel_grad <- function(lavmodel_x, dmom, block, plan) {
  d <- lisrel_df_dmlist(
    block,
    -2 * twolevel_sym_halve(dmom$Sigma.B),
    -matrix(dmom$Mu.B, ncol = 1L)
  )
  dmom$Mu.B <- d$alpha
  dmom$Sigma.B <- d$psi
  dx <- twolevel_moments_to_x(lavmodel_x, dmom)
  dx[plan$column] <- dx[plan$column] - d$lambda[plan$at]
  dx
}

# LOCO uses the forward derivative instead, shared by all people.
# Delta has one column per free row, with the between rows last.
# d(A mu) = A dmu + dA mu, d(ABA') = A dB A' + dA B A' + A B dA'.
latent_panel_delta <- function(delta, block, plan) {
  A <- block$lambda
  B <- block$psi
  mu <- block$alpha
  q <- nrow(A)
  lower <- lower.tri(B, diag = TRUE)
  v <- nrow(delta) - sum(lower)
  mean_rows <- v - q + seq_len(q)
  cov_rows <- v + seq_len(sum(lower))
  delta[mean_rows, ] <- A %*% delta[mean_rows, , drop = FALSE]
  for (j in seq_len(ncol(delta))) {
    dB <- vech_to_sym(delta[cov_rows, j], q)
    dV <- A %*% dB %*% t(A)
    k <- match(j, plan$column)
    if (!is.na(k)) {
      dA <- matrix(0, q, q)
      dA[plan$at[k]] <- -1
      delta[mean_rows, j] <- delta[mean_rows, j] + dA %*% mu
      cross <- dA %*% B %*% t(A)
      dV <- dV + cross + t(cross)
    }
    delta[cov_rows, j] <- dV[lower]
  }
  delta
}

# With a random slope the intercept contains the product of two Gaussian
# effects. Condition on the slope and integrate the person mean analytically.
latent_ar_quad_plan <- function(fit, pt, lag, y, x, bad_model) {
  data <- fit@Data
  slope <- pt$rv[lag]
  # In order, the six entries are innovation variance, person mean,
  # variance of the mean, slope mean, variance of the slope and covariance
  # of the mean and slope. An omitted covariance is zero.
  row <- function(level, lhs, op, rhs = "") {
    which(pt$level == level & pt$lhs == lhs & pt$op == op & pt$rhs == rhs)
  }
  rows <- c(row(1, y, "~~", y), row(2, y, "~1"), row(2, y, "~~", y))
  if (length(rows) != 3L) {
    bad_model()
  }
  rows <- c(rows, row(2, slope, "~1"), row(2, slope, "~~", slope))
  if (length(rows) != 5L) {
    bad_model()
  }
  rows <- c(rows, row(2, y, "~~", slope), row(2, slope, "~~", y))
  allowed <- c(rows, lag, row(2, slope, "=~", slope))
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
  if (pt$free[rows[5]] == 0L && par[5] <= 0) {
    cli_abort(
      "Use a shared slope instead of fixing the random slope variance to zero."
    )
  }

  stats <- latent_panel_stats(latent_panel_data(data, y), random = TRUE)
  if (any(stats$n == 0L)) {
    cli_abort(
      "Each person needs at least one observed transition for latent centring."
    )
  }
  c(
    list(
      par = par,
      active = active,
      free = pt$free[pt$free > 0L],
      gh = rs_gh_nodes(fit@Options$integration.ngh)
    ),
    stats
  )
}

# Align response and lag columns in the order of the between-level block.
latent_panel_data <- function(data, outcomes) {
  lp <- data@Lp[[1L]]
  ov <- data@ov.names[[1L]]
  cols <- function(names) {
    z <- data@X[[1L]][, match(names, ov), drop = FALSE]
    colnames(z) <- outcomes
    z
  }
  list(
    x = cols(paste0(outcomes, ".lag1")),
    y = cols(outcomes),
    id = lp$cluster.idx[[2L]],
    labels = lp$cluster.id[[2L]]
  )
}

# In prediction a series can consist of just an initial lag and a future
# response. Use zero sufficient statistics for people with no observations.
latent_panel_stats <- function(data, random = FALSE) {
  xy <- cbind(data$x, data$y)
  keep <- stats::complete.cases(xy)
  xy <- xy[keep, , drop = FALSE]
  id <- data$id[keep]
  n <- tabulate(id, length(data$labels))
  sums <- function(z) {
    out <- matrix(0, length(n), ncol(z))
    if (length(id)) {
      out[n > 0L, ] <- rowsum(z, id)
    }
    out
  }
  means <- sums(xy) / pmax(n, 1L)
  if (!random) {
    q <- seq_len(ncol(data$x))
    return(list(
      n = n,
      x = means[, q, drop = FALSE],
      y = means[, length(q) + q, drop = FALSE]
    ))
  }
  # The empirical means and within-person contrasts are sufficient
  # statistics. The mean is never substituted for the latent person mean.
  z <- xy - means[id, , drop = FALSE]
  ss <- sums(cbind(z^2, z[, 1L] * z[, 2L]))
  list(
    n = n,
    x = means[, 1L],
    y = means[, 2L],
    xx = ss[, 1L],
    yy = ss[, 2L],
    xy = ss[, 3L]
  )
}

# Conditional log likelihood and its scores, one row per person. Let
# (m, phi) have means (mu, p), variances (a, b) and covariance k, with
# innovation variance v. The contrasts eliminate m. Completing the square
# in their Gaussian likelihood gives a log density lc and a normal law for
# phi with mean p + b*d/h and variance b*v/h. Using this law for quadrature
# keeps the nodes near the mass even for long series. Only the density of
# the mean coordinate, sqrt(n) * ybar, remains to be integrated.
latent_ar_terms <- function(x, plan, score = FALSE, nodes = FALSE) {
  par <- plan$par
  par[plan$active] <- x[plan$free]
  v <- par[1L]
  mu <- par[2L]
  a <- par[3L]
  p <- par[4L]
  b <- par[5L]
  k <- par[6L]
  n <- plan$n
  if (
    any(!is.finite(par)) ||
      v <= 0 ||
      a < 0 ||
      b <= 0 ||
      k^2 > a * b
  ) {
    if (nodes) {
      return(NULL)
    }
    if (score) {
      return(matrix(0, length(n), length(plan$active)))
    }
    return(rep(-Inf, length(n)))
  }
  h <- v + b * plan$xx
  d <- plan$xy - p * plan$xx

  # At a node phi = p + b*z, m | phi has mean mu + k*z and variance
  # a - k^2/b. Reuse the Gauss-Hermite rule with a grid adapted to
  # each person's contrasts.
  offset <- outer(sqrt(v / (b * h)), plan$gh$x)
  z <- d / h + offset
  phi <- p + b * z
  m <- mu + k * z
  u <- max(0, a - k^2 / b)
  w <- 1 - phi
  e <- plan$y - phi * plan$x - w * m
  s <- v + n * w^2 * u
  lm <- -0.5 * (log(2 * pi * s) + n * e^2 / s)
  lw <- sweep(lm, 2L, log(plan$gh$w), "+")
  if (nodes) {
    return(list(
      lw = lw,
      phi = phi,
      m = m,
      u = u,
      e = e,
      s = s,
      v = v,
      mu = mu,
      p = p,
      b = b,
      k = k
    ))
  }
  r <- plan$yy - 2 * p * plan$xy + p^2 * plan$xx
  if (!score) {
    lc <- -0.5 *
      ((n - 1) * log(2 * pi * v) + log(h / v) + (r - b * d^2 / h) / v)
    return(lc + rs_quad_lse(lw))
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
  weights <- rs_quad_weights(lw)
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
  grad[, plan$active, drop = FALSE]
}

# One joint draw of the slope and person mean per cluster at parameters x.
# Given a slope node, ybar - phi * xbar measures (1 - phi) * m with variance
# v / n. Updating the conditional normal for m gives the mean and variance
# below without dividing by 1 - phi, even when the slope is one.
latent_ar_draw <- function(x, plan) {
  q <- latent_ar_terms(x, plan, nodes = TRUE)
  if (is.null(q)) {
    return(NULL)
  }
  # Gumbel-max samples each row in proportion to its unnormalised weights.
  n <- plan$n
  g <- -log(stats::rexp(length(q$lw)))
  at <- cbind(seq_along(n), max.col(q$lw + g, ties.method = "first"))
  if (any(!is.finite(q$lw[at]))) {
    return(NULL)
  }
  phi <- q$phi[at]
  m <- q$m[at] + n * (1 - phi) * q$u * q$e[at] / q$s[at]
  # With no observed transitions, draw from the continuous population law.
  empty <- n == 0L
  if (any(empty)) {
    z <- stats::rnorm(sum(empty)) / sqrt(q$b)
    phi[empty] <- q$p + q$b * z
    m[empty] <- q$mu + q$k * z
  }
  mu <- stats::rnorm(length(n), m, sqrt(q$u * q$v / q$s[at]))
  list(mu = mu, phi = phi, innovation = sqrt(q$v))
}

latent_ar_loglik <- function(x, plan) {
  ll <- sum(latent_ar_terms(x, plan))
  if (is.finite(ll)) ll else -1e40
}

# The plan stays in the fit's cache for prediction, DIC and leave-one-person-out scores.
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
