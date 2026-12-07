# Binary factor models by their full-information likelihood, with the factors
# integrated out on a grid. The model is the underlying variable model in
# lavaan's delta parameterisation with std.lv = TRUE:
#   y*_s = Lambda eta_s + e_s,  eta_s ~ N(0, Psi),  Var(y*_sj) = 1,
# and item j of person s is in its second category when y*_sj > tau_j. The free
# parameters are the standardised loadings, the thresholds and the factor
# correlations. Given eta the items are independent, and
#   P(y_sj = 1 | eta) = F(c (lambda_j eta_k - tau_j) / sigma_j),
# with sigma_j^2 = 1 - lambda_j^2, for an item j on factor k. Under the probit
# link e is normal, F is pnorm() and c is 1. Under the logit link e is logistic
# with the same variance, F is plogis() and c = pi / sqrt(3). So the loading is
# the correlation of y* with its factor under both links.
#
# The likelihood of a person depends on the person only through the response
# pattern, so the work is one integral for each distinct pattern. An item that
# is not observed leaves its term out, which gives the full-information
# likelihood under missing at random.
#
# The integral is a sum over a fixed grid of equally spaced points on each
# factor (the trapezoidal rule, whose error falls faster than any power of the
# step for such an integrand). Every item is on one factor, so the items of
# factor k depend on eta_k only, and
#   p(y) = sum_i sum_j ... W[i, j, ...] L1[i] L2[j] ...,
# where Lk[i] is the probability of the items of factor k at point i and W the
# normal density of the factors at the points, times the step. The sums are
# matrix products with one row for each pattern, and the grid of all factors
# times all items is never formed. W is divided by its sum, so that it is a
# distribution on the points. This matters when a factor correlation comes near
# 1 or -1: the ridge of the density then falls between the points, and without
# the division the weights on the diagonal would grow with no bound. The points
# do not move with the parameters, so the derivatives below are the exact
# derivatives of the value.

# The largest number of factors on the grid
binary_max_factors <- 3L

## ----- The link --------------------------------------------------------------

# The scale c of the link: the SD of the standard logistic distribution, or 1
binary_link_scale <- function(link) {
  if (link == "logit") pi / sqrt(3) else 1
}

# log F(z)
binary_item_lp <- function(z, link, lower = TRUE) {
  if (link == "logit") {
    stats::plogis(z, lower.tail = lower, log.p = TRUE)
  } else {
    pnorm(z, lower.tail = lower, log.p = TRUE)
  }
}

# The first derivative d1 of lp = log F(z), w, minus its second, and its third
# derivative d3
binary_item <- function(z, lp, link) {
  if (link == "logit") {
    d1 <- stats::plogis(-z)
    w <- d1 * (1 - d1)
    d3 <- w * (1 - 2 * d1)
  } else {
    d1 <- exp(dnorm(z, log = TRUE) - lp)
    w <- d1 * (z + d1)
    d3 <- w * (z + d1) - d1 * (1 - w)
  }
  list(d1 = d1, w = w, d3 = d3)
}

# The points of the grid on each factor for a model with q factors. Two factors
# cost points^2 and three points^3 for each pattern.
binary_grid <- function(q, points = NULL) {
  points <- points %||% c(121L, 121L, 41L)[q]
  half <- c(6, 6, 5.5)[q]
  x <- seq(-half, half, length.out = points)
  list(x = x, step = x[2L] - x[1L], points = as.integer(points))
}

## ----- Set-up ----------------------------------------------------------------

# Everything the kernel needs from the model and the data: the response
# patterns with their counts, the factor of each item, and where the free
# parameters sit in the model matrices. `points` is the number of grid points
# on each factor, or of nodes of the other inner integrals (R/binary-inner.R).
# The model has passed check_binary_model().
binary_setup <- function(
  lavmodel,
  lavdata,
  points = NULL,
  link = "probit",
  inner = "quadrature",
  cores = NULL
) {
  glist <- lavmodel@GLIST
  pos <- function(name) match(name, names(glist))
  free <- function(name) {
    list(
      m = lavmodel@m.free.idx[[pos(name)]],
      x = lavmodel@x.free.idx[[pos(name)]]
    )
  }
  lam <- free("lambda")
  on_factor <- glist$lambda != 0
  on_factor[lam$m] <- TRUE
  fac <- max.col(on_factor, "first")
  q <- ncol(glist$lambda)
  p <- nrow(glist$lambda)
  # A free entry of Psi fills two cells, and the one above the diagonal is kept
  psi <- free("psi")
  above <- row(glist$psi)[psi$m] < col(glist$psi)[psi$m]
  psi <- list(m = psi$m[above], x = psi$x[above])

  pat <- binary_patterns(lavdata@X[[1L]])
  out <- list(
    y1 = pat$y1,
    y0 = pat$y0,
    n_pat = pat$n_pat,
    pat_of_row = pat$pat_of_row,
    p = p,
    q = q,
    fac = fac,
    items = lapply(seq_len(q), function(k) which(fac == k)),
    lambda0 = glist$lambda[cbind(seq_len(p), fac)],
    tau0 = as.numeric(glist$tau),
    psi0 = glist$psi,
    lam_j = row(glist$lambda)[lam$m],
    lam_x = lam$x,
    tau_j = free("tau")$m,
    tau_x = free("tau")$x,
    psi_m = psi$m,
    psi_x = psi$x,
    pairs = which(upper.tri(glist$psi), arr.ind = TRUE),
    nx = lavmodel@nx.free,
    link = link,
    inner = inner,
    memo = new.env(parent = emptyenv())
  )
  if (inner == "quadrature") {
    out$grid <- binary_grid(q, points)
  } else {
    out$alt <- binary_alt_setup(out, inner, points, cores)
  }
  out
}

# The distinct response patterns of a matrix of items that lavaan has coded 1
# and 2, with NA for an item that is not observed. y1 and y0 mark the items in
# the second and in the first category.
binary_patterns <- function(y) {
  key <- apply(y, 1L, paste, collapse = " ")
  first <- !duplicated(key)
  pat_of_row <- match(key, key[first])
  y <- unname(y[first, , drop = FALSE])
  list(
    y1 = 1 * (!is.na(y) & y == 2),
    y0 = 1 * (!is.na(y) & y == 1),
    n_pat = tabulate(pat_of_row, nbins = sum(first)),
    pat_of_row = pat_of_row
  )
}

# The model matrices at lavaan's free parameters x, or NULL outside the
# admissible region: a loading of 1 or more in size, or a Psi that is not
# positive definite.
binary_pars <- function(x, bin) {
  x <- as.numeric(x)
  lam <- bin$lambda0
  lam[bin$lam_j] <- x[bin$lam_x]
  tau <- bin$tau0
  tau[bin$tau_j] <- x[bin$tau_x]
  psi <- bin$psi0
  psi[bin$psi_m] <- x[bin$psi_x]
  psi[lower.tri(psi)] <- t(psi)[lower.tri(psi)]
  if (!all(is.finite(c(lam, tau, psi))) || any(abs(lam) >= 1)) {
    return(NULL)
  }
  ch <- tryCatch(chol(psi), error = function(e) NULL)
  if (is.null(ch)) {
    return(NULL)
  }
  list(
    lam = lam,
    tau = tau,
    sig = sqrt(1 - lam^2),
    link = bin$link,
    scale = binary_link_scale(bin$link),
    prec = chol2inv(ch),
    half_ldet = sum(log(diag(ch)))
  )
}

## ----- The grid --------------------------------------------------------------

# The sum over the grid for each pattern: `val` is log p(y). The other entries
# are what binary_posterior() needs to go on.
binary_integrate <- function(par, bin) {
  x <- bin$grid$x
  m <- length(x)
  q <- bin$q
  n_p <- nrow(bin$y1)
  slope <- par$scale / par$sig
  lin <- outer(x, slope * par$lam) - rep(slope * par$tau, each = m)
  lp1 <- binary_item_lp(lin, par$link)
  lp0 <- binary_item_lp(lin, par$link, lower = FALSE)

  # The probability of the items of each factor at its points, over the largest
  # in its row
  top <- 0
  lik <- vector("list", q)
  for (k in seq_len(q)) {
    j <- bin$items[[k]]
    ll <- tcrossprod(bin$y1[, j, drop = FALSE], lp1[, j, drop = FALSE]) +
      tcrossprod(bin$y0[, j, drop = FALSE], lp0[, j, drop = FALSE])
    row_top <- ll[cbind(seq_len(n_p), max.col(ll, "first"))]
    lik[[k]] <- exp(ll - row_top)
    top <- top + row_top
  }

  # The joint weights of the points. With three factors, the points of factors
  # 1 and 2 are one index, with factor 1 the fastest. `joint` is proportional to
  # the posterior over the points of factor 1, or of factors 1 and 2.
  prec <- par$prec
  const <- q * log(bin$grid$step) - q / 2 * log(2 * pi) - par$half_ldet
  if (q == 1L) {
    w <- exp(const - x^2 / 2)
    lik12 <- NULL
    joint <- lik[[1L]] * rep(w, each = n_p)
  } else if (q == 2L) {
    w <- exp(
      const -
        outer(prec[1L, 1L] * x^2 / 2, prec[2L, 2L] * x^2 / 2, "+") -
        prec[1L, 2L] * outer(x, x)
    )
    lik12 <- NULL
    joint <- lik[[1L]] * tcrossprod(lik[[2L]], w)
  } else {
    x1 <- rep(x, m)
    x2 <- rep(x, each = m)
    w <- exp(
      const -
        prec[1L, 1L] * x1^2 / 2 -
        prec[2L, 2L] * x2^2 / 2 -
        prec[1L, 2L] * x1 * x2 -
        outer(prec[1L, 3L] * x1 + prec[2L, 3L] * x2, x) -
        rep(prec[3L, 3L] * x^2 / 2, each = m^2)
    )
    lik12 <- lik[[1L]][, rep(seq_len(m), m), drop = FALSE] *
      lik[[2L]][, rep(seq_len(m), each = m), drop = FALSE]
    joint <- lik12 * tcrossprod(lik[[3L]], w)
  }
  total <- rowSums(joint)
  list(
    val = top + log(total) - log(sum(w)),
    total = total,
    joint = joint,
    w = w,
    lik = lik,
    lik12 = lik12,
    lin = lin,
    lp1 = lp1,
    lp0 = lp0
  )
}

# The posterior of the factors of each pattern, from the output of
# binary_integrate(). `post[[k]]` holds in row r the posterior probabilities of
# the points of factor k for pattern r, and `cross` the posterior means of the
# products eta_k eta_l, one column for each row of bin$pairs.
binary_posterior <- function(int, bin) {
  x <- bin$grid$x
  m <- length(x)
  n_p <- nrow(bin$y1)
  lik <- int$lik
  by_x <- function(l) l * rep(x, each = n_p)
  cross <- NULL
  if (bin$q == 1L) {
    post <- list(int$joint)
  } else if (bin$q == 2L) {
    post <- list(int$joint, lik[[2L]] * (lik[[1L]] %*% int$w))
    if (length(bin$psi_x) > 0L) {
      cross <- by_x(lik[[1L]]) * tcrossprod(by_x(lik[[2L]]), int$w)
      cross <- matrix(rowSums(cross), n_p)
    }
  } else {
    by_2 <- array(int$joint, c(n_p, m, m))
    post <- list(
      rowSums(by_2, dims = 2L),
      colSums(aperm(by_2, c(2L, 1L, 3L))),
      lik[[3L]] * (int$lik12 %*% int$w)
    )
    if (length(bin$psi_x) > 0L) {
      x1 <- rep(x, m)
      x2 <- rep(x, each = m)
      joint_x3 <- int$lik12 * tcrossprod(by_x(lik[[3L]]), int$w)
      cross <- cbind(int$joint %*% (x1 * x2), joint_x3 %*% x1, joint_x3 %*% x2)
    }
  }
  list(
    post = lapply(post, `/`, int$total),
    cross = if (!is.null(cross)) cross / int$total
  )
}

# The derivatives of log p(y) of each pattern in lavaan's free parameters x, a
# row for each pattern, from the output of binary_integrate(). By Fisher's
# identity they are posterior means of the derivatives of the log of the
# integrand. They use U_j = E[d] and V_j = E[d eta_k], with d the derivative of
# log P(y_j | eta) in (lambda_j eta_k - tau_j) / sigma_j (binary_item_chain()).
# For a factor correlation, with Q = Psi^-1 and M = E[eta eta'],
#   d / d psi_kl   = (Q (M - M0) Q)_kl,
# where M0 = E[eta eta'] under the weights W, which is close to Psi. It comes
# from the division of W by its sum.
binary_scores <- function(par, bin, int) {
  pst <- binary_posterior(int, bin)
  n_p <- nrow(bin$y1)
  x <- bin$grid$x
  u <- v <- matrix(0, n_p, bin$p)
  d1 <- par$scale * binary_item(int$lin, int$lp1, par$link)$d1
  d0 <- par$scale * binary_item(-int$lin, int$lp0, par$link)$d1
  for (k in seq_len(bin$q)) {
    j <- bin$items[[k]]
    post <- pst$post[[k]]
    y1 <- bin$y1[, j, drop = FALSE]
    y0 <- bin$y0[, j, drop = FALSE]
    d1_k <- d1[, j, drop = FALSE]
    d0_k <- d0[, j, drop = FALSE]
    u[, j] <- y1 * (post %*% d1_k) - y0 * (post %*% d0_k)
    v[, j] <- y1 * (post %*% (d1_k * x)) - y0 * (post %*% (d0_k * x))
  }
  item <- binary_item_chain(u, v, par)
  out <- matrix(0, n_p, bin$nx)
  out[, bin$lam_x] <- item$lam[, bin$lam_j]
  out[, bin$tau_x] <- item$tau[, bin$tau_j]
  if (length(bin$psi_x) > 0L) {
    q <- bin$q
    mom <- array(0, c(n_p, q, q))
    for (k in seq_len(q)) {
      mom[, k, k] <- pst$post[[k]] %*% x^2
    }
    for (i in seq_len(nrow(bin$pairs))) {
      k <- bin$pairs[i, 1L]
      l <- bin$pairs[i, 2L]
      mom[, k, l] <- mom[, l, k] <- pst$cross[, i]
    }
    mom <- matrix(mom, n_p)
    mom <- mom - rep(binary_grid_moments(int$w, x, q), each = n_p)
    prec <- par$prec
    for (i in seq_along(bin$psi_x)) {
      k <- (bin$psi_m[i] - 1L) %% q + 1L
      l <- (bin$psi_m[i] - 1L) %/% q + 1L
      out[, bin$psi_x[i]] <- mom %*% as.numeric(outer(prec[, k], prec[, l]))
    }
  }
  out
}

# The second moments of two or three factors under the weights w of the grid
# with points x, as a vector of the q x q matrix
binary_grid_moments <- function(w, x, q) {
  m <- length(x)
  pts <- if (q == 2L) cbind(x) else cbind(rep(x, m), rep(x, each = m))
  first <- seq_len(q - 1L)
  out <- matrix(0, q, q)
  out[first, first] <- crossprod(pts, pts * rowSums(w))
  out[first, q] <- out[q, first] <- crossprod(pts, w %*% x)
  out[q, q] <- sum(colSums(w) * x^2)
  as.numeric(out / sum(w))
}

# The derivatives in the loadings and the thresholds from U and V (one column
# for each item), by the chain rule through sigma_j^2 = 1 - lambda_j^2:
#   d / d lambda_j = V_j / sigma_j + lambda_j (lambda_j V_j - tau_j U_j)
#                    / sigma_j^3
#   d / d tau_j    = -U_j / sigma_j
binary_item_chain <- function(u, v, par) {
  by_item <- function(a, b) a * rep(b, each = nrow(a))
  e <- by_item(v, par$lam) - by_item(u, par$tau)
  list(
    lam = by_item(v, 1 / par$sig) + by_item(e, par$lam / par$sig^3),
    tau = -by_item(u, 1 / par$sig)
  )
}

## ----- The log-likelihood and its gradient -----------------------------------

# The model matrices and the integrals at lavaan's free parameters x, or NULL
# where the log-likelihood fails. The last evaluation is kept in bin$memo,
# because the engine takes the gradient at the point whose log-likelihood it
# has just taken.
binary_eval <- function(x, bin) {
  x <- as.numeric(x)
  if (identical(x, bin$memo$x)) {
    return(bin$memo$out)
  }
  par <- binary_pars(x, bin)
  out <- NULL
  if (!is.null(par)) {
    int <- binary_integrate(par, bin)
    if (all(is.finite(int$val))) {
      out <- list(par = par, int = int)
    }
  }
  bin$memo$x <- x
  bin$memo$out <- out
  out
}

# The log-likelihood, or -1e40, INLAvaan's value for a failed evaluation
binary_loglik <- function(x, bin) {
  if (!is.null(bin$alt)) {
    return(binary_alt_eval(x, bin$alt)$loglik)
  }
  at <- binary_eval(x, bin)
  if (is.null(at)) -1e40 else sum(bin$n_pat * at$int$val)
}

# The gradient of the log-likelihood in lavaan's free parameters, zero where
# the log-likelihood fails
binary_grad <- function(x, bin) {
  if (!is.null(bin$alt)) {
    return(binary_alt_eval(x, bin$alt)$grad)
  }
  at <- binary_eval(x, bin)
  if (is.null(at)) {
    return(numeric(bin$nx))
  }
  colSums(bin$n_pat * binary_scores(at$par, bin, at$int))
}

# The log-likelihood of each row of the data and its derivatives in x, a row
# for each row of the data
binary_casewise <- function(x, bin) {
  at <- binary_eval(x, bin)
  if (is.null(at)) {
    cli_abort("The log-likelihood is not defined at these parameters.")
  }
  scores <- binary_scores(at$par, bin, at$int)
  list(
    loglik = at$int$val[bin$pat_of_row],
    scores = scores[bin$pat_of_row, , drop = FALSE]
  )
}

## ----- Accuracy of the grid --------------------------------------------------

# The error of the log-likelihood at x: its value less that on the grid with
# half the step. An item with a loading near 1 is close to a step function of
# its factor, and a correlation near 1 gives a narrow ridge, and either can
# fall between the points.
binary_grid_error <- function(x, bin) {
  fine <- bin
  fine$grid <- binary_grid(bin$q, 2L * bin$grid$points - 1L)
  fine$memo <- new.env(parent = emptyenv())
  binary_loglik(x, bin) - binary_loglik(x, fine)
}

# Warn when the error of the grid at the posterior mode is above 0.05, a change
# of the log-likelihood that can be seen in the marginals
warn_binary_grid <- function(x, bin, limit = 0.05) {
  err <- binary_grid_error(x, bin)
  if (!is.finite(err) || abs(err) > limit) {
    more <- 2L * bin$grid$points - 1L
    cli_warn(
      c(
        "The grid over the factors is too coarse for this fit.",
        "x" = "At the posterior mode the log-likelihood moves by
               {signif(abs(err), 2)} on a grid with half the step.",
        "i" = "Fit the model again with
               {.code inner_nodes = {more}}."
      ),
      class = "inlavaan_binary_grid"
    )
  }
  invisible(err)
}

## ----- Factor scores ---------------------------------------------------------

# One draw of the factors of each row of the data from their posterior at the
# parameters x. The first factor, or the first two of three, is drawn from its
# posterior over the grid. The last factor is then drawn given the others: its
# density is the normal density given them times the probability of its own
# items. Last, a uniform step of at most half a cell spreads each draw over its
# cell, which adds step^2 / 12 to the variance.
binary_draw_eta <- function(x, bin) {
  at <- binary_eval(x, bin)
  n <- length(bin$pat_of_row)
  q <- bin$q
  eta <- matrix(NA_real_, n, q)
  if (is.null(at)) {
    return(eta)
  }
  par <- at$par
  int <- at$int
  pts <- bin$grid$x
  m <- length(pts)
  rows <- split(seq_len(n), bin$pat_of_row)
  point <- integer(n)
  for (r in seq_along(rows)) {
    point[rows[[r]]] <- sample.int(
      ncol(int$joint),
      length(rows[[r]]),
      replace = TRUE,
      prob = int$joint[r, ]
    )
  }
  if (q < 3L) {
    eta[, 1L] <- pts[point]
  } else {
    eta[, 1L] <- pts[(point - 1L) %% m + 1L]
    eta[, 2L] <- pts[(point - 1L) %/% m + 1L]
  }
  if (q > 1L) {
    given <- seq_len(q - 1L)
    prec <- par$prec[q, q]
    mean <- -drop(eta[, given, drop = FALSE] %*% par$prec[given, q]) / prec
    log_prior <- -prec / 2 * outer(mean, pts, function(a, b) (b - a)^2)
    top <- log_prior[cbind(seq_len(n), max.col(log_prior, "first"))]
    last <- exp(log_prior - top) *
      int$lik[[q]][bin$pat_of_row, , drop = FALSE]
    cum <- last
    for (i in seq_len(m)[-1L]) {
      cum[, i] <- cum[, i - 1L] + last[, i]
    }
    eta[, q] <- pts[pmin(1L + rowSums(cum < stats::runif(n) * cum[, m]), m)]
  }
  eta + (stats::runif(n * q) - 0.5) * bin$grid$step
}
