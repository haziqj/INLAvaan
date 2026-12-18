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
#
# Covariates x_s of a person can move the means of the factors,
#   eta_s = mu_s + zeta_s,  mu_s = Gamma x_s,  zeta_s ~ N(0, Psi),
# with the residual variances of the factors at 1. Everything that is
# standardised is then standardised given the covariates. The density of the
# factors at a point eta is
#   exp(-eta' Q eta / 2 + eta' b_s) times a constant,  Q = Psi^-1,  b_s = Q mu_s,
# and exp(eta' b_s) is a product over the factors. So all persons share one
# table W, and the tilt exp(eta_k b_sk) of a person goes with the probability of
# the items of factor k. When the numbers would leave the range of doubles, the
# persons are worked in blocks, each with W around a centre of its own
# (binary_blocks()), which gives the same sum. The sum is divided by the sum of
# the same tilted W with no items, which takes the place of the sum of W above.
# The derivatives are
# again the exact ones of the value: a posterior mean less the mean under the
# tilted and normalised W. The work is one integral for each distinct pair of a
# response pattern and a row of covariates, and one normaliser for each distinct
# row of covariates.
#
# The grid stands around 0, and a covariate such as the age in years would move
# every mu_s off it. Take a constant c_k from factor k, and tau_j - lambda_j c_k
# for tau_j: the likelihood is the same. With c = Gamma xbar this is the model
# with centred covariates, and the kernel works there (binary_pars()). The
# derivatives go back to the parameters of the raw covariates by the chain rule.
# The spread of mu_s that is left needs a wider grid (binary_grid_half()). Its
# width is fixed before the fit, and no evaluation changes it.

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
# cost points^2 and three points^3 for each pattern. The grid runs from -half to
# half. A wider grid than the default keeps the default step, unless `points` is
# given.
binary_grid <- function(q, points = NULL, half = NULL) {
  default <- c(121L, 121L, 41L)[q]
  base <- binary_base_half[q]
  half <- half %||% base
  if (is.null(points)) {
    steps <- ceiling(half / base * (default - 1L) / 2 - 1e-8)
    points <- 2L * steps + 1L
    if (points != default) {
      half <- steps * 2 * base / (default - 1L)
    }
  }
  x <- seq(-half, half, length.out = points)
  list(
    x = x,
    step = x[2L] - x[1L],
    points = as.integer(points),
    half = half
  )
}

# Half the width of the grid for one, two and three factors, with no covariates
binary_base_half <- c(6, 6, 5.5)

# The half-width for factors whose means given the covariates lie within
# `spread` of their centre. A person at the mean mu needs the grid to go about 5
# beyond mu: with four items whose loadings are 0.8, the largest error of
# log p(y) is 3e-5 at 4 beyond mu and 2e-7 at 5. The quarter of the spread on top
# leaves room for the coefficients to move in the fit. The caps keep the table W
# in memory, and warn_binary_grid() tells when they bind.
binary_grid_half <- function(q, spread) {
  base <- binary_base_half[q]
  max(base, min(base + 1.25 * spread, binary_max_half[q]))
}

# The cap on the half-width for one, two and three factors
binary_max_half <- c(60, 30, 14)

## ----- Set-up ----------------------------------------------------------------

# Everything the kernel needs from the model and the data: the response
# patterns with their counts, the factor of each item, and where the free
# parameters sit in the model matrices. `points` is the number of grid points
# on each factor, or of nodes of the other inner integrals (R/binary-inner.R).
# `half` is the half-width of a wider grid, for covariates. The model has passed
# check_binary_model().
binary_setup <- function(
  lavmodel,
  lavdata,
  points = NULL,
  link = "probit",
  inner = "quadrature",
  cores = NULL,
  half = NULL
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

  has_x <- "gamma" %in% names(glist)
  if (has_x) {
    x_bar <- colMeans(lavdata@eXo[[1L]])
    pat <- binary_patterns(lavdata@X[[1L]], binary_centre_x(lavdata, x_bar))
  } else {
    pat <- binary_patterns(lavdata@X[[1L]])
  }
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
  if (has_x) {
    gam <- free("gamma")
    out$x_bar <- x_bar
    out$x_rows <- pat$x_rows
    out$x_of_pat <- pat$x_of_pat
    out$gamma0 <- unname(glist$gamma)
    out$gam_m <- gam$m
    out$gam_x <- gam$x
  }
  if (inner == "quadrature") {
    out$grid <- binary_grid(q, points, half)
  } else {
    out$alt <- binary_alt_setup(out, inner, points, cores)
  }
  out
}

# The distinct response patterns of a matrix of items that lavaan has coded 1
# and 2, with NA for an item that is not observed. y1 and y0 mark the items in
# the second and in the first category. With a matrix x of covariates, the
# patterns are the distinct pairs of a response pattern and a row of x. Then
# `x_rows` has the distinct rows of x, and `x_of_pat` the one of each pattern.
binary_patterns <- function(y, x = NULL) {
  key <- apply(y, 1L, paste, collapse = " ")
  if (!is.null(x)) {
    x_key <- apply(x, 1L, paste, collapse = " ")
    key <- paste(key, x_key, sep = "|")
  }
  first <- !duplicated(key)
  pat_of_row <- match(key, key[first])
  y <- unname(y[first, , drop = FALSE])
  out <- list(
    y1 = 1 * (!is.na(y) & y == 2),
    y0 = 1 * (!is.na(y) & y == 1),
    n_pat = tabulate(pat_of_row, nbins = sum(first)),
    pat_of_row = pat_of_row
  )
  if (!is.null(x)) {
    x_first <- !duplicated(x_key)
    out$x_rows <- unname(x[x_first, , drop = FALSE])
    out$x_of_pat <- match(x_key[first], x_key[x_first])
  }
  out
}

# The covariates of the data less `x_bar`
binary_centre_x <- function(lavdata, x_bar) {
  x <- lavdata@eXo[[1L]]
  x - rep(x_bar, each = nrow(x))
}

# The model matrices at lavaan's free parameters x, or NULL outside the
# admissible region: a loading of 1 or more in size, or a Psi that is not
# positive definite. With covariates, `centre` is the mean Gamma xbar of the
# factors, and `tau` holds the thresholds of the factors less this mean.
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
  out <- list(
    lam = lam,
    tau = tau,
    sig = sqrt(1 - lam^2),
    link = bin$link,
    scale = binary_link_scale(bin$link),
    prec = chol2inv(ch),
    half_ldet = sum(log(diag(ch)))
  )
  if (!is.null(bin$gamma0)) {
    out$gamma <- bin$gamma0
    out$gamma[bin$gam_m] <- x[bin$gam_x]
    out$centre <- drop(out$gamma %*% bin$x_bar)
    out$tau <- tau - lam * out$centre[bin$fac]
    if (!all(is.finite(out$tau))) {
      return(NULL)
    }
  }
  out
}

# The means of the factors less their centre, a row for each distinct row of
# the covariates
binary_means <- function(par, bin) {
  tcrossprod(bin$x_rows, par$gamma)
}

## ----- The grid --------------------------------------------------------------

# The sum over the grid for each pattern: `val` is log p(y). The other entries
# are what binary_scores() and binary_draw_eta() need to go on. With covariates
# the sums are in `parts`, and `base` has the same sums with no items, for each
# distinct row of the covariates (binary_sums()).
binary_integrate <- function(par, bin) {
  x <- bin$grid$x
  m <- length(x)
  slope <- par$scale / par$sig
  lin <- outer(x, slope * par$lam) - rep(slope * par$tau, each = m)
  lp1 <- binary_item_lp(lin, par$link)
  lp0 <- binary_item_lp(lin, par$link, lower = FALSE)
  out <- list(lin = lin, lp1 = lp1, lp0 = lp0)

  # The log-probability of the items of each factor at its points
  item_ll <- lapply(bin$items, function(j) {
    tcrossprod(bin$y1[, j, drop = FALSE], lp1[, j, drop = FALSE]) +
      tcrossprod(bin$y0[, j, drop = FALSE], lp0[, j, drop = FALSE])
  })
  if (!is.null(bin$gamma0)) {
    mu <- binary_means(par, bin)
    none <- matrix(0, nrow(mu), m)
    blocks <- binary_blocks(mu, par, bin)
    sums <- binary_sums(
      item_ll,
      mu[bin$x_of_pat, , drop = FALSE],
      blocks$of_row[bin$x_of_pat],
      blocks,
      par,
      bin
    )
    base <- binary_sums(
      rep(list(none), bin$q),
      mu,
      blocks$of_row,
      blocks,
      par,
      bin
    )
    out$val <- sums$val - base$val[bin$x_of_pat]
    out$parts <- sums$parts
    out$base <- base
    out$last_ll <- item_ll[[bin$q]]
    return(out)
  }

  # The probabilities, over the largest in their row
  top <- 0
  lik <- lapply(item_ll, function(ll) {
    row_top <- binary_row_max(ll)
    top <<- top + row_top
    exp(ll - row_top)
  })
  w <- binary_weights(par, bin)
  sums <- binary_joint(lik, w)
  out$val <- top + log(sums$total) - log(sum(w))
  c(out, sums, list(w = w, lik = lik))
}

binary_row_max <- function(ll) {
  ll[cbind(seq_len(nrow(ll)), max.col(ll, "first"))]
}

# With covariates, the log of the density of the factors at a point eta is, up
# to a constant and for any centre c,
#   -(eta - c)' (Q - a I) (eta - c) / 2
#     + sum_k {(eta_k - c_k) r_k - a (eta_k - c_k)^2 / 2} - (mu - c)' r / 2,
#   r = Q (mu - c).
# The first term is the table W, which persons with the same c share, and the
# sum over k the tilts, one for each factor. The last term is a constant of the
# person. `share` is a, just below the smallest eigenvalue of Q, and takes a
# part of the precision from W to the tilts. The choice of c and a changes no
# value. It decides the size of the numbers.
#
# With c = 0, two factors with a high correlation and means such as 4 and -4
# give a W around exp(-600) next to tilts that make up for it, and the products
# underflow. So binary_blocks() gives each row of mu a centre near it. Take mu -
# c of norm u in the metric of Q, and a point at distance d from mu. The log of
# W there times the tilts of any of the factors, or of none, is at least
#   -u^2 / 2 - d^2 / 2 - d K u,
# where K is the largest norm of the map from mu - c to the tilts of some of the
# factors. The centres are such that this is above -700 for d = 12. One centre,
# 0, does for all persons in an ordinary model. Otherwise the space of mu is cut
# into cells in that metric.
binary_reach <- 12

binary_blocks <- function(mu, par, bin) {
  q <- bin$q
  root <- chol(par$prec)
  inv <- backsolve(root, diag(q))
  eig <- eigen(par$prec, symmetric = TRUE, only.values = TRUE)$values
  share <- 0.9 * min(eig)
  rest <- par$prec - diag(share, q)
  used <- as.matrix(expand.grid(rep(list(0:1), q)))[-1L, , drop = FALSE]
  k_max <- max(apply(used, 1L, function(s) {
    norm(crossprod(inv, s * rest) %*% inv, "2")
  }))
  # The positive root u of u^2 / 2 + d K u = room
  room <- 700 + min(binary_log_const(par, bin), 0) - binary_reach^2 / 2
  dk <- binary_reach * k_max
  reach <- 2 * room / (dk + sqrt(dk^2 + 2 * room))

  u <- tcrossprod(mu, root)
  far <- sqrt(rowSums(u^2)) > reach
  cell <- round(u * sqrt(q) / (2 * reach))
  cell[!far, ] <- 0
  key <- apply(cell, 1L, paste, collapse = " ")
  first <- !duplicated(key)
  centre <- cell[first, , drop = FALSE] * 2 * reach / sqrt(q)
  list(
    of_row = match(key, key[first]),
    centre = tcrossprod(centre, inv),
    share = share
  )
}

# The sums over the grid for rows with the log-probabilities `item_ll` of the
# items of each factor and the means `mu` of the factors, where `of_row` is the
# block of each row. `val` is the log of the sum, and `parts` holds what
# binary_posterior() and binary_draw_eta() need.
#
# The centre of a block is near the mean of a person. The answers can pull the
# posterior far from it: a person whose mean is 20 and who has the lowest answer
# to every item. What is lost beyond the distance binary_reach is at most
# exp(-72) of the best possible fit to the answers. So a row whose sum is below
# exp(-42) of that fit is summed again with every term on the log scale
# (binary_log_rows()). The same goes for a row whose sum is near either end of
# the range of doubles. Near the upper end the sum can be finite and its
# products with the factors not.
#
# A table W is kept only for a block with at least a twentieth of the rows, so
# that 20 tables at most are in memory. The posteriors of the other rows are
# small and are taken at once. `value_only` in `bin` keeps nothing.
binary_sums <- function(item_ll, mu, of_row, blocks, par, bin) {
  n <- nrow(mu)
  val <- numeric(n)
  parts <- list()
  best <- Reduce(`+`, lapply(item_ll, binary_row_max))
  x <- bin$grid$x
  for (b in unique(of_row)) {
    rows <- which(of_row == b)
    near <- (mu[rows, , drop = FALSE] - x[1L]) / bin$grid$step
    at <- pmax(pmin(round(near) + 1, length(x)), 1)
    centre <- blocks$centre[b, ]
    log_w <- binary_log_weights(par, bin, blocks$share, centre)
    tilt <- binary_tilt(rows, item_ll, mu, centre, blocks$share, par, bin)
    part <- binary_part(rows, tilt, at, exp(log_w))
    ok <- is.finite(part$val) &
      !part$cut &
      part$total > 1e-280 &
      part$total < 1e280 &
      part$val - best[rows] > 30 - binary_reach^2 / 2
    val[rows] <- part$val
    if (any(ok) && !isTRUE(bin$value_only)) {
      part <- binary_part_rows(part, ok)
      if (20 * length(rows) < n) {
        part <- c(part[c("rows", "joint")], binary_posterior(part, bin))
      }
      parts <- c(parts, list(part))
    }
    if (!all(ok)) {
      part <- binary_log_rows(rows, which(!ok), tilt, log_w, bin)
      val[part$rows] <- part$val
      if (!isTRUE(bin$value_only)) {
        parts <- c(parts, list(part))
      }
    }
  }
  list(val = val, parts = parts)
}

# The log of what the terms of the rows `rows` have besides the table W around
# `centre`: `ll` for each factor, with a column for each of its points, and the
# constant `add` of the row
binary_tilt <- function(rows, item_ll, mu, centre, share, par, bin) {
  off <- mu[rows, , drop = FALSE] - rep(centre, each = length(rows))
  r <- off %*% par$prec
  ll <- lapply(seq_len(bin$q), function(k) {
    z <- bin$grid$x - centre[k]
    item_ll[[k]][rows, , drop = FALSE] +
      outer(r[, k], z) -
      rep(share * z^2 / 2, each = length(rows))
  })
  list(ll = ll, add = -rowSums(off * r) / 2)
}

# The sums over the grid of the rows `rows` with their `tilt` and the table w.
# `at` is the index of a point of each factor near which the sum has its largest
# terms. The terms of a factor are divided by their value there. The tilt alone
# can be very large at the end of the grid, so a division by the largest entry
# could leave nothing of the others. No entry may be above exp(690) after it,
# nor a product over the factors 1 and 2 of three, and `cut` tells where this
# moves the divisor.
binary_part <- function(rows, tilt, at, w) {
  q <- length(tilt$ll)
  at <- matrix(at, ncol = q)
  val <- tilt$add
  cut <- logical(length(rows))
  lik <- vector("list", q)
  for (k in seq_len(q)) {
    ll <- tilt$ll[[k]]
    here <- ll[cbind(seq_along(rows), at[, k])]
    scale <- pmax(here, binary_row_max(ll) - if (q == 3L) 345 else 690)
    cut <- cut | scale > here
    lik[[k]] <- exp(ll - scale)
    val <- val + scale
  }
  sums <- binary_joint(lik, w)
  c(
    list(rows = rows, val = val + log(sums$total), cut = cut, w = w, lik = lik),
    sums
  )
}

# Some of the rows of a part
binary_part_rows <- function(part, keep) {
  if (all(keep)) {
    return(part)
  }
  part$rows <- part$rows[keep]
  part$total <- part$total[keep]
  part$lik <- lapply(part$lik, function(l) l[keep, , drop = FALSE])
  part$joint <- part$joint[keep, , drop = FALSE]
  if (!is.null(part$lik12)) {
    part$lik12 <- part$lik12[keep, , drop = FALSE]
  }
  part
}

# The same sums for the rows `which_rows` of `rows`, one row at a time with the
# log of every term, over the largest. No term can overflow, and one that
# underflows is below exp(-700) of the largest. The entries are `joint` as in
# binary_joint(), and `post` and `cross` as in binary_posterior().
binary_log_rows <- function(rows, which_rows, tilt, log_w, bin) {
  q <- bin$q
  x <- bin$grid$x
  m <- length(x)
  n <- length(which_rows)
  val <- numeric(n)
  joint <- matrix(0, n, m^max(q - 1L, 1L))
  post <- rep(list(matrix(0, n, m)), q)
  cross <- if (length(bin$psi_x) > 0L) matrix(0, n, nrow(bin$pairs))
  for (i in seq_len(n)) {
    term <- tilt$ll[[1L]][which_rows[i], ]
    for (k in seq_len(q)[-1L]) {
      term <- outer(as.numeric(term), tilt$ll[[k]][which_rows[i], ], "+")
    }
    term <- term + log_w
    top <- max(term)
    prob <- exp(term - top)
    total <- sum(prob)
    val[i] <- tilt$add[which_rows[i]] + top + log(total)
    if (isTRUE(bin$value_only)) {
      next
    }
    prob <- matrix(prob / total, ncol = if (q == 1L) 1L else m)
    joint[i, ] <- rowSums(prob)
    if (q == 3L) {
      by_2 <- matrix(joint[i, ], m)
      post[[1L]][i, ] <- rowSums(by_2)
      post[[2L]][i, ] <- colSums(by_2)
    } else {
      post[[1L]][i, ] <- joint[i, ]
    }
    if (q > 1L) {
      post[[q]][i, ] <- colSums(prob)
    }
    if (!is.null(cross)) {
      by_last <- matrix(prob %*% x, m)
      cross[i, ] <- if (q == 2L) {
        sum(x * by_last)
      } else {
        c(
          sum(x * (by_2 %*% x)),
          sum(x * rowSums(by_last)),
          sum(x * colSums(by_last))
        )
      }
    }
  }
  list(
    rows = rows[which_rows],
    val = val,
    joint = joint,
    post = post,
    cross = cross
  )
}

# The log of the weights of the points, with `share` taken off the diagonal of
# the precision matrix and around `centre` (see binary_blocks()). With three
# factors, the points of factors 1 and 2 are one index, with factor 1 the
# fastest.
binary_log_weights <- function(par, bin, share = 0, centre = numeric(bin$q)) {
  m <- bin$grid$points
  q <- bin$q
  z <- lapply(centre, function(c_k) bin$grid$x - c_k)
  prec <- par$prec
  diag(prec) <- diag(prec) - share
  const <- binary_log_const(par, bin)
  if (q == 1L) {
    return(const - prec[1L, 1L] * z[[1L]]^2 / 2)
  }
  if (q == 2L) {
    return(
      const -
        outer(
          prec[1L, 1L] * z[[1L]]^2 / 2,
          prec[2L, 2L] * z[[2L]]^2 / 2,
          "+"
        ) -
        prec[1L, 2L] * outer(z[[1L]], z[[2L]])
    )
  }
  x1 <- rep(z[[1L]], m)
  x2 <- rep(z[[2L]], each = m)
  const -
    prec[1L, 1L] * x1^2 / 2 -
    prec[2L, 2L] * x2^2 / 2 -
    prec[1L, 2L] * x1 * x2 -
    outer(prec[1L, 3L] * x1 + prec[2L, 3L] * x2, z[[3L]]) -
    rep(prec[3L, 3L] * z[[3L]]^2 / 2, each = m^2)
}

# The log of the constant of the normal density times the step of each factor
binary_log_const <- function(par, bin) {
  q <- bin$q
  q * log(bin$grid$step) - q / 2 * log(2 * pi) - par$half_ldet
}

binary_weights <- function(par, bin) {
  exp(binary_log_weights(par, bin))
}

# The sums over the points of the weights w times the factors' terms `lik`, a
# matrix for each factor. `joint` is proportional to the posterior over the
# points of factor 1, or of factors 1 and 2.
binary_joint <- function(lik, w) {
  q <- length(lik)
  lik12 <- NULL
  if (q == 1L) {
    joint <- lik[[1L]] * rep(w, each = nrow(lik[[1L]]))
  } else if (q == 2L) {
    joint <- lik[[1L]] * tcrossprod(lik[[2L]], w)
  } else {
    m <- ncol(lik[[1L]])
    lik12 <- lik[[1L]][, rep(seq_len(m), m), drop = FALSE] *
      lik[[2L]][, rep(seq_len(m), each = m), drop = FALSE]
    joint <- lik12 * tcrossprod(lik[[3L]], w)
  }
  list(total = rowSums(joint), joint = joint, lik12 = lik12)
}

# The posterior of the factors of each pattern, from the output of
# binary_integrate(). `post[[k]]` holds in row r the posterior probabilities of
# the points of factor k for pattern r, and `cross` the posterior means of the
# products eta_k eta_l, one column for each row of bin$pairs. With covariates
# `int` has `parts`, whose rows are put back in their order, and a part can hold
# its posteriors already. The `base` of binary_integrate() gives the same of the
# factors given the covariates.
binary_posterior <- function(int, bin) {
  if (!is.null(int$post)) {
    return(int[c("post", "cross")])
  }
  if (!is.null(int$parts)) {
    by_part <- lapply(int$parts, binary_posterior, bin = bin)
    back <- order(unlist(lapply(int$parts, `[[`, "rows")))
    stack <- function(get) {
      do.call(rbind, lapply(by_part, get))[back, , drop = FALSE]
    }
    cross <- if (!is.null(by_part[[1L]]$cross)) stack(function(p) p$cross)
    post <- lapply(seq_len(bin$q), function(k) stack(function(p) p$post[[k]]))
    return(list(post = post, cross = cross))
  }
  x <- bin$grid$x
  m <- length(x)
  n_p <- nrow(int$joint)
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
# from the division of W by its sum. With covariates M0 is that of the person,
# under the tilted weights. With m = E[eta] - E0[eta], centred covariates x and
# mu = Gamma x,
#   d / d Gamma_kl = (Q m)_k x_l + (what moves with the centre of the factors),
#   d / d psi_kl   = (Q (M - M0 - m mu' - mu m') Q)_kl,
# the second from -eta' Q eta / 2 + eta' Q mu. The centre c = Gamma xbar enters
# through the thresholds tau_j - lambda_j c_k only, whose derivative is T_j:
#   d / d lambda_j has the further term -c_k T_j,
#   d / d Gamma_kl has -xbar_l sum_j lambda_j T_j over the items of factor k.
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
  has_x <- !is.null(bin$gamma0)
  if (has_x) {
    base <- binary_posterior(int$base, bin)
    shift <- binary_post_means(pst, bin) -
      binary_post_means(base, bin)[bin$x_of_pat, , drop = FALSE]
    mu <- binary_means(par, bin)[bin$x_of_pat, , drop = FALSE]
    item$lam <- item$lam - item$tau * rep(par$centre[bin$fac], each = n_p)
  }
  out <- matrix(0, n_p, bin$nx)
  out[, bin$lam_x] <- item$lam[, bin$lam_j]
  out[, bin$tau_x] <- item$tau[, bin$tau_j]
  if (length(bin$psi_x) > 0L) {
    q <- bin$q
    mom <- binary_post_moments(pst, bin)
    if (has_x) {
      mom <- mom - binary_post_moments(base, bin)[bin$x_of_pat, , drop = FALSE]
      for (k in seq_len(q)) {
        for (l in seq_len(q)) {
          i <- (l - 1L) * q + k
          mom[, i] <- mom[, i] - shift[, k] * mu[, l] - mu[, k] * shift[, l]
        }
      }
    } else {
      mom <- mom - rep(binary_grid_moments(int$w, x, q), each = n_p)
    }
    prec <- par$prec
    for (i in seq_along(bin$psi_x)) {
      k <- (bin$psi_m[i] - 1L) %% q + 1L
      l <- (bin$psi_m[i] - 1L) %/% q + 1L
      out[, bin$psi_x[i]] <- mom %*% as.numeric(outer(prec[, k], prec[, l]))
    }
  }
  if (has_x && length(bin$gam_x) > 0L) {
    q <- bin$q
    by_tau <- item$tau * rep(par$lam, each = n_p)
    pull <- shift %*% par$prec
    for (i in seq_along(bin$gam_x)) {
      k <- (bin$gam_m[i] - 1L) %% q + 1L
      l <- (bin$gam_m[i] - 1L) %/% q + 1L
      out[, bin$gam_x[i]] <- pull[, k] *
        bin$x_rows[bin$x_of_pat, l] -
        bin$x_bar[l] * rowSums(by_tau[, bin$items[[k]], drop = FALSE])
    }
  }
  out
}

# The means and the second moments of the factors from the output of
# binary_posterior(): a row for each pattern, and a column for each factor or
# each entry of the q x q matrix
binary_post_means <- function(pst, bin) {
  matrix(unlist(lapply(pst$post, `%*%`, bin$grid$x)), ncol = bin$q)
}

binary_post_moments <- function(pst, bin) {
  q <- bin$q
  n_p <- nrow(pst$post[[1L]])
  mom <- array(0, c(n_p, q, q))
  for (k in seq_len(q)) {
    mom[, k, k] <- pst$post[[k]] %*% bin$grid$x^2
  }
  for (i in seq_len(nrow(bin$pairs))) {
    k <- bin$pairs[i, 1L]
    l <- bin$pairs[i, 2L]
    mom[, k, l] <- mom[, l, k] <- pst$cross[, i]
  }
  matrix(mom, n_p)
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
  fine$grid <- binary_grid(bin$q, 2L * bin$grid$points - 1L, bin$grid$half)
  fine$memo <- new.env(parent = emptyenv())
  binary_loglik(x, bin) - binary_loglik_blocks(x, fine)
}

# The same against a grid of the same step that is 2 wider on each side. Half
# the step does not see a person whose mean given the covariates is near the end
# of the grid.
binary_range_error <- function(x, bin) {
  more <- ceiling(2 / bin$grid$step)
  wide <- bin
  wide$grid <- binary_grid(
    bin$q,
    bin$grid$points + 2L * as.integer(more),
    bin$grid$half + more * bin$grid$step
  )
  wide$memo <- new.env(parent = emptyenv())
  binary_loglik(x, bin) - binary_loglik_blocks(x, wide)
}

# The log-likelihood on a finer or wider grid. With covariates nearly every
# person is a pattern, and with three factors the tables of all of them on such a
# grid take gigabytes, so the patterns are then worked in blocks, and nothing but
# the values is kept.
binary_loglik_blocks <- function(x, bin, size = 200L) {
  bin$value_only <- TRUE
  n_p <- length(bin$n_pat)
  if (is.null(bin$gamma0) || bin$q < 3L || n_p <= size) {
    return(binary_loglik(x, bin))
  }
  total <- 0
  for (rows in split(seq_len(n_p), (seq_len(n_p) - 1L) %/% size)) {
    part <- bin
    x_used <- unique(bin$x_of_pat[rows])
    part$y1 <- bin$y1[rows, , drop = FALSE]
    part$y0 <- bin$y0[rows, , drop = FALSE]
    part$n_pat <- bin$n_pat[rows]
    part$x_rows <- bin$x_rows[x_used, , drop = FALSE]
    part$x_of_pat <- match(bin$x_of_pat[rows], x_used)
    part$memo <- new.env(parent = emptyenv())
    ll <- binary_loglik(x, part)
    if (ll <= -1e40) {
      return(-1e40)
    }
    total <- total + ll
  }
  total
}

# The largest distance of the mean of a factor, given the covariates of a
# person, from the centre of the grid: over all persons, and for each distinct
# row of the covariates
binary_spread <- function(x, bin) {
  max(binary_row_spread(x, bin))
}

binary_row_spread <- function(x, bin) {
  par <- binary_pars(x, bin)
  if (is.null(par)) {
    return(numeric(nrow(bin$x_rows)))
  }
  binary_row_max(abs(binary_means(par, bin)))
}

# The half-width of a wider grid when the means of the factors at the mode x
# leave less than 5 to the end of the grid of the fit, and NULL when the grid is
# wide enough or cannot be wider
binary_wider_half <- function(x, bin) {
  spread <- binary_spread(x, bin)
  half <- binary_grid_half(bin$q, spread)
  if (spread + 5 > bin$grid$half && half > bin$grid$half + 1e-8) half
}

# Warn when the error of the grid at the posterior mode is above 0.05, a change
# of the log-likelihood that can be seen in the marginals. On a grid that is too
# narrow for the covariates half the step moves the value too, so only the
# larger of the two errors gives its warning.
warn_binary_grid <- function(x, bin, limit = 0.05) {
  err <- binary_grid_error(x, bin)
  range_err <- if (is.null(bin$gamma0)) 0 else binary_range_error(x, bin)
  if (abs(range_err) > max(limit, abs(err))) {
    spread <- binary_spread(x, bin)
    cli_warn(
      c(
        "The grid over the factors is too narrow for the covariates of this
         fit.",
        "x" = "At the posterior mode the log-likelihood moves by
               {signif(abs(range_err), 2)} on a wider grid.",
        "x" = "The covariates move the mean of a factor by up to
               {signif(spread, 2)} residual SDs.",
        "i" = "Look for outliers in the covariates."
      ),
      class = "inlavaan_binary_grid"
    )
    err <- range_err
  } else if (!is.finite(err) || abs(err) > limit) {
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
# items. With covariates, the normal density is that given the covariates of the
# person too, and the centre of the factors is added at the end. Last, a uniform
# step of at most half a cell spreads each draw over its cell, which adds step^2
# / 12 to the variance.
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
  has_x <- !is.null(bin$gamma0)
  joint <- if (has_x) binary_stack_joint(int$parts) else int$joint
  pts <- bin$grid$x
  m <- length(pts)
  rows <- split(seq_len(n), bin$pat_of_row)
  point <- integer(n)
  for (r in seq_along(rows)) {
    point[rows[[r]]] <- sample.int(
      ncol(joint),
      length(rows[[r]]),
      replace = TRUE,
      prob = joint[r, ]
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
    mean <- 0
    from <- eta[, given, drop = FALSE]
    if (has_x) {
      mu <- binary_means(par, bin)[bin$x_of_pat[bin$pat_of_row], , drop = FALSE]
      mean <- mu[, q]
      from <- from - mu[, given, drop = FALSE]
    }
    mean <- mean - drop(from %*% par$prec[given, q]) / prec
    last <- -prec / 2 * outer(mean, pts, function(a, b) (b - a)^2)
    if (has_x) {
      last <- last + int$last_ll[bin$pat_of_row, , drop = FALSE]
      last <- exp(last - binary_row_max(last))
    } else {
      last <- exp(last - binary_row_max(last)) *
        int$lik[[q]][bin$pat_of_row, , drop = FALSE]
    }
    cum <- last
    for (i in seq_len(m)[-1L]) {
      cum[, i] <- cum[, i - 1L] + last[, i]
    }
    eta[, q] <- pts[pmin(1L + rowSums(cum < stats::runif(n) * cum[, m]), m)]
  }
  eta <- eta + (stats::runif(n * q) - 0.5) * bin$grid$step
  if (!is.null(par$centre)) {
    eta <- eta + rep(par$centre, each = n)
  }
  eta
}

# The entries `joint` of the parts of a fit with covariates, a row for each
# pattern. The rows of different parts have different scales.
binary_stack_joint <- function(parts) {
  back <- order(unlist(lapply(parts, `[[`, "rows")))
  do.call(rbind, lapply(parts, `[[`, "joint"))[back, , drop = FALSE]
}
