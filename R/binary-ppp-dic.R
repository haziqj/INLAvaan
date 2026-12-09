# The posterior predictive p-value (PPP) and the DIC of a binary factor model
# (R/binary-kernels.R), from the posterior draws of the fit.
#
# The PPP is a posterior predictive check with the M2 statistic of
# Maydeu-Olivares and Joe (2005, 2006) as its discrepancy. M2 is the VCF Wald
# test of Jamil, Moustaki and Skinner (2025, BJMSP, eq. 33). Its moments are the
# margins of the p items and the (1, 1) cells of the p (p - 1) / 2 pairs, S in
# all. With e = m(y) - pi(x) the residuals of the moments,
#   T(y, x) = n e' C2 e,  C2 = S2^-1 - S2^-1 D (D' S2^-1 D)^-1 D' S2^-1,
# where S2 is the covariance of the moments of one person and D = d pi / d x,
# both at the posterior mode. C2 is fixed, so T is a fixed quadratic form, and
# it has no weight in the directions the parameters fit. Each draw gives one
# replicate data set, and the PPP is the share of draws with
# T(y_rep, x) >= T(y, x). M2 itself, n e' C2 e at the mode, is also reported,
# with S - m degrees of freedom and its chi-square p-value.
#
# S2 needs moments of up to four items. The items are independent given the
# factors, so each is a sum over points of the factors of products of item
# curves: a grid for one to three factors, and 20,000 factor vectors drawn with a
# fixed seed for more. The moments pi(x) themselves come from the grid of the
# pairs (binary_pair_probs()), for any number of factors.
#
# In a study of 17 designs with 200 data sets each (2026-12-09), M2 kept its
# level and had the most power, against the Pearson form n e' diag(pi)^-1 e and
# against a weighted sum of residual covariances with a simulated weight. As a
# PPP the Pearson form had no power. So had the plain sum of Pearson's X2 over
# the two-way tables of blavaan 0.6-1, which counts the noise in the margin of
# an item once for each pair of the item.
#
# With missing items, the pairs that were observed need not look like the
# population when the data are missing at random, so counts of the observed
# pairs would show misfit of a true model. Each draw therefore completes the
# data: it draws the factors of each person given the observed items, and the
# missing items given the factors (Gelman et al. 2005). The completed data are
# compared with a complete replicate.
#
# The DIC is that of a continuous fit (see score_draws()), with the factors
# integrated out: D(x) = -2 log p(y | x), which has no term for the factor
# scores. It needs the grid, and so at most three factors.

# The number of draws whose log-likelihood is taken with two or three factors.
# One takes 3 ms with two factors and 40 ms with three (n = 1,000, 5 items for
# each factor).
binary_dic_draws <- 250L

## ----- Pairs of items --------------------------------------------------------

# The probabilities of the items at the points of the grid, as a points x items
# matrix for each category, the second one first
binary_item_curves <- function(par, x) {
  slope <- par$scale / par$sig
  lin <- outer(x, slope * par$lam) - rep(slope * par$tau, each = length(x))
  list(
    exp(binary_item_lp(lin, par$link)),
    exp(binary_item_lp(lin, par$link, lower = FALSE))
  )
}

# The model probabilities of the four cells of each pair of items, as a pairs x
# 4 matrix with columns 11, 10, 01 and 00. `pairs` is a two-column matrix of
# items j < l. Two items of one factor need one sum over the grid, and two items
# of different factors a double sum, so this works for any number of factors.
binary_pair_probs <- function(par, bin, pairs, grid = binary_grid(2L)) {
  x <- grid$x
  curve <- binary_item_curves(par, x)
  psi <- chol2inv(chol(par$prec))
  cells <- list(c(1L, 1L), c(1L, 2L), c(2L, 1L), c(2L, 2L))
  out <- lapply(cells, function(cell) matrix(0, bin$p, bin$p))
  for (k in seq_len(bin$q)) {
    for (l in k:bin$q) {
      jk <- bin$items[[k]]
      jl <- bin$items[[l]]
      if (k == l) {
        w <- exp(-x^2 / 2)
        w <- w / sum(w)
      } else {
        rho <- psi[k, l]
        w <- exp(
          -(outer(x^2, x^2, "+") - 2 * rho * outer(x, x)) / (2 * (1 - rho^2))
        )
        w <- w / sum(w)
      }
      for (i in seq_along(cells)) {
        a <- curve[[cells[[i]][1L]]][, jk, drop = FALSE]
        b <- curve[[cells[[i]][2L]]][, jl, drop = FALSE]
        val <- if (k == l) crossprod(a, w * b) else crossprod(a, w %*% b)
        out[[i]][jk, jl] <- val
        if (k != l) {
          # Cell (a, b) of items (j, l) is cell (b, a) of items (l, j)
          out[[c(1L, 3L, 2L, 4L)[i]]][jl, jk] <- t(val)
        }
      }
    }
  }
  do.call(cbind, lapply(out, function(m) m[pairs]))
}

# The counts of the same cells, from a persons x items matrix of 0 and 1
binary_pair_counts <- function(y, pairs) {
  n11 <- crossprod(y)
  n1 <- diag(n11)
  both <- n11[pairs]
  first <- n1[pairs[, 1L]]
  second <- n1[pairs[, 2L]]
  cbind(both, first - both, second - both, nrow(y) - first - second + both)
}

# The standardised residual covariance of each pair, from the counts of n persons
# and the probabilities of the model. The variance has a floor for a pair with
# loadings near 1, where it can underflow to 0.
binary_pair_z <- function(count, prob, n) {
  covariance <- function(cell) {
    cell[, 1L] - (cell[, 1L] + cell[, 2L]) * (cell[, 1L] + cell[, 3L])
  }
  p1 <- prob[, 1L] + prob[, 2L]
  p2 <- prob[, 1L] + prob[, 3L]
  model <- covariance(prob)
  v <- prob[, 1L] *
    ((1 - p1) * (1 - p2))^2 +
    prob[, 2L] * ((1 - p1) * p2)^2 +
    prob[, 3L] * (p1 * (1 - p2))^2 +
    prob[, 4L] * (p1 * p2)^2 -
    model^2
  sqrt(n) * (covariance(count / n) - model) / sqrt(pmax(v, 1e-12))
}

## ----- M2 --------------------------------------------------------------------

# The points of the factors and their weights for the covariance of the moments.
# A grid for one to three factors, and draws with a fixed seed for more, which
# leave the random number stream of the session as it was.
binary_m2_points <- function(par, bin) {
  q <- bin$q
  psi <- chol2inv(chol(par$prec))
  if (q <= 3L) {
    x <- binary_grid(q, c(121L, 61L, 31L)[q])$x
    eta <- as.matrix(expand.grid(rep(list(x), q)))
    w <- exp(-rowSums((eta %*% par$prec) * eta) / 2)
    return(list(eta = unname(eta), w = w / sum(w)))
  }
  seed <- if (exists(".Random.seed", envir = globalenv())) {
    get(".Random.seed", envir = globalenv())
  }
  on.exit(
    if (is.null(seed)) {
      rm(".Random.seed", envir = globalenv())
    } else {
      assign(".Random.seed", seed, envir = globalenv())
    }
  )
  set.seed(20261209L)
  n_draw <- 20000L
  list(
    eta = matrix(rnorm(n_draw * q), n_draw) %*% chol(psi),
    w = rep(1 / n_draw, n_draw)
  )
}

# The covariance of the S moments of one person at the parameters `par`. A sum
# over the points of products of moments gives the moment of the union of two
# sets of items when they share no item. The entries whose sets share an item
# are set apart: a moment with itself, a margin with a pair that holds it, and
# two pairs with one item in common (a moment of three items).
binary_m2_sigma <- function(par, bin, pairs) {
  p <- bin$p
  pts <- binary_m2_points(par, bin)
  slope <- par$scale / par$sig
  s <- p + nrow(pairs)
  E <- matrix(0, s, s)
  mom <- numeric(s)
  tri <- array(0, c(p, p, p))
  for (rows in split(seq_along(pts$w), ceiling(seq_along(pts$w) / 5000L))) {
    g <- length(rows)
    w <- pts$w[rows]
    lin <- pts$eta[rows, bin$fac, drop = FALSE] *
      rep(slope * par$lam, each = g) -
      rep(slope * par$tau, each = g)
    P <- exp(binary_item_lp(lin, par$link))
    M <- cbind(
      P,
      P[, pairs[, 1L], drop = FALSE] * P[, pairs[, 2L], drop = FALSE]
    )
    E <- E + crossprod(M, w * M)
    mom <- mom + colSums(w * M)
    for (k in seq_len(p)) {
      tri[,, k] <- tri[,, k] + crossprod(P, (w * P[, k]) * P)
    }
  }
  for (k in seq_len(p)) {
    at <- which(pairs[, 1L] == k | pairs[, 2L] == k)
    other <- ifelse(pairs[at, 1L] == k, pairs[at, 2L], pairs[at, 1L])
    E[p + at, p + at] <- tri[other, other, k]
    E[k, p + at] <- E[p + at, k] <- mom[p + at]
  }
  diag(E) <- mom
  E - tcrossprod(mom)
}

# The moments of the model at x: the margins, then the (1, 1) cells of the
# pairs. A margin is read from the first pair that holds its item.
binary_m2_moments <- function(x, bin, pairs, grid) {
  prob <- binary_pair_probs(binary_pars(x, bin), bin, pairs, grid)
  binary_m2_from_probs(prob, bin$p, pairs)
}
binary_m2_from_probs <- function(prob, p, pairs) {
  first <- match(seq_len(p), pairs[, 1L])
  second <- match(seq_len(p), pairs[, 2L])
  margin <- ifelse(
    is.na(first),
    prob[second, 1L] + prob[second, 3L],
    prob[first, 1L] + prob[first, 2L]
  )
  c(margin, prob[, 1L])
}

# The observed moments of a persons x items matrix of 0 and 1
binary_m2_observed <- function(y, pairs) {
  c(colMeans(y), (crossprod(y) / nrow(y))[pairs])
}

# The weight of M2 at the parameters x, as the Cholesky factor U of S2 and an
# orthonormal basis Q of U^-T D, so that n e' C2 e = n |(I - QQ') U^-T e|^2.
# D is taken by central differences of the moments (one-sided where a step
# leaves the parameter space). Returns NULL when the moments have no degrees of
# freedom left.
binary_m2_weight <- function(x, bin, pairs, grid) {
  par <- binary_pars(x, bin)
  sigma <- binary_m2_sigma(par, bin, pairs)
  U <- tryCatch(chol(sigma), error = function(e) NULL)
  if (is.null(U)) {
    U <- chol(sigma + diag(1e-10 * max(diag(sigma)), nrow(sigma)))
  }
  m0 <- binary_m2_moments(x, bin, pairs, grid)
  h <- 1e-5
  D <- vapply(
    seq_along(x),
    function(k) {
      up <- replace(x, k, x[k] + h)
      dn <- replace(x, k, x[k] - h)
      ok_up <- !is.null(binary_pars(up, bin))
      ok_dn <- !is.null(binary_pars(dn, bin))
      if (ok_up && ok_dn) {
        (binary_m2_moments(up, bin, pairs, grid) -
          binary_m2_moments(dn, bin, pairs, grid)) /
          (2 * h)
      } else if (ok_up) {
        (binary_m2_moments(up, bin, pairs, grid) - m0) / h
      } else {
        (m0 - binary_m2_moments(dn, bin, pairs, grid)) / h
      }
    },
    numeric(length(m0))
  )
  A <- backsolve(U, D, transpose = TRUE)
  qa <- qr(A)
  df <- length(m0) - qa$rank
  if (df < 1L) {
    return(NULL)
  }
  Q <- qr.Q(qa)[, seq_len(qa$rank), drop = FALSE]
  list(U = U, Q = Q, df = df)
}

# n e' C2 e for each column e of `e`
binary_m2_stat <- function(weight, e, n) {
  r <- backsolve(weight$U, as.matrix(e), transpose = TRUE)
  r <- r - weight$Q %*% crossprod(weight$Q, r)
  n * colSums(r^2)
}

## ----- Data ------------------------------------------------------------------

# The factors of n persons from the population
binary_draw_prior <- function(par, bin, n) {
  matrix(rnorm(n * bin$q), n) %*% chol(chol2inv(chol(par$prec)))
}

# Items (0 and 1) of persons with factors eta
binary_draw_items <- function(eta, par, fac) {
  n <- nrow(eta)
  p <- length(fac)
  e <- if (par$link == "logit") {
    stats::rlogis(n * p) / par$scale
  } else {
    rnorm(n * p)
  }
  ystar <- eta[, fac, drop = FALSE] *
    rep(par$lam, each = n) +
    matrix(e, n) * rep(par$sig, each = n)
  1 * (ystar > rep(par$tau, each = n))
}

## ----- One pass over the draws -----------------------------------------------

# The mean log-likelihood over all the draws, from its values `ll` at the first
# draws. `quad` is the log of the Gaussian approximation of the posterior at
# every draw. It follows the log-likelihood closely and costs nothing, so the
# mean of ll is moved by what the first draws miss of the mean of quad (a
# control variate).
binary_mean_loglik <- function(ll, quad) {
  some <- quad[seq_along(ll)]
  ok <- is.finite(ll) & ll > -1e40
  if (!any(ok)) {
    return(NA_real_) # nocov
  }
  if (length(ll) == length(quad) || sum(ok) < 20L) {
    return(mean(ll[ok]))
  }
  slope <- stats::cov(ll[ok], some[ok]) / stats::var(some[ok])
  mean(ll[ok]) + slope * (mean(quad) - mean(some[ok]))
}

# The PPP and the DIC of a binary fit. `bin` is the kernel of the fit, x_samp
# and theta_samp its draws, x_hat the parameters at the centre of the
# approximation (the plug-in of the DIC), and mode and Omega the Gaussian
# approximation of the posterior, x_mode the parameters at the mode (the
# weight of M2). Returns list(ppp, ppp_pairs, m2, dic, skipped), with ppp_pairs
# the PPP of each pair of items, m2 the M2 statistic at the mode (complete data
# only), and skipped the reason for a measure that could not be computed.
binary_score_draws <- function(
  bin,
  lavmodel,
  lavdata,
  x_samp,
  theta_samp,
  x_hat,
  mode,
  Omega,
  ppp = TRUE,
  dic = TRUE,
  cli_env = NULL,
  x_mode = x_hat
) {
  # With three or more factors, a draw can have a Psi that is not positive
  # definite. Such draws are left out. When few others remain, the measures
  # would rest on a handful of draws, so there are none.
  ok <- binary_admissible(x_samp, bin)
  n_bad <- sum(!ok)
  if (mean(ok) < 0.1) {
    asked <- c("ppp", "dic")[c(ppp, dic)]
    reason <- paste(
      n_bad,
      "of",
      length(ok),
      "posterior draws have a factor correlation matrix that is not positive",
      "definite."
    )
    cli_warn(
      c(
        "Skipping {.val {asked}}.",
        "x" = "{reason}",
        "i" = "Fit the model again with
               {.code control = list(cor_map = \"xcpc\")}."
      ),
      class = "inlavaan_binary_draws"
    )
    return(list(skipped = stats::setNames(rep(reason, length(asked)), asked)))
  }
  if (n_bad > 0L) {
    cli_warn(
      "{n_bad} of {length(ok)} posterior draws have a factor correlation matrix
       that is not positive definite, and are left out of the fit measures.",
      class = "inlavaan_binary_draws"
    )
    x_samp <- x_samp[ok, , drop = FALSE]
    theta_samp <- theta_samp[ok, , drop = FALSE]
  }
  nsamp <- nrow(x_samp)
  missing_items <- any(bin$y1 + bin$y0 == 0)
  # The log-likelihood and the completed data need the grid
  if (!is.null(bin$alt) && dic) {
    bin_grid <- binary_setup(lavmodel, lavdata, NULL, bin$link)
  } else {
    bin_grid <- bin
  }
  n_grid <- if (bin$q == 1L) nsamp else min(nsamp, binary_dic_draws)
  n_ppp <- if (!ppp) {
    0L
  } else if (missing_items) {
    n_grid
  } else {
    nsamp
  }

  if (ppp) {
    pairs <- which(upper.tri(diag(bin$p)), arr.ind = TRUE)
    seen <- rowSums(bin$y1 + bin$y0)[bin$pat_of_row] > 0
    y <- bin$y1[bin$pat_of_row, , drop = FALSE]
    gap <- (y + bin$y0[bin$pat_of_row, , drop = FALSE]) == 0
    n <- sum(seen)
    # At least as fine as the grid of the fit, which the user may have refined
    points <- if (is.null(bin$alt)) bin$grid$points
    grid <- binary_grid(2L, max(121L, points))
    z_obs <- z_rep <- matrix(NA_real_, n_ppp, nrow(pairs))
    t_obs <- t_rep <- rep(NA_real_, n_ppp)
    # At the first draw when the mode itself is not admissible
    if (is.null(binary_pars(x_mode, bin))) {
      x_mode <- x_samp[1L, ] # nocov
    }
    weight <- binary_m2_weight(x_mode, bin, pairs, grid)
  }
  ll <- if (dic) numeric(n_grid)
  for (i in seq_len(max(n_ppp, length(ll)))) {
    if (!is.null(cli_env)) {
      cli_progress_update(.envir = cli_env) # nocov
    }
    if (i <= length(ll)) {
      ll[i] <- binary_loglik(x_samp[i, ], bin_grid)
    }
    if (i > n_ppp) {
      next
    }
    par <- binary_pars(x_samp[i, ], bin)
    prob <- binary_pair_probs(par, bin, pairs, grid)
    if (missing_items) {
      eta <- binary_draw_eta(x_samp[i, ], bin_grid)
      y[gap] <- binary_draw_items(eta, par, bin$fac)[gap]
    }
    y_rep <- binary_draw_items(binary_draw_prior(par, bin, n), par, bin$fac)
    if (i == 1L || missing_items) {
      count <- binary_pair_counts(y[seen, , drop = FALSE], pairs)
      m_obs <- binary_m2_observed(y[seen, , drop = FALSE], pairs)
    }
    z_obs[i, ] <- binary_pair_z(count, prob, n)
    z_rep[i, ] <- binary_pair_z(binary_pair_counts(y_rep, pairs), prob, n)
    if (!is.null(weight)) {
      m_model <- binary_m2_from_probs(prob, bin$p, pairs)
      both <- cbind(m_obs, binary_m2_observed(y_rep, pairs)) - m_model
      t_draw <- binary_m2_stat(weight, both, n)
      t_obs[i] <- t_draw[1L]
      t_rep[i] <- t_draw[2L]
    }
  }

  out <- list()
  no_draw <- "No posterior draw could be scored."
  if (ppp && is.null(weight)) {
    out$skipped <- c(
      ppp = paste(
        "The model has as many parameters as the margins and pairs of the",
        "items it is checked against, so M2 has no degrees of freedom."
      )
    )
  } else if (ppp) {
    out$ppp <- ppp_mean(as.numeric(t_rep >= t_obs))
    # M2 at the mode needs the observed items of every person
    if (!missing_items) {
      m_mode <- binary_m2_moments(x_mode, bin, pairs, grid)
      m2 <- binary_m2_stat(weight, m_obs - m_mode, n)
      out$m2 <- list(
        stat = m2,
        df = weight$df,
        pvalue = stats::pchisq(m2, weight$df, lower.tail = FALSE)
      )
    }
  }
  if (ppp && !is.null(out[["ppp"]]) && is.na(out[["ppp"]])) {
    out$ppp <- NULL
    out$m2 <- NULL
    out$skipped <- c(ppp = no_draw)
  }
  if (ppp) {
    items <- lavdata@ov.names[[1L]]
    out$ppp_pairs <- data.frame(
      item1 = items[pairs[, 1L]],
      item2 = items[pairs[, 2L]],
      ppp = colMeans(abs(z_rep) >= abs(z_obs))
    )
  }
  if (dic) {
    dev <- sweep(theta_samp, 2L, as.numeric(mode))
    quad <- -rowSums((dev %*% solve(Omega)) * dev) / 2
    Dbar <- -2 * binary_mean_loglik(ll, quad)
    Dhat <- -2 * binary_loglik(x_hat, bin_grid)
    pD <- Dbar - Dhat
    if (is.na(Dbar) || Dhat >= 1e40) {
      reason <- "The DIC has no log-likelihood at the centre of the posterior."
      out$skipped <- c(out$skipped, dic = reason)
    } else {
      out$dic <- list(
        dic = Dbar + pD,
        Dbar = Dbar,
        Dhat = Dhat,
        pD = pD,
        loglik_samp = ll
      )
    }
  }
  out
}
