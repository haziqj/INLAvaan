# The posterior predictive p-value (PPP) and the DIC of a binary factor model
# (R/binary-kernels.R), from the posterior draws of the fit.
#
# The PPP checks the covariances of the items, as the PPP of a continuous fit
# does. The margins of the items are left out, because the thresholds fit them.
# For items j < l, let c_jl be the sample covariance of the two 0/1 items,
# C_jl(x) the covariance under the model at a draw x, and
#   z_jl(y, x) = sqrt(n) (c_jl - C_jl(x)) / sqrt(v_jl(x)),
# with v_jl the variance of (y_j - P_j)(y_l - P_l) under the model. The
# discrepancy is the quadratic form
#   T(y, x) = z' W^-1 z,
# with W the correlation matrix of the z under the model at the centre of the
# posterior. It is a limited-information chi-square, like M2 (Maydeu-Olivares
# and Joe 2005) and the statistics of weighted least squares. Each draw gives
# one replicate data set, and the PPP is the share of draws with
# T(y_rep, x) >= T(y, x).
#
# The plain sum of Pearson's X2 over the two-way tables, as in blavaan 0.6-1, had
# almost no power in simulations of factor models with 10 binary items and n of
# 200 to 1,000. It counts the noise in the margin of an item once for each pair
# of the item.
#
# A pair with an expected count below 1 in a cell is left out of T. Its z is far
# from normal, and the simulated W is not exact there.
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

# A root of the inverse of W: T = sum((z %*% root)^2). W is the correlation
# matrix of the products (y_j - P_j)(y_l - P_l), from persons simulated at the
# parameters `par`. These persons are no part of the replicates, so an error in W
# weighs the data and the replicates alike. The small ridge keeps W away from
# singular when two pairs are almost the same.
binary_pair_root <- function(par, bin, pairs, n_sim = 20000L) {
  n_sim <- max(n_sim, 10L * nrow(pairs))
  chunk <- 5000L
  n_chunk <- ceiling(n_sim / chunk)
  p1 <- drop(pnorm(par$tau, lower.tail = FALSE))
  if (par$link == "logit") {
    x <- binary_grid(1L)$x
    w <- exp(-x^2 / 2)
    p1 <- drop(crossprod(binary_item_curves(par, x)[[1L]], w / sum(w)))
  }
  total <- numeric(nrow(pairs))
  cross <- 0
  for (i in seq_len(n_chunk)) {
    y <- binary_draw_items(binary_draw_prior(par, bin, chunk), par, bin$fac)
    y <- y - rep(p1, each = chunk)
    u <- y[, pairs[, 1L], drop = FALSE] * y[, pairs[, 2L], drop = FALSE]
    total <- total + colSums(u)
    cross <- cross + crossprod(u)
  }
  n_all <- n_chunk * chunk
  v <- cross / n_all - tcrossprod(total / n_all)
  s <- sqrt(pmax(diag(v), 1e-12))
  w <- v / tcrossprod(s)
  diag(w) <- 1.01
  backsolve(chol(w), diag(nrow(w)))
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
# approximation of the posterior. Returns list(ppp, ppp_pairs, dic, skipped),
# with ppp_pairs the PPP of each pair of items, and skipped the reason for a
# measure that could not be computed.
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
  cli_env = NULL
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
    # At the first draw when the centre itself is not admissible
    centre <- binary_pars(x_hat, bin) %||% binary_pars(x_samp[1L, ], bin)
    least <- apply(binary_pair_probs(centre, bin, pairs, grid), 1L, min)
    used <- which(n * least >= 1)
    if (length(used) == 0L) {
      used <- seq_len(nrow(pairs))
    }
    root <- binary_pair_root(centre, bin, pairs[used, , drop = FALSE])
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
    }
    z_obs[i, ] <- binary_pair_z(count, prob, n)
    z_rep[i, ] <- binary_pair_z(binary_pair_counts(y_rep, pairs), prob, n)
  }

  out <- list()
  no_draw <- "No posterior draw could be scored."
  if (ppp) {
    stat <- function(z) rowSums((z[, used, drop = FALSE] %*% root)^2)
    out$ppp <- ppp_mean(as.numeric(stat(z_rep) >= stat(z_obs)))
  }
  if (ppp && is.na(out$ppp)) {
    out$ppp <- NULL
    out$skipped <- c(ppp = no_draw)
  } else if (ppp) {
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
