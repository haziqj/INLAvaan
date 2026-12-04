# The map of the correlation blocks (control entry `cor_map`, see
# inlavaan_control()). With "tanh" each free correlation is the tanh of its own
# coordinate, as up to INLAvaan 0.4.2, and a block of correlations can leave the
# positive definite (PD) set. With "xcpc" (default) each block of two or more
# free correlations goes through the extended CPC map, a bijection from R^m onto
# the PD correlation matrices with the zero pattern of the model.
#
# A block is a connected part of the graph of free covariances of one matrix
# (Theta or Psi) in one group or level. A block of one pair keeps the tanh map,
# which is what xcpc gives for one pair. The correlations that the model does
# not name stay exact zeros.
#
# The map. Order the variables of a block by a maximum cardinality search, so
# that a chordal pattern (every dense block among them) needs no solved entry.
# Build a lower-triangular factor U row by row. A free entry is the
# stick-breaking of the CPC map,
#   U_ij = tanh(z_ij) * prod over free k < j of row i of sech(z_ik),
# the diagonal is U_ii = prod over the free entries of row i of sech(z_ik), and
# an entry that is a structural zero of R but not of U is solved so that rows i
# and j of U are orthogonal:
#   U_ij = -sum_{k < j} U_ik U_jk / U_jj.
# Then R = cov2cor(U U'). Each row of U is the row of a unit lower-triangular
# factor T (T_ii = 1, free entries T_ij = sinh(z_ij) times the product of
# cosh(z_ik) over the free entries to its right) scaled by U_ii. The scaling
# does not change R, keeps every free entry and diagonal in [0, 1], and so does
# not overflow where the T form does. The log Jacobian is closed form:
#   log |det(d rho / d z)| = -sum_i c_i log s_i + sum_k a_k log cosh(z_k).
# Here s_i is the norm of row i of U. c_i is the number of free entries in
# column i, plus, when row i has free entries, their number plus 2. a_k is the
# rank of entry k in its row (from the left) minus c of its row. A row of a
# chordal block has unit norm, so there the first sum is zero.
#
# Gradients come in reverse mode (cor_block_pull()), at about the cost of the
# map itself, from the state that the forward map keeps.

## ----- Blocks of a parameter table -----------------------------------------

# The blocks of free correlations of `pt` that take the xcpc map, or NULL when
# there are none. A block keeps the tanh map when one of its correlations is
# held equal to another parameter, is named in a constraint, belongs to a wiggle
# set, or when a covariance between two of its variables is fixed at a value
# other than zero. A model with composites or random slopes keeps the tanh map
# for every block.
cor_map_spec <- function(pt, random_slopes = FALSE) {
  if (isTRUE(random_slopes) || any(pt$op == "<~")) {
    return(NULL)
  }
  npt <- length(pt$free)
  blk <- if ("level" %in% names(pt)) partable_block_index(pt) else pt$group
  is_cov_mat <- grepl("theta_cov|psi_cov|theta_cor|psi_cor", pt$mat)
  is_free <- pt$free > 0L
  cand <- which(is_free & is_cov_mat & pt$op == "~~" & pt$lhs != pt$rhs)
  if (length(cand) < 2L) {
    return(NULL)
  }
  kind <- ifelse(grepl("^theta", pt$mat), "theta", "psi")

  # Rows that cannot take the map
  shared <- is_free & (duplicated(pt$free) | duplicated(pt$free, fromLast = TRUE))
  labels <- pt$label %||% rep("", npt)
  con_rows <- pt$op %in% c("==", "<", ">")
  con_text <- paste(pt$lhs[con_rows], pt$rhs[con_rows])
  in_con <- labels != "" &
    vapply(
      labels,
      function(l) {
        l != "" && any(grepl(paste0("\\b", l, "\\b"), con_text, perl = TRUE))
      },
      logical(1)
    )
  anchor <- pt$wiggle_anchor %||% integer(npt)
  in_wiggle <- anchor > 0L | seq_len(npt) %in% anchor
  bad_row <- shared | in_con | in_wiggle

  # Fixed covariances other than zero, by matrix and block
  fixed_nz <- which(
    !is_free & is_cov_mat & pt$op == "~~" & pt$lhs != pt$rhs & pt$parstart != 0
  )

  thidx <- integer(npt)
  thidx[which(is_free)] <- seq_len(sum(is_free))
  key <- paste(kind[cand], blk[cand])
  blocks <- list()
  for (k in unique(key)) {
    r <- cand[key == k]
    vars <- unique(c(rbind(pt$lhs[r], pt$rhs[r])))
    a <- match(pt$lhs[r], vars)
    b <- match(pt$rhs[r], vars)
    comp <- graph_components(length(vars), a, b)
    for (cc in unique(comp)) {
      re <- r[comp[a] == cc]
      if (length(re) < 2L || any(bad_row[re])) {
        next
      }
      # The variables in a fixed order by name (locale-free), so that the
      # coordinates of the map, and the approximation in them, do not depend
      # on the order of the model syntax
      v <- sort(vars[comp == cc], method = "radix")
      fz <- fixed_nz[
        kind[fixed_nz] == kind[re[1L]] &
          blk[fixed_nz] == blk[re[1L]] &
          pt$lhs[fixed_nz] %in% v &
          pt$rhs[fixed_nz] %in% v
      ]
      if (length(fz) > 0L) {
        next
      }
      ia <- match(pt$lhs[re], v)
      ib <- match(pt$rhs[re], v)
      i <- pmax(ia, ib)
      j <- pmin(ia, ib)
      ord <- order(j, i)
      re <- re[ord]
      b_spec <- cor_block_setup(length(v), i[ord], j[ord])
      b_spec$rows <- re
      b_spec$idx_unp <- thidx[re]
      b_spec$idx_pk <- pt$free[re]
      b_spec$vars <- v
      blocks[[length(blocks) + 1L]] <- b_spec
    }
  }
  if (length(blocks) == 0L) {
    return(NULL)
  }
  list(
    blocks = blocks,
    rows = unlist(lapply(blocks, `[[`, "rows")),
    idx_pk = unlist(lapply(blocks, `[[`, "idx_pk"))
  )
}

# Connected parts of a graph on n vertices with edges (a, b), as a part label
# per vertex
graph_components <- function(n, a, b) {
  comp <- seq_len(n)
  repeat {
    old <- comp
    for (e in seq_along(a)) {
      lo <- min(comp[a[e]], comp[b[e]])
      comp[comp == comp[a[e]] | comp == comp[b[e]]] <- lo
    }
    if (identical(comp, old)) {
      break
    }
  }
  comp
}

# The names of the rows that take the xcpc map, which the warm start of update()
# compares (the internal coordinates of these rows depend on the map)
cor_map_stamp <- function(pt) {
  spec <- attr(pt, "cor_map")
  if (is.null(spec)) character(0) else pt$names[spec$rows]
}

## ----- One block: the pattern and its fixed indices ---------------------------

# Everything about a block of d variables with free pairs (i, j), i > j, in the
# order of the correlations (column-major in the lower triangle), that does not
# depend on the coordinates. The variables are ordered by a maximum cardinality
# search, whose reverse is a perfect elimination order of a chordal pattern.
cor_block_setup <- function(d, i, j) {
  m <- length(i)
  free <- matrix(FALSE, d, d)
  free[cbind(i, j)] <- TRUE
  free[cbind(j, i)] <- TRUE
  edge <- matrix(0L, d, d)
  edge[cbind(i, j)] <- seq_len(m)
  edge[cbind(j, i)] <- seq_len(m)
  perm <- rev(mcs_order(free))
  f <- free[perm, perm, drop = FALSE]
  e <- edge[perm, perm, drop = FALSE]

  # The free entries in the order of a row-major visit of the lower triangle
  # of U, and the solved entries that are not structurally zero
  vis <- fi <- fj <- integer(0)
  solved <- list()
  nz <- diag(TRUE, d)
  for (r in seq_len(d)[-1L]) {
    for (cl in seq_len(r - 1L)) {
      if (f[r, cl]) {
        vis <- c(vis, e[r, cl])
        fi <- c(fi, r)
        fj <- c(fj, cl)
        nz[r, cl] <- TRUE
      } else if (cl > 1L) {
        kk <- seq_len(cl - 1L)
        if (any(nz[r, kk] & nz[cl, kk])) {
          nz[r, cl] <- TRUE
          solved[[length(solved) + 1L]] <- c(r, cl)
        }
      }
    }
  }
  pos <- as.integer(stats::ave(seq_len(m), fi, FUN = seq_along))
  first <- seq_len(m) - pos + 1L
  n_free <- tabulate(fi, d)
  n_col <- tabulate(fj, d)
  cc <- n_col + ifelse(n_free > 0L, n_free + 2L, 0L)
  m_row <- matrix(0, d, m)
  m_row[cbind(fi, seq_len(m))] <- 1
  m_inc <- m_row
  m_inc[cbind(fj, seq_len(m))] <- m_inc[cbind(fj, seq_len(m))] + 1
  lin_diag <- (seq_len(d) - 1L) * (d + 1L) + 1L
  list(
    d = d,
    m = m,
    perm = perm,
    vis = vis,
    fi = fi,
    fj = fj,
    lin_free = (fj - 1L) * d + fi,
    lin_free_t = (fi - 1L) * d + fj,
    lin_diag = lin_diag,
    lin_diag_fi = lin_diag[fi],
    lin_ij = cbind(fi, fj),
    solved = solved,
    pos = pos,
    first = first,
    last = first + n_free[fi] - 1L,
    cc = cc,
    a = pos - cc[fi],
    m_row = m_row,
    m_inc = m_inc,
    chordal = length(solved) == 0L
  )
}

# Maximum cardinality search. For a chordal graph, the reverse of the visiting
# order is a perfect elimination order.
mcs_order <- function(free) {
  d <- nrow(free)
  weight <- integer(d)
  done <- logical(d)
  ord <- integer(d)
  for (k in seq_len(d)) {
    cand <- which(!done)
    v <- cand[which.max(weight[cand])]
    ord[k] <- v
    done[v] <- TRUE
    nb <- free[v, ] & !done
    weight[nb] <- weight[nb] + 1L
  }
  ord
}

## ----- One block: forward map, gradient and inverse ---------------------------

log_cosh <- function(z) {
  az <- abs(z)
  az + log1p(exp(-2 * az)) - 0.6931471805599453
}

# The forward map of one block at its coordinates z (in the order of the
# correlations). Returns the correlations `rho` (same order), the log Jacobian
# `ldj`, and the state that cor_block_pull() needs.
cor_block_fwd <- function(z, b) {
  d <- b$d
  zv <- z[b$vis]
  tz <- tanh(zv)
  # log(cosh()) is exact and fast up to |z| of about 710, where cosh()
  # overflows
  lc <- log(cosh(zv))
  if (any(lc == Inf)) {
    lc <- log_cosh(zv)
  }
  # The sum of lc over the free entries to the left in the same row
  cs <- cumsum(lc)
  left <- cs - lc - c(0, cs)[b$first]
  p_left <- exp(-left)
  row_lc <- as.vector(b$m_row %*% lc)
  u_diag <- exp(-row_lc)
  U <- diag(u_diag, d)
  U[b$lin_free] <- tz * p_left
  S <- if (b$chordal) {
    # Every row of U has unit norm (stick-breaking), so R = U U'
    tcrossprod(U)
  } else {
    for (s in b$solved) {
      r <- s[1L]
      cl <- s[2L]
      kk <- seq_len(cl - 1L)
      U[r, cl] <- -sum(U[r, kk] * U[cl, kk]) / U[cl, cl]
    }
    tcrossprod(U)
  }
  if (b$chordal) {
    s2 <- s <- rep(1, d)
    rho_vis <- S[b$lin_free]
    ldj <- sum(b$a * lc)
  } else {
    s2 <- S[b$lin_diag]
    s <- sqrt(s2)
    rho_vis <- S[b$lin_free] / (s[b$fi] * s[b$fj])
    ldj <- -sum(b$cc * log(s)) + sum(b$a * lc)
  }
  rho <- numeric(b$m)
  rho[b$vis] <- rho_vis
  list(
    rho = rho,
    ldj = ldj,
    U = U,
    s2 = s2,
    s = s,
    rho_vis = rho_vis,
    tz = tz,
    p_left = p_left,
    u_diag = u_diag
  )
}

# The gradient with respect to z of f(rho(z)) + w * ldj(z), from the gradient g
# of f with respect to rho (in the order of the correlations) and the state of
# cor_block_fwd() at z
cor_block_pull <- function(st, b, g, w = 0) {
  d <- b$d
  U <- st$U
  s2 <- st$s2
  gv <- g[b$vis]
  # Adjoint of S = U U'. The off-diagonal comes from rho, and the diagonal
  # from the normalisation and from the row norms in the log Jacobian. It is
  # held symmetric, with twice the diagonal adjoint on the diagonal, so that
  # one product gives the adjoint of U.
  sb <- if (b$chordal) gv else gv / (st$s[b$fi] * st$s[b$fj])
  Sb <- matrix(0, d, d)
  Sb[b$lin_free] <- sb
  Sb[b$lin_free_t] <- sb
  Sb[b$lin_diag] <- -(as.vector(b$m_inc %*% (gv * st$rho_vis)) + w * b$cc) / s2
  Ub <- Sb %*% U
  # Back through the solved entries, last first
  for (s in rev(b$solved)) {
    r <- s[1L]
    cl <- s[2L]
    v <- Ub[r, cl] / U[cl, cl]
    if (v != 0) {
      kk <- seq_len(cl - 1L)
      ub_r <- Ub[r, kk] - v * U[cl, kk]
      Ub[cl, kk] <- Ub[cl, kk] - v * U[r, kk]
      Ub[r, kk] <- ub_r
      Ub[cl, cl] <- Ub[cl, cl] - v * U[r, cl]
    }
  }
  # From U to z. A free entry moves with its own coordinate and, through the
  # product of sech, with every free entry to its left in the row. The diagonal
  # moves with every free entry of its row.
  ub_free <- Ub[b$lin_free]
  q <- ub_free * U[b$lin_free]
  cq <- cumsum(q)
  later <- cq[b$last] - cq
  diag_term <- Ub[b$lin_diag_fi] * st$u_diag[b$fi]
  tz <- st$tz
  grad_vis <- ub_free * (1 - tz^2) * st$p_left -
    tz * (later + diag_term) +
    w * b$a * tz
  grad <- numeric(b$m)
  grad[b$vis] <- grad_vis
  grad
}

# The Jacobian d rho / d z of one block (rows rho, columns z), row by row
cor_block_jacobian <- function(st, b) {
  J <- matrix(0, b$m, b$m)
  e <- numeric(b$m)
  for (k in seq_len(b$m)) {
    e[k] <- 1
    J[k, ] <- cor_block_pull(st, b, e, w = 0)
    e[k] <- 0
  }
  J
}

# The coordinates z of one block at the correlations rho, or NULL when the
# matrix is not PD
cor_block_inv <- function(rho, b) {
  d <- b$d
  # rho is in the order of the correlations, and b$vis maps the visiting order
  # to that order, so the permuted factor reads them back through b$vis
  R_perm <- diag(d)
  R_perm[b$lin_ij] <- rho[b$vis]
  R_perm[cbind(b$fj, b$fi)] <- rho[b$vis]
  L <- tryCatch(t(chol(R_perm)), error = function(e) NULL)
  if (is.null(L)) {
    return(NULL)
  }
  Tm <- L / diag(L)
  x <- Tm[b$lin_free]
  zv <- numeric(b$m)
  # Within a row, from the last free entry to the first, x_k = sinh(z_k) times
  # the product of cosh over the free entries to its right
  acc <- 0
  for (k in rev(seq_len(b$m))) {
    if (k == b$m || b$fi[k + 1L] != b$fi[k]) {
      acc <- 0
    }
    zv[k] <- asinh(x[k] * exp(-acc))
    acc <- acc + log_cosh(zv[k])
  }
  z <- numeric(b$m)
  z[b$vis] <- zv
  z
}

## ----- All blocks ------------------------------------------------------------

# The forward map of every block, from `pars`, a vector with one entry per row
# of the parameter table (as in pars_to_x()). Returns the state of each block
# and the total log Jacobian.
cor_map_fwd <- function(pars, spec) {
  blocks <- spec$blocks
  if (length(blocks) == 1L) {
    st <- cor_block_fwd(pars[blocks[[1L]]$rows], blocks[[1L]])
    return(list(states = list(st), rho = st$rho, ldj = st$ldj))
  }
  states <- vector("list", length(blocks))
  rho <- vector("list", length(blocks))
  ldj <- 0
  for (k in seq_along(blocks)) {
    st <- cor_block_fwd(pars[blocks[[k]]$rows], blocks[[k]])
    states[[k]] <- st
    rho[[k]] <- st$rho
    ldj <- ldj + st$ldj
  }
  list(states = states, rho = unlist(rho), ldj = ldj)
}

# Pull a gradient through the map: `grad` holds, at the entries `which` of each
# block ("idx_unp" or "idx_pk"), the gradient with respect to rho, and gets the
# gradient with respect to z, plus w times that of the log Jacobian
cor_map_pull <- function(grad, fwd, spec, which = "idx_unp", w = 0) {
  for (k in seq_along(spec$blocks)) {
    b <- spec$blocks[[k]]
    at <- b[[which]]
    grad[at] <- cor_block_pull(fwd$states[[k]], b, grad[at], w = w)
  }
  grad
}

# The coordinates of the start values. `pars` has one entry per row of the
# parameter table with tanh coordinates at the rows of the blocks. A block whose
# start values are not PD starts at R = I.
cor_map_start <- function(pars, spec) {
  for (b in spec$blocks) {
    z <- cor_block_inv(tanh(pars[b$rows]), b)
    pars[b$rows] <- if (is.null(z)) 0 else z
  }
  pars
}

## ----- Priors ------------------------------------------------------------------

# The prior of a block is the product of the priors of its correlations, on the
# correlations, times the Jacobian of the map. prepare_priors_for_optim() gives
# the rows of the map the identity scale, and cor_prior_pars() puts the
# correlations, from x, in their (packed) entries, so that the prior code
# evaluates each family at the correlation. cor_prior_ldj() is the log Jacobian.
cor_prior_pars <- function(pars, x, map) {
  spec <- map$xcpc
  if (is.null(spec)) {
    return(pars)
  }
  pars[spec$idx_pk] <- attr(x, "xcpc")$rho
  pars
}

cor_prior_ldj <- function(x) {
  attr(x, "xcpc")$ldj %||% 0
}

## ----- Summaries from the draws -------------------------------------------------

# The rows whose summary the fit takes from the draws of the correlations of
# the xcpc map: the correlation rows of the blocks (psi_cor and theta_cor), and
# with cov_as_cor their covariance rows too. A covariance row without
# cov_as_cor is summarised on the covariance scale with the other covariances.
cor_map_summary_rows <- function(pt, cov_as_cor = FALSE) {
  rows <- attr(pt, "cor_map")$rows
  if (is.null(rows)) {
    return(integer(0))
  }
  if (isTRUE(cov_as_cor)) rows else rows[grepl("_cor", pt$mat[rows])]
}

# The correlations of `rows` (rows of the blocks) at each packed draw of theta,
# as a matrix with a column per row, named as the summary names them. A
# correlation row of `x_samp` (the draws of pars_to_x()) already holds its
# correlation, so only the covariance rows (with cov_as_cor) run the map again.
cor_map_draws <- function(theta_samp, pt, lavmodel, rows, x_samp = NULL) {
  spec <- attr(pt, "cor_map")
  packed_rows <- which(pt$free > 0L & !duplicated(pt$free))
  if (!is.null(x_samp) && all(grepl("_cor", pt$mat[rows]))) {
    out <- x_samp[, match(rows, packed_rows), drop = FALSE]
    colnames(out) <- pt$names[rows]
    return(out)
  }
  if (isTRUE(lavmodel@ceq.simple.only)) {
    theta_samp <- tcrossprod(theta_samp, lavmodel@ceq.simple.K)
  }
  free_rows <- which(pt$free > 0L)
  at <- match(rows, spec$rows)
  pars <- pt$parstart
  out <- matrix(NA_real_, nrow(theta_samp), length(rows))
  for (s in seq_len(nrow(theta_samp))) {
    pars[free_rows] <- theta_samp[s, ]
    out[s, ] <- cor_map_fwd(pars, spec)$rho[at]
  }
  colnames(out) <- pt$names[rows]
  out
}

# The Jacobian of each block at the state `fwd` of cor_map_fwd(), with the
# unpacked indices of its rows, for the chain rule of loo_chain_rule()
cor_map_jacobians <- function(fwd, spec) {
  if (is.null(spec)) {
    return(NULL)
  }
  Map(
    function(st, b) list(idx = b$idx_unp, J = cor_block_jacobian(st, b)),
    fwd$states,
    spec$blocks
  )
}

## ----- Prior draws -------------------------------------------------------------

# The prior draws of the blocks of the xcpc map. The prior of a block is the
# product of the priors of its correlations, restricted to the PD matrices with
# its zero pattern. Draws come by rejection from the product of the priors while
# that accepts often enough. The mass of the product on the PD set falls fast
# with the size of a block (about 1e-3 for a dense block of 6 with uniform
# priors), so the draws that rejection leaves come from a Gibbs sampler on the
# truncated prior (cor_block_gibbs()). `x_natural` holds the draws on the scale
# of the priors, one packed column per free parameter. Returns theta_samp with
# the coordinates of the map in the columns of the blocks.
cor_map_prior_theta <- function(
  theta_samp,
  x_natural,
  pt,
  ptfreeidx,
  draw_natural,
  max_rounds = 20L,
  min_accept = 0.2
) {
  spec <- attr(pt, "cor_map")
  if (is.null(spec)) {
    return(theta_samp)
  }
  for (b in spec$blocks) {
    cols <- match(b$rows, ptfreeidx)
    rho <- x_natural[, cols, drop = FALSE]
    n <- nrow(rho)
    z <- matrix(NA_real_, n, b$m)
    todo <- seq_len(n)
    for (round in seq_len(max_rounds)) {
      for (s in todo) {
        zs <- cor_block_inv(rho[s, ], b)
        if (!is.null(zs)) {
          z[s, ] <- zs
        }
      }
      left <- which(is.na(z[, 1L]))
      accept <- 1 - length(left) / length(todo)
      todo <- left
      if (length(todo) == 0L || accept < min_accept) {
        break
      }
      for (k in seq_len(b$m)) {
        rho[todo, k] <- draw_natural(cols[k], length(todo))
      }
    }
    if (length(todo) > 0L) {
      priors <- parse_prior_strings(trimws(pt$prior[b$rows]))
      rho_g <- cor_block_gibbs(length(todo), b, priors)
      for (s in seq_along(todo)) {
        z[todo[s], ] <- cor_block_inv(rho_g[s, ], b)
      }
    }
    theta_samp[, cols] <- z
  }
  theta_samp
}

# n draws of the correlations of block b (in the order of the correlations)
# from the product of their priors restricted to the PD matrices with the
# pattern of b, by a Gibbs sampler. With the other correlations fixed, the PD
# set of one correlation R_ij is the interval c +/- h, with
#   c = r_i' Q^-1 r_j and h = sqrt((1 - r_i' Q^-1 r_i) (1 - r_j' Q^-1 r_j)),
# where Q is R without rows and columns i and j and r_i is column i of R
# without those rows. Each step draws R_ij from its prior truncated to that
# interval by the inverse CDF. The chain starts at R = I, and keeps one sweep
# in `thin` after `burn` sweeps. `priors` is parse_prior_strings() of the
# priors of the correlations.
cor_block_gibbs <- function(n, b, priors, burn = 200L, thin = 10L) {
  d <- b$d
  m <- b$m
  i_k <- b$fi
  j_k <- b$fj
  fam <- priors$family[b$vis]
  p1 <- priors$p1[b$vis]
  p2 <- priors$p2[b$vis]
  # The CDF and quantile of the prior of correlation k, on (-1, 1)
  cdf <- function(k, x) {
    switch(
      fam[k],
      beta = stats::pbeta((x + 1) / 2, p1[k], p2[k]),
      normal = stats::pnorm(x, p1[k], p2[k]),
      gamma = stats::pgamma(pmax(x, 0), p1[k], p2[k]),
      (x + 1) / 2
    )
  }
  qf <- function(k, u) {
    switch(
      fam[k],
      beta = 2 * stats::qbeta(u, p1[k], p2[k]) - 1,
      normal = stats::qnorm(u, p1[k], p2[k]),
      gamma = stats::qgamma(u, p1[k], p2[k]),
      2 * u - 1
    )
  }
  R <- diag(d)
  out <- matrix(NA_real_, n, m)
  sweeps <- burn + n * thin
  for (sw in seq_len(sweeps)) {
    for (k in seq_len(m)) {
      i <- i_k[k]
      j <- j_k[k]
      rest <- seq_len(d)[-c(i, j)]
      if (length(rest) > 0L) {
        rij <- R[rest, c(i, j), drop = FALSE]
        qq <- solve(R[rest, rest, drop = FALSE], rij)
        cen <- sum(rij[, 2L] * qq[, 1L])
        half <- sqrt(
          max(0, 1 - sum(rij[, 1L] * qq[, 1L])) *
            max(0, 1 - sum(rij[, 2L] * qq[, 2L]))
        )
      } else {
        cen <- 0
        half <- 1
      }
      # Stay just inside the interval, so that R stays strictly PD
      lo <- max(-1, cen - half * (1 - 1e-10))
      hi <- min(1, cen + half * (1 - 1e-10))
      flo <- cdf(k, lo)
      fhi <- cdf(k, hi)
      x <- if (fhi - flo > 1e-12) {
        qf(k, stats::runif(1, flo, fhi))
      } else {
        stats::runif(1, lo, hi)
      }
      x <- min(max(x, lo), hi)
      R[i, j] <- R[j, i] <- x
    }
    if (sw > burn && (sw - burn) %% thin == 0L) {
      rho_vis <- R[b$lin_free]
      out[(sw - burn) %/% thin, b$vis] <- rho_vis
    }
  }
  out
}
