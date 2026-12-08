# The map of the correlation blocks (control entry `cor_map`, see
# inlavaan_control()). With "tanh" each free correlation is the tanh of its own
# coordinate, as up to INLAvaan 0.4.2, and a block of correlations can leave the
# positive definite (PD) set. "tanh" is the default for now, and "xcpc" is meant
# to become the default in a later version. With "xcpc" each block of two or more
# free correlations goes through the extended CPC map, a bijection from R^m onto
# the PD correlation matrices with the zero pattern of the model.
#
# A block is a connected part of the graph of free covariances of one matrix
# (Theta or Psi) in one group or level. A block of one pair keeps the tanh map,
# which is what xcpc gives for one pair. The correlations that the model does
# not name stay exact zeros.
#
# The map. Order the variables of a block so that a chordal pattern (every dense
# block among them) needs no solved entry (cor_block_order()). Build a
# lower-triangular factor U row by row. A free entry is the stick-breaking of
# the CPC map,
#   U_ij = tanh(z_ij) * prod over free k < j of row i of sech(z_ik),
# the diagonal is U_ii = prod over the free entries of row i of sech(z_ik), and
# an entry that is a structural zero of R but not of U is solved so that rows i
# and j of U are orthogonal:
#   U_ij = -sum_{k < j} U_ik U_jk / U_jj.
# Then R = cov2cor(U U'). Each row of U is the row of a unit lower-triangular
# factor T (T_ii = 1, free entries T_ij = sinh(z_ij) times the product of
# cosh(z_ik) over the free entries to its right) scaled by U_ii. The scaling
# does not change R, keeps every free entry and diagonal in [-1, 1], and so does
# not overflow where the T form does. In exact arithmetic R is PD for every z.
# In floating point a correlation rounds to 1 from |z| of about 19, and a solved
# entry can fail from |z| of about 300. The engine reads a value that is not
# finite as a failed point. The log Jacobian is closed form:
#   log |det(d rho / d z)| = -sum_i c_i log s_i + sum_k a_k log cosh(z_k).
# Here s_i is the norm of row i of U. c_i is the number of free entries in
# column i, plus, when row i has free entries, their number plus 2. a_k is the
# rank of entry k in its row (from the left) minus c of its row. A row of a
# chordal block has unit norm, so there the first sum is zero.
#
# Gradients come in reverse mode (cor_block_pull()), at about the cost of the
# map itself, from the state that the forward map keeps.

## ----- Blocks of a parameter table -----------------------------------------

# The sets of free covariances of `pt` that are connected, each in one matrix
# (Theta or Psi) of one group or level. Returns a list with, per set, its rows
# (`rows`), its variables in the order in which they first appear in the
# covariance rows (`vars`), and whether its correlations can be held apart from
# every other parameter (`own`). They cannot when one of them is held equal to
# another parameter, is named in a constraint or belongs to a wiggle set, or
# when a covariance of one of its variables is fixed at a value other than zero,
# which ties the set to that value. No set of a model with composites or random
# slopes can. `pair` is whether the set is one correlation whose prior is cut to
# (-1, 1) and to nothing else: a pair of its own, or pairs of several groups
# held equal as correlations.
cor_components <- function(pt, random_slopes = FALSE) {
  npt <- length(pt$free)
  blk <- if ("level" %in% names(pt)) partable_block_index(pt) else pt$group
  is_cov_mat <- grepl("theta_cov|psi_cov|theta_cor|psi_cor", pt$mat)
  is_free <- pt$free > 0L
  cand <- which(is_free & is_cov_mat & pt$op == "~~" & pt$lhs != pt$rhs)

  # The matrix of each row. `mat` calls a covariance of two observed variables
  # theta. But lavaan holds the covariances of an observed variable in Psi when
  # it covaries with a latent variable (two outcomes of a model, one latent and
  # one observed, for example), so a row that such a variable connects to a Psi
  # row is in Psi too.
  kind <- ifelse(grepl("^theta", pt$mat), "theta", "psi")
  end1 <- paste(blk, pt$lhs)
  end2 <- paste(blk, pt$rhs)
  repeat {
    in_psi <- cand[kind[cand] == "psi"]
    psi_ends <- c(end1[in_psi], end2[in_psi])
    move <- cand[
      kind[cand] == "theta" &
        (end1[cand] %in% psi_ends | end2[cand] %in% psi_ends)
    ]
    if (length(move) == 0L) {
      break
    }
    kind[move] <- "psi"
  }

  # Rows that cannot take the map
  shared <- is_free &
    (duplicated(pt$free) | duplicated(pt$free, fromLast = TRUE))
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

  # The variables with a covariance fixed at a value other than zero. A fixed
  # correlation above 1 has the start value NaN, which is not zero either.
  fixed_nz <- which(
    !is_free &
      is_cov_mat &
      pt$op == "~~" &
      pt$lhs != pt$rhs &
      !(pt$parstart %in% 0)
  )
  fixed_ends <- c(end1[fixed_nz], end2[fixed_nz])
  no_map <- isTRUE(random_slopes) || any(pt$op == "<~")
  touches_fixed <- function(rows) {
    any(c(end1[rows], end2[rows]) %in% fixed_ends)
  }

  out <- list()
  key <- paste(kind[cand], blk[cand])
  for (k in unique(key)) {
    r <- cand[key == k]
    vars <- unique(c(rbind(pt$lhs[r], pt$rhs[r])))
    a <- match(pt$lhs[r], vars)
    b <- match(pt$rhs[r], vars)
    comp <- graph_components(length(vars), a, b)
    for (cc in unique(comp)) {
      re <- r[comp[a] == cc]
      out[[length(out) + 1L]] <- list(
        rows = re,
        vars = vars[comp == cc],
        own = !no_map && !any(bad_row[re]) && !touches_fixed(re)
      )
    }
  }
  # The pairs, with the copies of a pair that is held equal
  single <- unlist(lapply(out, function(cp) {
    if (length(cp$rows) == 1L) cp$rows
  }))
  lapply(out, function(cp) {
    same <- which(pt$free == pt$free[cp$rows[1L]])
    cp$pair <- length(cp$rows) == 1L &&
      !any(pt$op == "<~") &&
      !any((in_con | in_wiggle)[same]) &&
      !touches_fixed(same) &&
      (length(same) == 1L ||
        (all(same %in% single) && all(grepl("_cor", pt$mat[same]))))
    cp
  })
}

# The blocks of free correlations of `pt` that take the xcpc map, or NULL when
# there are none: the sets of cor_components() with two or more covariances
# that can be held apart from the other parameters. The other sets keep the
# tanh map. `order` is the rule for the order of the variables of each block
# (see cor_block_order() and cor_order in inlavaan_control()).
cor_map_spec <- function(pt, random_slopes = FALSE, order = "fill") {
  npt <- length(pt$free)
  is_free <- pt$free > 0L
  thidx <- integer(npt)
  thidx[which(is_free)] <- seq_len(sum(is_free))
  blocks <- list()
  for (comp in cor_components(pt, random_slopes)) {
    re <- comp$rows
    if (length(re) < 2L || !comp$own) {
      next
    }
    # The coordinates of a dense block, and so the approximation, follow the
    # order of the variables in the covariance rows of the model (for latent
    # variables, the order of their definitions), which the user sets by the
    # order of the syntax. A block that is not dense takes the order that the
    # rule `order` gives (see cor_block_order()).
    v <- comp$vars
    ia <- match(pt$lhs[re], v)
    ib <- match(pt$rhs[re], v)
    i <- pmax(ia, ib)
    j <- pmin(ia, ib)
    ord <- order(j, i)
    re <- re[ord]
    b_spec <- cor_block_setup(length(v), i[ord], j[ord], rule = order)
    # The rows in the visiting order of the map, which the hot path reads
    # (first, see cor_block_setup()), then in the order of the correlations
    vis <- b_spec$vis
    b_spec <- c(
      list(
        rows_vis = re[vis],
        idx_pk_vis = pt$free[re][vis],
        idx_unp_vis = thidx[re][vis]
      ),
      b_spec,
      list(rows = re, idx_unp = thidx[re], idx_pk = pt$free[re], vars = v)
    )
    blocks[[length(blocks) + 1L]] <- b_spec
  }
  if (length(blocks) == 0L) {
    return(NULL)
  }
  rows <- unlist(lapply(blocks, `[[`, "rows"))
  rows_vis <- unlist(lapply(blocks, `[[`, "rows_vis"))
  list(
    blocks = blocks,
    rows = rows,
    # The rows whose correlation is exactly tanh of their own coordinate (see
    # cor_block_exact())
    exact_rows = unlist(lapply(blocks, function(b) b$rows[b$exact])),
    # How the correlations of the blocks are summarised (see cor_marginals in
    # inlavaan_control()), set by inlavaan()
    marginals = "hybrid",
    idx_pk = unlist(lapply(blocks, `[[`, "idx_pk")),
    rows_vis = rows_vis,
    idx_pk_vis = unlist(lapply(blocks, `[[`, "idx_pk_vis")),
    # rho in the order of `rows` from rho in the order of `rows_vis`
    vis_to_rows = match(rows, rows_vis)
  )
}

# Under cor_map = "xcpc", warn about the blocks of two or more correlations that
# keep the tanh map (see cor_components()), which the user did not ask for
warn_cor_map_kept_tanh <- function(pt, random_slopes = FALSE) {
  kept <- Filter(
    function(cp) length(cp$rows) > 1L && !cp$own,
    cor_components(pt, random_slopes)
  )
  if (length(kept) == 0L) {
    return(invisible(FALSE))
  }
  blocks <- unique(vapply(
    kept,
    function(cp) paste(cp$vars, collapse = ", "),
    character(1)
  ))
  cli_warn(
    c(
      "{cli::qty(length(blocks))}{?A correlation block keeps/Some correlation
       blocks keep} the tanh map, although {.code cor_map = \"xcpc\"}.",
      "x" = "{cli::qty(length(blocks))}Block{?s}: {.val {blocks}}.",
      "i" = "The xcpc map cannot hold correlations that are in an equality or
             other constraint, or next to a covariance fixed at a nonzero
             value, nor any block of a model with random slopes or
             composites.",
      "i" = "Such a block can leave the positive definite matrices, and
             {.code mloglik} does not normalise its prior."
    ),
    class = "inlavaan_cor_map_kept_tanh"
  )
  invisible(TRUE)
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

# The names of the rows that take the xcpc map, and the order of the variables
# of each block, which the warm start of update() compares (the internal
# coordinates of these rows depend on the map and on the order, which
# cor_block_order() chooses and which a later version may choose otherwise)
cor_map_stamp <- function(pt) {
  # The coordinates of the loadings of binary items count too
  c(cor_map_stamp_blocks(pt), attr(pt, "loading_map")$map)
}

cor_map_stamp_blocks <- function(pt) {
  spec <- attr(pt, "cor_map")
  if (is.null(spec)) {
    return(character(0))
  }
  c(
    pt$names[spec$rows],
    vapply(
      spec$blocks,
      function(b) paste0("order: ", paste(b$vars[b$perm], collapse = ", ")),
      character(1)
    )
  )
}

## ----- One block: the pattern and its fixed indices ---------------------------

# Everything about a block of d variables with free pairs (i, j), i > j, in the
# order of the correlations (column-major in the lower triangle), that does not
# depend on the coordinates. The variables take the order that
# cor_block_order() gives under the rule `rule`. `order`, a permutation of 1..d,
# forces another order of the variables (the first is the first variable of the
# map), as the reordered scans of cor_map_scans() do. The correlations keep
# their order.
cor_block_setup <- function(d, i, j, order = NULL, rule = "fill") {
  m <- length(i)
  free <- matrix(FALSE, d, d)
  free[cbind(i, j)] <- TRUE
  free[cbind(j, i)] <- TRUE
  edge <- matrix(0L, d, d)
  edge[cbind(i, j)] <- seq_len(m)
  edge[cbind(j, i)] <- seq_len(m)
  perm <- if (is.null(order)) {
    cor_block_order(free, rule)
  } else {
    stopifnot(identical(sort(as.integer(order)), seq_len(d)))
    as.integer(order)
  }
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
  # The rows with free entries, and for each the first and one past the last
  # of its entries in c(0, cumsum()) of the visiting order
  rows_f <- unique(fi)
  first_r <- first[match(rows_f, fi)]
  # The linear indices of each solved entry (r, cl): the entry, the diagonal
  # U[cl, cl], and the entries 1..cl-1 of rows r and cl
  solved_lin <- lapply(solved, function(s) {
    r <- s[1L]
    cl <- s[2L]
    kk <- seq_len(cl - 1L)
    list(
      at = (cl - 1L) * d + r,
      dg = (cl - 1L) * (d + 1L) + 1L,
      ri = (kk - 1L) * d + r,
      ci = (kk - 1L) * d + cl
    )
  })
  # `$` finds a name of a list by a scan from the start, so the fields that
  # the forward map and its pull read at every call come first
  list(
    chordal = length(solved) == 0L,
    U0 = diag(d),
    first = first,
    km = seq_len(m),
    first_r = first_r,
    last_r1 = first_r + n_free[rows_f],
    lin_diag_r = lin_diag[rows_f],
    lin_free = (fj - 1L) * d + fi,
    a = pos - cc[fi],
    Z0 = matrix(0, d, d),
    lin_free_t = (fi - 1L) * d + fj,
    last = first + n_free[fi] - 1L,
    lin_diag_fi = lin_diag[fi],
    fi_r = match(fi, rows_f),
    solved_lin = solved_lin,
    solved = solved,
    fi = fi,
    fj = fj,
    lin_diag = lin_diag,
    cc = cc,
    m_inc = m_inc,
    d = d,
    m = m,
    perm = perm,
    vis = vis,
    lin_ij = cbind(fi, fj),
    pos = pos,
    m_row = m_row,
    exact = cor_block_exact(d, m, vis, fi, fj, pos, solved)
  )
}

# Which correlations of a block (in the order of the correlations) are exactly
# tanh of their own coordinate. rho_ij is when j is the first earlier neighbour
# of i, j has no earlier neighbour itself (row j of U is a unit vector), and row
# i has no solved entry (so it has unit norm). In a dense block these are the
# d - 1 correlations of the first variable. No order gives more there. In a
# block that is not dense the number depends on the order (see
# cor_block_order()).
cor_block_exact <- function(d, m, vis, fi, fj, pos, solved) {
  root <- !(seq_len(d) %in% fi)
  solved_rows <- vapply(solved, `[`, integer(1), 1L)
  exact <- logical(m)
  exact[vis] <- pos == 1L & root[fj] & !(fi %in% solved_rows)
  exact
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
    # Ties go to the last variable, so that the reverse of the search keeps
    # the given order where it can: a dense block takes the variables as given
    hit <- which(weight[cand] == max(weight[cand]))
    v <- cand[hit[length(hit)]]
    ord[k] <- v
    done[v] <- TRUE
    nb <- free[v, ] & !done
    weight[nb] <- weight[nb] + 1L
  }
  ord
}

## ----- One block: the order with the least fill-in -----------------------------

# The order of the variables of a block with free pattern `free` (a symmetric
# logical matrix) that the map takes when the model does not force one, under
# the rule `rule` (cor_order in inlavaan_control()). Under "syntax" it is the
# order of the syntax, 1..d. Under "fill" (default) it is the order with the
# fewest solved entries (the fill-in of the pattern), then the most exact
# correlations (see cor_block_exact()). Under "exact" the two criteria swap.
# Ties go to the maximum cardinality search below. A solved entry is derived
# from the free ones, so an order with fewer of them has more coordinates of
# their own. A chordal pattern has an order with none, and in it the coordinates
# are partial correlations (the map is CPC). An exact correlation is tanh of its
# own coordinate, so its marginal is that of its own scan and needs no draws. A
# dense block has no fill-in and d - 1 exact correlations in any order, and
# takes the order of the syntax. A block that is not dense can have more exact
# correlations in one order than in another: the path 1-2-3-4 has one in the
# order 1, 2, 3, 4 and two in the order 1, 4, 2, 3, where 1 and 4 both start a
# row of U. Up to six variables every order is tried, starting from the order of
# a maximum cardinality search with ties to the syntax order, and then in the
# lexicographic order of the positions in that search, so that ties go to it.
# The fewest solved entries is NP-hard in general (minimum fill-in), so above
# six variables there is no search, and the block takes the order of the maximum
# cardinality search, which has no fill-in when the pattern is chordal.
cor_block_order <- function(free, rule = "fill") {
  d <- nrow(free)
  if (identical(rule, "syntax")) {
    return(seq_len(d))
  }
  p0 <- rev(mcs_order(free))
  if (sum(free) == d * (d - 1L) || d > 6L) {
    return(p0)
  }
  best <- p0
  best_s <- cor_order_score(free, p0)
  # Under "fill" fewer solved entries, then more exact correlations, and under
  # "exact" the other way round
  better <- if (identical(rule, "exact")) {
    function(s) {
      s[1L] > best_s[1L] || (s[1L] == best_s[1L] && s[2L] < best_s[2L])
    }
  } else {
    function(s) {
      s[2L] < best_s[2L] || (s[2L] == best_s[2L] && s[1L] > best_s[1L])
    }
  }
  for (p in permutations(p0)[-1L]) {
    if (best_s[1L] == d - 1L && best_s[2L] == 0L) {
      break
    }
    s <- cor_order_score(free, p)
    if (better(s)) {
      best <- p
      best_s <- s
    }
  }
  best
}

# The permutations of `v`, in the lexicographic order of the positions in `v`
permutations <- function(v) {
  if (length(v) <= 1L) {
    return(list(v))
  }
  unlist(
    lapply(seq_along(v), function(k) {
      lapply(permutations(v[-k]), function(p) c(v[k], p))
    }),
    recursive = FALSE
  )
}

# Row k of U in the order `perm`, given rows 1..k-1 of the nonzero pattern `nz`
# of U in that order: which of its entries are nonzero (the free ones and the
# solved ones), the position of its first free entry (0 when there is none, so
# that the row is a unit vector), and whether it has a solved entry. The rule
# is that of the visit in cor_block_setup().
cor_order_row <- function(free_row, nz, k) {
  row <- logical(k)
  row[k] <- TRUE
  first <- 0L
  solved <- FALSE
  for (cl in seq_len(k - 1L)) {
    if (free_row[cl]) {
      row[cl] <- TRUE
      if (first == 0L) {
        first <- cl
      }
    } else if (cl > 1L) {
      kk <- seq_len(cl - 1L)
      if (any(row[kk] & nz[cl, kk])) {
        row[cl] <- TRUE
        solved <- TRUE
      }
    }
  }
  list(row = row, first = first, solved = solved)
}

# The number of exact correlations and of solved entries of a block with free
# pattern `free` in the order `perm`, as cor_block_setup() finds them
cor_order_score <- function(free, perm) {
  d <- length(perm)
  f <- free[perm, perm, drop = FALSE]
  nz <- matrix(FALSE, d, d)
  root <- logical(d)
  n_exact <- n_solved <- 0L
  for (k in seq_len(d)) {
    r <- cor_order_row(f[k, ], nz, k)
    nz[k, seq_len(k)] <- r$row
    root[k] <- r$first == 0L
    n_solved <- n_solved + sum(r$row[-k] & !f[k, seq_len(k - 1L)])
    if (!root[k] && root[r$first] && !r$solved) {
      n_exact <- n_exact + 1L
    }
  }
  c(n_exact, n_solved)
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
  st <- cor_block_fwd_vis(z[b$vis], b)
  rho <- numeric(b$m)
  rho[b$vis] <- st$rho_vis
  st$rho <- rho
  st
}

# The forward map at the coordinates `zv` in the visiting order (z[b$vis]),
# with the correlations `rho_vis` in that order. This is the hot path of
# pars_to_x(), so it does no reordering.
cor_block_fwd_vis <- function(zv, b) {
  tz <- tanh(zv)
  # log(cosh()) is exact and fast up to |z| of about 710, where cosh()
  # overflows
  lc <- log(cosh(zv))
  if (any(lc == Inf)) {
    lc <- log_cosh(zv)
  }
  # cs0[k] - cs0[first[k]] is the sum of lc over the free entries to the left
  # of entry k in its row, and cs0[last_r1] - cs0[first_r] that over a row
  cs0 <- c(0, cumsum(lc))
  p_left <- exp(cs0[b$first] - cs0[b$km])
  ud <- exp(cs0[b$first_r] - cs0[b$last_r1])
  uf <- tz * p_left
  U <- b$U0
  U[b$lin_diag_r] <- ud
  U[b$lin_free] <- uf
  if (b$chordal) {
    # Every row of U has unit norm (stick-breaking), so R = U U'
    return(list(
      rho_vis = tcrossprod(U)[b$lin_free],
      ldj = sum(b$a * lc),
      U = U,
      tz = tz,
      p_left = p_left,
      ud = ud,
      uf = uf
    ))
  }
  for (s in b$solved_lin) {
    U[s$at] <- -sum(U[s$ri] * U[s$ci]) / U[s$dg]
  }
  S <- tcrossprod(U)
  s2 <- S[b$lin_diag]
  s <- sqrt(s2)
  list(
    rho_vis = S[b$lin_free] / (s[b$fi] * s[b$fj]),
    ldj = -sum(b$cc * log(s)) + sum(b$a * lc),
    U = U,
    tz = tz,
    p_left = p_left,
    ud = ud,
    uf = uf,
    s2 = s2,
    s = s
  )
}

# The gradient with respect to z of f(rho(z)) + w * ldj(z), from the gradient g
# of f with respect to rho (in the order of the correlations) and the state of
# cor_block_fwd() at z
cor_block_pull <- function(st, b, g, w = 0) {
  grad <- numeric(b$m)
  grad[b$vis] <- cor_block_pull_vis(st, b, g[b$vis], w)
  grad
}

# The same with gv and the result in the visiting order
cor_block_pull_vis <- function(st, b, gv, w = 0) {
  U <- st$U
  # Adjoint of S = U U'. The off-diagonal comes from rho, and the diagonal
  # from the normalisation and from the row norms in the log Jacobian. It is
  # held symmetric, with twice the diagonal adjoint on the diagonal, so that
  # one product gives the adjoint of U. In a chordal block every row of U has
  # unit norm whatever z is, so the diagonal adjoint pulls back to zero, and
  # the log Jacobian has no row norms: the diagonal is left at zero.
  Sb <- b$Z0
  if (b$chordal) {
    Sb[b$lin_free] <- gv
    Sb[b$lin_free_t] <- gv
    Ub <- Sb %*% U
  } else {
    sb <- gv / (st$s[b$fi] * st$s[b$fj])
    Sb[b$lin_free] <- sb
    Sb[b$lin_free_t] <- sb
    Sb[b$lin_diag] <- -(as.vector(b$m_inc %*% (gv * st$rho_vis)) + w * b$cc) /
      st$s2
    Ub <- Sb %*% U
    # Back through the solved entries, last first
    for (s in rev(b$solved_lin)) {
      v <- Ub[s$at] / U[s$dg]
      # A NaN in g comes back as NaN, for the engine to read as a failed point
      if (is.na(v) || v != 0) {
        ub_r <- Ub[s$ri] - v * U[s$ci]
        Ub[s$ci] <- Ub[s$ci] - v * U[s$ri]
        Ub[s$ri] <- ub_r
        Ub[s$dg] <- Ub[s$dg] - v * U[s$at]
      }
    }
  }
  # From U to z. A free entry moves with its own coordinate and, through the
  # product of sech, with every free entry to its left in the row. The diagonal
  # moves with every free entry of its row.
  ub_free <- Ub[b$lin_free]
  cq <- cumsum(ub_free * st$uf)
  tz <- st$tz
  ub_free *
    (1 - tz * tz) *
    st$p_left -
    tz * (cq[b$last] - cq + Ub[b$lin_diag_fi] * st$ud[b$fi_r] - w * b$a)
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
# of the parameter table (as in pars_to_x()). Returns the state of each block,
# the correlations in the order of spec$rows_vis (`rho_vis`) and of spec$rows
# (`rho`), and the total log Jacobian.
cor_map_fwd <- function(pars, spec) {
  blocks <- spec$blocks
  if (length(blocks) == 1L) {
    st <- cor_block_fwd_vis(pars[blocks[[1L]]$rows_vis], blocks[[1L]])
    rho_vis <- st$rho_vis
    return(list(
      states = list(st),
      rho_vis = rho_vis,
      rho = rho_vis[spec$vis_to_rows],
      ldj = st$ldj
    ))
  }
  states <- vector("list", length(blocks))
  ldj <- 0
  for (k in seq_along(blocks)) {
    st <- cor_block_fwd_vis(pars[blocks[[k]]$rows_vis], blocks[[k]])
    states[[k]] <- st
    ldj <- ldj + st$ldj
  }
  rho_vis <- unlist(lapply(states, `[[`, "rho_vis"))
  list(
    states = states,
    rho_vis = rho_vis,
    rho = rho_vis[spec$vis_to_rows],
    ldj = ldj
  )
}

# Pull a gradient through the map: `grad` holds, at the entries `which` of each
# block ("idx_unp" or "idx_pk"), the gradient with respect to rho, and gets the
# gradient with respect to z, plus w times that of the log Jacobian
cor_map_pull <- function(grad, fwd, spec, which = "idx_unp", w = 0) {
  pk <- identical(which, "idx_pk")
  states <- fwd$states
  blocks <- spec$blocks
  for (k in seq_along(blocks)) {
    b <- blocks[[k]]
    at <- if (pk) b$idx_pk_vis else b$idx_unp_vis
    grad[at] <- cor_block_pull_vis(states[[k]], b, grad[at], w = w)
  }
  grad
}

# The correlations of every block at each row of `theta` (a matrix with a
# column per unpacked free parameter), put in the columns of the coordinates.
# pars_to_x() with a map whose `xcpc` is NULL then takes them as they are, so
# that a matrix of draws runs the map once over its columns, and not once per
# draw. `UU` holds U of every draw, a row per draw and a column per entry of U
# (column-major), with the same steps as cor_block_fwd_vis().
cor_map_rows <- function(theta, spec) {
  n <- nrow(theta)
  for (b in spec$blocks) {
    at <- b$idx_unp_vis
    d <- b$d
    Z <- theta[, at, drop = FALSE]
    LC <- log(cosh(Z))
    if (any(LC == Inf)) {
      LC <- log_cosh(Z)
    }
    TZ <- tanh(Z)
    UU <- matrix(0, n, d * d)
    UU[, b$lin_diag] <- 1
    acc <- numeric(n)
    for (k in seq_len(b$m)) {
      if (k == b$first[k]) {
        acc[] <- 0
      }
      UU[, b$lin_free[k]] <- TZ[, k] * exp(-acc)
      acc <- acc + LC[, k]
      if (k == b$last[k]) {
        UU[, b$lin_diag_fi[k]] <- exp(-acc)
      }
    }
    for (s in b$solved_lin) {
      UU[, s$at] <- -rowSums(
        UU[, s$ri, drop = FALSE] * UU[, s$ci, drop = FALSE]
      ) /
        UU[, s$dg]
    }
    # Row i of U, as columns of UU
    row_cols <- function(i) (seq_len(d) - 1L) * d + i
    if (!b$chordal) {
      s_row <- vapply(
        seq_len(d),
        function(i) sqrt(rowSums(UU[, row_cols(i), drop = FALSE]^2)),
        numeric(n)
      )
      s_row <- matrix(s_row, n, d)
    }
    for (k in seq_len(b$m)) {
      i <- b$fi[k]
      j <- b$fj[k]
      cols <- seq_len(j)
      r <- rowSums(
        UU[, (cols - 1L) * d + i, drop = FALSE] *
          UU[, (cols - 1L) * d + j, drop = FALSE]
      )
      if (!b$chordal) {
        r <- r / (s_row[, i] * s_row[, j])
      }
      theta[, at[k]] <- r
    }
  }
  theta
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
  pars[spec$idx_pk_vis] <- attr(x, "xcpc")$rho_vis
  pars
}

cor_prior_ldj <- function(x) {
  attr(x, "xcpc")$ldj %||% 0
}

## ----- Prior mass of the blocks ---------------------------------------------------

# The prior of a block is the product of the priors of its correlations,
# restricted to the PD matrices with its zero pattern, C. The log posterior
# uses the product unnormalised, so the marginal log-likelihood of the engine
# is that of an improper prior of total mass P = integral over C of
# prod_e pi_e(rho_e). cor_map_log_mass() gives log P for each block, and
# inlavaan() subtracts the sum from mloglik, so that it is the evidence under
# the prior normalised on C. Each pi_e is the density of the stated prior as
# the log posterior evaluates it at the correlation: beta(a, b) on
# (rho + 1) / 2 (so a density 1/2 times that of the Beta on (-1, 1)), and
# normal and gamma on rho itself. The methods, in the order in which they are
# tried:
#
#   * "exact": all priors are beta(1, 1), so that P is the volume of C times
#     2^-m, in closed form for every chordal pattern (dense blocks, paths,
#     stars) and for a 4-cycle, also with other variables attached
#     (cor_log_volume()). For example P = pi / 4 for two correlations of one
#     variable (a disc in a square) and pi^2 / 16 for a dense block of three.
#   * "lattice": up to 30 correlations. An integral over the unit cube on fixed
#     lattice points (cor_block_lattice()), with no random numbers.
#   * "importance": a dense block whose priors are wide. P = vol(C)
#     E[prod_e pi_e(rho_e)] with R uniform on C, drawn by the C-vine of LKJ(1).
#     Priors that are narrow next to C leave a few draws with all the weight,
#     so the estimate stands only when its standard error is below `tol`.
#   * "sequential": what is left, large blocks with informative priors. The
#     correlations are drawn one at a time, each from its own prior truncated to
#     its PD interval given those before it (cor_block_sequential()). The weight
#     of a draw is a product of prior masses of intervals, so P cannot come out
#     above 1, and the narrower the priors are, the less the weights vary.
#
# An estimate whose standard error is above `max_mcse` is not reliable, and
# log P is NA. The last two methods draw random numbers, with a fixed seed, and
# leave the random number stream of the session as they found it, so a fit gives
# the same mloglik every time.
#
# A pair of its own has the PD set (-1, 1). Its beta prior has mass 1 there, and
# a normal or gamma prior has the mass of the interval, which is exact. A set
# that keeps the tanh map (see cor_components()) has no constant of its own: its
# support depends on other parameters. It has a row with the method "none" and
# log P = NA, so that compare() can tell. Returns NULL when there is no row.
cor_map_log_mass <- function(
  pt,
  random_slopes = FALSE,
  n_is = 20000L,
  n_seq = 2000L,
  n_batch = 20L,
  tol = 0.01,
  max_mcse = 0.25,
  seed = 20261205L
) {
  mass_row <- function(vars, m, est) {
    data.frame(
      block = paste(vars, collapse = ", "),
      d = length(vars),
      m = m,
      method = est$method,
      log_mass = est$log_mass,
      error = est$mcse
    )
  }
  blocks <- attr(pt, "cor_map")$blocks
  rows <- lapply(seq_along(blocks), function(k) {
    b <- blocks[[k]]
    priors <- parse_prior_strings(trimws(pt$prior[b$rows]))
    est <- with_rng_kept({
      # With the kind too, which with_rng_kept() puts back with the stream
      set.seed(
        seed + k,
        kind = "Mersenne-Twister",
        normal.kind = "Inversion",
        sample.kind = "Rejection"
      )
      cor_block_log_mass(b, priors, n_is, n_seq, n_batch, tol, max_mcse)
    })
    mass_row(b$vars, b$m, est)
  })
  mapped <- unlist(lapply(blocks, `[[`, "rows"))
  seen <- integer(0)
  for (cp in cor_unnormalised(pt, random_slopes)) {
    if (cp$rows[1L] %in% mapped || (cp$pair && pt$free[cp$rows] %in% seen)) {
      next
    }
    est <- list(method = "none", log_mass = NA_real_, mcse = NA_real_)
    if (cp$pair) {
      seen <- c(seen, pt$free[cp$rows])
      pr <- parse_prior_strings(owner_priors(pt, cp$rows))
      log_p <- cor_prior_truncated(pr$family, pr$p1, pr$p2, -1, 1, 0.5)$log_mass
      est <- list(method = "exact", log_mass = log_p, mcse = 0)
    }
    rows[[length(rows) + 1L]] <- mass_row(cp$vars, length(cp$rows), est)
  }
  do.call(rbind, rows)
}

# The sets of cor_components() whose prior the PD requirement cuts, so that
# mloglik needs a constant for them: every set of two or more correlations, a
# pair with a normal or gamma prior, and a pair whose interval is not (-1, 1)
cor_unnormalised <- function(pt, random_slopes = FALSE) {
  Filter(
    function(cp) {
      length(cp$rows) > 1L ||
        !cp$pair ||
        !grepl("^beta", owner_priors(pt, cp$rows))
    },
    cor_components(pt, random_slopes)
  )
}

# The priors of `rows`. Rows held equal share a free index, and the parameter
# table keeps their prior on the first of them.
owner_priors <- function(pt, rows) {
  trimws(pt$prior[match(pt$free[rows], pt$free)])
}

# The blocks whose prior mloglik leaves unnormalised in a fit, as one string
# per block that is the same for the same block in another fit, whatever the
# order of the syntax: its pairs, which of them are held equal, over how many
# rows, and their priors. `int` is the internal list of the fit.
cor_open_blocks <- function(int) {
  pt <- int$partable
  sets <- cor_unnormalised(pt)
  if (!is.null(int$cor_log_mass)) {
    blocks <- attr(pt, "cor_map")$blocks
    mapped <- unlist(lapply(blocks, `[[`, "rows"))
    sets <- Filter(function(cp) !cp$pair && !cp$rows[1L] %in% mapped, sets)
    # The masses of the blocks come first in the table
    failed <- is.na(int$cor_log_mass$log_mass[seq_along(blocks)])
    sets <- c(sets, blocks[failed])
  }
  keys <- vapply(
    sets,
    function(cp) {
      r <- cp$rows
      pairs <- paste(pmin(pt$lhs[r], pt$rhs[r]), pmax(pt$lhs[r], pt$rhs[r]))
      ord <- order(pairs)
      r <- r[ord]
      tie <- match(pt$free[r], unique(pt$free[r]))
      copies <- tabulate(pt$free)[pt$free[r]]
      paste(pairs[ord], tie, copies, owner_priors(pt, r), collapse = "; ")
    },
    character(1)
  )
  sort(keys)
}

# log P of block b (see cor_map_log_mass()), as a list with `method`,
# `log_mass` and `mcse`
cor_block_log_mass <- function(
  b,
  priors,
  n_is = 20000L,
  n_seq = 2000L,
  n_batch = 20L,
  tol = 0.01,
  max_mcse = 0.25,
  max_lattice = 30L
) {
  d <- b$d
  m <- b$m
  dense <- m == d * (d - 1L) / 2L
  uniform <- all(priors$family == "beta" & priors$p1 == 1 & priors$p2 == 1)
  pr <- cor_block_pairs(b)
  if (uniform) {
    adj <- matrix(FALSE, d, d)
    adj[cbind(c(pr$i, pr$j), c(pr$j, pr$i))] <- TRUE
    log_vol <- cor_log_volume(adj)
    if (!is.na(log_vol)) {
      return(list(method = "exact", log_mass = log_vol - m * log(2), mcse = 0))
    }
  }
  if (m <= max_lattice) {
    est <- cor_block_lattice(b, priors)
    if (!is.null(est)) {
      return(c(list(method = "lattice"), est))
    }
  }
  est <- NULL
  if (dense) {
    R <- lkj_uniform_draws(n_is, d)
    lw <- numeric(n_is)
    for (e in seq_len(m)) {
      lw <- lw + cor_prior_logdens(priors, e, R[, pr$i[e], pr$j[e]])
    }
    est <- c(
      list(method = "importance"),
      log_mean_exp(lkj_log_volume(d) + lw)
    )
  }
  if (is.null(est) || !isTRUE(est$mcse < tol)) {
    # A large block can need more draws
    for (n in n_seq * c(1L, 3L)) {
      lz <- vapply(
        seq_len(n_batch),
        function(k) cor_block_sequential(n, b, priors),
        numeric(1)
      )
      sq <- c(list(method = "sequential"), log_mean_exp(lz))
      if (isTRUE(sq$mcse < 10 * tol)) {
        break
      }
    }
    # Wide priors on a large dense block can favour the importance draws. A
    # larger standard error of theirs is too small to trust, because the draws
    # that matter are then missing.
    if (
      is.null(est) || !isTRUE(est$mcse < 5 * tol) || !isTRUE(est$mcse < sq$mcse)
    ) {
      est <- sq
    }
  }
  if (!is.finite(est$log_mass) || !isTRUE(est$mcse <= max_mcse)) {
    est$log_mass <- est$mcse <- NA_real_
  }
  est
}

# The log of the volume of the PD correlation matrices whose free pairs are the
# edges of the graph `adj` (a symmetric logical matrix), in the coordinates of
# their free correlations, or NA when the graph has no closed form here.
#
# Take a variable v whose neighbours K are all neighbours of one another, and r
# its correlations with them. R is PD when S = R_(-v) - r r' is, and S has the
# zeros of the graph without v, with the diagonal 1 - r_j^2 for j in K. Scaled
# to a correlation matrix, S runs over the set of that smaller graph, whatever
# r is, and each of its free correlations at j in K brings a factor
# sqrt(1 - r_j^2). So v takes out, for each j in K,
#   integral over (-1, 1) of (1 - r^2)^(g_j / 2) dr = B(g_j / 2 + 1, 1 / 2),
# with g_j the number of neighbours of j in the graph without v. A chordal graph
# reduces to one variable in this way, and other graphs to a core with cycles.
# A core of two sets of p and q variables, with every pair across and none
# within (a 4-cycle has p = q = 2), holds the p x q matrices of norm below 1,
# with volume pi^(pq/2) G_p((p + 1) / 2) / G_p((p + q + 1) / 2), where G_p(a) is
# the product of gamma(a - k / 2) over k = 0..p - 1 (Hua's integral).
cor_log_volume <- function(adj) {
  out <- 0
  repeat {
    d <- nrow(adj)
    if (d < 2L) {
      return(out)
    }
    v <- 0L
    for (k in seq_len(d)) {
      nb <- which(adj[k, ])
      if (sum(adj[nb, nb]) == length(nb) * (length(nb) - 1L)) {
        v <- k
        break
      }
    }
    if (v == 0L) {
      break
    }
    nb <- adj[v, -v]
    adj <- adj[-v, -v, drop = FALSE]
    out <- out + sum(lbeta(rowSums(adj)[nb] / 2 + 1, 0.5))
  }
  across <- adj[1L, ]
  if (any(adj[across, across]) || any(adj[!across, !across])) {
    return(NA_real_)
  }
  if (!all(adj[across, !across])) {
    return(NA_real_)
  }
  p <- sum(across)
  q <- d - p
  k <- (seq_len(p) - 1) / 2
  out +
    p * q / 2 * log(pi) +
    sum(lgamma((p + 1) / 2 - k) - lgamma((p + q + 1) / 2 - k))
}

# log P of block b by a lattice rule, as a list with `log_mass` and `mcse` (the
# standard error over the shifts), or NULL when the rule is not accurate. With
# each correlation at the quantile u_k of its prior truncated to its PD interval
# (cor_block_sequential()), P is the integral over the unit cube of the product
# of the prior masses of the intervals. The points are `n_shift` shifted copies
# of one lattice of n points, frac(i sqrt(prime_k)), folded so that the
# integrand is periodic, as in the rules for multivariate normal probabilities
# (Genz 1992). Each axis is stretched by a beta distribution, fitted to the
# weighted points of the pass before, so that the integrand becomes flat. The
# first pass takes the better of no stretch and the one that is exact for flat
# priors on a chordal block. The result stands when the weights are worth at
# least `min_ess` of the points. The passes stop at a standard error of `tol`,
# which is small next to the Laplace error of mloglik. On 355 random blocks of
# three to eight variables, with mixed and extreme priors, the error was below
# 0.025 in nine of ten, and at most 0.085.
cor_block_lattice <- function(
  b,
  priors,
  n = 500L,
  n_shift = 8L,
  max_pass = 5L,
  tol = 0.02,
  min_ess = 0.2
) {
  m <- b$m
  n_all <- n * n_shift
  step <- sqrt(first_primes(m))
  fold <- function(x) 1 - abs(2 * (x %% 1) - 1)
  shift <- fold(outer(seq_len(n_shift), step) + 0.5)
  x <- outer(rep(seq_len(n), n_shift), step) +
    shift[rep(seq_len(n_shift), each = n), ]
  x <- pmin(pmax(fold(x), 1e-12), 1 - 1e-12)
  # The number of points that the log weights are worth
  ess <- function(lw) {
    w <- exp(lw - max(lw))
    sum(w)^2 / sum(w^2)
  }
  pass <- function(s1, s2) {
    u <- x
    lw <- numeric(n_all)
    for (k in which(s1 != 1 | s2 != 1)) {
      # qbeta() warns when it misses the quantile, and such a stretch is wrong
      uk <- tryCatch(
        stats::qbeta(x[, k], s1[k], s2[k]),
        warning = function(w) NULL
      )
      if (is.null(uk)) {
        return(list(ess = 0))
      }
      u[, k] <- pmin(pmax(uk, 1e-14), 1 - 1e-14)
      lw <- lw - stats::dbeta(u[, k], s1[k], s2[k], log = TRUE)
    }
    lw <- lw + cor_block_sequential(n_all, b, priors, u)
    lw[is.nan(lw)] <- -Inf
    list(u = u, lw = lw, ess = if (max(lw) > -Inf) ess(lw) else 0)
  }
  summed <- function(p) {
    log_mean_exp(apply(matrix(p$lw, n), 2L, function(l) {
      log_mean_exp(l)$log_mass
    }))
  }
  q <- -b$a / 2
  best <- pass(rep(1, m), rep(1, m))
  flat <- pass(q, q)
  if (flat$ess > best$ess) {
    best <- flat
  }
  cur <- best
  for (k in seq_len(max_pass)) {
    done <- best$ess >= min_ess * n_all && isTRUE(summed(best)$mcse < tol)
    if (done || cur$ess == 0) {
      break
    }
    # Few points with all the weight would make the stretch collapse on them,
    # so the weights are then raised to a power below 1
    alive <- sum(cur$lw > -Inf)
    if (alive < n_all / 20) {
      break
    }
    power <- 1
    while (ess(power * cur$lw) < min(n_all / 20, alive / 2)) {
      power <- 0.8 * power
    }
    w <- exp(power * (cur$lw - max(cur$lw)))
    w <- w / sum(w)
    mu <- colSums(w * cur$u)
    size <- mu * (1 - mu) / (colSums(w * cur$u^2) - mu^2) - 1
    if (!all(is.finite(size))) {
      break
    }
    size <- pmax(size, 0.5)
    cur <- pass(mu * size, (1 - mu) * size)
    better <- cur$ess > best$ess
    if (better) {
      best <- cur
    } else if (power == 1) {
      break
    }
  }
  if (best$ess < min_ess * n_all) {
    return(NULL)
  }
  summed(best)
}

# The first n prime numbers
first_primes <- function(n) {
  out <- 2
  k <- 3
  while (length(out) < n) {
    if (all(k %% out != 0)) {
      out <- c(out, k)
    }
    k <- k + 2
  }
  out[seq_len(n)]
}

# The log of the mean of exp(lw), as `log_mass`, and its standard error, as
# `mcse`, from independent log weights lw
log_mean_exp <- function(lw) {
  top <- max(lw)
  if (!is.finite(top)) {
    return(list(log_mass = -Inf, mcse = NA_real_))
  }
  w <- exp(lw - top)
  list(
    log_mass = top + log(mean(w)),
    mcse = stats::sd(w) / (mean(w) * sqrt(length(w)))
  )
}

# One estimate of log P for block b (see cor_map_log_mass()) from n weighted
# draws. exp() of it is unbiased for P. The draws fill the factor U of R = U U'
# row by row, in the order of the map. Given the entries before it, a free
# correlation R_ij makes R PD inside the interval c +/- h, with
#   c = sum_{k < j} U_ik U_jk and h = U_jj sqrt(1 - sum_{k < j} U_ik^2).
# It is drawn from its prior truncated to that interval, and the prior mass of
# the interval goes into the weight. A structural zero of R with a solved entry
# in U has no draw, and a draw that it takes out of the PD set has weight 0.
# After each row, when the weights have become uneven, the draws are resampled.
# The resampling weight looks ahead: the diagonal entry of row i scales h of
# every later free entry in column i. With uniform priors on a dense block that
# accounts for all that the later rows depend on.
#
# With `u`, a matrix of n rows and a column per correlation in the order of the
# visit, the draws take these uniform numbers, there is no resampling, and the
# function returns the n log weights (see cor_block_lattice()).
cor_block_sequential <- function(n, b, priors, u = NULL) {
  d <- b$d
  fam <- priors$family[b$vis]
  p1 <- priors$p1[b$vis]
  p2 <- priors$p2[b$vis]
  free <- solved <- matrix(0L, d, d)
  free[b$lin_free] <- b$km
  for (s in b$solved) {
    solved[s[1L], s[2L]] <- 1L
  }
  n_below <- tabulate(b$fj, d)
  # Column (j - 1) * d + i of U holds U_ij of every draw
  at <- function(i, j) (j - 1L) * d + i
  U <- matrix(0, n, d * d)
  U[, 1L] <- 1
  lw <- numeric(n)
  lz <- 0
  for (i in seq_len(d)[-1L]) {
    # 1 minus the squared norm of the entries of row i so far
    left <- rep(1, n)
    for (j in seq_len(i - 1L)) {
      k <- free[i, j]
      if (k == 0L && solved[i, j] == 0L) {
        next
      }
      prev <- seq_len(j - 1L)
      cen <- rowSums(
        U[, at(i, prev), drop = FALSE] * U[, at(j, prev), drop = FALSE]
      )
      if (k > 0L) {
        half <- U[, at(j, j)] * sqrt(left)
        # Stratified uniforms, one in each of n equal parts of (0, 1)
        u_k <- if (is.null(u)) {
          (order(stats::runif(n)) - stats::runif(n)) / n
        } else {
          u[, k]
        }
        tr <- cor_prior_truncated(
          fam[k],
          p1[k],
          p2[k],
          cen - half,
          cen + half,
          u_k
        )
        lw <- lw + tr$log_mass
        # The partial correlation, held off +/- 1
        p <- pmin(pmax((tr$x - cen) / half, -1 + 1e-12), 1 - 1e-12)
        U[, at(i, j)] <- p * sqrt(left)
        left <- left * (1 - p^2)
      } else {
        v <- -cen / U[, at(j, j)]
        U[, at(i, j)] <- v
        left <- left - v^2
        # A draw outside the PD set has weight 0 from here on. It can stay until
        # the next resampling, so it gets values that keep the later rows finite.
        dead <- which(left <= 0)
        lw[dead] <- -Inf
        U[dead, at(i, j)] <- 0
        left[dead] <- 1
      }
    }
    U[, at(i, i)] <- sqrt(left)
    if (i == d || !is.null(u)) {
      next
    }
    ahead <- 0.5 * n_below[i] * log(left)
    lr <- lw + ahead
    top <- max(lr)
    if (top == -Inf) {
      return(-Inf)
    }
    w <- exp(lr - top)
    if (sum(w)^2 < 0.5 * n * sum(w^2)) {
      lz <- lz + top + log(mean(w))
      # Systematic resampling
      pts <- (seq_len(n) - stats::runif(1)) / n
      keep <- pmin(findInterval(pts, cumsum(w) / sum(w)) + 1L, n)
      U <- U[keep, , drop = FALSE]
      lw <- -ahead[keep]
    }
  }
  if (is.null(u)) lz + log_mean_exp(lw)$log_mass else lw
}

# The log density of the prior of correlation e at rho, as the log posterior
# evaluates it (see cor_map_log_mass())
cor_prior_logdens <- function(priors, e, rho) {
  p1 <- priors$p1[e]
  p2 <- priors$p2[e]
  switch(
    priors$family[e],
    beta = stats::dbeta((rho + 1) / 2, p1, p2, log = TRUE) - log(2),
    normal = stats::dnorm(rho, p1, p2, log = TRUE),
    gamma = stats::dgamma(rho, p1, p2, log = TRUE)
  )
}

# One draw from the prior family(p1, p2) of a correlation, truncated to each of
# the intervals [lo, hi], at the uniform number u (`x`), and the log of the
# prior mass of the interval (`log_mass`). The mass and the draw come from the
# log of the tail probability on the side where the interval lies, so they hold
# in the far tails of the prior, where its CDF is 0 or 1 to working precision.
# An interval with less than 1e-8 of that tail is too short for a difference of
# tail probabilities, and the density is constant on it to that order. An
# interval with no mass (a gamma prior below zero) has log_mass = -Inf.
cor_prior_truncated <- function(family, p1, p2, lo, hi, u) {
  if (family == "beta" && p1 == 1 && p2 == 1) {
    return(list(x = lo + u * (hi - lo), log_mass = log((hi - lo) / 2)))
  }
  if (family == "gamma") {
    lo <- pmax(lo, 0)
    hi <- pmax(hi, 0)
  }
  x <- lo
  log_mass <- rep(-Inf, length(lo))
  upper <- cor_prior_log_tail(family, p1, p2, lo, FALSE) > log(0.5)
  for (up in unique(upper)) {
    k <- which(upper == up)
    l <- lo[k]
    h <- hi[k]
    big <- cor_prior_log_tail(family, p1, p2, if (up) l else h, up)
    small <- cor_prior_log_tail(family, p1, p2, if (up) h else l, up)
    # Rounding can put `small` just above `big`
    diff <- pmin(small - big, 0)
    # x increases with u on both sides
    from_big <- if (up) u[k] else 1 - u[k]
    log_p <- big + log1p(from_big * expm1(diff))
    # qbeta() and qgamma() warn when they miss the quantile, as they can for
    # extreme shapes. Bisection on the interval finds those points.
    missed <- FALSE
    xk <- withCallingHandlers(
      cor_prior_tail_quantile(family, p1, p2, log_p, up),
      warning = function(w) {
        missed <<- TRUE
        invokeRestart("muffleWarning")
      }
    )
    if (missed) {
      from <- l
      to <- h
      for (step in seq_len(60L)) {
        mid <- (from + to) / 2
        below <- cor_prior_log_tail(family, p1, p2, mid, up) < log_p
        # The lower tail grows with x, and the upper tail falls
        right <- which(below != up)
        from[right] <- mid[right]
        left <- which(below == up)
        to[left] <- mid[left]
      }
      xk <- (from + to) / 2
    }
    lk <- big + log(-expm1(diff))
    short <- which(diff > -1e-8)
    if (length(short) > 0L) {
      xk[short] <- l[short] + u[k][short] * (h - l)[short]
      lk[short] <- cor_prior_logdens(
        list(family = family, p1 = p1, p2 = p2),
        1L,
        (l + h)[short] / 2
      ) +
        log((h - l)[short])
    }
    none <- big == -Inf
    xk[none] <- l[none]
    lk[none] <- -Inf
    x[k] <- pmin(pmax(xk, l), h)
    log_mass[k] <- lk
  }
  list(x = x, log_mass = log_mass)
}

# The log of the lower or upper tail probability at x of the prior of a
# correlation, and the correlation at a given log tail probability. A beta
# prior takes the distance of x to the nearer of -1 and 1, which is exact.
cor_prior_log_tail <- function(family, p1, p2, x, upper) {
  switch(
    family,
    beta = if (upper) {
      stats::pbeta((1 - x) / 2, p2, p1, log.p = TRUE)
    } else {
      stats::pbeta((1 + x) / 2, p1, p2, log.p = TRUE)
    },
    normal = stats::pnorm(x, p1, p2, lower.tail = !upper, log.p = TRUE),
    gamma = stats::pgamma(x, p1, p2, lower.tail = !upper, log.p = TRUE)
  )
}

cor_prior_tail_quantile <- function(family, p1, p2, log_p, upper) {
  switch(
    family,
    beta = if (upper) {
      1 - 2 * stats::qbeta(log_p, p2, p1, log.p = TRUE)
    } else {
      2 * stats::qbeta(log_p, p1, p2, log.p = TRUE) - 1
    },
    normal = stats::qnorm(log_p, p1, p2, lower.tail = !upper, log.p = TRUE),
    gamma = stats::qgamma(log_p, p1, p2, lower.tail = !upper, log.p = TRUE)
  )
}

# log of the volume of the d x d correlation matrices in the coordinates of
# their d(d - 1)/2 correlations: pi^2 / 2 for d = 3 (Lewandowski, Kurowicka
# and Joe 2009)
lkj_log_volume <- function(d) {
  if (d < 2L) {
    return(0)
  }
  k <- seq_len(d - 1L)
  sum((d - k)^2) *
    log(2) +
    sum((d - k) * lbeta((d - k + 1) / 2, (d - k + 1) / 2))
}

# n correlation matrices of size d, uniform on the PD set (LKJ(1)), by the
# C-vine of Lewandowski, Kurowicka and Joe (2009): the partial correlations of
# level k are 2 Beta(b_k, b_k) - 1 with b_k = 1 + (d - 1 - k) / 2. Returns an
# n x d x d array.
lkj_uniform_draws <- function(n, d) {
  P <- array(0, c(n, d, d))
  R <- array(0, c(n, d, d))
  for (v in seq_len(d)) {
    R[, v, v] <- 1
  }
  for (k in seq_len(d - 1L)) {
    shape <- 1 + (d - 1 - k) / 2
    for (i in (k + 1L):d) {
      P[, k, i] <- 2 * stats::rbeta(n, shape, shape) - 1
      p <- P[, k, i]
      if (k > 1L) {
        for (l in (k - 1L):1L) {
          p <- p *
            sqrt((1 - P[, l, i]^2) * (1 - P[, l, k]^2)) +
            P[, l, i] * P[, l, k]
        }
      }
      R[, k, i] <- p
      R[, i, k] <- p
    }
  }
  R
}

## ----- Summaries from the draws -------------------------------------------------

# The rows whose summary the fit takes from the draws of the correlations of
# the xcpc map: the correlation rows of the blocks (psi_cor and theta_cor), and
# with cov_as_cor their covariance rows too, without the exact rows unless
# `marginals` is "draws", and without the rows named in `scanned`, which have
# a reordered scan of their own (see cor_map_scans()). A covariance row
# without cov_as_cor is summarised on the covariance scale with the other
# covariances.
cor_map_summary_rows <- function(pt, cov_as_cor = FALSE, scanned = NULL) {
  spec <- attr(pt, "cor_map")
  rows <- spec$rows
  if (is.null(rows)) {
    return(integer(0))
  }
  rows <- if (isTRUE(cov_as_cor)) rows else rows[grepl("_cor", pt$mat[rows])]
  # The exact rows keep the marginal of their own coordinate, mapped by tanh,
  # unless every correlation is summarised from the draws. A spec from before
  # `marginals` existed summarised every row from the draws.
  marginals <- spec$marginals %||% "draws"
  if (marginals != "draws") {
    rows <- setdiff(rows, spec$exact_rows)
  }
  rows[!pt$names[rows] %in% scanned]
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

# The summary of the draws y of a correlation, as summarise_samples() gives it,
# with the density cut at -1 and 1, which the kernel estimate can pass
summarise_cor_draws <- function(y) {
  out <- summarise_samples(y)
  d <- out$pdf_data
  if (!is.null(d)) {
    d <- d[abs(d$x) <= 1, , drop = FALSE]
    mass <- sum((d$y[-1L] + d$y[-nrow(d)]) / 2 * diff(d$x))
    d$y <- d$y / mass
    rownames(d) <- NULL
    out$pdf_data <- d
    out$summary[["Mode"]] <- d$x[which.max(d$y)]
  }
  out
}

# The same from a skew-normal, which is fitted to atanh(y) and mapped by tanh,
# like the marginal of a correlation with a coordinate of its own. The limits
# and the density so stay inside (-1, 1). `sn_params` is on the atanh scale. A
# draw that rounding puts at -1 or 1 is moved inside.
summarise_cor_draws_sn <- function(y) {
  lim <- 1 - .Machine$double.eps
  z <- atanh(pmin(pmax(y, -lim), lim))
  if (length(z) < 2 || is_constant(z)) {
    out <- summarise_cor_draws(y)
    out$sn_params <- approx_data_row(NULL)
    return(out)
  }
  sn <- approx_data_row(fit_skew_normal_samp(z))
  out <- post_marg_skewnorm(
    g = atanh,
    g_prime = function(x) 1 / (1 - x^2),
    ginv = tanh,
    ginv_prime = function(x) 1 - tanh(x)^2,
    transform = "atanh",
    theta_star = mean(z),
    Omega = matrix(stats::var(z)),
    sn_params = t(sn)
  )
  out$sn_params <- sn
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

## ----- Marginals from reordered scans ----------------------------------------

# With cor_marginals = "scan" (see inlavaan_control()), each correlation of a
# block that the summary reports as a correlation, and that is not exact in the
# order of the fit, gets a marginal of its own. The block is set up again in an
# order in which that correlation is exact, rho = tanh(z'), and its coordinate
# z' is scanned as the engine scans a coordinate of the fit.
#
# The change of coordinates touches the block alone. theta' is theta with the
# coordinates z of the block replaced by z' = cor_block_inv(rho(z), b'), where
# b' is the reordered block. Both maps are bijections onto the same correlation
# matrices, so the log-posterior in theta' is
#   lp'(theta') = lp(theta(theta')) - ldj_b(z) + ldj_b'(z'),
# with ldj the log Jacobian of each map, and its gradient follows from that of
# lp by the chain rule. The Laplace approximation moves with the change: the
# mode to its image, and the covariance to Jt Sigma Jt', with Jt the Jacobian
# of theta -> theta' at the mode, the identity outside the block and
#   d z' / d z = (d rho / d z')^-1 (d rho / d z)
# in it. The image of the mode is not the mode of lp', since the log Jacobian
# of the change moves it, and the covariance is not computed again there. On
# three CFAs with MCMC references (three and five factors), a Newton step to
# the mode of lp', with or without the Hessian there, did not bring the
# marginals closer to MCMC, so neither is taken. The scan then runs as in the
# fit (fit_marginals()), with the same width term, grid and threshold, and its
# skew-normal in z', mapped by tanh, is the marginal of the correlation. Like
# the fit's own, the scan is around the mode and does not move with the VB
# correction. The VB mean sets only the grid of the density, and with Gaussian
# marginals the mean, at
#   mean_vb' = mode' + Jt (mean_vb - mode).
#
# A dense block of d variables has d - 1 exact correlations in any order, and
# the d - 1 of its first variable are exact already, so it needs d - 2 orders.
# The scans cost about as much as those of the fit for the same number of
# coordinates, plus 2m + 1 gradient calls per order for the width terms.

# The marginals of the correlations at `rows` (rows of the parameter table, in
# blocks of the xcpc map) from reordered scans. `lp` and `gr` are the
# log-posterior and its gradient in the packed coordinates theta, as the engine
# takes them (engine_fns()), `mode` (named) and `mean_vb` the mode and the VB
# mean, `Sigma` the Laplace covariance at the mode, `ctrl` the engine's control
# (check_control()), and `method`, `marginal_scan` and `tk_fallback` the
# settings of the fit's marginals. With
# `method` "gaussian" there are no scans: the marginal of z' is the Gaussian
# N(mean_vb', Sigma'_jj).
#
# Returns a data frame with a row per correlation, named as its row of the
# summary: the skew-normal of its coordinate z' (`xi`, `omega`, `alpha`), the
# diagnostics of its scan (`logC`, `nmad`, `gamma1`, `tails`, `ridge_bend`,
# `unscanned_mass`), the centre and scale of the grid of its density (`centre`,
# `scale`, the VB mean and the Laplace SD of z'), and the order of the
# variables of its block (`order`). A row that could not be scanned is left
# out, and its name, with the reason, is in the attribute `fallback` (of an
# empty data frame when no row could be scanned). The fit then summarises it
# from the draws. An error in the choice of the orders of a block does the
# same for every row of that block. NULL when there is no row and no fallback.
cor_map_scans <- function(
  rows,
  pt,
  lp,
  gr,
  mode,
  mean_vb,
  Sigma,
  ctrl,
  method = "skewnorm",
  marginal_scan = "linear",
  tk_fallback = FALSE
) {
  spec <- attr(pt, "cor_map")
  out <- list()
  fallback <- character(0)
  for (b in spec$blocks) {
    targets <- which(b$rows %in% rows)
    if (length(targets) == 0L) {
      next
    }
    st0 <- cor_block_fwd(mode[b$idx_pk], b)
    J0 <- cor_block_jacobian(st0, b)
    orders <- tryCatch(
      cor_block_orders(b, targets),
      error = function(e) conditionMessage(e)
    )
    if (is.character(orders)) {
      fallback[pt$names[b$rows[targets]]] <- orders
      next
    }
    for (o in orders) {
      res <- tryCatch(
        cor_block_scan(
          o$b,
          o$pairs,
          b,
          st0,
          J0,
          lp,
          gr,
          mode,
          mean_vb,
          Sigma,
          ctrl,
          method,
          marginal_scan,
          tk_fallback
        ),
        error = function(e) conditionMessage(e)
      )
      if (is.character(res)) {
        fallback[pt$names[b$rows[o$pairs]]] <- res
        next
      }
      rownames(res) <- pt$names[b$rows[o$pairs]]
      res$order <- paste(b$vars[o$b$perm], collapse = ", ")
      # A scan is not used when its skew-normal does not fit or it misses mass,
      # at the levels of the engine's own scans
      bad <- which(
        res$nmad > warn_levels$nmad |
          res$unscanned_mass > warn_levels$unscanned_mass
      )
      if (length(bad) > 0L) {
        fallback[rownames(res)[bad]] <-
          "The skew-normal does not fit the scan, or the scan misses mass."
        res <- res[-bad, , drop = FALSE]
      }
      if (nrow(res) > 0L) {
        out[[length(out) + 1L]] <- res
      }
    }
  }
  out <- if (length(out) > 0L) do.call(rbind, out) else NULL
  if (length(fallback) > 0L) {
    out <- out %||% data.frame()
    attr(out, "fallback") <- fallback
  }
  out
}

# The pairs (i, j), i > j, of block b in the order of its correlations, with
# the variables numbered as in b$vars
cor_block_pairs <- function(b) {
  a <- b$perm[b$fi]
  c <- b$perm[b$fj]
  i <- j <- integer(b$m)
  i[b$vis] <- pmax(a, c)
  j[b$vis] <- pmin(a, c)
  list(i = i, j = j)
}

# The orders of block b that make the correlations `targets` (indices in the
# order of its correlations) exact, as few as a greedy choice finds. Each round
# tries, for each variable v of a pair still to cover: v first and then the
# order of the fit; v first, then those of its partners in the pairs to cover
# that are all neighbours of one another, then the rest; and v first with one
# partner second, which makes that pair exact in any pattern, so that every
# round covers at least one pair. In a dense block the first gives every pair
# of v. The order that covers the most pairs wins, ties to the one tried first,
# with the variables v tried in the order of the fit.
# Returns a list with, per order, the setup of the block in that order (`b`)
# and the targets it makes exact (`pairs`).
cor_block_orders <- function(b, targets) {
  pr <- cor_block_pairs(b)
  adj <- matrix(FALSE, b$d, b$d)
  adj[cbind(pr$i, pr$j)] <- TRUE
  adj[cbind(pr$j, pr$i)] <- TRUE
  todo <- targets
  out <- list()
  while (length(todo) > 0L) {
    best <- NULL
    for (v in b$perm[b$perm %in% c(pr$i[todo], pr$j[todo])]) {
      at_v <- todo[pr$i[todo] == v | pr$j[todo] == v]
      partner <- pr$i[at_v] + pr$j[at_v] - v
      clique <- integer(0)
      for (w in partner) {
        if (all(adj[w, clique])) {
          clique <- c(clique, w)
        }
      }
      rest <- function(first) c(first, setdiff(b$perm, first))
      orders <- unique(c(
        list(rest(v), rest(c(v, clique))),
        lapply(partner, function(w) rest(c(v, w)))
      ))
      for (ord in orders) {
        bk <- cor_block_setup(b$d, pr$i, pr$j, order = ord)
        hit <- todo[bk$exact[todo]]
        if (is.null(best) || length(hit) > length(best$pairs)) {
          best <- list(b = bk, pairs = hit)
        }
      }
    }
    out[[length(out) + 1L]] <- best
    todo <- setdiff(todo, best$pairs)
  }
  out
}

# The scans of the correlations `pairs` of block b in the reordered block bk,
# for cor_map_scans(). `st0` and `J0` are the state of b and its Jacobian
# d rho / d z at the mode. Returns the rows of cor_map_scans() without names
# and order, or an error.
cor_block_scan <- function(
  bk,
  pairs,
  b,
  st0,
  J0,
  lp,
  gr,
  mode,
  mean_vb,
  Sigma,
  ctrl,
  method,
  marginal_scan,
  tk_fallback
) {
  m <- length(mode)
  idx <- b$idx_pk
  js <- idx[pairs]

  # The image of the mode, where the correlations of `pairs` are tanh of their
  # own coordinates, and the Jacobian of the change there
  zp <- cor_block_inv(st0$rho, bk)
  if (is.null(zp)) {
    stop("The correlations at the mode are not positive definite.")
  }
  stp <- cor_block_fwd(zp, bk)
  if (max(abs(stp$rho[pairs] - tanh(zp[pairs]))) > 1e-8) {
    stop("A correlation is not exact in the order of its scan.")
  }
  Jt <- diag(m)
  Jt[idx, idx] <- solve(cor_block_jacobian(stp, bk), J0)
  mode_p <- mode
  mode_p[idx] <- zp
  Sigma_p <- Jt %*% Sigma %*% t(Jt)
  Sigma_p <- 0.5 * (Sigma_p + t(Sigma_p))
  dimnames(Sigma_p) <- list(names(mode), names(mode))
  mean_p <- mode_p + drop(Jt %*% (mean_vb - mode))
  sds <- sqrt(diag(Sigma_p))
  if (method == "gaussian") {
    na <- rep(NA_real_, length(js))
    return(data.frame(
      xi = mean_p[js],
      omega = sds[js],
      alpha = 0,
      logC = na,
      nmad = na,
      gamma1 = na,
      tails = na,
      ridge_bend = na,
      unscanned_mass = na,
      centre = mean_p[js],
      scale = sds[js]
    ))
  }

  # The log-posterior in theta' and its gradient
  fns <- cor_block_change(b, bk, lp, gr)
  lp_p <- fns$lp
  gr_p <- fns$gr

  # The Laplace approximation in theta', with the fields that the scans read
  H_p <- solve(Sigma_p)
  lap <- list(
    mode = mode_p,
    Sigma = Sigma_p,
    A = cov_root(Sigma_p),
    H = H_p,
    R = chol(H_p),
    lp_max = lp_p(mode_p),
    scales = 1 / sqrt(diag(H_p))
  )
  if (!is.finite(lap$lp_max)) {
    stop("The log-posterior is not finite at the image of the mode.")
  }
  mar <- fit_marginals(
    lp_p,
    gr_p,
    lap,
    ctrl,
    marginal_scan = marginal_scan,
    tk_fallback = tk_fallback,
    gaussian = setdiff(seq_len(m), js),
    mean_vb = mean_p
  )
  sn <- mar$sn[js, , drop = FALSE]
  if (!all(is.finite(sn[, c("xi", "omega", "alpha")]))) {
    stop("The skew-normal fit of a scan failed.")
  }
  data.frame(
    sn[, c("xi", "omega", "alpha", "logC", "nmad", "gamma1"), drop = FALSE],
    tails = sn[, "tails"],
    ridge_bend = sn[, "ridge_bend"],
    unscanned_mass = unscanned_mass(sn, mode_p[js], sds[js]),
    centre = mean_p[js],
    scale = sds[js]
  )
}

# The log-posterior and its gradient in theta', where the coordinates of block
# b (at its entries idx_pk of theta) are those of the same block in another
# order, bk: lp'(theta') = lp(theta) - ldj_b(z) + ldj_bk(z'), with z the
# coordinates of b at the correlations of z'. The gradient of lp - ldj_b with
# respect to rho is that with respect to z times (d rho / d z)^-T, and it is
# pulled to z' with the log Jacobian of bk. `lp` and `gr` are those the engine
# scans with (engine_fns()), and lp' reads a failed point as the engine does
# (failed_lp()). lp' is -Inf, and its gradient NA, where lp fails and where
# the correlations are not PD to working precision.
cor_block_change <- function(b, bk, lp, gr) {
  idx <- b$idx_pk
  back <- function(thp) {
    stq <- cor_block_fwd(thp[idx], bk)
    z <- cor_block_inv(stq$rho, b)
    if (is.null(z)) {
      return(NULL)
    }
    th <- thp
    th[idx] <- z
    list(th = th, st = cor_block_fwd(z, b), stq = stq)
  }
  list(
    lp = function(thp) {
      bc <- back(thp)
      if (is.null(bc)) {
        return(-Inf)
      }
      v <- failed_lp(lp(bc$th))
      if (v == -Inf) {
        return(-Inf)
      }
      v - bc$st$ldj + bc$stq$ldj
    },
    gr = function(thp) {
      bc <- back(thp)
      if (is.null(bc)) {
        return(rep(NA_real_, length(thp)))
      }
      g <- gr(bc$th)
      if (anyNA(g)) {
        return(rep(NA_real_, length(thp)))
      }
      g_rho <- solve(
        t(cor_block_jacobian(bc$st, b)),
        g[idx] - cor_block_pull(bc$st, b, numeric(b$m), w = 1)
      )
      g[idx] <- cor_block_pull(bc$stq, bk, g_rho, w = 1)
      g
    }
  )
}

# The summary and density of row r of the parameter table from its row `scan`
# of cor_map_scans(), as post_marg_skewnorm() and post_marg_marggaus() give
# them for a free parameter: the marginal of z' mapped by ginv of the row
# (tanh)
cor_scan_marginal <- function(scan, pt, r, method = "skewnorm") {
  args <- list(
    j = 1L,
    g = pt$g[[r]],
    g_prime = pt$g_prime[[r]],
    ginv = pt$ginv[[r]],
    ginv_prime = pt$ginv_prime[[r]],
    transform = partable_transform_type(pt$mat[r])
  )
  if (method == "gaussian") {
    args$theta_star <- scan$xi
    args$Omega <- matrix(scan$omega^2)
    return(do.call(post_marg_marggaus, args))
  }
  args$theta_star <- scan$centre
  args$Omega <- matrix(scan$scale^2)
  args$sn_params <- matrix(
    c(scan$xi, scan$omega, scan$alpha),
    1L,
    dimnames = list(NULL, c("xi", "omega", "alpha"))
  )
  do.call(post_marg_skewnorm, args)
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
    # A prior that piles up at -1 and 1, such as beta(0.01,0.01), gives some
    # Gibbs draws that are singular to working precision, which are drawn again
    for (round in seq_len(max_rounds)) {
      if (length(todo) == 0L) {
        break
      }
      priors <- parse_prior_strings(trimws(pt$prior[b$rows]))
      rho_g <- cor_block_gibbs(length(todo), b, priors)
      for (s in seq_along(todo)) {
        zs <- cor_block_inv(rho_g[s, ], b)
        if (!is.null(zs)) {
          z[todo[s], ] <- zs
        }
      }
      todo <- todo[is.na(z[todo, 1L])]
    }
    if (length(todo) > 0L) {
      # nocov start
      cli_abort(
        c(
          "Cannot draw the correlations of {.val {b$vars}} from their priors.",
          "x" = "The priors put almost all of their mass on the edge of the
                 positive definite matrices.",
          "i" = "Use priors that are less concentrated at -1 and 1."
        ),
        class = "inlavaan_cor_prior_draws"
      )
    } # nocov end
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
      # Stay just inside the interval, so that R stays strictly PD. In the first
      # half of the burn-in, stay further inside: strong priors that are far from
      # R = I push one correlation after another to the end of its interval, and
      # R would become singular before the others have followed.
      inside <- 1 - if (sw <= burn / 2) 0.05 else 1e-10
      lo <- max(-1, cen - half * inside)
      hi <- min(1, cen + half * inside)
      # An interval in the far tail of the prior, or a very short one, has no
      # usable difference of CDF values, and takes the slower draw by log tail
      # probabilities
      flo <- cdf(k, lo)
      fhi <- cdf(k, hi)
      x <- if (fhi - flo > 1e-10) {
        qf(k, stats::runif(1, flo, fhi))
      } else {
        cor_prior_truncated(fam[k], p1[k], p2[k], lo, hi, stats::runif(1))$x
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
