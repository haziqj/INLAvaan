# With a mean structure, a free intercept carries the mean of its variable at
# zero means of the variables that reach it through the coefficients of the
# model. When such a mean lies far from zero (a covariate such as age, or a
# latent mean such as the intercept of a growth model), the intercept and the
# coefficients on the path are almost collinear, and the posterior is curved in
# these coordinates. The Laplace approximation and the copula draws then miss
# its shape: the intercepts and the coefficients come out too narrow, and the
# implied means too wide.
#
# So the optimisation and the approximation hold each such intercept at the
# implied mean of its variable, theta = b + d, where b is the raw intercept and
# the shift d depends only on the coefficients and on the means of the sources.
# Classes of rows are ordered so that the shift of a class never depends on the
# class itself. The map is therefore unit triangular, with Jacobian 1, and the
# exact posterior, its mode and the marginal likelihood do not change. Only
# their approximations do. The priors stay on the raw intercepts (those of the
# thresholds of binary items are a choice, see below), and the lavaan-side
# parameters x are the raw ones.
#
# Per group, write the mean equation mu = b + C mu, where C[v, u] is the loading
# of `u =~ v` or the regression of `v ~ u`. An edge is a coefficient that is
# free or fixed at a value other than zero. A source passes its mean on: a
# variable with an outgoing edge, not on a feedback loop, that has a free
# intercept (an observed mediator, a latent variable with a free mean, or a
# covariate under fixed.x = FALSE) or that has no incoming edge and a fixed mean
# far from zero (a covariate under fixed.x = TRUE or conditional.x = TRUE). Its
# value q is the coordinate of its mean row before the shift. A variable with no
# free intercept that is not a source passes on what reaches it, unless it is on
# a feedback loop. A variable with a free intercept that a source reaches is a
# receiver. With C_s the columns of the sources, C_n the other columns, and D
# marking the variables that pass, a = C_s q, M = (I - D C_n)^-1, r = M D a and
# d = a + C_n r. The variables that pass are not on a loop, so D C_n is
# nilpotent and M always exists. With P = I + C_n M D, the shift d changes by
# P[, v] q_u for a coefficient C[v, u] (q_u = r_u when u is not a source), and
# by P C_s[, s] for the value of a source s.
#
# Rows held equal share one free index and one internal coordinate. Such a class
# takes the shift of its owner, the first of its rows, and moves only when the
# owner is a receiver. Only single-level ML fits with a mean structure, without
# composites or thresholds, are centred, and models of binary items with
# covariates.
#
# In a model of binary items (R/binary-kernels.R) the thresholds take the place
# of the intercepts. A threshold tau_j is that of a person whose covariates are
# all 0, and the covariates reach item j through its factor k. So the fit holds
#   t_j = tau_j - lambda_j sum_h Gamma_kh xbar_h,
# the threshold at the means of the covariates. This is the shift d above with
# the other sign, since a threshold is the negative of an intercept. The spec
# has `threshold = TRUE`. A loading is the sine of its coordinate (`load_rows`
# and `load_th` of the spec), so its entries in the Jacobian take the cosine.
# Under another map of the loadings (R/binary-map.R) the map acts on lambda_j
# and t_j.
#
# The priors of the thresholds are a separate choice, the control entry
# `threshold_prior`. Under "mean" (default) the prior of threshold j is on t_j,
# and under "zero" on tau_j. This is a choice of model: the two have other
# posteriors and other marginal likelihoods. The centring is a choice of
# coordinates, and the four combinations all work. Given lambda and Gamma, tau_j
# -> t_j has Jacobian 1, so a prior on t_j needs no extra term. Each threshold
# belongs to one item, on one factor, in one group, because equality constraints
# and several groups are refused for these models. So t_j is well defined: no
# threshold is shared by items or groups with other shifts.

## ----- Specification ---------------------------------------------------------

# The groups, rows and classes that the shift needs, or NULL when no free
# intercept is reached. `binary` is TRUE for a model of binary items, whose free
# thresholds then take the place of the intercepts.
centring_spec <- function(pt, lavmodel, lavdata, binary = FALSE) {
  if (
    !binary &&
      (!isTRUE(lavmodel@meanstructure) ||
        lavdata@nlevels > 1L ||
        !identical(lavmodel@estimator, "ML") ||
        any(pt$op %in% c("<~", "|")))
  ) {
    return(NULL)
  }
  free_rows <- which(pt$free > 0L)
  thidx <- integer(length(pt$free))
  thidx[free_rows] <- seq_along(free_rows)
  groups <- lapply(sort(unique(pt$group[pt$group > 0L])), function(g) {
    centring_spec_group(pt, g, thidx)
  })
  groups <- groups[!vapply(groups, is.null, logical(1))]
  if (length(groups) == 0L) {
    return(NULL)
  }

  # A class moves only when its owner row is a receiver
  owner_rows <- free_rows[!duplicated(pt$free[free_rows])]
  int_rows <- sort(unlist(lapply(groups, `[[`, "recv_rows")))
  int_rows <- int_rows[int_rows %in% owner_rows]
  if (length(int_rows) == 0L) {
    return(NULL)
  }
  classes <- pt$free[int_rows]
  class_rows <- which(pt$free %in% classes)

  # Every row the shift reads or moves has the identity transform, apart from
  # the loadings of binary items, and no coefficient shares a class with a moved
  # intercept.
  coef_rows <- unlist(lapply(groups, `[[`, "coef_rows"))
  src_rows <- unlist(lapply(groups, `[[`, "src_rows"))
  load_rows <- if (binary) {
    coef_rows[pt$mat[coef_rows] %in% "lambda_std" & pt$free[coef_rows] > 0L]
  }
  used <- setdiff(c(coef_rows, src_rows, class_rows), load_rows)
  is_identity <- vapply(pt$ginv[used], identical, logical(1), identity)
  if (!all(is_identity) || any(pt$free[coef_rows] %in% classes)) {
    return(NULL)
  }
  if (!centring_classes_acyclic(groups, int_rows, classes, pt)) {
    return(NULL)
  }

  # Each group keeps the receivers that own their class
  groups <- lapply(groups, function(sg) {
    keep <- sg$recv_rows %in% int_rows
    sg$recv_var <- sg$recv_var[keep]
    sg$recv_pos <- match(sg$recv_rows[keep], int_rows)
    sg$recv_rows <- NULL
    sg$reach <- NULL
    sg
  })
  groups <- groups[lengths(lapply(groups, `[[`, "recv_var")) > 0L]

  out <- list(
    groups = groups,
    # The owner rows, one per class
    int_rows = int_rows,
    # Every row of a moved class, owners and copies, with the position of its
    # owner in int_rows and its unpacked theta index.
    class_rows = class_rows,
    class_owner = match(pt$free[class_rows], classes),
    class_thidx = thidx[class_rows],
    # Packed positions and unpacked theta indices of the owners
    packed = match(classes, pt$free[owner_rows]),
    owner_thidx = thidx[int_rows],
    n_classes = length(classes),
    # The coordinates of a fit, for the warm start of update()
    stamp = pt$names[int_rows]
  )
  if (binary) {
    out$threshold <- TRUE
    out$load_rows <- load_rows
    out$load_th <- thidx[load_rows]
  }
  out
}

# The variables, coefficients, sources and receivers of group g. thidx maps a
# row to its unpacked theta index (0 when the row is fixed).
centring_spec_group <- function(pt, g, thidx) {
  in_g <- pt$group == g
  start <- pt$parstart
  is_edge <- pt$free > 0L | (!is.na(start) & start != 0)
  coef_rows <- which(in_g & pt$op %in% c("=~", "~") & is_edge)
  if (length(coef_rows) == 0L) {
    return(NULL)
  }
  # Coefficient C[v, u]: the mean of v moves with the mean of u
  is_load <- pt$op[coef_rows] == "=~"
  v <- ifelse(is_load, pt$rhs[coef_rows], pt$lhs[coef_rows])
  u <- ifelse(is_load, pt$lhs[coef_rows], pt$rhs[coef_rows])
  nodes <- unique(c(v, u))
  n <- length(nodes)
  vi <- match(v, nodes)
  ui <- match(u, nodes)
  if (anyDuplicated(vi + (ui - 1L) * n) > 0L) {
    return(NULL)
  }
  A <- matrix(FALSE, n, n)
  A[cbind(vi, ui)] <- TRUE

  # A variable on a feedback loop reaches itself
  R <- A
  repeat {
    R_next <- R | (R %*% A) > 0
    if (identical(R_next, R)) {
      break
    }
    R <- R_next
  }
  on_cycle <- diag(R)

  mean_rows <- which(in_g & pt$op == "~1")
  mean_row <- mean_rows[match(nodes, pt$lhs[mean_rows])]
  # A binary item has a threshold, and its intercept is fixed at 0
  th_rows <- which(in_g & pt$op == "|")
  th_row <- th_rows[match(nodes, pt$lhs[th_rows])]
  mean_row[!is.na(th_row)] <- th_row[!is.na(th_row)]
  has_mean <- !is.na(mean_row)
  row_or_1 <- ifelse(has_mean, mean_row, 1L)
  free_int <- has_mean & pt$free[row_or_1] > 0L
  b <- start[row_or_1]
  exo <- rowSums(A) == 0
  far <- has_mean & !free_int & !is.na(b) & abs(b) > sqrt(.Machine$double.eps)
  src <- !on_cycle & colSums(A) > 0 & (free_int | (exo & far))
  if (!any(src)) {
    return(NULL)
  }
  passes <- !free_int & !on_cycle & !src

  # The variables each source reaches, directly or through variables that pass
  src_idx <- which(src)
  reach <- matrix(FALSE, n, length(src_idx))
  for (k in seq_along(src_idx)) {
    hit <- A[, src_idx[k]]
    repeat {
      from <- hit & passes
      hit_next <- hit | rowSums(A[, from, drop = FALSE]) > 0
      if (identical(hit_next, hit)) {
        break
      }
      hit <- hit_next
    }
    reach[, k] <- hit
  }
  recv <- free_int & !exo & rowSums(reach) > 0
  if (!any(recv)) {
    return(NULL)
  }

  coef_src <- src[ui]
  src_pos <- match(ui, src_idx)
  src_rows <- mean_row[src_idx]
  list(
    n = n,
    ns = length(src_idx),
    coef_rows = coef_rows,
    coef_v = vi,
    coef_u = ui,
    coef_src = coef_src,
    # Positions in C_n (n x n) and C_s (n x ns) of the coefficients
    idx_n = (vi + (ui - 1L) * n)[!coef_src],
    idx_s = (vi + (src_pos - 1L) * n)[coef_src],
    src_rows = src_rows,
    # The source of each coefficient from a source
    src_of_coef = src_pos[coef_src],
    passes = passes,
    th = c(thidx[coef_rows], thidx[src_rows]),
    recv_var = which(recv),
    recv_rows = mean_row[recv],
    reach = reach
  )
}

# The class of an owner depends on the classes of the free-valued sources that
# reach it. Kahn's algorithm: the classes must be ordered with no loop, a class
# that reaches itself included.
centring_classes_acyclic <- function(groups, int_rows, classes, pt) {
  dep <- vector("list", length(classes))
  for (sg in groups) {
    for (k in which(sg$recv_rows %in% int_rows)) {
      w <- sg$recv_var[k]
      s_cls <- pt$free[sg$src_rows[sg$reach[w, ]]]
      pos <- match(sg$recv_rows[k], int_rows)
      dep[[pos]] <- unique(c(dep[[pos]], match(s_cls, classes)))
    }
  }
  dep <- lapply(dep, function(x) x[!is.na(x)])
  left <- seq_along(classes)
  repeat {
    ready <- left[vapply(dep[left], function(x) !any(x %in% left), logical(1))]
    if (length(ready) == 0L) {
      break
    }
    left <- setdiff(left, ready)
  }
  length(left) == 0L
}

## ----- Shift and its Jacobian ------------------------------------------------

# The shift of every row of a moved class (in the order of spec$class_rows) at
# the row values x, and the chain-rule entries (theta index, x index,
# d x / d theta) of x = theta - d, both unpacked. Only the coefficient and
# source rows of x are read, and these have the identity transform. The entries
# of a loading of a binary item are d x / d lambda, which centring_load_jcb()
# takes to its angle. A loading is NaN at an angle beyond pi / 2, where the
# log-likelihood fails whatever the shift is.
centring_shift <- function(spec, x, jacobian = TRUE) {
  if (isTRUE(spec$threshold)) {
    x[is.nan(x)] <- 0
  }
  n_own <- length(spec$int_rows)
  d_own <- numeric(n_own)
  jac_i <- jac_v <- vector("list", n_own)
  for (sg in spec$groups) {
    n <- sg$n
    coef <- x[sg$coef_rows]
    q_s <- x[sg$src_rows]
    C_n <- matrix(0, n, n)
    C_n[sg$idx_n] <- coef[!sg$coef_src]
    C_s <- matrix(0, n, sg$ns)
    C_s[sg$idx_s] <- coef[sg$coef_src]
    a <- as.numeric(C_s %*% q_s)
    if (any(sg$passes)) {
      M <- solve(diag(n) - C_n * sg$passes)
      r <- as.numeric(M %*% (sg$passes * a))
    } else {
      r <- numeric(n)
    }
    d <- a + as.numeric(C_n %*% r)
    w <- sg$recv_var
    d_own[sg$recv_pos] <- d[w]
    if (!jacobian) {
      next
    }

    # Derivatives of d at the receivers: one column per coefficient, then one
    # per source.
    P_w <- diag(n)[w, , drop = FALSE]
    if (any(sg$passes)) {
      P_w <- P_w + C_n[w, , drop = FALSE] %*% (M * rep(sg$passes, each = n))
    }
    q <- numeric(length(sg$coef_rows))
    q[sg$coef_src] <- q_s[sg$src_of_coef]
    q[!sg$coef_src] <- r[sg$coef_u[!sg$coef_src]]
    dd <- cbind(
      P_w[, sg$coef_v, drop = FALSE] * rep(q, each = length(w)),
      P_w %*% C_s
    )
    for (k in seq_along(w)) {
      jac_i[[sg$recv_pos[k]]] <- sg$th
      jac_v[[sg$recv_pos[k]]] <- -dd[k, ]
    }
  }

  # Copies take the shift and the derivatives of their owner. A threshold moves
  # against the mean of its item.
  sign <- if (isTRUE(spec$threshold)) -1 else 1
  own <- spec$class_owner
  shift <- sign * d_own[own]
  if (!jacobian) {
    return(list(shift = shift, jcb = NULL))
  }
  lens <- lengths(jac_i)[own]
  jcb <- cbind(
    unlist(jac_i[own], use.names = FALSE),
    rep(spec$class_thidx, lens),
    sign * unlist(jac_v[own], use.names = FALSE)
  )
  jcb <- jcb[jcb[, 1L] != 0 & jcb[, 3L] != 0, , drop = FALSE]
  list(shift = shift, jcb = jcb)
}

# The entries of centring_shift() in the unpacked theta: those of a loading of a
# binary item times the derivative of lambda = sin(theta)
centring_load_jcb <- function(jcb, theta, spec) {
  hit <- which(jcb[, 1L] %in% spec$load_th)
  jcb[hit, 3L] <- jcb[hit, 3L] * cos(theta[jcb[hit, 1L]])
  jcb
}

## ----- Coordinates -----------------------------------------------------------

# An unpacked theta with raw intercepts in the centred coordinates (the inverse
# of the shift in pars_to_x()). The shift of a class reads the centred values of
# the classes before it, so the fixed-point passes end, exactly, after the depth
# of the order of the classes plus one.
centre_theta <- function(theta, pt) {
  spec <- attr(pt, "centring")
  # nocov start
  if (is.null(spec)) {
    return(theta)
  }
  # nocov end
  free_rows <- which(pt$free > 0L)
  rows <- spec$class_thidx
  raw <- theta[rows]
  pars <- pt$parstart
  for (pass in seq_len(spec$n_classes + 2L)) {
    pars[free_rows] <- theta
    pars[spec$load_rows] <- sin_inside(pars[spec$load_rows])
    new <- raw + centring_shift(spec, pars, jacobian = FALSE)$shift
    if (identical(new, theta[rows])) {
      return(theta)
    }
    theta[rows] <- new
  }
  # nocov start
  cli_abort(
    "The centred coordinates of the intercepts did not settle.",
    .internal = TRUE
  )
  # nocov end
}

# The same for a packed theta, with the matrix K of the equality constraints
# (NULL without them).
centre_packed <- function(theta_packed, pt, K = NULL) {
  if (is.null(attr(pt, "centring"))) {
    return(theta_packed)
  }
  theta <- if (is.null(K)) theta_packed else as.numeric(K %*% theta_packed)
  theta <- centre_theta(theta, pt)
  theta[!duplicated(pt$free[pt$free > 0L])]
}

# The chain-rule terms of the shift, added to the gradient `out` in the
# unpacked theta from the gradient `gll` in the unpacked x.
centring_chain_add <- function(out, gll, jcb) {
  if (is.null(jcb) || nrow(jcb) == 0L) {
    return(out)
  }
  i <- as.integer(jcb[, 1L])
  s <- rowsum(jcb[, 3L] * gll[jcb[, 2L]], i)
  i <- as.integer(rownames(s))
  out[i] <- out[i] + s[, 1L]
  out
}

## ----- Priors ----------------------------------------------------------------

# The spec of the shift between the coordinates of the fit and the values that
# the priors are on, or NULL when the priors read the coordinates. The priors
# sit on the raw intercepts, so a centred fit needs the shift. The attribute
# "threshold_prior" of the table is the spec of a model of binary items whose
# thresholds have their priors at the means of the covariates. There a centred
# fit reads the priors at its coordinates, and a fit that is not centred needs
# the shift.
centring_prior_spec <- function(pt) {
  centred <- attr(pt, "centring")
  at_mean <- attr(pt, "threshold_prior")
  if (is.null(at_mean)) {
    centred
  } else if (is.null(centred)) {
    at_mean
  }
}

# The shift of the prior of raw thresholds to the means of the covariates, at
# the row values x: t - tau for each threshold, and the chain-rule entries
# d t / d theta with the angles of the loadings in `theta`
threshold_prior_shift <- function(spec, x, theta) {
  shifted <- centring_shift(spec, x)
  jcb <- centring_load_jcb(shifted$jcb, theta, spec)
  jcb[, 3L] <- -jcb[, 3L]
  list(shift = shifted$shift, jcb = jcb)
}

# The packed parameters at which the prior is read. `spec` is that of
# centring_prior_spec(). The moved coordinates hold the raw values from x
# (packed), plus the shift to the means of the covariates when x has one.
centring_prior_pars <- function(pars, x, spec) {
  if (!is.null(spec)) {
    pars[spec$packed] <- x[spec$packed]
    at_mean <- attr(x, "threshold_prior")
    if (!is.null(at_mean)) {
      pars[spec$packed] <- pars[spec$packed] + at_mean$shift
    }
  }
  pars
}

# The prior gradient in the coordinates of the fit: the gradient at the values
# of centring_prior_pars() plus its pull through the shift on the coefficients
# and the sources.
centring_prior_grad <- function(grad, x, spec, K = NULL) {
  jcb <- attr(x, "threshold_prior")$jcb %||% attr(x, "centring_jcb")
  if (is.null(spec) || is.null(jcb) || nrow(jcb) == 0L) {
    return(grad)
  }
  # Owner rows only: a copy repeats the entries of its owner
  p <- spec$packed[match(jcb[, 2L], spec$owner_thidx)]
  keep <- !is.na(p)
  m_unpacked <- if (is.null(K)) length(grad) else nrow(K)
  cross <- centring_chain_add(
    numeric(m_unpacked),
    grad[p[keep]],
    cbind(jcb[keep, 1L], seq_len(sum(keep)), jcb[keep, 3L])
  )
  if (!is.null(K)) {
    cross <- as.numeric(cross %*% K)
  }
  grad + cross
}

# Prior draws of an unpacked theta, which hold the values that the priors are
# on, in the coordinates of the fit (in the angles of the loadings)
centring_prior_theta <- function(theta, pt) {
  if (is.null(attr(pt, "threshold_prior"))) {
    return(centre_theta(theta, pt))
  }
  spec <- centring_prior_spec(pt)
  if (!is.null(spec)) {
    pars <- pt$parstart
    pars[pt$free > 0L] <- theta
    pars[spec$load_rows] <- sin_inside(pars[spec$load_rows])
    rows <- spec$class_thidx
    shift <- centring_shift(spec, pars, jacobian = FALSE)$shift
    theta[rows] <- theta[rows] - shift
  }
  theta
}

## ----- Summaries -------------------------------------------------------------

# The SD, the quantiles and the skew-normal of a centred intercept are
# summaries of its draws, so they carry the Monte Carlo error of the draws.
# With the 1000 draws of the fit, this error reached a tenth of a posterior SD
# at the 2.5% point, and a skew-normal fitted to nearly normal draws could take
# a skew that the posterior does not have. So these summaries come from a draw
# of their own, of centring_nsamp draws or nsamp when that is larger. It draws
# only the coordinates that the shift reads and those of the intercepts, which
# the copula couples as in the full draw, and it computes no likelihood, so
# its cost is mostly that of the skew-normal fits to its draws.
centring_nsamp <- 20000L

# The packed coordinates of the draw of its own: those of the free rows that
# the shift reads, and those of the intercepts
centring_draw_cols <- function(pt) {
  spec <- attr(pt, "centring")
  read_rows <- unlist(lapply(spec$groups, function(sg) {
    c(sg$coef_rows, sg$src_rows)
  }))
  rows <- unique(c(read_rows, spec$int_rows))
  rows <- rows[pt$free[rows] > 0L]
  sort(unique(centring_packed_of(rows, pt)))
}

# The packed position of the free rows `rows`
centring_packed_of <- function(rows, pt) {
  free_rows <- which(pt$free > 0L)
  owner_rows <- free_rows[!duplicated(pt$free[free_rows])]
  match(pt$free[rows], pt$free[owner_rows])
}

# The draw of its own: nsamp draws of the coordinates centring_draw_cols(pt)
# from the copula of sample_params(), with the marginals `sn` (see
# sample_params_marginals()) and the correlation matrix `corr` of the packed
# theta. It leaves the random stream as it found it, so the rest of the fit
# draws the same numbers as without it.
#
# For a model of binary items the draws of the angles are cut as in
# sample_params(), and the draws are in the base coordinates of R/binary-map.R,
# the angles and the centred thresholds.
centring_own_draw <- function(sn, corr, pt, nsamp) {
  cols <- centring_draw_cols(pt)
  theta <- with_rng_kept(sn_draws(
    sn[cols, , drop = FALSE],
    NULL,
    nsamp,
    corr = corr[cols, cols, drop = FALSE]
  ))
  if (!isTRUE(attr(pt, "centring")$threshold)) {
    return(theta)
  }
  full <- matrix(0, nsamp, nrow(sn))
  full[, cols] <- theta
  full <- cut_angle_draws(full, sn, pt)
  if (!is.null(attr(pt, "loading_map"))) {
    full <- apply_rows(full, loading_to_base, lm = attr(pt, "loading_map"))
  }
  full[, cols, drop = FALSE]
}

# Draws of the raw values of the centred intercepts, one column per owner in the
# order of spec$int_rows, and their posterior means, from the draws `theta` of
# the packed coordinates centring_draw_cols(pt) (one column each) and the
# marginal means `theta_mean` of the packed theta.
#
# A raw intercept is b = theta - d(theta), the centred coordinate less the
# shift. The plain mean of the draws of b carries the Monte Carlo error of the
# shift, which is large when the mean of a source is far from zero. But the
# marginal means of the theta draws are known, and the shift is linear in theta
# up to a small remainder. So the mean of b is theta_mean less the shift at
# theta_mean, less the mean of the remainder over the draws. This is a control
# variate with fixed weights (the gradient of the shift at theta_mean), so it
# has the same expectation as the plain mean, and its error is that of the
# remainder only. It is 0 when the shift is linear in theta, as for the
# indicator of a factor whose loading is fixed.
#
# The thresholds of binary items take the plain mean of the draws, because the
# means of the angles are not those of their marginals when these are cut. Its
# error is 0.7% of the posterior SD of the threshold with centring_nsamp draws.
centring_draws <- function(theta, theta_mean, pt) {
  spec <- attr(pt, "centring")
  cols <- centring_draw_cols(pt)
  free_rows <- which(pt$free > 0L)
  nsamp <- nrow(theta)

  # The draws of rows of pt, one column per row. A fixed row keeps its value.
  value_of <- function(r) {
    out <- matrix(pt$parstart[r], nsamp, length(r), byrow = TRUE)
    free <- pt$free[r] > 0L
    out[, free] <- theta[, match(centring_packed_of(r[free], pt), cols)]
    load <- r %in% spec$load_rows
    out[, load] <- sin(out[, load])
    out
  }
  shift <- centring_shift_draws(spec, value_of)
  if (isTRUE(spec$threshold)) {
    draws <- value_of(spec$int_rows) + shift
    return(list(draws = draws, means = colMeans(draws)))
  }
  draws <- value_of(spec$int_rows) - shift

  # The means by the control variate
  pars <- pt$parstart
  pars[free_rows] <- theta_mean[centring_packed_of(free_rows, pt)]
  at_mean <- centring_shift(spec, pars)
  shift_mean <- at_mean$shift[match(spec$int_rows, spec$class_rows)]
  jcb <- at_mean$jcb
  means <- vapply(
    seq_along(spec$int_rows),
    function(k) {
      # The entries of jcb are d x / d theta = -d d / d theta, with theta
      # indices that name the free rows
      hit <- jcb[, 2L] == spec$owner_thidx[k]
      r <- free_rows[jcb[hit, 1L]]
      dev <- sweep(value_of(r), 2L, pars[r])
      lin <- -as.numeric(dev %*% jcb[hit, 3L])
      pars[spec$int_rows[k]] -
        shift_mean[k] -
        mean(shift[, k] - shift_mean[k] - lin)
    },
    numeric(1)
  )
  list(draws = draws, means = means)
}

# The shift of each owner (in the order of spec$int_rows) in every draw, as
# centring_shift() gives it at one point. value_of(rows) returns the draws of
# rows of pt, one column per row. The products run over the coefficients, one
# at a time for all draws, so the shifts equal those of centring_shift() up to
# rounding.
centring_shift_draws <- function(spec, value_of) {
  out <- NULL
  for (sg in spec$groups) {
    coef <- value_of(sg$coef_rows)
    q_s <- value_of(sg$src_rows)
    nsamp <- nrow(coef)
    if (is.null(out)) {
      out <- matrix(0, nsamp, length(spec$int_rows))
    }
    # The product of C restricted to the coefficients ks with the draws y,
    # where coefficient ks[i] reads column from[i] of y
    times <- function(y, ks, from) {
      z <- matrix(0, nsamp, sg$n)
      for (i in seq_along(ks)) {
        v <- sg$coef_v[ks[i]]
        z[, v] <- z[, v] + coef[, ks[i]] * y[, from[i]]
      }
      z
    }
    k_s <- which(sg$coef_src)
    k_n <- which(!sg$coef_src)
    a <- times(q_s, k_s, sg$src_of_coef)

    # r = M D a solves r = D (a + C_n r). D C_n is nilpotent, so the passes
    # settle, exactly, within n of them.
    r <- matrix(0, nsamp, sg$n)
    if (any(sg$passes)) {
      pass <- rep(sg$passes, each = nsamp)
      for (step in seq_len(sg$n)) {
        r_next <- (a + times(r, k_n, sg$coef_u[k_n])) * pass
        if (identical(r_next, r)) {
          break
        }
        r <- r_next
      }
    }
    d <- a + times(r, k_n, sg$coef_u[k_n])
    out[, sg$recv_pos] <- d[, sg$recv_var, drop = FALSE]
  }
  out
}

# A summary of draws (from summarise_samples() or summarise_samples_sn())
# moved by delta: its mean, quantiles and mode, its density and the location
# of its skew-normal.
shift_draw_summary <- function(summ, delta) {
  at <- setdiff(names(summ$summary), "SD")
  summ$summary[at] <- summ$summary[at] + delta
  if (!is.null(summ$pdf_data)) {
    summ$pdf_data$x <- summ$pdf_data$x + delta
  }
  if (!is.null(summ$sn_params)) {
    summ$sn_params[["xi"]] <- summ$sn_params[["xi"]] + delta
  }
  summ
}

## ----- Accessors -------------------------------------------------------------

# The owner rows of the moved classes, whose summaries come from the draws
centring_summary_rows <- function(pt) {
  attr(pt, "centring")$int_rows %||% integer(0)
}

# The names of the moved intercepts, which mark the coordinates of a fit
centring_stamp <- function(pt) {
  attr(pt, "centring")$stamp %||% character(0)
}
