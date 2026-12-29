# Internal machinery for Taylor-approximation leave-one-out cross-validation.
# The user-facing interface lives in R/method-loo.R.
#
# For a unit u (a subject for LOSO, a cluster for LOCO) with log-likelihood
# contribution l_u(theta), score s_u and Hessian H_u at the posterior summary
# (theta, Sigma), the case-deletion predictive density is approximated by a
# Taylor expansion of l_u around theta:
#
#   log_cpo_1 = l_u - 1/2 s_u' Sigma s_u
#   log_cpo_2 = l_u - 1/2 s_u' (Sigma^-1 + H_u)^-1 s_u + 1/2 log|I + Sigma H_u|
#
# and the full-posterior pointwise predictive density (used for p_loo) has the
# sign-flipped Gaussian-integral form
#
#   lpd_1 = l_u + 1/2 s_u' Sigma s_u
#   lpd_2 = l_u + 1/2 s_u' (Sigma^-1 - H_u)^-1 s_u - 1/2 log|I - Sigma H_u|
#
# Everything is evaluated from a single fit: no refitting and no sampling.

# Model-implied moments from a lavaan model whose parameters are already set.
# Single-level: a list over groups, each holding that group's (mu, Sigma) --
# lavaan's implied blocks are group-indexed there. Two-level: the flat
# within/between view of group g, whose blocks are the levels. Under
# conditional.x: per group, the moments of the outcomes given the covariates
# (res_int, res_slopes, Sigma), and no mu, so that a code path that forgets to
# take the residuals (loso_cond_rows()) fails instead of scoring raw outcomes.
loo_implied_moments <- function(
  lavmodel_x,
  two_level = FALSE,
  g = 1L,
  imp = lavaan::lav_model_implied(lavmodel_x)
) {
  if (two_level) {
    imp <- twolevel_group_implied(imp, g)
    pw <- ncol(imp$cov[[1L]])
    pb <- ncol(imp$cov[[2L]])
    list(
      mu_w = if (is.null(imp$mean[[1L]])) {
        rep(0, pw) # nocov
      } else {
        as.numeric(imp$mean[[1L]])
      },
      Sigma_w = imp$cov[[1L]],
      mu_b = if (is.null(imp$mean[[2L]])) {
        rep(0, pb) # nocov
      } else {
        as.numeric(imp$mean[[2L]])
      },
      Sigma_b = imp$cov[[2L]]
    )
  } else if (isTRUE(lavmodel_x@conditional.x)) {
    # imp$cov would partially match imp$cov.x here, hence [[ ]]
    lapply(seq_along(imp[["res.cov"]]), function(g) {
      Sigma <- imp[["res.cov"]][[g]]
      res_int <- imp[["res.int"]][[g]]
      list(
        res_int = if (is.null(res_int)) {
          rep(0, ncol(Sigma)) # nocov
        } else {
          as.numeric(res_int)
        },
        res_slopes = imp[["res.slopes"]][[g]],
        Sigma = Sigma
      )
    })
  } else {
    lapply(seq_along(imp$cov), function(g) {
      p <- ncol(imp$cov[[g]])
      list(
        mu = if (is.null(imp$mean[[g]])) {
          rep(0, p)
        } else {
          as.numeric(imp$mean[[g]])
        },
        Sigma = imp$cov[[g]]
      )
    })
  }
}

# Derivative pieces that are constant across units at a given theta: build
# once, reuse for every unit. `theta` is in the packed space (as stored in
# `theta_star`); equality constraints are unpacked with ceq.simple.K before
# the transformation and scores are repacked in loo_chain_rule().
loo_grad_cache <- function(
  theta,
  lavmodel,
  pt,
  two_level = FALSE,
  g = 1L,
  panel = NULL
) {
  K <- NULL
  if (isTRUE(lavmodel@ceq.simple.only)) {
    K <- lavmodel@ceq.simple.K
  }
  theta_unp <- if (is.null(K)) theta else as.numeric(K %*% theta)
  map <- pars_to_x_map(pt)
  x <- pars_to_x(theta_unp, pt, map)
  lavmodel_x <- lavaan::lav_model_set_parameters(lavmodel, x)
  jcb_mat <- attr(x, "jcb_mat")
  imp <- lavaan::lav_model_implied(lavmodel_x)
  if (!is.null(panel)) {
    imp <- latent_panel_moments(lavmodel_x, imp, panel)
    if (is.null(imp)) {
      cli_abort("Invalid person-mean moments for leave-one-person-out scoring.")
    }
  }
  list(
    x = x,
    panel = panel,
    mom = loo_implied_moments(lavmodel_x, two_level, g, imp),
    Delta = if (two_level) {
      delta <- twolevel_delta(lavmodel_x, g)
      if (!is.null(panel)) {
        delta <- latent_panel_delta(delta, imp$panel, panel)
      }
      list(delta)
    } else {
      lavaan___lav_model_delta(lavmodel_x, glist = lavmodel_x@GLIST)
    },
    jcb_vec = pars_to_x_jcb(theta_unp, pt, map),
    sd1sd2 = attr(x, "sd1sd2"),
    jcb_mat = jcb_mat,
    centring_jcb = attr(x, "centring_jcb"),
    # The Jacobian of each block of the xcpc map (see R/cor-map.R)
    xcpc_jcb = cor_map_jacobians(attr(x, "xcpc"), map$xcpc),
    K = K
  )
}

# Chain rule for likelihood gradients, vectorised over units: an n x q matrix
# of gradients w.r.t. lavaan-x (unpacked columns) becomes an n x m matrix
# w.r.t. packed theta. Mirrors the Jacobian adjustment in joint_lp_grad().
loo_chain_rule <- function(gll_x, cache) {
  n <- nrow(gll_x)
  G <- gll_x * rep(cache$jcb_vec * cache$sd1sd2, each = n)
  jm <- cache$jcb_mat
  if (!is.null(jm) && nrow(jm) > 0L) {
    for (k in seq_len(nrow(jm))) {
      G[, jm[k, 1L]] <- G[, jm[k, 1L]] + jm[k, 3L] * gll_x[, jm[k, 2L]]
    }
  }
  # The rows of the xcpc map hold the gradient with respect to the
  # correlations, and go to the coordinates of the map
  for (bj in cache$xcpc_jcb) {
    G[, bj$idx] <- G[, bj$idx, drop = FALSE] %*% bj$J
  }
  # The centred intercepts (see R/centring.R)
  cj <- cache$centring_jcb
  if (!is.null(cj) && nrow(cj) > 0L) {
    for (k in seq_len(nrow(cj))) {
      G[, cj[k, 1L]] <- G[, cj[k, 1L]] + cj[k, 3L] * gll_x[, cj[k, 2L]]
    }
  }
  if (!is.null(cache$K)) {
    G <- G %*% cache$K
  }
  G
}

# ---- LOSO (single level): per-row log-likelihoods and theta-scores ---------

# Data view for the unit kernels, one entry per group (groups are
# independent, so every transformation is blockwise). With an estimated
# mean structure the units are iid within group and Y is used as-is.
# Without one the fit uses the marginalised likelihood (saturated means,
# flat priors, integrated out), under which units are exchangeable within
# their group and the coherent unit contribution is the case-deletion
# conditional
#   l_i = log phi(y_i; ybar_{g,-i}, c_g * Sigma_g),  c_g = n_g / (n_g - 1),
# which equals log phi(ytilde_i; 0, Sigma_g) - (p_g/2) log c_g with
# ytilde_i = sqrt(c_g) (y_i - ybar_g). Transforming the data once lets
# every iid kernel (casewise logliks, mvn scores, chain rule,
# second-order) apply verbatim -- the zero implied mean is then exact, and
# the theta-free constant shifts l_i without touching the scores. The
# transformation always uses the group's full-data ybar_g and n_g,
# regardless of any `units` subset. For the conditional (fixed.x) flavour
# the same marginalisation applies blockwise -- flat priors on
# (mu_y, mu_x) reparameterise with unit Jacobian to the regression
# intercept and mu_x, so the conditional contribution is the difference of
# two exchangeable conditionals. The subtracted x-block term evaluated on
# the transformed data carries its own theta-free constant, returned as
# `lx_const` (per group; x_idx gives each group's frozen exogenous
# columns). A conditional.x fit keeps its covariates out of X, in lavdata@eXo,
# which the view carries as `eXo` (NULL for any other fit). Its rows are scored
# as the residuals of the outcomes on the covariates (loso_cond_rows()), and
# lavaan forces a mean structure there, so the view returns before the
# transformation.
loso_data_view <- function(lavmodel, lavdata, x_idx = NULL) {
  G <- lavdata@ngroups
  Y <- lavdata@X[seq_len(G)]
  eXo <- if (isTRUE(lavmodel@conditional.x)) lavdata@eXo[seq_len(G)]
  if (isTRUE(lavmodel@meanstructure)) {
    return(list(Y = Y, eXo = eXo, l_const = numeric(G), lx_const = numeric(G)))
  }
  l_const <- lx_const <- numeric(G)
  for (g in seq_len(G)) {
    n <- nrow(Y[[g]])
    cc <- n / (n - 1)
    l_const[g] <- -0.5 * ncol(Y[[g]]) * log(cc)
    lx_const[g] <- 0.5 * length(x_idx[[g]]) * log(cc)
    Y[[g]] <- sqrt(cc) * sweep(Y[[g]], 2L, colMeans(Y[[g]]), "-")
  }
  list(Y = Y, l_const = l_const, lx_const = lx_const)
}

# Resolve the requested units of a single-level fit against its
# group-stacked rows. Units are identified by case index (the row number
# of the analysed dataset, as recorded in lavdata@case.idx), so a unit
# keeps its identity across fits that assign or order groups differently.
# Returns, in the requested order, each unit's id and group, plus the
# per-group gather/scatter maps: pos[[g]] indexes rows within group g's
# data block, rows[[g]] their positions in the output vectors.
loso_resolve_units <- function(lavdata, units) {
  G <- lavdata@ngroups
  ids_g <- lavdata@case.idx[seq_len(G)]
  ids <- unlist(ids_g)
  grp <- rep.int(seq_len(G), lengths(ids_g))
  if (is.null(units)) {
    sel <- seq_along(ids)
  } else {
    units <- as.integer(units)
    sel <- match(units, ids)
    if (length(units) == 0L || anyNA(sel) || anyDuplicated(units) > 0L) {
      cli_abort(
        "{.arg units} must be distinct case numbers of the analysed data
         (the row numbers recorded in the fit)."
      )
    }
  }
  pos_in_group <- sequence(lengths(ids_g))
  grp_sel <- grp[sel]
  list(
    ids = ids[sel],
    grp = grp_sel,
    rows = lapply(seq_len(G), function(g) which(grp_sel == g)),
    pos = lapply(seq_len(G), function(g) pos_in_group[sel][grp_sel == g]),
    n = length(sel)
  )
}

# ---- LOSO under conditional.x: rows scored given their covariates -----------
#
# A single-level fit with conditional.x = TRUE has the likelihood of the
# outcomes y_i given the covariates x_i, with implied intercepts nu, slopes B
# and residual covariance Sigma (lavaan's res.int, res.slopes and res.cov).
# The density of y_i given x_i is the density of the residual
# e_i = y_i - nu - B x_i under N(0, Sigma), so the rows are passed to the row
# kernels as residuals with zero mean. A missing outcome gives a missing
# residual, and the row is scored on the outcomes it has. These are the
# conditional scores of the same model fitted with fixed.x = TRUE,
# conditional.x = FALSE and meanstructure = TRUE: the frozen covariate moments
# cancel from the conditional moments of that joint model. Without the mean
# structure that fit marginalises the means and has other free parameters.

# The covariate rows of the units of group g of a conditional.x fit, NULL for
# any other fit.
loso_cond_x <- function(dv, uv, g) {
  if (is.null(dv$eXo)) {
    return(NULL)
  }
  dv$eXo[[g]][uv$pos[[g]], , drop = FALSE]
}

# The rows Y of a conditional.x group, with covariates X and moments mom (see
# loo_implied_moments()), as zero-mean Gaussian rows: the residuals, with the
# residual covariance.
loso_cond_rows <- function(Y, X, mom) {
  E <- Y - rep(mom$res_int, each = nrow(Y))
  if (length(mom$res_slopes) > 0L) {
    E <- E - X %*% t(mom$res_slopes)
  }
  list(Y = E, mom = list(mu = numeric(ncol(E)), Sigma = mom$Sigma))
}

# The design rows z_i = (1, x_i) of the regression coefficients. lavaan forces
# a mean structure under conditional.x, so its Delta always has intercept rows:
# p (q + 1) rows of coefficients for p outcomes and q covariates, then vech
# Sigma.
loso_cond_design <- function(X, n_rows, p) {
  if (n_rows != p * (ncol(X) + 1L) + p * (p + 1L) / 2L) {
    # nocov start
    cli_abort(c(
      "{.fn loo} cannot read the conditional moments of this fit.",
      "i" = "Fit the model with {.code conditional.x = FALSE},
             {.code fixed.x = TRUE} and {.code meanstructure = TRUE}, which
             gives the same scores."
    ))
    # nocov end
  }
  cbind(1, X)
}

# The moment scores of conditional.x rows, in the rows of lavaan's Delta.
# lavaan stacks the regression coefficients beta = rbind(t(nu), t(B)), a
# (q + 1) x p matrix, by column (vec beta: for each outcome, its intercept and
# then its slopes), and then vech Sigma. The score of beta[c, r] for row i is
# z_ic a_ir, with a_i the mean score of the residual row. The vech Sigma scores
# are those of the residual row.
loso_cond_moment_scores <- function(Y, X, mom, n_rows) {
  rr <- loso_cond_rows(Y, X, mom)
  sc <- if (anyNA(rr$Y)) {
    fiml_scores_mu_vech(rr$Y, rr$mom)
  } else {
    mvn_scores_rows(rr$Y, rr$mom$mu, rr$mom$Sigma)
  }
  p <- ncol(Y)
  Z <- loso_cond_design(X, n_rows, p)
  n_z <- ncol(Z)
  a <- sc[, seq_len(p), drop = FALSE]
  beta_sc <- a[, rep(seq_len(p), each = n_z), drop = FALSE] *
    Z[, rep(seq_len(n_z), times = p), drop = FALSE]
  cbind(beta_sc, sc[, -seq_len(p), drop = FALSE])
}

# ---- FIML (missing data): observed-data casewise kernels --------------------
#
# Under FIML the fitted likelihood is the observed-data likelihood, so each
# unit's contribution is Gaussian on the entries it actually has,
#   l_i = log N(y_i,obs ; mu[o_i], Sigma[o_i, o_i]),
# scoring the held-out unit on its observed entries with its full row removed
# from the conditioning set. Rows sharing a missing pattern share the observed
# set o_i, so the complete-data kernels evaluate verbatim on the subsetted
# moments; scores scatter back into full (mu, vech Sigma) coordinates (zero
# where unobserved, since l_i does not depend on the unobserved blocks). FIML
# forces a mean structure, so the saturated-means transformation never
# coincides with missingness and the iid kernels apply as-is. Under fixed.x the
# conditional flavour subtracts each row's covariate density on the covariate
# entries it has (missing = "ml.x" keeps rows with missing covariates), and a
# row with none adds nothing. A conditional.x fit has only its outcomes in X
# and is scored on its residuals, so it needs no subtraction. inlav_loo()
# leaves out of the scored units any row with nothing to predict: no observed
# entries, or no observed outcomes under the conditional flavour.

# Rows grouped by missing pattern: each entry lists the row positions (within
# Y) sharing a pattern and that pattern's observed column indices.
fiml_patterns <- function(Y) {
  obs <- !is.na(Y)
  key <- apply(obs, 1L, paste0, collapse = "")
  lapply(
    split(seq_len(nrow(Y)), key),
    function(rows) list(rows = rows, o = which(obs[rows[1L], ]))
  )
}

# Column-major lower-triangle (lavaan vech) index of full-matrix entry (a, b)
vech_idx <- function(a, b, p) {
  lo <- pmin(a, b)
  hi <- pmax(a, b)
  (lo - 1L) * p - (lo - 1L) * lo / 2L + hi
}

# Vectorised per-row multivariate normal log-likelihood at fixed moments
mvn_loglik_rows <- function(Y, mu, Sigma) {
  p <- length(mu)
  Sigma_inv <- chol2inv(chol(Sigma))
  log_det <- as.numeric(determinant(Sigma, logarithm = TRUE)$modulus)
  D <- sweep(Y, 2L, mu, "-")
  quad <- rowSums((D %*% Sigma_inv) * D)
  as.numeric(-0.5 * (p * log(2 * pi) + log_det + quad))
}

# Per-row log-likelihood at fixed moments. Complete rows use the full moments;
# rows with missing entries are scored on their observed subset (the FIML
# observed-data contribution), grouping rows by pattern so each subset is
# factorised once.
loso_loglik_all <- function(Y, mom) {
  if (!anyNA(Y)) {
    return(mvn_loglik_rows(Y, mom$mu, mom$Sigma))
  }
  out <- numeric(nrow(Y))
  for (pat in fiml_patterns(Y)) {
    o <- pat$o
    if (length(o) == 0L) {
      next # nothing observed, log-density zero
    }
    out[pat$rows] <- mvn_loglik_rows(
      Y[pat$rows, o, drop = FALSE],
      mom$mu[o],
      mom$Sigma[o, o, drop = FALSE]
    )
  }
  out
}

# All-rows theta-scores at one theta from a single shared build; row i is
# the gradient of row i's log-likelihood w.r.t. packed theta. Y holds rows
# of one group; its Delta block has columns for all free parameters, so
# the result needs no cross-group assembly
# Complete-data (mu, vech Sigma)-coordinate scores, one row per observation;
# a lone row is duplicated because lavaan drops a single-row matrix internally
mvn_scores_rows <- function(Y, mu, Sigma) {
  n <- nrow(Y)
  Yc <- if (n == 1L) rbind(Y, Y) else Y
  sc <- lavaan___lav_mvn_sc_mu_sigma(
    y = Yc,
    wt = NULL,
    mu = mu,
    sigma_1 = Sigma
  )
  if (n == 1L) sc[1L, , drop = FALSE] else sc
}

# (mu, vech Sigma)-coordinate scores with missing entries: per pattern, the
# complete-data scores on the observed subset scattered into full coordinates
# (zero where unobserved)
fiml_scores_mu_vech <- function(Y, mom) {
  p <- length(mom$mu)
  SC <- matrix(0, nrow(Y), p + p * (p + 1L) / 2L)
  for (pat in fiml_patterns(Y)) {
    o <- pat$o
    po <- length(o)
    sck <- mvn_scores_rows(
      Y[pat$rows, o, drop = FALSE],
      mom$mu[o],
      mom$Sigma[o, o, drop = FALSE]
    )
    pr <- which(lower.tri(diag(po), diag = TRUE), arr.ind = TRUE)
    cols <- c(o, p + vech_idx(o[pr[, 1L]], o[pr[, 2L]], p))
    SC[pat$rows, cols] <- sck
  }
  SC
}

# X holds the covariates of the rows of a conditional.x fit (NULL otherwise)
loso_scores_theta <- function(
  theta,
  Y,
  lavmodel,
  pt,
  cache = NULL,
  group = 1L,
  X = NULL
) {
  if (is.null(cache)) {
    cache <- loo_grad_cache(theta, lavmodel, pt, two_level = FALSE)
  }
  mom <- cache$mom[[group]]
  Delta_g <- cache$Delta[[group]]
  if (!is.null(X)) {
    scores <- loso_cond_moment_scores(Y, X, mom, nrow(Delta_g))
    return(loo_chain_rule(scores %*% Delta_g, cache))
  }
  scores <- if (anyNA(Y)) {
    fiml_scores_mu_vech(Y, mom)
  } else {
    mvn_scores_rows(Y, mom$mu, mom$Sigma)
  }
  # Without an estimated mean structure Delta has only the vech(Sigma) rows,
  # so drop the leading Mu columns of the scores
  n_sig <- nrow(Delta_g)
  n_tot <- ncol(scores)
  if (n_tot > n_sig) {
    scores <- scores[, (n_tot - n_sig + 1L):n_tot, drop = FALSE]
  }
  loo_chain_rule(scores %*% Delta_g, cache)
}

# Which resolved units have at least one observed entry (all of them unless
# rows are fully missing under FIML, which lavaan keeps in the data). x_idx
# gives each group's covariate columns, which a conditional score does not
# predict, so they are left out of the check.
loso_observed_units <- function(uv, lavdata, x_idx = NULL) {
  keep <- logical(uv$n)
  for (g in seq_along(uv$rows)) {
    Xg <- lavdata@X[[g]][uv$pos[[g]], , drop = FALSE]
    if (length(x_idx[[g]]) > 0L) {
      Xg <- Xg[, -x_idx[[g]], drop = FALSE]
    }
    keep[uv$rows[[g]]] <- rowSums(!is.na(Xg)) > 0L
  }
  keep
}

# Stacked per-unit log-likelihoods over the resolved units (uv), scattered
# back into the requested order; includes the exchangeability constant of
# each unit's group (zero with a mean structure)
loso_loglik_units <- function(uv, dv, mom) {
  out <- numeric(uv$n)
  for (g in seq_along(dv$Y)) {
    rows <- uv$rows[[g]]
    if (length(rows) == 0L) {
      next
    }
    Yg <- dv$Y[[g]][uv$pos[[g]], , drop = FALSE]
    mom_g <- mom[[g]]
    Xg <- loso_cond_x(dv, uv, g)
    if (!is.null(Xg)) {
      rr <- loso_cond_rows(Yg, Xg, mom_g)
      Yg <- rr$Y
      mom_g <- rr$mom
    }
    out[rows] <- loso_loglik_all(Yg, mom_g) + dv$l_const[g]
  }
  out
}

# Stacked per-unit theta-scores over the resolved units at one theta; the
# per-theta build (cache) is shared across groups
loso_scores_units <- function(theta, uv, dv, lavmodel, pt, cache = NULL) {
  if (is.null(cache)) {
    cache <- loo_grad_cache(theta, lavmodel, pt, two_level = FALSE)
  }
  out <- matrix(0, uv$n, length(theta))
  for (g in seq_along(dv$Y)) {
    rows <- uv$rows[[g]]
    if (length(rows) == 0L) {
      next
    }
    Yg <- dv$Y[[g]][uv$pos[[g]], , drop = FALSE]
    out[rows, ] <- loso_scores_theta(
      theta,
      Yg,
      lavmodel,
      pt,
      cache,
      group = g,
      X = loso_cond_x(dv, uv, g)
    )
  }
  out
}

# ---- LOCO (two level): per-cluster sufficient stats, loglik, theta-scores --

loco_suff_stats <- function(lavdata, g = 1L) {
  Lp <- lavdata@Lp[[g]]
  cluster_idx <- Lp$cluster.idx[[2L]]
  X <- lavdata@X[[g]]

  J <- Lp$nclusters[[2L]]
  p <- ncol(X)
  # lavaan's kernels take the cluster means of the other variables in data
  # column order, which differs from the order of both.idx when the levels list
  # the variables in different orders
  z_idx <- Lp$between.idx[[2L]]
  y_idx <- setdiff(seq_len(p), z_idx)
  zy_idx <- c(z_idx, y_idx)
  d <- length(zy_idx)

  n_j <- integer(J)
  S <- vector("list", J)
  mean_d <- vector("list", J)
  ybar <- matrix(0, J, p)
  for (j in seq_len(J)) {
    Yj <- X[cluster_idx == j, , drop = FALSE]
    n_j[j] <- nrow(Yj)
    ybar[j, ] <- colMeans(Yj)
    Yc <- sweep(Yj, 2L, ybar[j, ], "-")
    S[[j]] <- crossprod(Yc)
    mean_d[[j]] <- ybar[j, zy_idx]
  }
  list(
    J = J,
    n_j = n_j,
    S = S,
    mean_d = mean_d,
    Lp = Lp,
    p = p,
    d = d,
    ybar = ybar,
    zy_idx = zy_idx,
    cluster_idx = cluster_idx,
    g = g
  )
}

# Single-cluster sample statistics in the (YLp, Lp) shapes that lavaan's
# two-level loglik/gradient kernels expect
loco_stats_build <- function(nj, S_j, mean_d_j, css) {
  S_w_j <- if (nj > 1L) S_j / (nj - 1L) else matrix(0, css$p, css$p)
  YLp_j <- list(
    NULL,
    list(
      Sigma.W = S_w_j,
      cov.d = list(matrix(0, css$d, css$d)),
      mean.d = list(mean_d_j),
      loglik.x = 0
    )
  )
  Lp_j <- css$Lp
  Lp_j$nclusters[[1L]] <- nj
  Lp_j$nclusters[[2L]] <- 1L
  Lp_j$cluster.size[[2L]] <- nj
  Lp_j$cluster.sizes[[2L]] <- nj
  Lp_j$ncluster.sizes[[2L]] <- 1L
  Lp_j$cluster.size.ns[[2L]] <- 1L
  list(YLp = YLp_j, Lp = Lp_j)
}

loco_unit_stats <- function(j, css) {
  loco_stats_build(css$n_j[j], css$S[[j]], css$mean_d[[j]], css)
}

loco_loglik_us <- function(us, mom) {
  as.numeric(twolevel_loglik_samp(
    us$YLp,
    us$Lp,
    mom$mu_w,
    mom$Sigma_w,
    mom$mu_b,
    mom$Sigma_b,
    log2pi = TRUE,
    minus_two = FALSE
  ))
}

loco_loglik_one <- function(j, css, mom) {
  loco_loglik_us(loco_unit_stats(j, css), mom)
}

loco_grad_x_us <- function(us, mom, Delta) {
  DX <- twolevel_dlogl_samp(
    us$YLp,
    us$Lp,
    mom$mu_w,
    mom$Sigma_w,
    mom$mu_b,
    mom$Sigma_b
  )
  # dlogl is the derivative of -2 * loglik w.r.t. the stacked moments
  -0.5 * as.numeric(DX %*% Delta[[1L]])
}

loco_grad_x_one <- function(j, css, mom, Delta) {
  loco_grad_x_us(loco_unit_stats(j, css), mom, Delta)
}

# All-cluster theta-scores at one theta; the moment/Delta build is shared,
# the per-cluster gradient kernel does not vectorise so loops over units
loco_scores_theta <- function(theta, css, lavmodel, pt, units, cache = NULL) {
  # nocov start
  if (is.null(cache)) {
    cache <- loo_grad_cache(theta, lavmodel, pt, two_level = TRUE, g = css$g)
  }
  # nocov end
  q <- ncol(cache$Delta[[1L]])
  G_x <- t(vapply(
    units,
    function(j) loco_grad_x_one(j, css, cache$mom, cache$Delta),
    numeric(q)
  ))
  loo_chain_rule(G_x, cache)
}

# ---- LOCO with random slopes -------------------------------------------------
#
# A random-slope model implies no single within-cluster covariance matrix, so
# the sufficient-statistic kernels above do not describe its likelihood.
# lavaan builds that likelihood from per-cluster crossproducts of the
# outcomes on the covariates, held in the fit's cache, and exposes both the
# per-cluster log-likelihood and the per-cluster score -- exactly the two
# ingredients the Taylor expansion needs. The chain rule and everything
# downstream then apply verbatim.
#
# Two properties of these kernels shape the branch in inlav_loo(). They
# condition on the covariates that are within-only or between-only, but score
# a covariate observed at both levels jointly with the outcomes, so its frozen
# density is subtracted (loco_rs_split_const()). And they handle missing data
# themselves, so the FIML path is the same code.
#
# Both return every cluster on every call, so a `units` subset trims the
# result without trimming the work.

# Per-cluster log-likelihoods at one theta, in lavaan's cluster order
loco_rs_loglik_all <- function(
  theta,
  rs,
  lavmodel,
  pt,
  units,
  cache = NULL,
  rs_x = NULL
) {
  if (is.null(cache)) {
    cache <- loo_grad_cache(theta, lavmodel, pt, two_level = TRUE)
  }
  lavmodel_x <- lavaan::lav_model_set_parameters(lavmodel, cache$x)
  out <- rs_cluster_loglik(rs_any_plan(rs), lavmodel_x)[units]
  # The covariate term of a fit with fixed.x = FALSE
  if (!is.null(rs_x)) {
    out <- out + rs_x_cluster_term(rs_x, lavmodel_x, units)$loglik
  }
  out
}

# All-cluster theta-scores at one theta. lavaan returns the per-cluster
# scores on the natural log-likelihood scale in lavaan-x order, which the
# shared chain rule maps into the packed theta space.
loco_rs_scores_theta <- function(
  theta,
  rs,
  lavmodel,
  pt,
  units,
  cache = NULL,
  rs_x = NULL
) {
  if (is.null(cache)) {
    cache <- loo_grad_cache(theta, lavmodel, pt, two_level = TRUE)
  }
  lavmodel_x <- lavaan::lav_model_set_parameters(lavmodel, cache$x)
  G_x <- rs_cluster_scores(rs_any_plan(rs), lavmodel_x)
  # lavaan scores the packed free parameters here, one column per equality
  # group, while the chain rule works one column per free partable row
  if (rs_grad_is_packed(ncol(G_x), lavmodel)) {
    G_x <- rs_unpack_grad(G_x, lavmodel)
  }
  G_x <- G_x[units, , drop = FALSE]
  # The covariate term of a fit with fixed.x = FALSE
  if (!is.null(rs_x)) {
    G_x <- G_x + rs_x_cluster_term(rs_x, lavmodel_x, units, grad = TRUE)$grad
  }
  loo_chain_rule(G_x, cache)
}

# Frozen log-density of the covariates a random-slope kernel scores with the
# outcomes (those observed at both levels, such as a covariate carrying no
# slope, or the one carrying it on the quadrature route) given the covariates
# it conditions on. Subtracting it from each cluster's kernel value leaves the
# outcomes given every covariate, the score of an ordinary fixed.x fit. Zero
# when the kernel conditions on every covariate.
loco_rs_split_const <- function(int, spec, units, mom) {
  ovn <- int$lavdata@ov.names[[1L]]
  x_idx <- int$lavsamplestats@x.idx[[1L]]
  cond_idx <- x_idx[ovn[x_idx] %in% spec$cond]
  if (length(cond_idx) == length(x_idx)) {
    return(numeric(length(units)))
  }
  Lp <- int$lavdata@Lp[[1L]]
  X <- int$lavdata@X[[1L]]
  Y2 <- int$lavsamplestats@YLp[[1L]][[2L]]$Y2
  cl <- Lp$cluster.idx[[2L]]
  frozen <- function(idx) {
    if (length(idx) == 0L) {
      return(numeric(length(units)))
    }
    int_sub <- int
    int_sub$lavsamplestats@x.idx[[1L]] <- idx
    info <- loo_fixedx_info_loco(int_sub, list(Lp = Lp), mom)
    vapply(
      units,
      function(j) {
        loo_fixedx_const_raw(
          X[cl == j, , drop = FALSE],
          Y2[j, , drop = FALSE],
          info
        )
      },
      numeric(1)
    )
  }
  frozen(x_idx) - frozen(cond_idx)
}

# ---- LOCO under missing data (two-level FIML) ------------------------------
#
# With incomplete data a cluster's sufficient statistics (n_j, ybar_j, S_j) no
# longer determine its observed-data likelihood -- rows in a cluster have
# different observed patterns -- so the samplestats kernels above do not
# apply. lavaan exposes raw-data kernels for exactly this case (the same ones
# it fits two-level FIML with), which we reuse per cluster: the same kernel
# swap as the complete-data path, fed each cluster's raw rows and missing
# pattern object instead of its sufficient statistics. Because LOCO deletes a
# whole cluster, no downdating is needed. Under fixed.x the kernels return the
# joint density, and the conditional score subtracts each cluster's covariate
# density (loo_fixedx_missing_loco()), as on complete data.

# Single-cluster missing-kernel inputs from a level-1 data block Y1j (raw rows
# of one cluster, possibly with a row removed for the per-row override), its
# level-2 row Y2j, the full-data Lp template and the between-only columns. The
# missing-pattern object is (re)built on Y1j.
#
# Rows fully missing on the within variables stay in. They contribute nothing
# to the cluster's marginal likelihood (a zero-observed pattern integrates to
# 1), and both kernels skip them as empty rows. A block of fewer than two rows
# (a singleton cluster, or a two-row cluster after the per-row removal) is
# padded with such rows, because the loglik kernel cannot score a one-row block
# when two or more variables vary at both levels. Padding leaves both kernels'
# values unchanged.
loco_missing_build_cj <- function(Y1j, Y2j, Lp, between_idx) {
  if (nrow(Y1j) < 2L) {
    Y1j <- rbind(Y1j, matrix(NA_real_, 2L - nrow(Y1j), ncol(Y1j)))
  }
  nj <- nrow(Y1j)
  Lpj <- Lp
  Lpj$nclusters[[1L]] <- nj
  Lpj$nclusters[[2L]] <- 1L
  Lpj$cluster.size[[2L]] <- nj
  Lpj$cluster.sizes[[2L]] <- nj
  Lpj$ncluster.sizes[[2L]] <- 1L
  Lpj$cluster.size.ns[[2L]] <- 1L
  Lpj$cluster.idx[[2L]] <- rep.int(1L, nj)
  # Pass all columns: the pattern builder drops the between-only columns itself
  # and reads the between-level pattern (Mp$Zp) from the cluster's first row.
  # The kernels score the level-2 values in Y2j, so copy those onto every row
  # first. Otherwise a removed first row or a padding row could leave a pattern
  # that disagrees with Y2j.
  if (length(between_idx) > 0L) {
    Y1j[, between_idx] <- Y2j[rep.int(1L, nj), between_idx, drop = FALSE]
  }
  Mpj <- lavaan___lav_data_mi_patterns(
    y = Y1j,
    sort_freq = FALSE,
    coverage = FALSE,
    lp = Lpj
  )
  # A cluster missing all its between-only values has no between-level pattern,
  # but the kernels assume at least one. A zero-frequency placeholder pattern
  # satisfies them without changing the result: the cluster stays flagged as
  # empty and is scored marginally over the between-only variables.
  if (!is.null(Mpj$Zp) && Mpj$Zp$npatterns == 0L) {
    Mpj$Zp$npatterns <- 1L
    Mpj$Zp$freq <- 0L
    Mpj$Zp$case.idx <- list(integer(0L))
    Mpj$Zp$pat <- matrix(TRUE, 1L, length(between_idx))
  }
  list(Y1 = Y1j, Y2 = Y2j, Lp = Lpj, Mp = Mpj)
}

# Theta-independent inputs for the missing-data kernels, built once and reused
# at every theta: per-cluster single-cluster inputs (Y1, Y2, Lp, Mp), plus the
# data and maps needed by the per-row override (raw X, cluster index, and each
# row's position within its cluster). The implied moments are passed in
# lavaan's flat (mu_w, Sigma_w, mu_b, Sigma_b) view, which is cache$mom.
loco_missing_info <- function(int, g = 1L) {
  Lp <- int$lavdata@Lp[[g]]
  X <- int$lavdata@X[[g]]
  Y2 <- int$lavsamplestats@YLp[[g]][[2L]]$Y2
  cl <- Lp$cluster.idx[[2L]]
  J <- Lp$nclusters[[2L]]
  between_idx <- Lp$between.idx[[2L]]
  # Covariates of a conditional score are conditioned on, not predicted, so
  # only the outcome columns decide whether a row or cluster has data to score.
  x_cols <- if (loo_flavour(int) == "conditional") {
    int$lavsamplestats@x.idx[[g]]
  } else {
    integer(0L)
  }
  within_cols <- setdiff(seq_len(ncol(X)), c(between_idx, x_cols))
  between_cols <- setdiff(between_idx, x_cols)
  row_observed <- rowSums(!is.na(X[, within_cols, drop = FALSE])) > 0L
  between_observed <- rowSums(!is.na(Y2[, between_cols, drop = FALSE])) > 0L
  rows_by_cluster <- lapply(seq_len(J), function(j) which(cl == j))
  clusters <- lapply(seq_len(J), function(j) {
    loco_missing_build_cj(
      X[rows_by_cluster[[j]], , drop = FALSE],
      Y2[j, , drop = FALSE],
      Lp,
      between_idx
    )
  })
  n_obs <- vapply(
    rows_by_cluster,
    function(r) sum(row_observed[r]),
    integer(1)
  )
  list(
    clusters = clusters,
    J = J,
    n_j = tabulate(cl, J),
    # Rows with observed outcomes per cluster: the effective unit count the
    # per-row override needs for its singleton guard.
    n_obs = n_obs,
    # clusters with observed data at either level, the scorable LOCO units
    cluster_observed = n_obs > 0L | between_observed,
    X = X,
    row_observed = row_observed,
    rows_by_cluster = rows_by_cluster,
    Lp = Lp,
    cl = cl,
    between_idx = between_idx,
    g = g
  )
}

loco_missing_loglik_cj <- function(cj, mom) {
  as.numeric(twolevel_mi_loglik_samp(
    cj$Y1,
    cj$Y2,
    cj$Lp,
    cj$Mp,
    mom$mu_w,
    mom$Sigma_w,
    mom$mu_b,
    mom$Sigma_b,
    log2pi = TRUE,
    loglik_x = 0,
    minus_two = FALSE
  ))
}

loco_missing_loglik_one <- function(j, minfo, mom) {
  loco_missing_loglik_cj(minfo$clusters[[j]], mom)
}

loco_missing_grad_cj <- function(cj, mom, Delta) {
  DX <- twolevel_mi_dlogl_samp(
    cj$Y1,
    cj$Y2,
    cj$Lp,
    cj$Mp,
    mom$mu_w,
    mom$Sigma_w,
    mom$mu_b,
    mom$Sigma_b
  )
  # dlogl is the derivative of -2 * loglik w.r.t. the stacked moments
  -0.5 * as.numeric(DX %*% Delta[[1L]])
}

loco_missing_grad_x_one <- function(j, minfo, mom, Delta) {
  loco_missing_grad_cj(minfo$clusters[[j]], mom, Delta)
}

# All-cluster theta-scores at one theta (missing-data analogue of
# loco_scores_theta); the moment/Delta build is shared across clusters
loco_missing_scores_theta <- function(
  theta,
  minfo,
  lavmodel,
  pt,
  units,
  cache = NULL
) {
  if (is.null(cache)) {
    cache <- loo_grad_cache(theta, lavmodel, pt, two_level = TRUE, g = minfo$g)
  }
  q <- ncol(cache$Delta[[1L]])
  G_x <- t(vapply(
    units,
    function(j) loco_missing_grad_x_one(j, minfo, cache$mom, cache$Delta),
    numeric(q)
  ))
  loo_chain_rule(G_x, cache)
}

# ---- Per-row deletion under two-level missing data (LOSO override) ----------
#
# The leave-one-unit-out contribution of row i is the conditional density of
# its observed entries given the rest of its cluster (Merkle, Furr &
# Rabe-Hesketh, 2019), l_i = ll_j(full cluster) - ll_j(cluster minus row i),
# both observed-data cluster marginals from the missing kernel. "Minus row i"
# drops the raw row and rebuilds the pattern object (no sufficient-statistic
# downdating). A row with no observed within-level outcome is not a prediction
# target: it scores l_i = 0, and inlav_loo() drops such rows from the scored
# units. The only observed row of a cluster is the cluster itself,
# l_i = ll_j(full), as for a singleton cluster.

# Cluster of row i with that row removed: rebuild from the cluster's original
# rows minus i.
loco_missing_minus_row <- function(i, minfo) {
  j <- minfo$cl[i]
  keep <- setdiff(minfo$rows_by_cluster[[j]], i)
  loco_missing_build_cj(
    minfo$X[keep, , drop = FALSE],
    minfo$clusters[[j]]$Y2,
    minfo$Lp,
    minfo$between_idx
  )
}

loso2l_missing_loglik_all <- function(units, minfo, mom) {
  cl <- minfo$cl[units]
  need <- unique(cl)
  ll_full <- vapply(
    need,
    function(j) loco_missing_loglik_one(j, minfo, mom),
    numeric(1)
  )
  vapply(
    seq_along(units),
    function(u) {
      if (!minfo$row_observed[units[u]]) {
        return(0)
      }
      ll_j <- ll_full[match(cl[u], need)]
      if (minfo$n_obs[cl[u]] == 1L) {
        return(ll_j)
      }
      ll_j -
        loco_missing_loglik_cj(loco_missing_minus_row(units[u], minfo), mom)
    },
    numeric(1)
  )
}

loso2l_missing_scores_theta <- function(
  theta,
  minfo,
  lavmodel,
  pt,
  units,
  cache = NULL
) {
  if (is.null(cache)) {
    cache <- loo_grad_cache(theta, lavmodel, pt, two_level = TRUE, g = minfo$g)
  }
  q <- ncol(cache$Delta[[1L]])
  cl <- minfo$cl[units]
  need <- unique(cl)
  g_full <- vapply(
    need,
    function(j) loco_missing_grad_x_one(j, minfo, cache$mom, cache$Delta),
    numeric(q)
  )
  G_x <- t(vapply(
    seq_along(units),
    function(u) {
      if (!minfo$row_observed[units[u]]) {
        return(numeric(q))
      }
      g_j <- g_full[, match(cl[u], need)]
      if (minfo$n_obs[cl[u]] == 1L) {
        return(g_j)
      }
      g_j -
        loco_missing_grad_cj(
          loco_missing_minus_row(units[u], minfo),
          cache$mom,
          cache$Delta
        )
    },
    numeric(q)
  ))
  loo_chain_rule(G_x, cache)
}

# ---- Row deletion on two-level models (LOSO override) -----------------------
#
# Removing row i from cluster j changes the dataset likelihood by
#   l_i(theta) = ll_j(theta; full cluster) - ll_j(theta; cluster minus row i),
# i.e. the conditional density of the row given the remaining rows in its
# cluster. Both terms use the cluster kernels above, with the cluster's
# sufficient statistics downdated for the removed row. A singleton cluster's
# only row is the cluster itself: l_i = ll_j(full).

# Sufficient statistics of cluster `j = cluster_idx[i]` with row i removed
loso2l_minus_stats <- function(i, css, X) {
  j <- css$cluster_idx[i]
  n <- css$n_j[j]
  y_i <- X[i, ]
  ybar <- css$ybar[j, ]
  dvec <- y_i - ybar
  S_minus <- css$S[[j]] - (n / (n - 1)) * tcrossprod(dvec)
  ybar_minus <- (n * ybar - y_i) / (n - 1)
  loco_stats_build(n - 1L, S_minus, ybar_minus[css$zy_idx], css)
}

loso2l_loglik_all <- function(units, css, X, mom) {
  cl <- css$cluster_idx[units]
  need <- unique(cl)
  ll_full <- vapply(
    need,
    function(j) loco_loglik_one(j, css, mom),
    numeric(1)
  )
  vapply(
    seq_along(units),
    function(u) {
      i <- units[u]
      j <- cl[u]
      ll_j <- ll_full[match(j, need)]
      if (css$n_j[j] == 1L) {
        return(ll_j)
      }
      ll_j - loco_loglik_us(loso2l_minus_stats(i, css, X), mom)
    },
    numeric(1)
  )
}

loso2l_scores_theta <- function(
  theta,
  css,
  X,
  lavmodel,
  pt,
  units,
  cache = NULL
) {
  if (is.null(cache)) {
    cache <- loo_grad_cache(theta, lavmodel, pt, two_level = TRUE, g = css$g)
  }
  q <- ncol(cache$Delta[[1L]])
  cl <- css$cluster_idx[units]
  need <- unique(cl)
  g_full <- vapply(
    need,
    function(j) loco_grad_x_one(j, css, cache$mom, cache$Delta),
    numeric(q)
  )
  G_x <- t(vapply(
    seq_along(units),
    function(u) {
      i <- units[u]
      j <- cl[u]
      g_j <- g_full[, match(j, need)]
      if (css$n_j[j] == 1L) {
        return(g_j)
      }
      g_j -
        loco_grad_x_us(loso2l_minus_stats(i, css, X), cache$mom, cache$Delta)
    },
    numeric(q)
  ))
  loo_chain_rule(G_x, cache)
}

# ---- Per-unit Hessians and the Taylor formulas ------------------------------

# Per-unit Hessians of the unit log-likelihoods via central finite differences
# of the analytic scores, batched across units: the perturbed thetas do not
# depend on the unit, so the expensive per-theta build (implied moments,
# Delta, transformation Jacobian) inside score_fn is shared by every unit at
# each of the 2m points. score_fn(theta_act) must return an (n_units x m)
# score matrix from one shared build. Returns an m x m x n_units array of
# symmetrised Hessians.
loo_batched_hessians <- function(
  theta_act,
  score_fn,
  n_units,
  h = 1e-5,
  cores = NULL,
  verbose = FALSE
) {
  m <- length(theta_act)
  one_dir <- function(k) {
    tp <- theta_act
    tm <- theta_act
    tp[k] <- tp[k] + h
    tm[k] <- tm[k] - h
    (score_fn(tp) - score_fn(tm)) / (2 * h)
  }
  # cols[[k]] is n_units x m: column k of every unit's Hessian
  cols <- run_parallel_or_serial(
    m = m,
    FUN = one_dir,
    cores = cores,
    verbose = verbose,
    msg_serial = "Differentiating unit scores {j}/{m} direction{?s}.",
    msg_parallel = "Differentiating unit scores {done}/{m} directions ({cores} workers).",
    msg_done = "Differentiated unit scores in {m} direction{?s}"
  )
  H_arr <- array(0, dim = c(m, m, n_units))
  for (k in seq_len(m)) {
    H_arr[, k, ] <- t(cols[[k]])
  }
  for (u in seq_len(n_units)) {
    H_u <- H_arr[,, u]
    H_arr[,, u] <- 0.5 * (H_u + t(H_u))
  }
  H_arr
}

# Pointwise log CPO behind the headline ELPD, at whichever order that ELPD was
# reported at. compare() pairs it across models so that the reported elpd_diff
# and its se_diff rest on the same per-unit contributions.
loo_headline_pointwise <- function(per_unit, use_second) {
  if (isTRUE(use_second)) per_unit$log_cpo_2 else per_unit$log_cpo_1
}

# Insert a group column (labels when available) after `unit` for multigroup
# fits; single-group tables keep their original shape
add_loo_group_column <- function(per_unit, unit_group, lavdata) {
  if (is.null(unit_group) || lavdata@ngroups == 1L) {
    return(per_unit)
  }
  labs <- lavdata@group.label
  grp <- if (length(labs) == lavdata@ngroups) {
    labs[unit_group]
  } else {
    unit_group # nocov
  }
  cbind(per_unit[1L], group = grp, per_unit[-1L])
}

# Parallelism for loo() and waic() follows future::plan() when cores is NULL;
# a positive integer overrides it for that call (1 forces serial).
resolve_loo_cores <- function(cores) {
  if (is.null(cores)) {
    return(NULL)
  }
  cores <- as.integer(cores)
  if (is.na(cores) || cores < 1L) {
    cores <- 1L
  }
  cores
}

# ---- Workhorse ---------------------------------------------------------------

# The flavour of the score follows the fitted likelihood: a fixed.x fit is
# scored on its own conditional likelihood, a fit with modelled covariates
# on the joint one
loo_flavour <- function(int) {
  # A random-slope kernel conditions on the between-level exogenous
  # covariates it carries whatever the covariate bookkeeping says, so the
  # label is conditional. On the quadrature route a split covariate is part
  # of the kernel's response vector instead and is scored jointly with the
  # outcomes, which the label does not say: comparability across fits is
  # enforced on the kernel's own response set in check_rs_comparable().
  # With fixed.x = FALSE the covariates are scored too
  # (R/random-slope-covariates.R).
  if (has_random_slopes(int$lavmodel)) {
    joint <- !isTRUE(int$lavmodel@fixed.x) &&
      length(unlist(int$lavmodel@ov.x.dummy.ov.idx)) > 0L
    return(if (joint) "joint" else "conditional")
  }
  # A conditional.x fit with covariates has fixed.x = TRUE and a nonempty x.idx
  # too, so it is conditional here.
  if (
    isTRUE(int$lavmodel@fixed.x) &&
      length(unlist(int$lavsamplestats@x.idx)) > 0L
  ) {
    "conditional"
  } else {
    "joint"
  }
}

# The frozen-covariate marginal log-density per unit: the theta-free constant
# separating the joint kernel value of a fixed.x fit from its conditional
# likelihood. (The conditional likelihood itself is exactly invariant to the
# frozen covariate moments, which cancel from the implied conditional
# moments; only this additive constant distinguishes the two.) Evaluated
# blockwise on each unit's own group: the x-block term on the transformed
# data carries its group's theta-free constant (dv$lx_const), folded in
# here so that subtracting the result converts a joint kernel value into
# the conditional likelihood under either mean treatment. For the
# two-level row-deletion override the analogous adjustment is the difference
# of the cluster constant before and after removing the row (zero when all
# covariates are cluster-level, since z_j appears once in both terms).
loso_fixedx_const_units <- function(int, uv, dv, mom) {
  x_idx <- int$lavsamplestats@x.idx
  out <- numeric(uv$n)
  for (g in seq_along(dv$Y)) {
    rows <- uv$rows[[g]]
    xg <- x_idx[[g]]
    if (length(rows) == 0L || length(xg) == 0L) {
      next
    }
    Yg <- dv$Y[[g]][uv$pos[[g]], xg, drop = FALSE]
    out[rows] <- loso_loglik_all(
      Yg,
      list(
        mu = mom[[g]]$mu[xg],
        Sigma = mom[[g]]$Sigma[xg, xg, drop = FALSE]
      )
    ) -
      dv$lx_const[g]
  }
  out
}

# The T-deletion term of a fit with composites, per unit. lavaan fixes the
# (co)variances T of the composite indicators at their sample values, a plug-in
# of the data with no posterior spread, so the Taylor terms cannot see that
# leaving a unit out changes them too. Scored against a T that contains it, each
# unit is predicted too well, by about one nat per fixed moment over the sample.
# The term
#   delta_u = l_u(theta; T) - l_u(theta; T^(-u)),
# with T^(-u) the plug-in without unit u (exact for complete data, to first
# order under missing data), moves the unit's log CPO to the one of a refit on
# the other units, which re-fixes T from them. inlav_loo() subtracts it from the
# log CPO terms, so it joins p_loo, and waic_from_taylor() adds it to p_waic. It
# is evaluated on the data view of l_u, whose constants cancel. The covariate
# part of a conditional score does not involve T, so the joint kernel suffices.
# NULL for a fit without such entries.
loso_t_deletion_units <- function(int, uv, dv, cache) {
  t_fixed <- composite_fixed_t(int$lavmodel, int$partable, int$lavdata)
  if (is.null(t_fixed)) {
    return(NULL)
  }
  lavmodel <- int$lavmodel
  out <- numeric(uv$n)
  for (g in seq_along(dv$Y)) {
    rows <- uv$rows[[g]]
    e <- t_fixed[[g]]
    if (length(rows) == 0L || length(e$pos) == 0L) {
      next
    }
    pos <- uv$pos[[g]]
    X <- int$lavdata@X[[g]]
    t_full <- lavmodel@GLIST[[e$mm]][e$pos]
    t_minus <- if (anyNA(X)) {
      loso_t_jackknife(X, int$lavsamplestats@missing.h1[[g]], t_full, e$rc, pos)
    } else {
      loso_t_downdates(X, t_full, e$rc, pos)
    }
    if (is.null(t_minus)) {
      # nocov start
      cli_warn(c(
        "Could not recompute the fixed covariances of the composite indicators
         without each unit.",
        "i" = "The LOO and WAIC treat them as known, which makes them optimistic
               by about one nat per fixed (co)variance."
      ))
      return(NULL)
      # nocov end
    }
    Yg <- dv$Y[[g]][pos, , drop = FALSE]
    l_minus <- vapply(
      seq_along(pos),
      function(r) {
        lavmodel_u <- lavmodel
        lavmodel_u@GLIST[[e$mm]][e$pos] <- t_minus[r, ]
        lavmodel_u <- lavaan::lav_model_set_parameters(lavmodel_u, cache$x)
        loso_loglik_all(
          Yg[r, , drop = FALSE],
          loo_implied_moments(lavmodel_u)[[g]]
        )
      },
      numeric(1)
    )
    out[rows] <- loso_loglik_all(Yg, cache$mom[[g]]) - l_minus
  }
  out
}

# The fixed composite indicator entries t_full of a group without each of its
# units at rows pos of its data X, one row per unit. t_full is the sample
# covariance at the positions rc (divisor n, as lavaan fixes it), so dropping a
# unit is a rank-one downdate to the sample covariance of the other n - 1.
loso_t_downdates <- function(X, t_full, rc, pos) {
  n <- nrow(X)
  D <- sweep(X[pos, , drop = FALSE], 2L, colMeans(X), "-")
  dd <- D[, rc[, 1L], drop = FALSE] * D[, rc[, 2L], drop = FALSE]
  sweep(-n / (n - 1) * dd, 2L, n * t_full, "+") / (n - 1)
}

# loso_t_downdates() for a group with missing values. lavaan then fixes the
# entries from its saturated estimates, whose change without a unit has no
# closed form, so the change is taken as one Newton step from the EM estimate h1
# (the jackknife to first order): theta_(-u) = theta + n / (n - 1) H^-1 s_u,
# with s_u the unit's observed-data score and H the Hessian of the saturated
# log-likelihood over the n units, both in (mu, vech Sigma) coordinates, and
# (n - 1) / n H standing in for the Hessian without the unit. The step is added
# to the fixed entries. Returns NULL when H is not negative definite.
loso_t_jackknife <- function(X, h1, t_full, rc, pos) {
  if (is.null(h1$sigma)) {
    return(NULL) # nocov
  }
  p <- ncol(X)
  n_par <- p + p * (p + 1L) / 2L
  as_mom <- function(th) {
    list(
      mu = th[seq_len(p)],
      Sigma = lavaan::lav_matrix_vech_reverse(th[-seq_len(p)])
    )
  }
  # Rows with nothing observed add nothing to the likelihood
  X_obs <- X[rowSums(!is.na(X)) > 0L, , drop = FALSE]
  n <- nrow(X_obs)
  total_score <- function(th) colSums(fiml_scores_mu_vech(X_obs, as_mom(th)))
  th <- c(h1$mu, lavaan::lav_matrix_vech(h1$sigma))
  H <- matrix(0, n_par, n_par)
  for (k in seq_len(n_par)) {
    h <- 1e-5 * max(1, abs(th[k]))
    th_plus <- th_minus <- th
    th_plus[k] <- th[k] + h
    th_minus[k] <- th[k] - h
    H[, k] <- (total_score(th_plus) - total_score(th_minus)) / (2 * h)
  }
  neg_H_chol <- tryCatch(chol(-0.5 * (H + t(H))), error = function(e) NULL)
  # nocov start
  if (is.null(neg_H_chol)) {
    return(NULL)
  }
  # nocov end
  scores <- fiml_scores_mu_vech(X[pos, , drop = FALSE], as_mom(th))
  step <- -n / (n - 1) * scores %*% chol2inv(neg_H_chol)
  cols <- p + vech_idx(rc[, 1L], rc[, 2L], p)
  sweep(step[, cols, drop = FALSE], 2L, t_full, "+")
}

# Positions and frozen blocks needed for the two-level covariate marginal:
# z = cluster-level (between-only) covariates, v = within-side covariates
# (with or without a between presence). Each v column is handled on its own:
# its mean is mu_w plus mu_b when it has a between presence, and it enters the
# between block B0 only then, so within-only and both-level covariates can mix.
loo_fixedx_info_loco <- function(int, css, mom, g = css$g %||% 1L) {
  ovn <- int$lavdata@ov.names[[g]]
  l1 <- int$lavdata@ov.names.l[[g]][[1L]]
  l2 <- int$lavdata@ov.names.l[[g]][[2L]]
  x_idx <- int$lavsamplestats@x.idx[[g]]
  z_cols <- intersect(x_idx, css$Lp$between.idx[[2L]])
  v_cols <- setdiff(x_idx, z_cols)
  qz <- length(z_cols)
  qv <- length(v_cols)
  v1 <- match(ovn[v_cols], l1)
  zv2 <- match(ovn[c(z_cols, v_cols)], l2)
  has_b <- !is.na(zv2)
  Sw_vv <- mom$Sigma_w[v1, v1, drop = FALSE]
  mu_zv <- c(rep(0, qz), mom$mu_w[v1])
  mu_zv[has_b] <- mu_zv[has_b] + mom$mu_b[zv2[has_b]]
  B0 <- matrix(0, qz + qv, qz + qv)
  B0[has_b, has_b] <- mom$Sigma_b[zv2[has_b], zv2[has_b]]
  list(
    z_cols = z_cols,
    v_cols = v_cols,
    qz = qz,
    qv = qv,
    Sw_vv = Sw_vv,
    logdet_Sw_vv = if (qv > 0L) {
      as.numeric(determinant(Sw_vv, logarithm = TRUE)$modulus)
    } else {
      0
    },
    mu_zv = mu_zv,
    B0 = B0
  )
}

# Frozen marginal log-density of one cluster's covariate data from its raw
# sufficient statistics: within deviations of v (n_j - 1 degrees of freedom)
# plus the joint between/mean density of (z_j, vbar_j) with the within
# mean-uncertainty inflation Sw_vv / n_j
loo_fixedx_const_cluster <- function(nj, ybar_j, S_j, info) {
  out <- 0
  B <- info$B0
  if (info$qv > 0L) {
    A_vv <- S_j[info$v_cols, info$v_cols, drop = FALSE]
    out <- out -
      0.5 * (nj - 1) * (info$qv * log(2 * pi) + info$logdet_Sw_vv) -
      0.5 * sum(diag(solve(info$Sw_vv, A_vv))) -
      0.5 * info$qv * log(nj)
    idx <- info$qz + seq_len(info$qv)
    B[idx, idx] <- B[idx, idx] + info$Sw_vv / nj
  }
  obs <- c(ybar_j[info$z_cols], ybar_j[info$v_cols])
  ch <- chol(B)
  d <- backsolve(ch, obs - info$mu_zv, transpose = TRUE)
  out -
    0.5 *
      (length(obs) * log(2 * pi) + 2 * sum(log(diag(ch))) + sum(d^2))
}

loo_fixedx_const_loco <- function(int, css, units, mom) {
  info <- loo_fixedx_info_loco(int, css, mom)
  vapply(
    units,
    function(j) {
      loo_fixedx_const_cluster(css$n_j[j], css$ybar[j, ], css$S[[j]], info)
    },
    numeric(1)
  )
}

# Row-deletion analogue for the two-level LOSO override: the covariate part
# of row i's contribution is c_j(full cluster) - c_j(cluster minus row i),
# via the same mean/scatter downdates; a singleton cluster's only row
# removes the whole cluster, so its covariate part is c_j itself
loo_fixedx_rowdiff_loco <- function(int, css, X, units, mom) {
  info <- loo_fixedx_info_loco(int, css, mom)
  vapply(
    units,
    function(i) {
      j <- css$cluster_idx[i]
      n <- css$n_j[j]
      c_full <- loo_fixedx_const_cluster(n, css$ybar[j, ], css$S[[j]], info)
      if (n == 1L) {
        return(c_full)
      }
      y_i <- X[i, ]
      ybar_m <- (n * css$ybar[j, ] - y_i) / (n - 1)
      S_m <- css$S[[j]] - (n / (n - 1)) * tcrossprod(y_i - css$ybar[j, ])
      c_full - loo_fixedx_const_cluster(n - 1L, ybar_m, S_m, info)
    },
    numeric(1)
  )
}

# Frozen covariate log-density of one cluster under FIML, from its raw rows Xj
# and its level-2 row Y2j. Each row is scored on the covariate entries it has
# and adds nothing without any, the convention of blavaan's two-level fixed.x
# term, here at the frozen two-level moments. With complete covariates this is
# loo_fixedx_const_cluster() on the cluster's sufficient statistics. With holes
# (missing = "ml.x") it is the Gaussian of the observed entries, whose
# covariance is the between block B0 shared by all rows plus Sw_vv per row.
loo_fixedx_const_raw <- function(Xj, Y2j, info) {
  V <- Xj[, info$v_cols, drop = FALSE]
  z <- Y2j[1L, info$z_cols]
  n <- nrow(V)
  if (!anyNA(V) && !anyNA(z)) {
    p <- ncol(Xj)
    ybar <- numeric(p)
    S <- matrix(0, p, p)
    ybar[info$z_cols] <- z
    if (info$qv > 0L) {
      ybar[info$v_cols] <- colMeans(V)
      Vc <- sweep(V, 2L, ybar[info$v_cols], "-")
      S[info$v_cols, info$v_cols] <- crossprod(Vc)
    }
    return(loo_fixedx_const_cluster(n, ybar, S, info))
  }
  # Stack z, then each row's v, with sel mapping each entry to its coordinate
  v_idx <- info$qz + seq_len(info$qv)
  sel <- c(seq_len(info$qz), rep(v_idx, n))
  vals <- c(z, as.numeric(t(V)))
  C <- info$B0[sel, sel, drop = FALSE]
  w <- info$qz + seq_len(n * info$qv)
  C[w, w] <- C[w, w] + kronecker(diag(n), info$Sw_vv)
  o <- which(!is.na(vals))
  # nocov start
  if (length(o) == 0L) {
    return(0)
  }
  # nocov end
  mvn_loglik_rows(
    matrix(vals[o], 1L),
    info$mu_zv[sel][o],
    C[o, o, drop = FALSE]
  )
}

# FIML analogues of loo_fixedx_const_loco() and loo_fixedx_rowdiff_loco(): the
# covariate part of a cluster, and of a row's contribution (the cluster term
# less the term without the row). A cluster's only observed row takes the whole
# term, and a row the override does not score takes zero.
loo_fixedx_missing_loco <- function(int, minfo, units, mom) {
  info <- loo_fixedx_info_loco(int, minfo, mom)
  vapply(
    units,
    function(j) {
      loo_fixedx_const_raw(
        minfo$X[minfo$rows_by_cluster[[j]], , drop = FALSE],
        minfo$clusters[[j]]$Y2,
        info
      )
    },
    numeric(1)
  )
}

loo_fixedx_missing_rowdiff <- function(int, minfo, units, mom) {
  info <- loo_fixedx_info_loco(int, minfo, mom)
  cl <- minfo$cl[units]
  need <- unique(cl)
  c_full <- loo_fixedx_missing_loco(int, minfo, need, mom)
  vapply(
    seq_along(units),
    function(u) {
      i <- units[u]
      j <- cl[u]
      # nocov start
      if (!minfo$row_observed[i]) {
        return(0)
      }
      # nocov end
      c_j <- c_full[match(j, need)]
      if (minfo$n_obs[j] == 1L) {
        return(c_j)
      }
      keep <- setdiff(minfo$rows_by_cluster[[j]], i)
      c_j -
        loo_fixedx_const_raw(
          minfo$X[keep, , drop = FALSE],
          minfo$clusters[[j]]$Y2,
          info
        )
    },
    numeric(1)
  )
}

# The unit terms of a two-level model, group by group: per-row deletion
# (type "loso") or per-cluster deletion (type "loco"), with the complete-data
# or the missing-data kernels. The units of all groups are numbered in group
# order, so `units` indexes the rows (or clusters) of group 1, then those of
# group 2, and so on. With one group this is the numbering of the data. Returns
# the scored units, the group of each, their log-likelihoods, scores and
# observation counts at `theta`, and the score function at any theta.
loo2l_groups <- function(int, type, units, theta, flavour, obs_what) {
  lavdata <- int$lavdata
  lavmodel <- int$lavmodel
  pt <- int$partable
  panel <- latent_ar_spec(int)$shared
  group_cache <- function(th, g) {
    loo_grad_cache(th, lavmodel, pt, two_level = TRUE, g = g, panel = panel)
  }
  missing <- isTRUE(int$lavsamplestats@missing.flag)
  groups <- seq_len(lavdata@ngroups)
  info <- lapply(groups, function(g) {
    if (missing) loco_missing_info(int, g) else loco_suff_stats(lavdata, g)
  })
  n_avail <- vapply(
    groups,
    function(g) {
      if (type == "loso") {
        if (missing) length(info[[g]]$cl) else nrow(lavdata@X[[g]])
      } else {
        info[[g]]$J
      }
    },
    numeric(1)
  )
  offset <- cumsum(c(0, n_avail))
  what <- if (type == "loso") "rows" else "clusters"
  units <- check_loo_units(units, sum(n_avail), what)
  grp <- findInterval(units - 1, offset[-1L]) + 1L
  local <- units - offset[grp]
  if (missing) {
    keep <- vapply(
      seq_along(units),
      function(u) {
        mi <- info[[grp[u]]]
        if (type == "loso") {
          mi$row_observed[local[u]]
        } else {
          mi$cluster_observed[local[u]]
        }
      },
      logical(1)
    )
    reason <- if (type == "loso") {
      paste("no observed within-level", obs_what)
    } else {
      paste("no observed", obs_what)
    }
    kept <- loo_drop_empty_units(
      units,
      keep,
      if (type == "loso") "row" else "cluster",
      reason
    )
    sel <- units %in% kept
    units <- units[sel]
    grp <- grp[sel]
    local <- local[sel]
  }
  # The log-likelihoods and scores of the units of group g, at one theta
  loglik_g <- function(g, u, cache) {
    mom <- cache$mom
    if (type == "loso" && missing) {
      out <- loso2l_missing_loglik_all(u, info[[g]], mom)
      if (flavour == "conditional") {
        out <- out - loo_fixedx_missing_rowdiff(int, info[[g]], u, mom)
      }
    } else if (type == "loso") {
      X <- lavdata@X[[g]]
      out <- loso2l_loglik_all(u, info[[g]], X, mom)
      if (flavour == "conditional") {
        out <- out - loo_fixedx_rowdiff_loco(int, info[[g]], X, u, mom)
      }
    } else if (missing) {
      out <- vapply(
        u,
        function(j) loco_missing_loglik_one(j, info[[g]], mom),
        numeric(1)
      )
      if (flavour == "conditional") {
        out <- out - loo_fixedx_missing_loco(int, info[[g]], u, mom)
      }
    } else {
      out <- vapply(
        u,
        function(j) loco_loglik_one(j, info[[g]], mom),
        numeric(1)
      )
      if (flavour == "conditional") {
        out <- out - loo_fixedx_const_loco(int, info[[g]], u, mom)
      }
    }
    out
  }
  scores_g <- function(g, u, th, cache) {
    if (type == "loso" && missing) {
      loso2l_missing_scores_theta(th, info[[g]], lavmodel, pt, u, cache)
    } else if (type == "loso") {
      X <- lavdata@X[[g]]
      loso2l_scores_theta(th, info[[g]], X, lavmodel, pt, u, cache)
    } else if (missing) {
      loco_missing_scores_theta(th, info[[g]], lavmodel, pt, u, cache)
    } else {
      loco_scores_theta(th, info[[g]], lavmodel, pt, u, cache)
    }
  }
  scores <- function(th) {
    out <- matrix(0, length(units), length(th))
    for (g in unique(grp)) {
      rows <- which(grp == g)
      cache <- group_cache(th, g)
      out[rows, ] <- scores_g(g, local[rows], th, cache)
    }
    out
  }
  l_star <- numeric(length(units))
  s_mat <- matrix(0, length(units), length(theta))
  nobs <- rep(1L, length(units))
  for (g in unique(grp)) {
    rows <- which(grp == g)
    cache <- group_cache(theta, g)
    l_star[rows] <- loglik_g(g, local[rows], cache)
    s_mat[rows, ] <- scores_g(g, local[rows], theta, cache)
    if (type == "loco") {
      nobs[rows] <- info[[g]]$n_j[local[rows]]
    }
  }
  # The semi-analytic unit Hessians of clusters with complete data
  # (R/loo-hessians.R), group by group; NULL for the other units
  hessians <- NULL
  if (type == "loco" && !missing) {
    hessians <- function(th, free) {
      out <- array(0, c(length(free), length(free), length(units)))
      for (g in unique(grp)) {
        rows <- which(grp == g)
        cache <- group_cache(th, g)
        out[,, rows] <- loco_unit_hessians(
          th,
          free,
          local[rows],
          info[[g]],
          lavmodel,
          pt,
          cache
        )
      }
      out
    }
  }
  list(
    units = units,
    unit_group = if (lavdata@ngroups > 1L) grp,
    l_star = l_star,
    s_mat = s_mat,
    nobs = nobs,
    scores = scores,
    hessians = hessians
  )
}

# Shared validation gate for the casewise log-likelihood machinery
check_loo_model <- function(int, fn = "loo") {
  # A fit of this version is always one of continuous data by ML. A fit saved
  # by INLAvaan 0.4.0 or earlier can hold ordinal data.
  check_saved_ordinal_fit(int, fn)
  # A fit with sampling weights maximises the weighted sum of the casewise
  # log-likelihoods, but the scores below read each case's log-likelihood
  # without its weight, so they would describe another model. lavaan takes
  # sampling weights for single-level fits only.
  if (has_sampling_weights(int$lavdata)) {
    abort_loo_refusal(
      c(
        "{.fn loo} and {.fn waic} do not score a fit with sampling weights.",
        "x" = "The fit weights the log-likelihood of each case by its sampling
               weight, and the casewise scores of {.fn loo} and {.fn waic}
               have no such weights.",
        "i" = "To score the model without weights, fit it again without
               {.arg sampling.weights}, for example with
               {.code update(fit, sampling.weights = NULL)}."
      ),
      class = "inlavaan_loo_weights"
    )
  }
  # The moments of a level with a composite are not those of the six LISREL
  # matrices, which are all that the casewise scores of a two-level fit
  # differentiate (twolevel_delta()). Its scores would be those of another
  # model, also when every weight is fixed. A single-level fit with composites
  # takes lavaan's own derivatives.
  if (has_twolevel_composites(int$lavdata, int$lavmodel)) {
    abort_loo_refusal(
      c(
        "{.fn loo} and {.fn waic} do not score a two-level fit with composites
         ({.code <~}).",
        "x" = "The casewise scores of a two-level fit leave out the composites,
               so they would score another model."
      ),
      class = "inlavaan_loo_composites"
    )
  }
  # Missing data is supported throughout: single-level units are scored with the
  # FIML observed-data casewise kernels, and two-level clusters and rows with
  # lavaan's raw-data missing kernels (the per-row override removes the raw row
  # rather than downdating sufficient statistics). A single-level fit with
  # conditional.x = TRUE is scored given its covariates (loso_cond_rows()), and
  # a two-level one is fitted as the joint model with fixed.x = TRUE
  # (inlavaan()).
  invisible(NULL)
}

# Keep the individual bullets for the warning about skipped fit measures and
# the one-line record in the fit. Expand cli markup before storing them.
abort_loo_refusal <- function(message, class, .envir = parent.frame()) {
  force(.envir)
  cli_abort(
    message,
    class = c(class, "inlavaan_loo_refusal"),
    call = NULL,
    bullets = vapply(
      message,
      cli::format_inline,
      character(1),
      .envir = .envir
    ),
    .envir = .envir
  )
}

# For an unexpected error, use its full message as the reason.
loo_refusal_bullets <- function(e) {
  bullets <- e[["bullets"]] %||% conditionMessage(e)
  names(bullets)[1L] <- "x"
  bullets
}

inlav_loo <- function(
  int,
  type = c("auto", "loso", "loco"),
  units = NULL,
  second_order = TRUE,
  theta = NULL,
  Sigma = NULL,
  eff_cores = NULL,
  verbose = FALSE,
  max_seconds = Inf,
  warn_route_b = TRUE
) {
  type <- match.arg(type)
  pt <- int$partable
  lavmodel <- int$lavmodel
  lavdata <- int$lavdata

  # Resolve LOSO (per-row) vs LOCO (per-cluster). This comes before the
  # general validation gate so that a scoring level that does not exist for
  # the model is reported as such, rather than as the gate's own reason.
  two_level <- is_multilevel(lavdata)
  if (type == "auto") {
    type <- if (two_level) "loco" else "loso"
  } else if (type == "loco" && !two_level) {
    cli_abort(
      "Leave-one-cluster-out requires a two-level model, but this model has
       no clusters."
    )
  } else if (type == "loso" && is_dynamic_panel(pt, lavdata)) {
    cli_abort(
      c(
        "Leave-one-unit-out LOO is not available for a model with lagged
         outcomes.",
        "x" = "The score of a row is also the lag of the next row.",
        "i" = "Use the default {.code type = \"loco\"}
               (leave-one-person-out)."
      ),
      class = "inlavaan_dynamic_panel"
    )
  } else if (type == "loso" && two_level && has_random_slopes(lavmodel)) {
    cli_abort(
      c(
        "Leave-one-unit-out LOO is not available for a random-slope
         model.",
        "x" = "The likelihood of a random-slope model is built from each
               cluster as a whole, so a single row cannot be left out.",
        "i" = "Use the default {.code type = \"loco\"}
               (leave-one-cluster-out)."
      ),
      class = "inlavaan_rs_loso"
    )
  }

  check_loo_model(int, fn = "loo")
  # The warning comes after the gate, so that a refused fit gives its refusal
  # alone.
  if (type == "loso" && two_level) {
    cli_warn(c(
      "Scoring leave-one-unit-out (the {.emph conditional} predictive) on a
       two-level model, not the default leave-one-cluster-out (the
       {.emph marginal} predictive).",
      "i" = "These target different predictions -- a new observation within an
       observed cluster vs a new cluster -- and are easily conflated
       (Merkle, Furr & Rabe-Hesketh, 2019). This diagnostic is expensive;
       consider subsetting with {.arg units}."
    ))
  }
  # NULL for an ordinary fit; the per-cluster random-slope kernels and the
  # cluster bookkeeping otherwise. The cache it reads is theta-free, so it is
  # resolved once here and reused by every evaluation below.
  spec <- rs_spec(int)
  flavour <- loo_flavour(int)
  # A conditional score predicts the outcomes only
  obs_what <- if (flavour == "conditional") "outcome data" else "data"

  # Posterior summary to score at (defaults to the fit's own Laplace summary)
  theta_star <- int$theta_star
  m <- length(theta_star)
  theta_overridden <- !is.null(theta) || !is.null(Sigma)
  if (is.null(theta)) {
    theta <- theta_star
  }
  if (is.null(Sigma)) {
    Sigma <- int$Omega
  }
  theta <- as.numeric(theta)
  if (length(theta) != m) {
    cli_abort(
      "{.arg theta} must have length {m} (the number of free parameters)."
    )
  }
  if (!is.matrix(Sigma) || !all(dim(Sigma) == c(m, m))) {
    cli_abort("{.arg Omega} must be a {m} x {m} covariance matrix.")
  }

  # Active (free) subspace: after Gaussian conditioning on a locked parameter
  # the corresponding diagonal of Sigma is exactly zero and Sigma is singular.
  # The second-order formula needs Sigma^{-1}, which exists only on this
  # block; restricting is exact (locked precisions are infinite, zeroing
  # those dimensions) and is a no-op for an unconditioned summary. chol()
  # stops when the block is not positive definite.
  free <- which(diag(Sigma) > .Machine$double.eps)
  S_act <- Sigma[free, free, drop = FALSE]
  chol(S_act)

  if (isTRUE(verbose)) {
    step_start <- elapsed()
    cli_progress_step(
      "Computing unit log-likelihoods and scores.",
      spinner = TRUE
    )
  }
  unit_group <- NULL # group of each scored unit; multigroup fits only
  res2l <- NULL # the unit terms of a two-level model (loo2l_groups())
  t_delta <- NULL # T-deletion term, single-level LOSO with composites only
  hess_fn <- NULL # the semi-analytic unit Hessians, where a route has them
  if (is_binary_fit(int)) {
    view <- binary_loo_view(int, theta, units)
    units <- view$units
    l_star <- view$l_star
    s_mat <- view$s_mat
    nobs <- rep(1L, length(units))
    score_fn <- function(th_act) {
      th <- theta
      th[free] <- th_act
      view$scores(th)[, free, drop = FALSE]
    }
  } else if (!is.null(latent_ar_spec(int)$gh)) {
    ar <- latent_ar_spec(int)
    units <- check_loo_units(units, length(ar$n), "clusters")
    cache <- loo_grad_cache(theta, lavmodel, pt, two_level = TRUE)
    l_star <- latent_ar_terms(cache$x, ar)[units]
    scores <- function(cache) {
      g <- latent_ar_terms(cache$x, ar, score = TRUE)
      loo_chain_rule(g[units, , drop = FALSE], cache)
    }
    s_mat <- scores(cache)
    score_fn <- function(th_act) {
      th <- theta
      th[free] <- th_act
      scores(loo_grad_cache(th, lavmodel, pt, two_level = TRUE))[,
        free,
        drop = FALSE
      ]
    }
    nobs <- ar$n[units]
  } else if (type == "loso" && two_level) {
    # Per-row deletion: each row's conditional density given the rest of its
    # cluster, group by group (see loo2l_groups())
    res2l <- loo2l_groups(int, "loso", units, theta, flavour, obs_what)
  } else if (type == "loso") {
    # A conditional.x fit keeps its covariates out of the data matrix X
    # (lavdata@eXo), and its rows are scored given them from the start, so there
    # is no covariate column to skip and no covariate density to subtract.
    cond_x <- isTRUE(lavmodel@conditional.x)
    x_idx <- if (!cond_x) int$lavsamplestats@x.idx
    dv <- loso_data_view(lavmodel, lavdata, x_idx = x_idx)
    uv <- loso_resolve_units(lavdata, units)
    keep <- loso_observed_units(
      uv,
      lavdata,
      if (flavour == "conditional") x_idx
    )
    if (!all(keep)) {
      units <- loo_drop_empty_units(
        uv$ids,
        keep,
        "case",
        paste("no observed", obs_what)
      )
      uv <- loso_resolve_units(lavdata, units)
    }
    cache <- loo_grad_cache(theta, lavmodel, pt, two_level = FALSE)
    l_star <- loso_loglik_units(uv, dv, cache$mom)
    if (flavour == "conditional" && !cond_x) {
      l_star <- l_star - loso_fixedx_const_units(int, uv, dv, cache$mom)
    }
    # NULL for a conditional.x fit: lavaan refuses composites there
    t_delta <- loso_t_deletion_units(int, uv, dv, cache)
    s_mat <- loso_scores_units(theta, uv, dv, lavmodel, pt, cache = cache)
    score_fn <- function(th_act) {
      th <- theta
      th[free] <- th_act
      loso_scores_units(th, uv, dv, lavmodel, pt)[, free, drop = FALSE]
    }
    hess_fn <- function() {
      loso_unit_hessians(theta, free, uv, dv, lavmodel, pt, cache)
    }
    units <- uv$ids
    unit_group <- uv$grp
    nobs <- rep(1L, uv$n)
  } else if (!is.null(spec)) {
    # Random slopes: lavaan's own per-cluster kernels. This comes before the
    # FIML branch below because those kernels handle incomplete data
    # themselves, and the sufficient-statistic missing objects would describe
    # the wrong likelihood.
    # The fit itself warns when it takes this route, so its own LOO pass
    # asks for silence here and the warning stays one per fit
    if (spec$route == "B" && isTRUE(warn_route_b)) {
      warn_rs_route_b(spec)
    }
    units <- check_loo_units(units, spec$ncl, "clusters")
    cache <- loo_grad_cache(theta, lavmodel, pt, two_level = TRUE)
    rs_x <- rs_x_setup(lavmodel, lavdata, int$lavsamplestats, int$lavcache)
    l_star <- loco_rs_loglik_all(
      theta,
      spec$rs,
      lavmodel,
      pt,
      units,
      cache,
      rs_x
    ) -
      loco_rs_split_const(int, spec, units, cache$mom)
    s_mat <- loco_rs_scores_theta(
      theta,
      spec$rs,
      lavmodel,
      pt,
      units,
      cache,
      rs_x
    )
    score_fn <- function(th_act) {
      th <- theta
      th[free] <- th_act
      loco_rs_scores_theta(th, spec$rs, lavmodel, pt, units, rs_x = rs_x)[,
        free,
        drop = FALSE
      ]
    }
    nobs <- spec$nobs[units]
  } else {
    # Two-level clusters, with complete or missing data, group by group
    res2l <- loo2l_groups(int, "loco", units, theta, flavour, obs_what)
  }
  if (!is.null(res2l)) {
    units <- res2l$units
    unit_group <- res2l$unit_group
    l_star <- res2l$l_star
    s_mat <- res2l$s_mat
    nobs <- res2l$nobs
    score_fn <- function(th_act) {
      th <- theta
      th[free] <- th_act
      res2l$scores(th)[, free, drop = FALSE]
    }
    if (!is.null(res2l$hessians)) {
      hess_fn <- function() res2l$hessians(theta, free)
    }
  }
  s_mat <- s_mat[, free, drop = FALSE]
  n_units <- length(units)

  H_arr <- NULL
  if (isTRUE(second_order)) {
    # Budget gate (reached only when a caller passes a finite max_seconds;
    # inlavaan() itself no longer does, since the fit-time LOO now runs
    # without a budget whenever "loo"/"waic" is requested through `test`):
    # the differences cost 2 * m_free score-matrix evaluations, so timing
    # a single evaluation predicts the total before committing to it. The
    # semi-analytic route costs less, so the prediction is an upper bound.
    if (is.finite(max_seconds)) {
      t_one <- as.numeric(system.time(score_fn(theta[free]))["elapsed"])
      # floor at clock resolution so a fast evaluation never predicts zero
      t_hat <- 1.2 * 2 * length(free) * max(t_one, 1e-4)
      if (t_hat > max_seconds) {
        cli_abort(
          c(
            "The LOO would take about {round(t_hat, 1)} s on one core, more
             than the limit of {max_seconds} s.",
            "i" = "Score fewer units with {.arg units}, or use more cores with
                   {.arg cores}."
          ),
          class = "inlavaan_loo_budget"
        )
      }
    }
    H_arr <- if (!is.null(hess_fn) && loo_hessian_route() == "auto") {
      # Closed form in the data, differences only of the model
      # (R/loo-hessians.R)
      hess_fn()
    } else {
      loo_batched_hessians(
        theta[free],
        score_fn,
        n_units = n_units,
        cores = eff_cores,
        verbose = verbose
      )
    }
  }

  if (isTRUE(verbose)) {
    progress_step_done("Computed unit log-likelihoods and scores", step_start)
  }

  # The per-unit terms come from the engine's Taylor layer (taylor_terms() in
  # R/vanilla-taylor.R), on the active block of Omega
  terms <- taylor_terms(
    l_star,
    s_mat,
    H = if (isTRUE(second_order)) H_arr,
    Omega = S_act
  )
  # Composite indicator (co)variances re-fixed without each unit. The
  # T-deletion term lowers the log CPO at both orders, and so joins the
  # first-order p_loo of the unit, s' Omega s.
  if (!is.null(t_delta)) {
    terms$log_cpo_1 <- terms$log_cpo_1 - t_delta
    terms$log_cpo_2 <- terms$log_cpo_2 - t_delta
    terms$quad <- terms$quad + t_delta
  }

  per_unit <- data.frame(
    unit = units,
    nobs = nobs,
    l_star = terms$l_star,
    score_norm = sqrt(rowSums(s_mat^2)),
    terms[c(
      "lpd_1",
      "lpd_2",
      "log_cpo_1",
      "log_cpo_2",
      "det_term",
      "k_max",
      "k_min",
      "k_sum",
      "k_ssq"
    )],
    ok = !is.na(terms$log_cpo_2)
  )
  if (!is.null(t_delta)) {
    per_unit$t_delta <- t_delta
  }
  per_unit <- add_loo_group_column(per_unit, unit_group, lavdata)

  # Two existence conditions on the same H_u. A unit's second-order log CPO
  # exists iff Omega^-1 + H_u is positive definite (equivalently k_u < 1), its
  # second-order lpd iff Omega^-1 - H_u is. The second condition reads the
  # opposite end of the spectrum of Omega H_u, and only p_loo needs it.
  #
  # The two divergences mean opposite things, so they get opposite remedies,
  # which taylor_loo() applies.
  #
  # E[1/p(y_u|theta)] can genuinely be infinite, so a missing log CPO term
  # says the unit's true leave-one-out term really is extreme; a first-order
  # stand-in, which ignores exactly the curvature that made the integral
  # diverge, would be wrong by an unbounded amount. elpd is also a predictive
  # score, whose meaning depends on scoring a fixed set of units, so dropping
  # the unit would score the model over fewer units and flatter it. Hence:
  # every estimate falls to first order over all units.
  #
  # E[p(y_u|theta)] is always finite in truth (a density is bounded), so a
  # missing lpd term is an artefact of extrapolating the quadratic, not a
  # feature of the unit: its true contribution is ordinary, and its
  # first-order contribution recovers roughly 90% of it against a sampled
  # reference, against 0% for dropping the unit. Hence: substitute.
  #
  # The loo-style SE of a total is sqrt(n * var(pointwise)), with n the number
  # of units scored, at both orders (loo_se()).
  terms_1 <- terms
  terms_1$log_cpo_2 <- NA_real_
  est_1 <- taylor_loo(terms_1)$estimates
  elpd_1 <- est_1[["elpd_loo", "Estimate"]]
  se_1 <- est_1[["elpd_loo", "SE"]]
  p_loo_1 <- est_1[["p_loo", "Estimate"]]
  loo_est <- taylor_loo(terms)
  use_second <- isTRUE(second_order) && loo_est$order == 2L
  if (use_second) {
    elpd_2 <- loo_est$estimates[["elpd_loo", "Estimate"]]
    se_2 <- loo_est$estimates[["elpd_loo", "SE"]]
    p_loo_2 <- loo_est$estimates[["p_loo", "Estimate"]]
  } else {
    elpd_2 <- se_2 <- p_loo_2 <- NA_real_
  }
  n_ok <- sum(per_unit$ok)
  n_lpd_ok <- sum(!is.na(per_unit$lpd_2))
  if (isTRUE(second_order) && n_ok < n_units) {
    n_bad <- n_units - n_ok
    # Name them. Omega^-1 + H_u is the *deleted* posterior precision, so this
    # condition is a statement about the unit rather than about arithmetic,
    # and the user's next move is to go and look at it.
    bad_units <- cli_vec(
      per_unit$unit[!per_unit$ok],
      style = list("vec-trunc" = 10L)
    )
    cli_warn(
      c(
        "The second-order LOO failed for some units, so the LOO is the
         first-order one.",
        "i" = "{n_bad} of {n_units} units {qty(n_bad)}{?has/have} no
               second-order term: {.val {bad_units}}.",
        "i" = "Without {qty(n_bad)}{?this unit/these units}, the other data
               and the prior cannot identify some combination of parameters
               ({.field k_max} at or above 1).",
        "i" = "This usually says something about the data or the model. The
               {.code per_unit} table of the result marks {qty(n_bad)}{?it/them}
               with {.code ok = FALSE}."
      ),
      class = "inlavaan_loo_first_order"
    )
  }
  # A missing lpd term deliberately says nothing at the console. It is the
  # ordinary state of an SEM fit, elpd_loo and looic are untouched, and the
  # substituted first-order contribution lands within ~10% of the true one --
  # an error several times smaller than the systematic bias the second-order
  # lpd carries on the units that keep it, which is not flagged either.
  # Announcing the smaller error while silent on the larger would misdirect,
  # so this is left to the printed summary and to `n_lpd_ok`.

  # p_loo accompanies elpd at the same order. Within second order it is summed
  # over the units whose lpd term exists, and the others add their first-order
  # term.
  estimates <- loo_est$estimates

  # The summed first-to-second-order gap, and the trace form of p_D against
  # which it is checked: sum_u (log CPO_u^(1) - log CPO_u^(2)) = tr(Omega* I)/2
  # + O(J^-1), the curvature correction the expansion makes over the sample.
  # Both are NA when the Hessian stage is skipped, since k_sum is then NA for
  # every unit and elpd_2 does not exist.
  pd_trace <- sum(per_unit$k_sum)
  elpd_gap <- elpd_1 - elpd_2

  structure(
    list(
      per_unit = per_unit,
      estimates = estimates,
      elpd_1 = elpd_1,
      elpd_2 = elpd_2,
      se_1 = se_1,
      se_2 = se_2,
      p_loo_1 = p_loo_1,
      p_loo_2 = p_loo_2,
      pd_trace = pd_trace,
      elpd_gap = elpd_gap,
      type = type,
      flavour = flavour,
      n_units = n_units,
      n_groups = lavdata@ngroups,
      n_ok = n_ok,
      n_lpd_ok = n_lpd_ok,
      second_order = isTRUE(second_order),
      use_second = use_second,
      theta_overridden = theta_overridden
    ),
    class = "inlavaan_loo"
  )
}

# ---- Deterministic WAIC ------------------------------------------------------
#
# WAIC from the same per-unit Taylor quantities as the LOO above -- no
# posterior draws. Under the Gaussian posterior N(theta*, Sigma) and the
# quadratic surrogate l_u(theta) ~= l*_u + s_u'd + d'H_u d / 2,
#   lpd_u    = lpd_1 or lpd_2 (see taylor_terms() in R/vanilla-taylor.R)
#   p_waic_u = Var[l_u(theta)] = s_u' Sigma s_u + tr[(H_u Sigma)^2] / 2
# (the cross term is a third Gaussian moment, hence zero). Both pieces are
# already computed: s_u' Sigma s_u = 2 * (lpd_1 - l*), and tr[(H_u Sigma)^2]
# is per_unit$k_ssq. The variance is a polynomial in Gaussian moments, so
# unlike the lpd and log CPO integrals it carries no existence condition of
# its own. At first order, lpd_1 - p_waic_1 = log_cpo_1 exactly: first-order
# WAIC and first-order LOO are the same number.
#   elpd_waic = sum_u (lpd_u - p_waic_u),  waic = -2 * elpd_waic

inlav_waic <- function(
  int,
  type = c("auto", "loso", "loco"),
  units = NULL,
  second_order = TRUE,
  eff_cores = NULL,
  verbose = FALSE
) {
  type <- match.arg(type)
  check_loo_model(int, fn = "waic")
  # The consolidated reversion to first order concerns the log CPO side
  # only; WAIC reads none of those terms, so the warning is muffled here
  res <- withCallingHandlers(
    inlav_loo(
      int,
      type = type,
      units = units,
      second_order = second_order,
      eff_cores = eff_cores,
      verbose = verbose
    ),
    inlavaan_loo_first_order = function(w) invokeRestart("muffleWarning")
  )
  waic_from_taylor(res)
}

# Assemble the WAIC object from a fitted inlavaan_loo result. Also used by
# the fit-time path, where it makes the WAIC free once the LOO has run.
#
# Existence. p_waic is a polynomial in the posterior moments -- s_u' Sigma
# s_u from the score, tr[(H_u Sigma)^2] from the curvature -- so it is
# finite for every unit and carries no condition of its own. The second-
# order WAIC therefore exists exactly where its lpd term does, i.e. where
# Sigma^-1 - H_u is positive definite (equivalently k_min > -1). The log CPO
# condition k_max < 1 is irrelevant here: WAIC reads no case-deletion term,
# so a unit whose deleted posterior is improper can still carry an exact
# second-order WAIC.
#
# When the lpd term fails, every estimate falls to first order over all
# units rather than substituting first-order terms for the failing units
# alone. elpd_waic is a headline predictive score, and mixing two Taylor
# orders inside one reported number is what the package refuses to do (the
# same discipline loo() applies to elpd_loo); the mixed alternative is
# reserved for p_loo, a secondary diagnostic. The fallback is exact rather
# than merely lower-order: at first order lpd_1 - p_waic_1 = log_cpo_1
# identically, so the first-order WAIC *is* the first-order LOO score.
waic_from_taylor <- function(res) {
  pu <- res$per_unit
  n_units <- res$n_units
  # The terms that the engine's taylor_waic() reads. s_u' Omega s_u is
  # 2 (lpd_1 - l_star). The T-deletion term of a composite fit (see
  # loso_t_deletion_units()) joins it, which keeps lpd_1 - p_waic_1 =
  # log_cpo_1.
  terms <- data.frame(
    quad = 2 * (pu$lpd_1 - pu$l_star) + (pu$t_delta %||% 0),
    lpd_1 = pu$lpd_1,
    lpd_2 = if (isTRUE(res$second_order)) pu$lpd_2 else NA_real_,
    k_ssq = pu$k_ssq
  )

  has_lpd_2 <- !is.na(pu$lpd_2)
  n_lpd_ok <- sum(has_lpd_2)

  if (isTRUE(res$second_order) && n_lpd_ok < n_units) {
    n_bad <- n_units - n_lpd_ok
    bad_units <- cli_vec(
      pu$unit[!has_lpd_2],
      style = list("vec-trunc" = 10L)
    )
    cli_warn(
      c(
        "The second-order WAIC does not exist for some units, so the WAIC is
         the first-order one.",
        "i" = "{n_bad} of {n_units} units {qty(n_bad)}{?has/have} no
               second-order {.field lpd}: {.val {bad_units}}.",
        "i" = "For {qty(n_bad)}{?this unit/these units} the second-order
               integral does not converge ({.field k_min} at or below -1).",
        "i" = "The first-order WAIC equals the first-order {.fn loo} score.
               Check the units named above for outliers, or the model for
               weak identification."
      ),
      class = "inlavaan_waic_first_order"
    )
  }

  waic_est <- taylor_waic(terms)
  use_second <- waic_est$order == 2L
  estimates <- waic_est$estimates

  per_unit <- data.frame(
    unit = pu$unit,
    nobs = pu$nobs,
    lpd = if (use_second) pu$lpd_2 else pu$lpd_1,
    p_waic = waic_est$pointwise[, "p_waic"],
    elpd_waic = waic_est$pointwise[, "elpd_waic"]
  )
  if (!is.null(pu$group)) {
    per_unit <- cbind(per_unit[1L], group = pu$group, per_unit[-1L])
  }

  structure(
    list(
      per_unit = per_unit,
      estimates = estimates,
      type = res$type,
      flavour = res$flavour,
      n_units = n_units,
      n_groups = res$n_groups,
      n_lpd_ok = n_lpd_ok,
      second_order = isTRUE(res$second_order),
      use_second = use_second
    ),
    class = "inlavaan_waic"
  )
}

# Units with no observed data carry no predictive information, so they are
# left out of the scored set with a note. `keep` flags the units to score.
loo_drop_empty_units <- function(units, keep, what, reason) {
  if (all(keep)) {
    return(units)
  }
  n_drop <- sum(!keep)
  if (n_drop == length(units)) {
    cli_abort(
      "No units to score: every requested {what} has {reason}."
    )
  }
  dropped <- cli_vec(units[!keep], style = list("vec-trunc" = 10L))
  inform_msg(
    c(
      "i" = "Not scoring {n_drop} {what}{qty(n_drop)}{?s} with {reason}:
             {.val {dropped}}."
    ),
    class = "inlavaan_loo_dropped_units"
  )
  units[keep]
}

check_loo_units <- function(units, n_avail, what) {
  if (is.null(units)) {
    return(seq_len(n_avail))
  }
  units <- as.integer(units)
  if (
    length(units) == 0L ||
      anyNA(units) ||
      any(units < 1L | units > n_avail) ||
      anyDuplicated(units) > 0L
  ) {
    cli_abort(
      "{.arg units} must be distinct integers between 1 and {n_avail}
       (the number of {what})."
    )
  }
  units
}
