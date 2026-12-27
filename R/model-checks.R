## ----- Checks of the model ---------------------------------------------------

# Three checks that are about the model and the data, not about the
# approximation, run once at the end of inlavaan(). Each one has a level at
# which no healthy fit of a study of 58 models (zoo animals and textbook
# models) raised it:
#
# * The data do not identify the model: the expected (Fisher) information in
#   the packed parameters, at the posterior mode, is singular. Its condition
#   number on the correlation scale is above model_check_levels$info_cond. The
#   expected information depends neither on the prior nor on how far the mode
#   is from the maximum of the likelihood, so it is singular along a direction
#   that the data leave flat, wherever the mode is. The Hessian of the
#   posterior is not: the prior props up that direction.
# * A variance is at zero: the posterior median of a free variance is below
#   model_check_levels$var_share of the model-implied variance of its variable
#   at the mode.
# * The DIC is not reliable: its effective number of parameters p_D is
#   negative.
#
# For a model of binary items the information is that of the continuous
# responses behind the items, see binary_information().
#
# The information check runs on single-level fits without random slopes or
# conditional.x, and not on a fit with `wiggle`: there the priors of the
# approximate equalities identify the model on purpose (with free latent means
# across groups, for example). The variance check skips fits with random
# slopes. The level
# of each check is a package default, not a calibrated cut-off.
model_check_levels <- list(info_cond = 1e10, var_share = 0.005)

# The expected information of a single-level fit at the packed parameters
# `theta`, for multivariate normal data: for each group,
#
#   I_g = n_g M_g' W_g M_g,
#   (M' W M)_jk = tr(A D_j A D_k) / 2 + d_j' A d_k,
#
# with A = Sigma^-1, D_j = dSigma / dtheta_j and d_j = dmu / dtheta_j, and M_g
# the moment Jacobian of loo_moment_jacobian() (lavaan's Delta and the chain
# rule of pars_to_x()). With A = R'R, tr(A D_j A D_k) is the inner product of
# R D_j R' and R D_k R', so one cross-product gives every pair. Returns NULL
# when the model is out of scope or a moment matrix is not positive definite.
expected_information <- function(theta, int) {
  lavmodel <- int$lavmodel
  wiggle <- int$partable$wiggle_anchor
  if (is_binary_fit(int)) {
    return(binary_information(theta, int))
  }
  if (
    int$lavdata@nlevels > 1L ||
      has_random_slopes(lavmodel) ||
      isTRUE(lavmodel@conditional.x) ||
      any(wiggle > 0L, na.rm = TRUE)
  ) {
    return(NULL)
  }
  cache <- loo_grad_cache(theta, lavmodel, int$partable, two_level = FALSE)
  info <- 0
  for (g in seq_along(cache$mom)) {
    Sigma <- cache$mom[[g]]$Sigma
    p <- ncol(Sigma)
    R <- tryCatch(chol(chol2inv(chol(Sigma))), error = function(e) NULL)
    if (is.null(R)) {
      return(NULL)
    }
    Mg <- loo_moment_jacobian(cache, g)
    ns <- p * (p + 1L) / 2L
    has_mu <- nrow(Mg) > ns
    m_sigma <- Mg[nrow(Mg) - ns + seq_len(ns), , drop = FALSE]
    rdr <- vapply(
      seq_len(ncol(Mg)),
      function(j) as.numeric(R %*% vech_to_sym(m_sigma[, j], p) %*% t(R)),
      numeric(p * p)
    )
    info_g <- crossprod(matrix(rdr, p * p)) / 2
    if (has_mu) {
      info_g <- info_g + crossprod(R %*% Mg[seq_len(p), , drop = FALSE])
    }
    info <- info + int$lavsamplestats@nobs[[g]] * info_g
  }
  info
}

# The same for a model of binary items, in the loadings, thresholds and factor
# correlations. The items depend on these through the thresholds and the
# correlations R of the responses behind them, so the data leave a direction
# flat when no correlation moves along it. (Under the logit link a factor with
# one item is not exactly flat, but close to it.) A threshold is a parameter of
# its own margin, and gets the information of a mean. At a correlation or a
# loading of 0 the rank can drop by chance, and the mode is not exactly there.
#
# With covariates the means of the responses are M_s = Lambda Gamma x_s - tau for
# person s, and the information of the means is
#   sum_s D_s' R^-1 D_s,  D_s = sum_l z_sl A_l,  z_s = (1, x_s),
# for the derivatives D_s of M_s in the parameters, which are linear in z_s. It
# is taken for centred covariates, with the thresholds at their means. That
# model is the same one, and the numbers do not depend on the origin of the
# covariates.
binary_information <- function(theta, int) {
  int <- binary_std(int)
  pt <- int$partable
  x <- as.numeric(pars_to_x(theta, pt, pars_to_x_map(pt)))
  lavmodel <- lavaan::lav_model_set_parameters(int$lavmodel, x)
  mats <- names(lavmodel@GLIST)
  lambda <- lavmodel@GLIST$lambda
  psi <- lavmodel@GLIST$psi
  p <- nrow(lambda)
  R <- lambda %*% psi %*% t(lambda)
  diag(R) <- 1
  root <- t(solve(chol(R)))
  # One column for each parameter, from half of its derivative of R, whose
  # diagonal is fixed
  rdr <- matrix(0, p * p, length(x))
  scaled <- function(half) {
    d <- half + t(half)
    diag(d) <- 0
    as.numeric(root %*% d %*% t(root))
  }
  free <- function(name) {
    k <- match(name, mats)
    cbind(
      arrayInd(lavmodel@m.free.idx[[k]], dim(lavmodel@GLIST[[k]])),
      lavmodel@x.free.idx[[k]]
    )
  }
  at <- free("lambda")
  for (i in seq_len(nrow(at))) {
    half <- matrix(0, p, p)
    half[at[i, 1L], ] <- lambda %*% psi[, at[i, 2L]]
    rdr[, at[i, 3L]] <- scaled(half)
  }
  at <- free("psi")
  for (i in which(at[, 1L] < at[, 2L])) {
    half <- tcrossprod(lambda[, at[i, 1L]], lambda[, at[i, 2L]])
    rdr[, at[i, 3L]] <- scaled(half)
  }
  info <- crossprod(rdr) / 2
  tau <- free("tau")
  n <- sum(unlist(int$lavdata@nobs))
  if (!"gamma" %in% mats) {
    info[cbind(tau[, 3L], tau[, 3L])] <- 1
    return(info * n)
  }
  seen <- rowSums(!is.na(int$lavdata@X[[1L]])) > 0
  x_cov <- int$lavdata@eXo[[1L]][seen, , drop = FALSE]
  x_cov <- x_cov - rep(colMeans(x_cov), each = nrow(x_cov))
  gamma <- lavmodel@GLIST$gamma
  # Row j of column i of A_l, with l = 1 for the constant
  a <- array(0, c(p, 1L + ncol(x_cov), length(x)))
  a[cbind(tau[, 1L], 1L, tau[, 3L])] <- -1
  at <- free("lambda")
  for (i in seq_len(nrow(at))) {
    a[at[i, 1L], -1L, at[i, 3L]] <- gamma[at[i, 2L], ]
  }
  at <- free("gamma")
  for (i in seq_len(nrow(at))) {
    a[, 1L + at[i, 2L], at[i, 3L]] <- lambda[, at[i, 1L]]
  }
  # A root that collinear covariates allow too, which a Cholesky root does not
  qr_x <- qr(cbind(1, x_cov))
  zz <- qr.R(qr_x)[, order(qr_x$pivot), drop = FALSE]
  mean_part <- apply(a, 3L, function(a_i) as.numeric(root %*% a_i %*% t(zz)))
  info * n + crossprod(matrix(mean_part, ncol = length(x)))
}

# The condition number of an information matrix on the correlation scale, and
# the unit vector of its flattest direction. A zero diagonal entry (a
# parameter that the likelihood does not touch at all) or a non-positive
# smallest eigenvalue gives an infinite condition number.
info_condition <- function(info) {
  d <- diag(info)
  if (any(!is.finite(d)) || any(d <= 0)) {
    v <- as.numeric(d <= 0 | !is.finite(d))
    return(list(cond = Inf, direction = v / sqrt(sum(v))))
  }
  s <- 1 / sqrt(d)
  info_cor <- info * outer(s, s)
  eig <- eigen((info_cor + t(info_cor)) / 2, symmetric = TRUE)
  ev <- eig$values
  m <- length(ev)
  list(
    cond = if (ev[m] <= 0) Inf else ev[1L] / ev[m],
    direction = eig$vectors[, m]
  )
}

# The posterior median of every free variance as a share of the model-implied
# variance of its variable at the mode: of the observed variable for a
# residual variance, of the latent variable for a latent variance. Returns a
# data frame (name, lhs, share), or NULL for a fit with random slopes.
variance_shares <- function(theta, int) {
  lavmodel <- int$lavmodel
  pt <- int$partable
  if (has_random_slopes(lavmodel) || !is.null(latent_ar_spec(int))) {
    return(NULL)
  }
  rows <- which(pt$op == "~~" & pt$lhs == pt$rhs & pt$free > 0L)
  summ <- int$summary
  if (length(rows) == 0L || is.null(summ) || !"50%" %in% colnames(summ)) {
    return(NULL)
  }
  K <- if (isTRUE(lavmodel@ceq.simple.only)) lavmodel@ceq.simple.K
  theta_unp <- if (is.null(K)) theta else as.numeric(K %*% theta)
  x <- pars_to_x(theta_unp, pt, pars_to_x_map(pt))
  lavmodel_x <- lavaan::lav_model_set_parameters(lavmodel, as.numeric(x))
  cov_ov <- lavaan::lav_model_implied(lavmodel_x)$cov
  cov_lv <- lavaan___lav_model_veta(lavmodel_x)
  block <- if (is.null(pt$block)) pt$group else pt$block
  implied_var <- function(row) {
    b <- block[row]
    latent <- pt$lhs[row] %in% lavaan::lavNames(pt, "lv", block = b)
    nms <- lavaan::lavNames(pt, if (latent) "lv" else "ov", block = b)
    covs <- if (latent) cov_lv else cov_ov
    k <- match(pt$lhs[row], nms)
    if (is.na(k) || length(covs) < b || is.null(covs[[b]])) {
      return(NA_real_)
    }
    covs[[b]][k, k]
  }
  med <- summ[match(pt$names[rows], rownames(summ)), "50%"]
  denom <- vapply(rows, implied_var, numeric(1))
  latent <- vapply(
    rows,
    function(row) {
      pt$lhs[row] %in% lavaan::lavNames(pt, "lv", block = block[row])
    },
    logical(1)
  )
  data.frame(
    name = pt$names[rows],
    lhs = pt$lhs[rows],
    latent = latent,
    share = med / denom
  )
}

# Run the three checks on the internal list of a fit. Every check that cannot
# run returns NA, so that a failure of a check never stops a fit.
model_checks <- function(int) {
  theta <- int$theta_star_novbc
  pnames <- int$engine$diagnostics$param$names %||% names(int$coefficients)
  out <- list(
    info_cond = NA_real_,
    info_params = character(0),
    var_min_share = NA_real_,
    var_at_zero = character(0),
    var_at_zero_latent = logical(0),
    pD = NA_real_
  )

  info <- tryCatch(expected_information(theta, int), error = function(e) NULL)
  if (!is.null(info)) {
    ic <- info_condition(info)
    out$info_cond <- ic$cond
    w <- abs(ic$direction)
    top <- order(w, decreasing = TRUE)
    top <- top[w[top] >= 0.25 * w[top[1L]]][seq_len(min(3L, length(top)))]
    if (length(pnames) == length(w)) {
      out$info_params <- pnames[top[!is.na(top)]]
    }
  }

  vs <- tryCatch(variance_shares(theta, int), error = function(e) NULL)
  if (!is.null(vs) && any(is.finite(vs$share))) {
    out$var_min_share <- min(vs$share, na.rm = TRUE)
    zero <- which(
      is.finite(vs$share) & vs$share < model_check_levels$var_share
    )
    zero <- zero[order(vs$share[zero])]
    zero <- zero[!duplicated(vs$lhs[zero])]
    out$var_at_zero <- vs$lhs[zero]
    out$var_at_zero_latent <- vs$latent[zero]
  }

  pd <- int$DIC$pD
  if (is.numeric(pd) && length(pd) == 1L) {
    out$pD <- pd
  }
  out
}

# The warning of the checks of the model, separate from the warning of the
# checks of the approximation, with condition class "inlavaan_model_warning".
# Returns the bullets invisibly.
warn_model_checks <- function(checks) {
  env <- new.env()
  issues <- character(0)

  if (isTRUE(checks$info_cond > model_check_levels$info_cond)) {
    env$info_params <- checks$info_params
    issues <- c(
      issues,
      "x" = paste0(
        "The data do not identify the model. The expected information is ",
        "singular",
        if (length(checks$info_params) > 0L) {
          " along a direction that moves {.code {info_params}}"
        },
        ". The prior alone decides where the posterior sits in that direction."
      ),
      "i" = paste0(
        "Check the identification of the model: for example, a factor ",
        "needs at least three indicators, or two with a constraint. If the ",
        "prior is meant to identify it, make that prior informative with ",
        "{.arg dp}."
      )
    )
  }

  if (length(checks$var_at_zero) > 0L) {
    latent <- checks$var_at_zero_latent
    if (length(latent) != length(checks$var_at_zero)) {
      latent <- rep(FALSE, length(checks$var_at_zero)) # nocov
    }
    env$var_ov <- checks$var_at_zero[!latent]
    env$var_lv <- checks$var_at_zero[latent]
    what <- paste(
      c(
        if (length(env$var_ov) == 1L) {
          "the residual variance of {.code {var_ov}}"
        } else if (length(env$var_ov) > 1L) {
          "the residual variances of {.code {var_ov}}"
        },
        if (length(env$var_lv) == 1L) {
          "the variance of the latent variable {.code {var_lv}}"
        } else if (length(env$var_lv) > 1L) {
          "the variances of the latent variables {.code {var_lv}}"
        }
      ),
      collapse = " and "
    )
    issues <- c(
      issues,
      "x" = paste0(
        toupper(substr(what, 1L, 1L)),
        substring(what, 2L),
        if (length(checks$var_at_zero) == 1L) " is" else " are",
        " at zero. The posterior median is below ",
        100 * model_check_levels$var_share,
        "% of the model-implied variance (a Heywood case)."
      ),
      "i" = paste0(
        "The posterior is valid for these data and priors. If you believe ",
        "the value is away from zero, set an informative prior where you ",
        "believe it is, with {.arg dp}. Near-duplicate indicators can cause ",
        "this too."
      )
    )
  }

  if (isTRUE(checks$pD < 0)) {
    env$pD <- format(round(checks$pD, 1), nsmall = 1)
    issues <- c(
      issues,
      "x" = paste0(
        "The effective number of parameters of the DIC is negative ",
        "(pD = {pD}), so the DIC is not reliable for this fit."
      ),
      "i" = paste0(
        "A negative pD usually means that the data identify some ",
        "parameters weakly or not at all. Compare models with {.fn loo} ",
        "or the marginal likelihood instead."
      )
    )
  }

  env$n_issues <- sum(names(issues) == "x")
  if (env$n_issues > 0L) {
    cli_warn(
      c(
        paste0(
          "The diagnostic checks flagged {n_issues} potential issue{?s}, ",
          "which concern{?s/} the model and the data, not the approximation:"
        ),
        issues
      ),
      class = "inlavaan_model_warning",
      .envir = env
    )
  }
  invisible(issues)
}
