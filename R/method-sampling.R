#' Draw Samples from the Generative Model
#'
#' Sample model parameters, latent variables, or observed variables from the
#' generative model underlying a fitted INLAvaan model. By default, parameters
#' are drawn from the **posterior** distribution; set `prior = TRUE` to draw
#' from the **prior** instead (useful for prior predictive checks).
#'
#' @details
#' Each row of the output corresponds to a **fresh parameter draw**: a new
#' \eqn{\boldsymbol\theta^{(s)}} is sampled and then propagated through the
#' generative chain to produce one latent vector and one observed vector. This
#' makes `sampling()` ideal for **prior and posterior predictive checks**
#' (e.g., density overlays, test statistic distributions).
#'
#' The generative chain is:
#' \deqn{\boldsymbol\theta^{(s)} \sim \pi(\boldsymbol\theta \mid \mathbf{y})}
#' \deqn{\boldsymbol\eta^{(s)} \sim N((\mathbf{I} - \mathbf{B})^{-1}\boldsymbol\alpha,\,\boldsymbol\Phi)}
#' \deqn{\mathbf{y}^{*(s)} \sim N(\boldsymbol\Lambda\boldsymbol\eta^{(s)} + \boldsymbol\nu,\,\boldsymbol\Theta)}
#'
#' If you need **complete replicate datasets** (many observations from a single
#' parameter draw) — for example, for simulation-based calibration (SBC) — use
#' [simulate()] instead.
#'
#' This is distinct from [predict()], which computes individual-specific
#' factor scores \eqn{\boldsymbol\eta \mid \mathbf{y},\boldsymbol\theta}
#' conditional on observed data.
#'
#' For a random-slope model, each draw takes the level-2 variables, slopes
#' included, first and puts the drawn slopes into their level-1 paths, and
#' `type = "implied"` gives the moments averaged over the covariates (see
#' [fitted()]). As for other models, the covariates of a latent or observed
#' draw come from their fitted moments, whereas [simulate()] keeps the
#' observed covariates of a random-slope model.
#'
#' @param object An object of class [INLAvaan] (or `inlavaan_internal`).
#' @param type Character string specifying what to sample:
#'   \describe{
#'     \item{`"lavaan"`}{(Default) The lavaan-side (constrained) model
#'       parameters. Returns an `nsamp` by `npar` matrix.}
#'     \item{`"theta"`}{The INLAvaan-side unconstrained parameters.
#'       Returns an `nsamp` by `npar` matrix. An intercept that the fit
#'       centres appears in its centred coordinate (see `centring` in
#'       [inlavaan_control()]).}
#'     \item{`"latent"`}{Latent variables from the model-implied
#'       distribution. Returns an `nsamp` by `nlv` matrix (one draw per
#'       posterior sample, not tied to any individual). For two-level
#'       models the matrix holds the within- *and* between-level latent
#'       variables, the level-2 columns carrying the `.l2` suffix when the
#'       same latent variable also exists at level 1.}
#'     \item{`"observed"`}{Observed variables generated from the full
#'       model. Returns an `nsamp` by `nobs_vars` matrix. For two-level
#'       models each row is a draw from the two-level generative model,
#'       \eqn{\mathbf{y} = \mathbf{y}^B + \mathbf{y}^W}: variables that
#'       live at both levels sum their between- and within-level draws,
#'       and within-only or between-only variables take the single level
#'       available to them.}
#'     \item{`"implied"`}{Model-implied moments. Returns a length-`nsamp`
#'       list, each element a list with `cov` (model-implied covariance
#'       matrix) and, when `meanstructure = TRUE`, `mean` (model-implied
#'       mean vector). For multi-group models each element is itself a
#'       list of groups. For two-level models each element is a list with
#'       a `within` and a `cluster` block, each holding a `cov` and a
#'       `mean`, as [lavaan::lavInspect()] reports them.}
#'     \item{`"all"`}{A named list with elements `lavaan`, `theta`,
#'       `latent`, `observed`, and `implied`.}
#'   }
#' @param nsamp Number of samples to draw.
#' @param samp_copula `r badge_deprecated()` Has no effect. The draws always
#'   couple the fitted marginals by a Gaussian copula, as the draws of the fit
#'   do. For a fit with `marginal_method = "gaussian"` they are the draws of
#'   the Laplace approximation.
#' @param prior Logical. When `TRUE`, parameters are drawn from the prior
#'   distribution and then propagated through the generative model. When
#'   `FALSE` (default), parameters come from the posterior.
#' @param silent Logical. When `TRUE`, suppresses the informational message
#'   about rejected non-PD draws during prior rejection sampling. Default
#'   `FALSE`.
#' @param ... Additional arguments (currently unused).
#'
#' @returns A matrix or named list, depending on `type`.
#'
#' @seealso [simulate()] for generating complete replicate datasets (e.g.,
#'   for SBC); [predict()] for individual-specific factor scores;
#'   [bfit_indices()] for Bayesian fit indices.
#'
#' @example inst/examples/ex-sampling.R
#' @export
# The default hands anything that is not an S4 INLAvaan object to the S3
# methods, so the internal list dispatches too.
setGeneric(
  "sampling",
  function(object, ...) standardGeneric("sampling"),
  useAsDefault = function(object, ...) UseMethod("sampling")
)

#' @name sampling
#' @rdname sampling
#' @aliases sampling,INLAvaan-method
#' @export
setMethod(
  "sampling",
  "INLAvaan",
  function(
    object,
    type = c("lavaan", "theta", "latent", "observed", "implied", "all"),
    nsamp = 1000L,
    samp_copula = NULL,
    prior = FALSE,
    silent = FALSE,
    ...
  ) {
    sampling_impl(
      object@external$inlavaan_internal,
      type = type,
      nsamp = nsamp,
      samp_copula = samp_copula,
      prior = prior,
      meanstructure = isTRUE(
        lavaan::lavInspect(object, "options")$meanstructure
      ),
      silent = silent,
      ...
    )
  }
)

#' @exportS3Method sampling inlavaan_internal
sampling.inlavaan_internal <- function(
  object,
  type = c("lavaan", "theta", "latent", "observed", "implied", "all"),
  nsamp = 1000L,
  samp_copula = NULL,
  prior = FALSE,
  silent = FALSE,
  ...
) {
  sampling_impl(
    object,
    type = type,
    nsamp = nsamp,
    samp_copula = samp_copula,
    prior = prior,
    meanstructure = isTRUE(object$lavmodel@meanstructure),
    silent = silent,
    ...
  )
}

# ---- Internal: draw parameter samples (theta/x) -----------------------------

# The draws of the fit: its marginals, coupled by a Gaussian copula
sample_params_posterior <- function(int, nsamp) {
  if (!is.null(int$marker)) {
    out <- sample_params_posterior(binary_std(int), nsamp)
    out$x_samp <- binary_to_marker(out$x_samp, int$marker)
    return(out)
  }
  sample_params(
    theta_star = int$theta_star,
    Omega = int$Omega,
    method = int$marginal_method,
    approx_data = int$approx_data,
    pt = int$partable,
    lavmodel = int$lavmodel,
    nsamp = nsamp
  )
}

# Draws from the normal distribution truncated to u > 0, by inversion of the
# upper tail on the log scale. A standard normal Z above a = -mean / sd has
# P(Z > z) = p * P(Z > a) for a uniform p. The log of that product stays
# accurate when the normal has almost no mass above zero (mean / sd far below
# zero), where a difference of two values of pnorm() would be all rounding. The
# sum mean + sd * z still cancels to zero or less for some draws when mean / sd
# is below about -1e6. The floor is the square root of the smallest positive
# double, so that a draw, its square and its reciprocal are all positive and
# finite.
rnorm_positive <- function(n, mean, sd) {
  log_mass <- stats::pnorm(-mean / sd, lower.tail = FALSE, log.p = TRUE)
  z <- stats::qnorm(
    log(stats::runif(n)) + log_mass,
    lower.tail = FALSE,
    log.p = TRUE
  )
  pmax(mean + sd * z, sqrt(.Machine$double.xmin))
}

# Draw from the prior: independent draws per free parameter, map to x-space. The
# draws follow prior_logdens_vectorized(). A prior on a variance is on the
# variance, the standard deviation ([sd]) or the precision ([prec]), and a
# normal prior on any of the three is truncated at zero. A follower of a wiggle
# set (see R/wiggle.R) is drawn given its anchor.
sample_params_prior <- function(int, nsamp) {
  if (!is.null(int$marker)) {
    out <- sample_params_prior(binary_std(int), nsamp)
    out$x_samp <- binary_to_marker(out$x_samp, int$marker)
    return(out)
  }
  pt <- int$partable
  lavmodel <- int$lavmodel

  # All unique free parameter indices in the partable
  PTFREEIDX <- which(pt$free > 0L & !duplicated(pt$free))
  m <- length(PTFREEIDX)

  # The row of the anchor of each follower, 0 for a parameter with its own
  # prior.
  anchor_row <- (pt$wiggle_anchor %||% integer(length(pt$free)))[PTFREEIDX]
  own <- which(anchor_row == 0L)

  # A fit saved by an older version can hold a prior that is now refused
  is_var <- grepl("theta_var|psi_var", pt$mat[PTFREEIDX])
  # A standardised loading of a binary item lies in (-1, 1) as a correlation
  # does
  is_cor <- grepl(
    "theta_cov|theta_cor|psi_cov|psi_cor|lambda_std",
    pt$mat[PTFREEIDX]
  )
  check_prior_scales(
    pt$prior[PTFREEIDX[own]],
    pt$names[PTFREEIDX[own]],
    is_var = is_var[own]
  )

  # Draw in the interpretable/natural scale for each parameter
  x_natural <- matrix(NA_real_, nrow = nsamp, ncol = m)

  draw_natural <- function(j, n) {
    prior_str <- trimws(pt$prior[PTFREEIDX[j]])
    if (is.na(prior_str) || !grepl("^(normal|gamma|beta)", prior_str)) {
      # nocov start
      # Fallback: wide normal for a parameter with no prior or an unknown family
      return(stats::rnorm(n, 0, 10))
    } # nocov end
    prior <- parse_prior_strings(prior_str)

    # A normal or gamma prior of a correlation is cut to (-1, 1), as the log
    # posterior cuts it. The draws stay off the ends, where atanh is infinite.
    if (is_cor[j] && prior$family != "beta") {
      end <- rep(1 - 1e-10, n)
      return(
        cor_prior_truncated(
          prior$family,
          prior$p1,
          prior$p2,
          -end,
          end,
          stats::runif(n)
        )$x
      )
    }

    # The value u that the prior string describes
    u <- switch(
      prior$family,
      normal = if (is_var[j]) {
        rnorm_positive(n, prior$p1, prior$p2)
      } else {
        stats::rnorm(n, prior$p1, prior$p2)
      },
      gamma = stats::rgamma(n, shape = prior$p1, rate = prior$p2),
      beta = stats::rbeta(n, prior$p1, prior$p2) * 2 - 1
    )

    # The prior of a variance v is on u = v^c, so v = u^(1 / c)
    if (is_var[j]) u^(1 / prior$power) else u
  }
  for (j in own) {
    x_natural[, j] <- draw_natural(j, nsamp)
  }

  # The prior of a follower is a normal centred on its anchor, on the identity
  # scale.
  free_idx <- pt$free[PTFREEIDX]
  for (j in which(anchor_row > 0L)) {
    a <- match(pt$free[anchor_row[j]], free_idx)
    x_natural[, j] <- x_natural[, a] +
      stats::rnorm(nsamp, 0, pt$wiggle_sd[PTFREEIDX[j]])
  }

  # Map natural scale → unconstrained theta-space via g()
  theta_samp <- x_natural
  for (j in seq_len(m)) {
    theta_samp[, j] <- vapply(
      x_natural[, j],
      pt$g[[PTFREEIDX[j]]],
      numeric(1)
    )
  }

  # Under the xcpc map the prior of a block of correlations is restricted to
  # the positive definite matrices, and its coordinates are those of the map
  # (see R/cor-map.R)
  theta_samp <- cor_map_prior_theta(
    theta_samp,
    x_natural,
    pt,
    PTFREEIDX,
    draw_natural
  )

  # Apply equality constraints if present, keeping theta_samp packed
  theta_full <- theta_samp
  if (lavmodel@ceq.simple.only) {
    K <- lavmodel@ceq.simple.K
    theta_full <- tcrossprod(theta_samp, K)
  }

  # The prior draws hold raw intercepts, or the thresholds of binary items at
  # the means of the covariates, as the priors do. Move them to the coordinates
  # of the fit, which pars_to_x() expects (see R/centring.R).
  if (!is.null(centring_prior_spec(pt))) {
    theta_full <- apply_rows(theta_full, centring_prior_theta, pt = pt)
    theta_samp <- theta_full[, !duplicated(pt$free[pt$free > 0L]), drop = FALSE]
  }

  # The map of the loadings of binary items starts from the angles
  if (!is.null(attr(pt, "loading_map"))) {
    theta_full <- theta_samp <- apply_rows(
      theta_samp,
      loading_from_base,
      lm = attr(pt, "loading_map")
    )
  }

  # Map theta → lavaan x-space (handles covariance = cor * sqrt(var1 * var2))
  x_samp <- apply_rows(
    theta_full,
    pars_to_x,
    pt = pt,
    map = pars_to_x_map(pt)
  )

  list(theta_samp = theta_samp, x_samp = x_samp)
}

# ---- Internal: generate eta from model-implied distribution ------------------

# Cholesky factor of a covariance block. Outside strict mode a non-PD block is
# projected onto the nearest PD matrix. Prior rejection sampling asks for
# strict = TRUE so that the error propagates and the draw is rejected.
chol_cov_block <- function(S, strict = FALSE) {
  if (strict) {
    t(chol(S)) # nocov - error propagates if non-PD
  } else {
    tryCatch(t(chol(S)), error = function(e) t(chol(make_pd(S))))
  }
}

# Root of the residual covariance Theta, which may be singular: an observed
# outcome keeps its residual variance in Psi of its dummy latent variable, so
# its row of Theta is zero. Theta is singular by design when it holds composite
# indicators (see composite_as_lisrel()). With strict = TRUE a Theta with a
# negative eigenvalue throws, so that prior rejection sampling rejects the draw.
theta_root <- function(Theta, strict = FALSE, singular = FALSE) {
  if (strict) {
    d <- eigen(Theta, symmetric = TRUE, only.values = TRUE)$values
    if (min(d) < -sqrt(.Machine$double.eps) * max(d, 0)) {
      stop("Theta is not positive semi-definite.")
    }
  }
  psd_root(Theta, singular = singular)
}

# Whether the model-implied covariance matrix of every block is positive
# definite at x. This is the screen that simulate() applies to its draws.
implied_cov_is_pd <- function(x, int) {
  lavmodel <- int$lavmodel
  implied <- tryCatch(
    lavaan::lav_model_implied(
      lavaan::lav_model_set_parameters(lavmodel, as.numeric(x))
    ),
    error = function(e) NULL
  )
  if (is.null(implied)) {
    return(FALSE) # nocov
  }
  for (b in seq_len(lavmodel@nblocks)) {
    S <- implied_block_moments(implied, b, lavmodel, int$lavsamplestats)$cov
    if (!all(is.finite(S))) {
      return(FALSE) # nocov
    }
    eigs <- eigen(S, symmetric = TRUE, only.values = TRUE)$values
    if (any(eigs < 1e-10)) {
      return(FALSE)
    }
  }
  TRUE
}

# Names of a block's latent and observed draws. Under conditional.x the
# covariates are not in the model matrices (their effects are in gamma), so
# they are drawn from their fixed moments and appended, as the dummy variables
# of other fits carry them.
block_lv_names <- function(glist) {
  c(colnames(glist$psi), colnames(glist$gamma))
}

block_ov_names <- function(glist) {
  c(rownames(glist$lambda), colnames(glist$gamma))
}

# Column names of the draws of a multigroup fit, "x1.g1", "x2.g1", ... Each
# group keeps the order of its own variables.
group_draw_names <- function(names_by_group) {
  g <- rep(seq_along(names_by_group), lengths(names_by_group))
  paste0(unlist(names_by_group), ".g", g, recycle0 = TRUE)
}

draw_latent_block <- function(glist, strict = FALSE) {
  Psi <- glist$psi
  if (nrow(Psi) == 0L) {
    return(stats::setNames(numeric(0), character(0)))
  }
  B <- glist$beta
  alpha <- glist$alpha

  IminB <- if (is.null(B)) diag(nrow(Psi)) else (diag(nrow(B)) - B)
  if (is.null(alpha)) {
    alpha <- rep(0, nrow(Psi))
  }
  IminB_inv <- solve(IminB)

  x <- NULL
  if (!is.null(glist$gamma)) {
    x <- as.numeric(glist$mean.x) +
      as.numeric(
        chol_cov_block(glist$cov.x, strict) %*%
          stats::rnorm(ncol(glist$gamma))
      )
    alpha <- alpha + glist$gamma %*% x
  }

  mu_eta <- as.numeric(IminB_inv %*% alpha)
  Phi <- IminB_inv %*% Psi %*% t(IminB_inv)
  chol_Phi <- chol_cov_block(Phi, strict)

  eta <- mu_eta + as.numeric(chol_Phi %*% stats::rnorm(length(mu_eta)))
  eta <- c(eta, x)
  names(eta) <- block_lv_names(glist)
  eta
}

sample_latent_from_model <- function(x_row, lavmodel, strict = FALSE) {
  GLIST <- get_SEM_param_matrix(x_row, lavmodel)
  nG <- lavmodel@ngroups
  eta_list <- lapply(seq_len(nG), function(g) {
    draw_latent_block(GLIST[[g]], strict = strict)
  })

  if (nG == 1L) eta_list[[1L]] else eta_list
}

# ---- Internal: generate y from model given eta ------------------------------

# eta carries the drawn covariates after the latent variables under
# conditional.x (see draw_latent_block()), and they pass through to y
draw_observed_block <- function(glist, eta, strict = FALSE) {
  Lambda <- glist$lambda
  Theta <- glist$theta
  nu <- glist$nu

  if (is.null(nu)) {
    nu <- rep(0, nrow(Lambda))
  }

  lv <- seq_len(ncol(Lambda))
  mu_y <- as.numeric(Lambda %*% eta[lv] + nu)
  root_Theta <- theta_root(
    Theta,
    strict,
    singular = !is.null(attr(glist, "composite_idx"))
  )
  y <- mu_y + as.numeric(root_Theta %*% stats::rnorm(length(mu_y)))
  y <- c(y, unname(eta[-lv]))
  names(y) <- block_ov_names(glist)
  y
}

sample_observed_from_model <- function(x_row, eta, lavmodel, strict = FALSE) {
  GLIST <- get_SEM_param_matrix(x_row, lavmodel)
  nG <- lavmodel@ngroups
  y_list <- lapply(seq_len(nG), function(g) {
    eta_g <- if (nG == 1L) eta else eta[[g]]
    draw_observed_block(GLIST[[g]], eta_g, strict = strict)
  })

  if (nG == 1L) y_list[[1L]] else y_list
}

# ---- Internal: compute model-implied moments --------------------------------

compute_implied_moments <- function(x_row, lavmodel, meanstructure = FALSE) {
  GLIST <- get_SEM_param_matrix(x_row, lavmodel)
  nG <- lavmodel@ngroups
  out_list <- vector("list", nG)

  for (g in seq_len(nG)) {
    glist <- GLIST[[g]]
    Lambda <- glist$lambda
    Psi <- glist$psi
    Theta <- glist$theta
    B <- glist$beta
    alpha <- glist$alpha
    nu <- glist$nu

    IminB <- if (is.null(B)) diag(nrow(Psi)) else (diag(nrow(B)) - B)
    IminB_inv <- if (nrow(Psi) == 0L) Psi else solve(IminB)

    # Sigma_y = Lambda (I-B)^{-1} Psi [(I-B)^{-1}]' Lambda' + Theta. Under
    # conditional.x the covariates enter through gamma, with their fixed
    # moments, and the joint matrix appends their block.
    front <- Lambda %*% IminB_inv
    Gamma <- glist$gamma
    if (!is.null(Gamma)) {
      Psi <- Psi + Gamma %*% glist$cov.x %*% t(Gamma)
    }
    Sigma_y <- front %*% Psi %*% t(front) + Theta
    if (!is.null(Gamma)) {
      Sigma_yx <- front %*% Gamma %*% glist$cov.x
      Sigma_y <- rbind(
        cbind(Sigma_y, Sigma_yx),
        cbind(t(Sigma_yx), glist$cov.x)
      )
    }
    rownames(Sigma_y) <- colnames(Sigma_y) <- block_ov_names(glist)

    res <- list(cov = Sigma_y)

    if (meanstructure) {
      # nocov start
      if (is.null(alpha)) {
        alpha <- rep(0, nrow(Psi))
      }
      if (is.null(nu)) {
        nu <- rep(0, nrow(Lambda))
      }
      mu_x <- NULL
      if (!is.null(Gamma)) {
        mu_x <- as.numeric(glist$mean.x)
        alpha <- alpha + Gamma %*% mu_x
      }
      mu_y <- c(as.numeric(Lambda %*% IminB_inv %*% alpha + nu), mu_x)
      names(mu_y) <- block_ov_names(glist)
      res$mean <- mu_y
    } # nocov end

    out_list[[g]] <- res
  }

  if (nG == 1L) out_list[[1L]] else out_list # nocov (else = multigroup)
}

# ---- Internal: two-level generative draws ------------------------------------
#
# A two-level fit stores nblocks = ngroups * nlevels sets of model matrices,
# block (g - 1) * nlevels + l holding level l of group g. Slicing the GLIST by
# group alone, as get_SEM_param_matrix() does, would return the within block
# only, so the helpers below address the blocks themselves through the number
# of matrices per block recorded in lavmodel@nmat.

get_block_param_matrix <- function(x_row, lavmodel) {
  lavmodel_x <- lavaan::lav_model_set_parameters(lavmodel, x_row)
  offset <- cumsum(c(0L, lavmodel_x@nmat))

  lapply(seq_len(lavmodel_x@nblocks), function(b) {
    mm <- seq_len(lavmodel_x@nmat[b]) + offset[b]
    glist <- Map(
      function(mat, dn) {
        rownames(mat) <- dn[[1]]
        colnames(mat) <- dn[[2]]
        mat
      },
      lavmodel_x@GLIST[mm],
      lavmodel_x@dimNames[mm]
    )
    names(glist) <- names(lavmodel_x@GLIST)[mm]
    composite_as_lisrel(glist)
  })
}

# Latent variable names across levels, flattened into a single vector. A
# level-2 name takes the level suffix of the coefficient labels (".l2", or
# ".lbetween" for a named level), but only when the same latent variable also
# exists at level 1.
ml_latent_names <- function(name_list, labels = seq_along(name_list)) {
  out <- name_list
  for (l in seq_along(name_list)[-1L]) {
    seen <- unlist(name_list[seq_len(l - 1L)], use.names = FALSE)
    dup <- out[[l]] %in% seen
    out[[l]][dup] <- paste0(out[[l]][dup], ".l", labels[l])
  }
  unlist(out, use.names = FALSE)
}

# One draw of the latent and (optionally) observed vectors from the two-level
# generative model. An observed variable that lives at both levels is the sum
# of its between- and within-level draws, and a variable that lives at one
# level only takes that level's draw.
sample_generative_ml <- function(
  x_row,
  lavmodel,
  lavdata,
  need_obs = TRUE,
  strict = FALSE,
  level_labels = seq_len(lavdata@nlevels),
  rs_paths = NULL
) {
  GLIST <- get_block_param_matrix(x_row, lavmodel)
  nG <- lavmodel@ngroups
  nlevels <- lavdata@nlevels
  eta_list <- vector("list", nG)
  y_list <- vector("list", nG)

  for (g in seq_len(nG)) {
    ov_names <- lavdata@ov.names[[g]]
    y_g <- rep(0, length(ov_names))
    names(y_g) <- ov_names
    eta_g <- vector("list", nlevels)

    # A random slope is a level-2 latent variable that multiplies a level-1
    # path, so the between level is drawn first and each drawn slope is put
    # in its level-1 carrier cell.
    level_order <- if (is.null(rs_paths)) {
      seq_len(nlevels)
    } else {
      rev(seq_len(nlevels))
    }
    for (l in level_order) {
      glist <- GLIST[[(g - 1) * nlevels + l]]
      if (!is.null(rs_paths) && l == 1L) {
        for (p in seq_len(nrow(rs_paths))) {
          glist$beta[rs_paths$lhs[p], rs_paths$rhs[p]] <-
            eta_g[[2L]][[rs_paths$rv[p]]]
        }
      }
      eta_g[[l]] <- draw_latent_block(glist, strict = strict)
      if (need_obs) {
        y_l <- draw_observed_block(glist, eta_g[[l]], strict = strict)
        y_g[names(y_l)] <- y_g[names(y_l)] + y_l
      }
    }

    eta_list[[g]] <- stats::setNames(
      unlist(eta_g, use.names = FALSE),
      ml_latent_names(lapply(eta_g, names), level_labels)
    )
    y_list[[g]] <- y_g
  }

  if (nG > 1L) {
    # nocov start
    suffix <- function(v, g) stats::setNames(v, paste0(names(v), ".g", g))
    eta_list <- Map(suffix, eta_list, seq_len(nG))
    y_list <- Map(suffix, y_list, seq_len(nG))
  } # nocov end

  list(
    latent = unlist(eta_list),
    observed = if (need_obs) unlist(y_list) else NULL
  )
}

# Model-implied moments of a two-level model, one within/between pair per
# group, named and ordered as lavInspect(object, "implied") reports them.
compute_implied_moments_ml <- function(
  x_row,
  lavmodel,
  lavdata,
  rs_info = NULL
) {
  lavmodel_x <- lavaan::lav_model_set_parameters(lavmodel, x_row)
  # A random-slope model's moments are averaged over the covariates, since
  # lavaan's own leave the slopes out (see rs_avg_glist()).
  implied <- if (is.null(rs_info)) {
    lavaan::lav_model_implied(lavmodel_x)
  } else {
    rs_avg_implied(lavmodel_x, rs_info)
  }
  nG <- lavmodel@ngroups
  nlevels <- lavdata@nlevels
  out_list <- vector("list", nG)

  for (g in seq_len(nG)) {
    Lp <- lavdata@Lp[[g]]
    blocks <- (g - 1) * nlevels + seq_len(nlevels)
    res <- vector("list", nlevels)

    for (l in seq_len(nlevels)) {
      ov_names <- Lp$ov.names[Lp$ov.idx[[l]]]
      Sigma_y <- implied$cov[[blocks[l]]]
      dimnames(Sigma_y) <- list(ov_names, ov_names)
      # A two-level model always carries a mean structure (the within-level
      # means are zero), so both blocks report a mean vector.
      mu_y <- as.numeric(implied$mean[[blocks[l]]])
      names(mu_y) <- ov_names
      res[[l]] <- list(cov = Sigma_y, mean = mu_y)
    }

    names(res) <- lavdata@block.label[blocks]
    out_list[[g]] <- res
  }

  if (nG == 1L) out_list[[1L]] else out_list # nocov (else = multigroup)
}

# The two-level counterpart of the generative steps in sampling_impl(): the
# implied moments, the latent draws and the observed draws all span both
# levels.
sampling_generative_ml <- function(int, samp, type, nsamp) {
  lavmodel <- int$lavmodel
  lavdata <- int$lavdata

  implied_list <- NULL
  if (type == "implied" || type == "all") {
    implied_list <- lapply(seq_len(nsamp), function(i) {
      compute_implied_moments_ml(
        samp$x_samp[i, ],
        lavmodel,
        lavdata,
        rs_info_of(int)
      )
    })
    if (type == "implied") {
      return(implied_list)
    }
  }

  need_obs <- type %in% c("observed", "all")
  level_labels <- partable_level_labels(int$partable)
  draws <- lapply(seq_len(nsamp), function(i) {
    sample_generative_ml(
      samp$x_samp[i, ],
      lavmodel,
      lavdata,
      need_obs = need_obs,
      rs_paths = rs_info_of(int)$path.tab,
      level_labels = level_labels
    )
  })

  eta_mat <- do.call(rbind, lapply(draws, `[[`, "latent"))
  if (type == "latent") {
    return(eta_mat)
  }

  y_mat <- do.call(rbind, lapply(draws, `[[`, "observed"))
  if (type == "observed") {
    return(y_mat)
  }

  # type == "all"
  list(
    lavaan = samp$x_samp,
    theta = samp$theta_samp,
    latent = eta_mat,
    observed = y_mat,
    implied = implied_list
  )
}

# ---- Internal: prior generative sampling with reject-and-redraw --------------
#
# When prior = TRUE and we need latent/observed draws, parameter vectors that
# produce non-positive-definite model-implied covariance matrices are rejected
# and redrawn.  This preserves the exact prior distribution rather than silently
# projecting non-PD matrices to PD space via make_pd(). The draws themselves
# also need a positive definite Phi and a positive semi-definite Theta.

sampling_prior_generative <- function(
  int,
  type,
  nsamp,
  meanstructure = FALSE,
  silent = FALSE
) {
  pt <- int$partable
  xnames <- pt$names[pt$free > 0 & !duplicated(pt$free)]
  lavmodel <- int$lavmodel
  lavdata <- int$lavdata
  nG <- lavmodel@ngroups
  two_level <- is_multilevel(lavdata)

  # For 'implied' alone, no Cholesky decomposition is needed — just sample
  # parameters and compute the moments directly (no rejection required).
  if (type == "implied") {
    samp <- sample_params_prior(int, nsamp)
    colnames(samp$x_samp) <- xnames
    return(lapply(seq_len(nsamp), function(i) {
      if (two_level) {
        compute_implied_moments_ml(
          samp$x_samp[i, ],
          lavmodel,
          lavdata,
          rs_info_of(int)
        )
      } else {
        compute_implied_moments(samp$x_samp[i, ], lavmodel, meanstructure)
      }
    }))
  }

  need_obs <- type %in% c("observed", "all")
  need_implied <- type == "all"

  # Pre-compute dimensions from a single draw
  samp0 <- sample_params_prior(int, 1L)
  if (two_level) {
    draw0 <- sample_generative_ml(
      samp0$x_samp[1, ],
      lavmodel,
      lavdata,
      rs_paths = rs_info_of(int)$path.tab,
      level_labels = partable_level_labels(pt)
    )
    eta_cn <- names(draw0$latent)
    y_cn <- names(draw0$observed)
  } else {
    GLIST0 <- get_SEM_param_matrix(samp0$x_samp[1, ], lavmodel)
    lv_names <- lapply(GLIST0, block_lv_names)
    ov_names <- lapply(GLIST0, block_ov_names)

    # Column names for output matrices
    if (nG == 1L) {
      eta_cn <- lv_names[[1L]]
      y_cn <- ov_names[[1L]]
    } else {
      eta_cn <- group_draw_names(lv_names)
      y_cn <- group_draw_names(ov_names)
    }
  }

  # Pre-allocate storage
  npar <- length(xnames)
  x_mat <- matrix(NA_real_, nsamp, npar)
  theta_mat <- matrix(NA_real_, nsamp, npar)
  eta_mat <- matrix(NA_real_, nsamp, length(eta_cn))
  y_mat <- if (need_obs) matrix(NA_real_, nsamp, length(y_cn)) else NULL
  colnames(x_mat) <- xnames
  colnames(theta_mat) <- xnames
  colnames(eta_mat) <- eta_cn
  if (need_obs) {
    colnames(y_mat) <- y_cn
  }
  implied_list <- if (need_implied) vector("list", nsamp) else NULL

  max_attempts <- nsamp * 20L # tolerate up to ~95% rejection rate
  collected <- 0L
  attempts <- 0L

  while (collected < nsamp && attempts < max_attempts) {
    # Draw a batch of parameters (draw what we still need)
    batch_n <- nsamp - collected
    samp_batch <- sample_params_prior(int, batch_n)

    for (i in seq_len(batch_n)) {
      attempts <- attempts + 1L
      if (attempts > max_attempts) {
        break # nocov
      }

      x1 <- samp_batch$x_samp[i, ]
      if (!implied_cov_is_pd(x1, int)) {
        next
      }

      # Try the generative draw (strict = TRUE: no make_pd fallback). The
      # two-level draw already returns both levels in one flat vector.
      if (two_level) {
        draw1 <- tryCatch(
          sample_generative_ml(
            x1,
            lavmodel,
            lavdata,
            need_obs = need_obs,
            strict = TRUE,
            rs_paths = rs_info_of(int)$path.tab,
            level_labels = partable_level_labels(pt)
          ),
          error = function(e) NULL
        )
        if (is.null(draw1)) {
          next # nocov
        }
        eta1 <- draw1$latent
        y1 <- draw1$observed
      } else {
        eta1 <- tryCatch(
          sample_latent_from_model(x1, lavmodel, strict = TRUE),
          error = function(e) NULL
        )
        if (is.null(eta1)) {
          next # nocov
        }

        # Try observed draw if needed
        if (need_obs) {
          y1 <- tryCatch(
            sample_observed_from_model(x1, eta1, lavmodel, strict = TRUE),
            error = function(e) NULL
          )
          if (is.null(y1)) next # nocov
        }
      }

      # Valid draw -- store it
      collected <- collected + 1L
      x_mat[collected, ] <- x1
      theta_mat[collected, ] <- samp_batch$theta_samp[i, ]

      if (two_level || nG == 1L) {
        eta_mat[collected, ] <- eta1
        if (need_obs) y_mat[collected, ] <- y1
      } else {
        # nocov start
        eta_mat[collected, ] <- unlist(eta1)
        if (need_obs) y_mat[collected, ] <- unlist(y1)
      } # nocov end

      if (need_implied) {
        implied_list[[collected]] <- if (two_level) {
          compute_implied_moments_ml(x1, lavmodel, lavdata, rs_info_of(int)) # nocov
        } else {
          compute_implied_moments(x1, lavmodel, meanstructure)
        }
      }

      if (collected >= nsamp) break
    }
  }

  rejected <- attempts - collected
  if (rejected > 0L && !isTRUE(silent)) {
    # nocov start
    rej_pct <- round(100 * rejected / attempts, 1)
    inform_msg(
      "Prior sampling: {rejected} of {attempts} draw{?s} ({rej_pct}%) rejected (a latent, residual or model-implied covariance not positive definite)."
    )
  } # nocov end

  if (collected < nsamp) {
    # nocov start
    if (collected == 0L) {
      cli_abort(c(
        "No valid prior draws in {attempts} attempts.",
        "x" = "Every draw gave a covariance matrix that is not positive
               definite.",
        "i" = "Set more informative priors with {.arg dp} (see
               {.fn priors_for}), or simplify the model."
      ))
    }
    cli_warn(c(
      "Prior sampling fell short of the requested number of draws.",
      "i" = "Only {collected} of {nsamp} draws obtained after {attempts}
             attempts.",
      "i" = "Consider more informative priors (see {.fn priors_for})."
    ))
    # Trim to valid rows
    x_mat <- x_mat[seq_len(collected), , drop = FALSE]
    theta_mat <- theta_mat[seq_len(collected), , drop = FALSE]
    eta_mat <- eta_mat[seq_len(collected), , drop = FALSE]
    if (need_obs) {
      y_mat <- y_mat[seq_len(collected), , drop = FALSE]
    }
    if (need_implied) implied_list <- implied_list[seq_len(collected)]
  } # nocov end

  if (type == "latent") {
    return(eta_mat)
  }
  if (type == "observed") {
    return(y_mat)
  }

  # type == "all"
  list(
    lavaan = x_mat,
    theta = theta_mat,
    latent = eta_mat,
    observed = y_mat,
    implied = implied_list
  )
}

# ---- Main workhorse ----------------------------------------------------------

sampling_impl <- function(
  int,
  type = c("lavaan", "theta", "latent", "observed", "implied", "all"),
  nsamp = 1000L,
  samp_copula = NULL,
  prior = FALSE,
  meanstructure = FALSE,
  silent = FALSE,
  ...
) {
  type <- match.arg(type)
  check_fit_layout(int, "sampling")
  if (!type %in% c("lavaan", "theta")) {
    check_lag_moments(
      int,
      paste0("`sampling(type = \"", type, "\")`"),
      'Use {.code type = "lavaan"} or {.code type = "theta"} for parameter draws.'
    )
  }
  warn_samp_copula(samp_copula)
  # These draws would be those of the latent responses, not of the items
  if (is_binary_fit(int) && type %in% c("observed", "all")) {
    abort_binary_method(
      paste0("`sampling(type = \"", type, "\")`"),
      "Use {.fn simulate} for data sets from the model."
    )
  }

  # For prior sampling with generative draws, use reject-and-redraw to preserve
  # the exact prior (no silent PD projection).
  if (isTRUE(prior) && type %in% c("latent", "observed", "implied", "all")) {
    return(sampling_prior_generative(
      int,
      type,
      nsamp,
      meanstructure,
      silent = silent
    ))
  }

  # Step 1: draw parameters
  if (isTRUE(prior)) {
    samp <- sample_params_prior(int, nsamp)
  } else {
    samp <- sample_params_posterior(int, nsamp)
  }

  pt <- int$partable
  xnames <- pt$names[pt$free > 0 & !duplicated(pt$free)]
  lavmodel <- int$lavmodel

  colnames(samp$x_samp) <- xnames
  pt_theta <- binary_std(int)$partable
  colnames(samp$theta_samp) <- pt_theta$names[
    pt_theta$free > 0 & !duplicated(pt_theta$free)
  ]

  # Early return for parameter-only types
  if (type == "lavaan") {
    return(samp$x_samp)
  }
  if (type == "theta") {
    return(samp$theta_samp)
  }

  # A two-level fit generates a within-level and a between-level quantity for
  # each of the types below, so it takes the two-level generative path.
  if (is_multilevel(int$lavdata)) {
    return(sampling_generative_ml(int, samp, type, nsamp))
  }

  # Compute model-implied moments if requested
  if (type == "implied" || type == "all") {
    implied_list <- lapply(seq_len(nsamp), function(i) {
      compute_implied_moments(samp$x_samp[i, ], lavmodel, meanstructure)
    })
    if (type == "implied") return(implied_list)
  }

  # Pre-compute dimensions from the first draw
  nG <- lavmodel@ngroups
  GLIST0 <- get_SEM_param_matrix(samp$x_samp[1, ], lavmodel)
  lv_names <- lapply(GLIST0, block_lv_names)
  ov_names <- lapply(GLIST0, block_ov_names)
  nlv <- lengths(lv_names)
  nobs <- lengths(ov_names)

  # Step 2: draw latent variables from model-implied distribution
  if (nG == 1L) {
    # matrix(..., byrow = TRUE) rather than t(vapply()): with a single latent
    # variable vapply() returns a length-nsamp vector and t() would produce a
    # 1 x nsamp row matrix, corrupting the sample/variable orientation.
    eta_mat <- matrix(
      vapply(
        seq_len(nsamp),
        function(i) {
          sample_latent_from_model(samp$x_samp[i, ], lavmodel)
        },
        numeric(nlv)
      ),
      nrow = nsamp,
      ncol = nlv,
      byrow = TRUE
    )
    colnames(eta_mat) <- lv_names[[1L]]
  } else {
    # nocov start
    eta_list <- lapply(seq_len(nsamp), function(i) {
      sample_latent_from_model(samp$x_samp[i, ], lavmodel)
    })
    eta_mat <- do.call(
      rbind,
      lapply(eta_list, function(el) {
        unlist(el)
      })
    )
    colnames(eta_mat) <- group_draw_names(lv_names)
  } # nocov end

  if (type == "latent") {
    return(eta_mat)
  }

  # Step 3: draw observed variables from model given eta
  if (nG == 1L) {
    # matrix(..., byrow = TRUE) rather than t(vapply()): guards the single
    # observed variable case the same way as the latent draws above.
    y_mat <- matrix(
      vapply(
        seq_len(nsamp),
        function(i) {
          sample_observed_from_model(samp$x_samp[i, ], eta_mat[i, ], lavmodel)
        },
        numeric(nobs)
      ),
      nrow = nsamp,
      ncol = nobs,
      byrow = TRUE
    )
    colnames(y_mat) <- ov_names[[1L]]
  } else {
    # nocov start
    y_mat <- t(vapply(
      seq_len(nsamp),
      function(i) {
        g <- factor(rep(seq_len(nG), nlv), levels = seq_len(nG))
        eta_per_group <- split(eta_mat[i, ], g)
        eta_per_group <- lapply(eta_per_group, unname)
        unlist(sample_observed_from_model(
          samp$x_samp[i, ],
          eta_per_group,
          lavmodel
        ))
      },
      numeric(sum(nobs))
    ))
    colnames(y_mat) <- group_draw_names(ov_names)
  } # nocov end

  # Without a mean structure, sample_observed_from_model() centres the
  # draws at zero (nu does not exist); add the saturated (sample) means of
  # the fitted data so replicates live on the data scale
  if (!isTRUE(lavmodel@meanstructure) && !isTRUE(prior) && nG == 1L) {
    y_mat <- sweep(y_mat, 2L, colMeans(int$lavdata@X[[1L]], na.rm = TRUE), "+")
    # under the marginalised likelihood the saturated means have posterior
    # N(ybar, Sigma/n); propagate that uncertainty into each replicate, as
    # estimated-nu draws do automatically when a mean structure exists
    if (marginalised_means_active(lavmodel)) {
      n_fit <- nrow(int$lavdata@X[[1L]])
      x_idx <- int$lavsamplestats@x.idx[[1L]]
      for (i in seq_len(nrow(y_mat))) {
        Sg <- compute_implied_moments(samp$x_samp[i, ], lavmodel)$cov
        shift <- draw_marginalised_mean_shift(Sg, x_idx, n_fit)
        if (!is.null(shift)) {
          y_mat[i, ] <- y_mat[i, ] + shift
        }
      }
    }
  }

  if (type == "observed") {
    return(y_mat)
  }

  # type == "all"
  list(
    lavaan = samp$x_samp,
    theta = samp$theta_samp,
    latent = eta_mat,
    observed = y_mat,
    implied = implied_list
  )
}

# The random-slope description of a fit, or NULL without random slopes
rs_info_of <- function(int) {
  if (has_random_slopes(int$lavmodel)) int$lavcache[[1L]]$rs$info
}
