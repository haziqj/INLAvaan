# Each prior must read "<family>(<number>,<number>)" with an optional scale
# qualifier. Anything else would be parsed into NA hyperparameters and fail
# later with an error that does not name the prior.
check_prior_strings <- function(priors, parnames) {
  num <- "[-+]?([0-9]+\\.?[0-9]*|\\.[0-9]+)([eE][-+]?[0-9]+)?"
  pattern <- paste0(
    "^\\s*(normal|gamma|beta)\\s*\\(\\s*",
    num,
    "\\s*,\\s*",
    num,
    "\\s*\\)\\s*(\\[(sd|var|prec)\\])?\\s*$"
  )
  bad <- !grepl(pattern, priors)
  if (!any(bad)) {
    return(invisible(NULL))
  }
  # One bullet for each prior that cannot be read, with the parameters that
  # have it, so that one typo in priors_for() gives one line, not one per
  # parameter.
  wrong <- unique(priors[bad])
  shown <- vapply(
    wrong,
    function(w) {
      who <- parnames[bad & priors == w]
      more <- length(who) - 3L
      who <- paste(utils::head(who, 3L), collapse = ", ")
      if (more > 0L) {
        who <- paste0(who, " and ", more, " more")
      }
      paste0(trimws(w), " (for ", who, ")")
    },
    ""
  )
  # Double the braces, which cli would otherwise interpolate
  shown <- gsub("([{}])", "\\1\\1", shown)
  cli_abort(
    c(
      "{cli::qty(length(wrong))}Cannot read {?this prior/these priors}.",
      stats::setNames(shown, rep("x", length(shown))),
      "i" = "A prior is {.code normal(mean, sd)}, {.code gamma(shape, rate)}
             or {.code beta(a, b)}. A prior on a variance may end in
             {.code [sd]}, {.code [var]} or {.code [prec]}, the scale it is
             set on. See {.fn priors_for}."
    ),
    call = NULL,
    class = "inlavaan_prior_parse"
  )
}

# A scale qualifier states the scale of a prior on a variance, so it has no
# meaning on any other parameter, and a beta prior lives on (-1, 1), so it has
# no meaning on a variance. Both stop here, when the prior cache is built, and
# so before any optimisation.
check_prior_scales <- function(priors, parnames, is_var) {
  beta_on_var <- is_var & grepl("^\\s*beta", priors)
  qualifier_elsewhere <- !is_var & grepl("\\[(sd|var|prec)\\]", priors)
  bad <- beta_on_var | qualifier_elsewhere
  if (!any(bad)) {
    return(invisible(NULL))
  }
  shown <- paste0(parnames[bad], ": ", priors[bad])
  # Double the braces, which cli would otherwise interpolate
  shown <- gsub("([{}])", "\\1\\1", shown)
  hint_beta <- if (any(beta_on_var)) {
    "A {.code beta} prior is for a correlation. A variance takes
     {.code normal(m,s)} or {.code gamma(a,b)}, optionally followed by
     {.code [sd]}, {.code [var]} or {.code [prec]}."
  }
  hint_qualifier <- if (any(qualifier_elsewhere)) {
    "{.code [sd]}, {.code [var]} and {.code [prec]} state the scale of a
     prior on a variance. A prior on any other parameter takes no qualifier."
  }
  cli_abort(
    c(
      "{cli::qty(sum(bad))}Cannot use the prior{?s} of
       {.val {parnames[bad]}}.",
      stats::setNames(shown, rep("x", length(shown))),
      "i" = hint_beta,
      "i" = hint_qualifier
    ),
    class = "inlavaan_prior_scale"
  )
}

# Flags for messages shown once per session
inlavaan_once <- new.env(parent = emptyenv())

# A gamma prior with no qualifier on a variance is a prior on the variance in
# INLAvaan, but blavaan reads the same string as a prior on the precision. Say
# so once per session, so that a user who copies blavaan syntax notices.
inform_gamma_variance_scale <- function(pt) {
  if (isTRUE(inlavaan_once$gamma_variance_scale)) {
    return(invisible(FALSE))
  }
  prior <- trimws(pt$prior)
  hit <- pt$free > 0 &
    grepl("theta_var|psi_var", pt$mat) &
    grepl("^gamma", prior) &
    !grepl("\\[(sd|var|prec)\\]", prior)
  hit[is.na(hit)] <- FALSE
  if (!any(hit)) {
    return(invisible(FALSE))
  }
  inlavaan_once$gamma_variance_scale <- TRUE
  inform_msg(
    c(
      "i" = "{cli::qty(sum(hit))}A {.code gamma} prior with no qualifier on
             {?a variance/variances} ({.val {unique(pt$names[hit])}}) is a
             prior on the variance in INLAvaan. blavaan reads the same prior
             as a prior on the precision.",
      " " = "Add {.code [var]}, {.code [sd]} or {.code [prec]} to state the
             scale. This message is shown once per session."
    ),
    class = "inlavaan_gamma_variance_scale"
  )
  invisible(TRUE)
}

# Family, hyperparameters and scale of prior strings that passed
# check_prior_strings(). `power` is the constant c of the scale u = v^c of a
# prior on a variance v: 1 for the variance (no qualifier or [var]), 1/2 for the
# standard deviation ([sd]) and -1 for the precision ([prec]).
parse_prior_strings <- function(priors) {
  qualifier <- rep("var", length(priors))
  qualifier[grepl("\\[sd\\]", priors)] <- "sd"
  qualifier[grepl("\\[prec\\]", priors)] <- "prec"
  clean <- gsub("\\[(sd|var|prec)\\]|\\s", "", priors)
  args <- strsplit(sub("^[a-z]+\\((.*)\\)$", "\\1", clean), ",")
  list(
    family = sub("\\(.*$", "", clean),
    p1 = as.numeric(vapply(args, `[`, character(1), 1L)),
    p2 = as.numeric(vapply(args, `[`, character(1), 2L)),
    power = unname(c(var = 1, sd = 0.5, prec = -1)[qualifier])
  )
}

# The priors of the unique free parameters as vectors of codes and numbers, for
# prior_logdens_vectorized() and prior_grad_vectorized(). The followers of the
# wiggle sets (see R/wiggle.R) are left out here: their prior is a normal
# centred on another free parameter, and it goes in the block `tether`.
prepare_priors_for_optim <- function(pt) {
  tethered <- wiggle_follower_rows(pt)
  idx <- which(
    !is.na(pt$prior) &
      pt$prior != "" &
      pt$free > 0 &
      !duplicated(pt$free) &
      !(seq_along(pt$free) %in% tethered)
  )

  # The transform of each parameter, as partable_transform_funcs() sets it: 0
  # for the identity, 1 for exp (variances), 2 for tanh (correlations and
  # covariances) and 3 for the sine (standardised loadings of binary items).
  trans_type <- integer(length(idx))
  mat_vals <- pt$mat[idx]
  trans_type[grepl("theta_var|psi_var", mat_vals)] <- 1L
  trans_type[grepl("theta_cor|theta_cov|psi_cor|psi_cov", mat_vals)] <- 2L
  trans_type[mat_vals %in% "lambda_std"] <- 3L
  # The correlations of the xcpc map are given to the prior on their own scale
  # (see cor_prior_pars())
  xcpc_rows <- attr(pt, "cor_map")$rows
  trans_type[idx %in% xcpc_rows] <- 0L

  raw_priors <- pt$prior[idx]
  check_prior_strings(raw_priors, pt$names[idx])
  check_prior_scales(raw_priors, pt$names[idx], is_var = trans_type == 1L)
  prior <- parse_prior_strings(raw_priors)

  # `prior_type` is 1 for normal, 2 for gamma and 3 for beta. `p1` and `p2` are
  # the mean and standard deviation, the shape and rate, or the two shapes.
  # `power` is read on variances only, and check_prior_scales() left it at 1 on
  # every other parameter.
  cache <- list(
    parname = pt$names[idx],
    idx_in_pt = idx,
    free_id = pt$free[idx],
    trans_type = trans_type,
    prior_type = match(prior$family, c("normal", "gamma", "beta")),
    p1 = prior$p1,
    p2 = prior$p2,
    power = prior$power,
    prior_names = raw_priors
  )
  cache$index <- prior_cache_index(cache)
  # Each follower of a wiggle set has a normal prior centred on its anchor, with
  # the standard deviation of its set. `follow` and `anchor` are free indices.
  if (length(tethered) > 0L) {
    cache$tether <- list(
      follow = pt$free[tethered],
      anchor = pt$free[pt$wiggle_anchor[tethered]],
      sd = pt$wiggle_sd[tethered],
      names = pt$names[tethered]
    )
  }
  cache
}

# Which priors have each transform and each family, as index vectors, with the
# constants of the priors on variances. They depend on the codes and the
# hyperparameters of the cache only, so they are found once per model, and
# prior_logdens_vectorized() and prior_grad_vectorized() do vector work only. A
# cache without `index` gets one on each call, and a cache without `power` has
# every prior on a variance on the variance itself.
prior_cache_index <- function(cache) {
  is_var <- cache$trans_type == 1L
  var <- which(is_var)
  var_power <- (cache$power %||% rep(1, length(is_var)))[var]
  norm_var <- which(is_var & cache$prior_type == 1L)
  norm_sin <- which(cache$trans_type == 3L & cache$prior_type == 1L)
  gam_var <- which(is_var & cache$prior_type == 2L)
  list(
    var = var,
    var_power = var_power,
    var_log_power = log(abs(var_power)),
    tanh = which(cache$trans_type == 2L),
    sin = which(cache$trans_type == 3L),
    norm_sin = norm_sin,
    # The mass on (-1, 1) is the same for the means m and -m, and the
    # difference keeps its digits for a positive mean
    norm_sin_log_mass = log(
      pnorm(1, abs(cache$p1[norm_sin]), cache$p2[norm_sin]) -
        pnorm(-1, abs(cache$p1[norm_sin]), cache$p2[norm_sin])
    ),
    norm = which(cache$prior_type == 1L),
    norm_var = norm_var,
    norm_var_log_mass = pnorm(
      cache$p1[norm_var] / cache$p2[norm_var],
      log.p = TRUE
    ),
    gam = which(cache$prior_type == 2L),
    gam_var = gam_var,
    gam_var_power = var_power[match(gam_var, var)],
    beta = which(cache$prior_type == 3L)
  )
}

# Log prior density on theta. The scale and the family are separate steps. The
# scale gives the value u that the prior string describes and the log Jacobian
# of theta -> u. The family gives the log density of u.
#
# A variance v is held as theta = log(v), and its prior is on u = v^c =
# exp(c * theta), with c = 1 (variance), 1/2 (standard deviation) or -1
# (precision), so that log pi(theta) = log f(u) + c * theta + log|c|. A normal
# prior on a variance is truncated to u > 0, which makes it a proper density:
# log f(u) = dnorm(u, m, s, log = TRUE) - log pnorm(m / s). Every other
# parameter has u = theta, or u = (1 - eps) * tanh(theta) for a correlation, and
# no scale.
prior_logdens_vectorized <- function(theta, cache, debug = FALSE) {
  index <- cache$index %||% prior_cache_index(cache)
  th <- theta[cache$free_id]
  n <- length(th)

  ## ----- Scale: the value u and the log Jacobian of theta -> u ---------------
  u <- th
  ljcb <- numeric(n)

  idx_var <- index$var
  if (length(idx_var) > 0) {
    log_u <- index$var_power * th[idx_var]
    u[idx_var] <- exp(log_u)
    ljcb[idx_var] <- log_u + index$var_log_power
  }

  idx_tanh <- index$tanh
  if (length(idx_tanh) > 0) {
    eps <- 1e-6
    safe_scale <- (1 - eps)
    t_val <- tanh(th[idx_tanh])
    u[idx_tanh] <- safe_scale * t_val
    ljcb[idx_tanh] <- log(abs(safe_scale * (1 - t_val^2)))
  }

  # A standardised loading is the sine of its angle. Beyond pi / 2 the density
  # is zero.
  idx_sin <- index$sin
  if (length(idx_sin) > 0) {
    angle <- th[idx_sin]
    if (any(abs(angle) >= pi / 2)) {
      return(-1e40)
    }
    u[idx_sin] <- sin(angle)
    ljcb[idx_sin] <- log(cos(angle))
  }

  ## ----- Family: the log density of u ----------------------------------------
  lp <- numeric(n)

  idx_norm <- index$norm
  if (length(idx_norm) > 0) {
    lp[idx_norm] <- dnorm(
      u[idx_norm],
      mean = cache$p1[idx_norm],
      sd = cache$p2[idx_norm],
      log = TRUE
    )
    # The mass of the normal on u > 0, for the priors on variances
    idx_norm_var <- index$norm_var
    lp[idx_norm_var] <- lp[idx_norm_var] - index$norm_var_log_mass
    # The mass of the normal on (-1, 1), for the standardised loadings
    idx_norm_sin <- index$norm_sin
    lp[idx_norm_sin] <- lp[idx_norm_sin] - index$norm_sin_log_mass
  }

  idx_gam <- index$gam
  if (length(idx_gam) > 0) {
    lp[idx_gam] <- dgamma(
      u[idx_gam],
      shape = cache$p1[idx_gam],
      rate = cache$p2[idx_gam],
      log = TRUE
    )
  }

  # The beta density is boxed on (-1, 1). With y = (u + 1) / 2 in (0, 1), the
  # density of u is dbeta(y) / 2.
  idx_beta <- index$beta
  if (length(idx_beta) > 0) {
    lp[idx_beta] <- dbeta(
      (u[idx_beta] + 1) / 2,
      shape1 = cache$p1[idx_beta],
      shape2 = cache$p2[idx_beta],
      log = TRUE
    ) -
      0.69314718
  }

  # The normal priors of the followers of the wiggle sets, centred on their
  # anchors. They are on the identity scale, so they have no Jacobian.
  tt <- cache$tether
  lp_tether <- if (is.null(tt)) {
    numeric(0)
  } else {
    dnorm(theta[tt$follow], mean = theta[tt$anchor], sd = tt$sd, log = TRUE)
  }

  if (debug) {
    names(lp) <- cache$prior_names
    out <- list(theta = theta, lp = lp, ljcb = ljcb)
    if (!is.null(tt)) {
      out$tether <- stats::setNames(lp_tether, tt$names)
    }
    return(out)
  }

  # The optimisers need a finite value where the density fails
  total_log_dens <- sum(lp + ljcb)
  if (length(lp_tether) > 0L) {
    total_log_dens <- total_log_dens + sum(lp_tether)
  }
  if (!is.finite(total_log_dens)) {
    return(-1e40)
  }
  total_log_dens
}

# Gradient of the log prior density with respect to theta, one element per free
# parameter. By the chain rule it is (d/du log f)(u) * du/dtheta plus the
# derivative of the log Jacobian. For a variance du/dtheta = c * u and the log
# Jacobian c * theta + log|c| has derivative c, so the gradient is
# c * u * (d/du log f)(u) + c. The truncation constant of a normal prior on a
# variance does not depend on theta.
prior_grad_vectorized <- function(theta, cache) {
  index <- cache$index %||% prior_cache_index(cache)
  th <- theta[cache$free_id]
  n <- length(th)

  ## ----- Scale: u, du/dtheta and the derivative of the log Jacobian ----------
  u <- th
  du_dth <- rep(1, n)
  dljcb_dth <- numeric(n)

  idx_var <- index$var
  if (length(idx_var) > 0) {
    power <- index$var_power
    u_var <- exp(power * th[idx_var])
    u[idx_var] <- u_var
    du_dth[idx_var] <- power * u_var
    dljcb_dth[idx_var] <- power
  }

  # The second derivative of (1 - eps) * tanh(theta) over the first
  idx_tanh <- index$tanh
  if (length(idx_tanh) > 0) {
    eps <- 1e-6
    safe_scale <- (1 - eps)
    t_val <- tanh(th[idx_tanh])
    dt_dth <- 1 - t_val^2
    u[idx_tanh] <- safe_scale * t_val
    du_dth[idx_tanh] <- safe_scale * dt_dth
    dljcb_dth[idx_tanh] <- safe_scale *
      (-2 * t_val * dt_dth) /
      du_dth[idx_tanh]
  }

  idx_sin <- index$sin
  if (length(idx_sin) > 0) {
    u[idx_sin] <- sin(th[idx_sin])
    du_dth[idx_sin] <- cos(th[idx_sin])
    dljcb_dth[idx_sin] <- -tan(th[idx_sin])
  }

  ## ----- Family: d/du of the log density of u --------------------------------
  dlp_du <- numeric(n)

  idx_norm <- index$norm
  if (length(idx_norm) > 0) {
    dlp_du[idx_norm] <- -(u[idx_norm] - cache$p1[idx_norm]) /
      (cache$p2[idx_norm]^2)
  }

  idx_gam <- index$gam
  if (length(idx_gam) > 0) {
    dlp_du[idx_gam] <- (cache$p1[idx_gam] - 1) / u[idx_gam] - cache$p2[idx_gam]
  }

  # With y = (u + 1) / 2, the derivative d/du log dbeta(y, a, b) is half of
  # (a - 1) / y - (b - 1) / (1 - y), that is (a - 1) / (u + 1) minus
  # (b - 1) / (1 - u).
  idx_beta <- index$beta
  if (length(idx_beta) > 0) {
    u_beta <- u[idx_beta]
    a1 <- cache$p1[idx_beta] - 1
    b1 <- cache$p2[idx_beta] - 1
    dlp_beta <- a1 / (u_beta + 1) - b1 / (1 - u_beta)
    # A correlation of the xcpc map can round to -1 or 1, where the term of a
    # shape of 1 is 0 / 0. That term is zero everywhere.
    if (anyNA(dlp_beta)) {
      dlp_beta <- ifelse(a1 == 0, 0, a1 / (u_beta + 1)) -
        ifelse(b1 == 0, 0, b1 / (1 - u_beta))
    }
    dlp_du[idx_beta] <- dlp_beta
  }

  grad <- dlp_du * du_dth + dljcb_dth

  # A gamma prior on a variance has the gradient c * (a - b * u). It is written
  # out, because the product above is 0 * Inf where u underflows to zero.
  idx_gam_var <- index$gam_var
  if (length(idx_gam_var) > 0) {
    grad[idx_gam_var] <- index$gam_var_power *
      (cache$p1[idx_gam_var] - cache$p2[idx_gam_var] * u[idx_gam_var])
  }
  # Each prior goes to the free parameter it is on, so a free parameter whose
  # prior is not in the cache gets no element from it.
  out <- numeric(length(theta))
  out[cache$free_id] <- grad
  # The tether of a follower f on its anchor a adds -(theta_f - theta_a) / sd^2
  # to f and the opposite to a.
  tt <- cache$tether
  if (!is.null(tt)) {
    d <- (theta[tt$follow] - theta[tt$anchor]) / tt$sd^2
    out[tt$follow] <- out[tt$follow] - d
    # Several followers can share one anchor, so the loop adds one at a time
    for (k in seq_along(d)) {
      out[tt$anchor[k]] <- out[tt$anchor[k]] + d[k]
    }
  }
  out
}
