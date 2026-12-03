# Finite-difference Jacobian of a gradient function. Central differences do 2m
# evaluations (vs numDeriv::jacobian's ~4m with Richardson extrapolation), with
# O(h^2) error. Forward differences reuse gr_fn(x) and do m + 1, with O(h)
# error, so they take a smaller default step, scaled by max(1, |x_j|) so that a
# large coordinate is not lost to rounding. At h = 1e-7 the forward error in
# the posterior SDs stayed below 2e-7 on small, curved and FIML test models,
# and smaller steps gained nothing.
fast_jacobian <- function(
  gr_fn,
  x,
  h = NULL,
  cols = seq_along(x),
  method = c("central", "forward")
) {
  method <- match.arg(method)
  if (is.null(h)) {
    h <- if (method == "central") 1e-5 else 1e-7
  }
  m <- length(x)
  H <- matrix(0, m, m)
  g0 <- if (method == "forward") gr_fn(x)
  for (j in cols) {
    xp <- x
    if (method == "forward") {
      hj <- h * max(1, abs(x[j]))
      xp[j] <- x[j] + hj
      H[, j] <- (gr_fn(xp) - g0) / (xp[j] - x[j])
    } else {
      xp[j] <- x[j] + h
      xm <- x
      xm[j] <- x[j] - h
      H[, j] <- (gr_fn(xp) - gr_fn(xm)) / (2 * h)
    }
  }
  H
}

# Saturated-means fast path: detect a saturated mean structure, with all
# intercepts free and unconstrained with normal priors, no fixed intercept, no
# free latent means and no fixed.x covariates. With a Gaussian likelihood the
# log-posterior is then exactly quadratic along each intercept axis with the
# other parameters fixed. So the intercept block of the Hessian is analytic
# (n Sigma^{-1}[free, free] + prior precision), and the intercepts are not
# scanned: the engine gives each the Gaussian marginal at its VB mean, with the
# Laplace SD (the `gaussian_marginals` of vanilla_core()).
#
# The intercepts are not independent of the other parameters. The block
# between the intercepts and the covariance parameters is n dSigma^{-1}/dtheta
# (ybar - mu_hat), which vanishes only where the fitted means equal the sample
# means. The prior of the intercepts pulls them apart, so this block is not
# zero at the mode: engine_hess_mode() takes it from the differenced columns,
# and the VB correction shifts the intercepts as it shifts every parameter.
# The marginal of an intercept is then a mixture of Gaussians over the other
# parameters, because its conditional variance moves with them, and so does
# its conditional mean under a prior that is not flat. The Gaussian is close
# to that mixture while the prior does not pull the intercepts far from the
# sample means, and its centre is only as accurate as the VB correction.
#
# Returns NULL when the fast path does not apply, else the packed indices,
# prior precisions, and Sigma row positions of the free intercepts.
saturated_mean_idx <- function(
  pt,
  lavmodel,
  lavsamplestats,
  lavdata,
  ceq.simple
) {
  if (!isTRUE(lavmodel@meanstructure)) {
    return(NULL)
  }
  # The intercepts of a centred fit are not the coordinates of the analytic
  # block (see R/centring.R).
  if (!is.null(attr(pt, "centring"))) {
    return(NULL)
  }
  if (lavmodel@ngroups > 1L || lavdata@nlevels > 1L) {
    return(NULL)
  }
  # Under FIML the intercept block of the Hessian is a sum over the patterns
  # of missing data, each with the inverse of the covariance matrix of its
  # observed variables. It is not n Sigma^{-1}, so the analytic block of
  # engine_hess_mode() does not hold.
  if (isTRUE(lavsamplestats@missing.flag)) {
    return(NULL)
  }
  if (isTRUE(ceq.simple)) {
    return(NULL)
  }
  # unreachable while no code sets the gcp_blocks attribute
  # nocov start
  if (!is.null(attr(pt, "gcp_blocks"))) {
    return(NULL)
  }
  # nocov end
  # A composite's mean is derived as w'nu at every parameter update, so the
  # outcome means depend on the weights and on the indicator intercepts. The
  # implied mean is then not nu, and the intercept block of the Hessian is not
  # n Sigma^{-1} plus the prior precision.
  if (any(pt$op == "<~")) {
    return(NULL)
  }
  if (any(pt$mat == "alpha" & pt$free > 0)) {
    return(NULL)
  }
  # mu must equal nu exactly. A nonzero alpha (frozen exogenous dummies under
  # fixed.x, or latent means fixed at nonzero values) makes the implied mean
  # depend on the free loadings and regressions. The intercept block of the
  # Hessian is still analytic, but the conditional mean of each intercept then
  # moves with those parameters whatever the prior, so its marginal is a
  # mixture of Gaussians that need not be near Gaussian, and it needs a scan.
  a_vals <- unlist(lavmodel@GLIST[names(lavmodel@GLIST) == "alpha"])
  if (length(a_vals) && any(abs(a_vals) > 1e-12)) {
    return(NULL)
  }
  if (length(unlist(lavsamplestats@x.idx)) > 0L) {
    return(NULL)
  }
  nu_rows <- which(pt$mat == "nu")
  # nocov start
  if (!length(nu_rows)) {
    return(NULL)
  }
  # nocov end
  # A wiggle set ties the priors of its intercepts together, so their prior
  # precision is not diagonal, and the prior string of a follower is not a
  # normal(m,s) with numbers (see R/wiggle.R).
  if (any(nu_rows %in% wiggle_set_rows(pt))) {
    return(NULL)
  }
  free_nu <- nu_rows[pt$free[nu_rows] > 0]
  if (!length(free_nu)) {
    return(NULL)
  }
  fixed_nu <- setdiff(nu_rows, free_nu)
  ovn <- lavdata@ov.names[[1L]]
  xn <- ovn[unlist(lavsamplestats@x.idx[[1L]])]
  if (length(fixed_nu) && !all(pt$lhs[fixed_nu] %in% xn)) {
    return(NULL)
  }
  # nocov start
  if (!setequal(pt$lhs[free_nu], setdiff(ovn, xn))) {
    return(NULL)
  }
  # nocov end
  if (!all(grepl("^normal\\(", pt$prior[free_nu]))) {
    return(NULL)
  }
  idx <- pt$free[free_nu]
  # nocov start
  if (any(duplicated(idx)) || any(idx %in% pt$free[-nu_rows])) {
    return(NULL)
  }
  # nocov end
  sds <- vapply(
    pt$prior[free_nu],
    function(s) {
      as.numeric(strsplit(gsub("normal\\(|\\)", "", s), ",")[[1]][2])
    },
    numeric(1)
  )
  ord <- order(idx)
  list(
    idx = idx[ord],
    prec = (1 / sds^2)[ord],
    sigma_pos = match(pt$lhs[free_nu], ovn)[ord]
  )
}
