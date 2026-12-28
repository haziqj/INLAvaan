inlav_model_loglik <- function(
  x,
  lavmodel,
  lavsamplestats,
  lavdata,
  lavoptions,
  lavcache = NULL,
  marginalise_means = TRUE,
  fiml = NULL,
  multilevel = NULL,
  binary = NULL
) {
  # Binary items (see R/binary-kernels.R)
  if (!is.null(binary)) {
    return(binary_loglik(x, binary))
  }
  ar <- attr(lavcache, "latent_centring")
  if (!is.null(ar$gh)) {
    return(latent_ar_loglik(x, ar))
  }
  lavmodel_x <- lavaan::lav_model_set_parameters(lavmodel, x)
  lavimplied <- lavaan::lav_model_implied(lavmodel_x)
  out <- implied_loglik(
    lavmodel_x,
    lavimplied,
    lavmodel,
    lavsamplestats,
    lavdata,
    lavoptions,
    lavcache,
    fiml = fiml,
    multilevel = multilevel
  )
  if (
    out != -1e40 &&
      lavmodel@estimator == "ML" &&
      isTRUE(marginalise_means) &&
      marginalised_means_active(lavmodel)
  ) {
    out <- out + marginalised_means_loglik_corr(lavimplied, lavsamplestats)
  }
  out
}

# The log-likelihood of inlav_model_loglik() at moments already computed:
# lavmodel_x is lavmodel at the parameters and lavimplied its implied moments.
# The term of the marginalised saturated means is left out, so that a caller
# that needs the log-likelihood with and without it computes the moments once
# (see score_draws()). Returns -1e40 when the log-likelihood fails.
implied_loglik <- function(
  lavmodel_x,
  lavimplied,
  lavmodel,
  lavsamplestats,
  lavdata,
  lavoptions,
  lavcache = NULL,
  fiml = NULL,
  multilevel = NULL
) {
  ar <- attr(lavcache, "latent_centring")
  if (!is.null(ar$gh)) {
    return(latent_ar_loglik(lavaan::lav_model_get_parameters(lavmodel_x), ar))
  }
  if (!is.null(ar$shared)) {
    lavimplied <- latent_panel_moments(lavmodel_x, lavimplied, ar$shared)
    if (is.null(lavimplied)) {
      return(-1e40)
    }
  }
  Sigma <- implied_block_moments(lavimplied, 1L, lavmodel, lavsamplestats)$cov

  out <- -1e40
  if (!is_bad_cov(Sigma)) {
    if (lavmodel@estimator == "ML") {
      # Multivariate normal log-likelihood. A random-slope model is scored
      # from the GLIST of `lavmodel` and from the per-cluster statistics in
      # `lavcache`, not from `lavimplied`, so both have to be the updated
      # ones -- otherwise the log-likelihood is constant in `x`. Passing
      # `lavmodel_x` is inert for every other model, which reads
      # `lavimplied`, itself already built from `lavmodel_x`.
      if (is.null(fiml)) {
        fiml <- fiml_setup(lavmodel, lavsamplestats, lavdata)
      }
      if (is.null(multilevel)) {
        multilevel <- multilevel_setup(
          lavmodel,
          lavsamplestats,
          lavdata,
          lavcache
        )
      }
      out <- NULL
      if (fiml$loglik) {
        out <- fiml_loglik_samp(lavsamplestats, lavimplied, fiml$plan)
      } else if (!is.null(multilevel$rs$quad)) {
        out <- rs_quad_loglik(multilevel$rs, lavmodel_x)
      } else if (!is.null(multilevel$rs)) {
        out <- rs_kernel_loglik(
          multilevel$rs,
          rs_implied(lavmodel_x, multilevel$rs$info)
        )
      } else if (multilevel$twolevel) {
        out <- twolevel_kernel_loglik(lavsamplestats, lavdata, lavimplied)
      } else if (!is.null(multilevel$twolevel_fiml)) {
        out <- twolevel_fiml_loglik_all(
          multilevel$twolevel_fiml,
          lavsamplestats,
          lavimplied
        )
      }
      if (!is.null(out) && !is.null(multilevel$rs_x)) {
        out <- out + rs_x_term(multilevel$rs_x, lavimplied)
      }
      if (is.null(out)) {
        out <- lavaan___lav_model_loglik(
          lavdata = lavdata,
          lavsamplestats = lavsamplestats,
          lavimplied = lavimplied,
          lavmodel = lavmodel_x,
          lavoptions = lavoptions,
          lavcache = lavcache
        )$loglik
      }
      # is_bad_cov() above only inspects the fixed-slope implied covariance,
      # so a random-slope kernel can still return a non-finite value.
      if (!is.finite(out)) {
        out <- -1e40
      }
    }
  }

  out
}

inlav_model_grad <- function(
  x,
  lavmodel,
  lavsamplestats,
  lavdata,
  lavcache,
  fiml = NULL,
  multilevel = NULL,
  binary = NULL
) {
  if (!is.null(binary)) {
    return(binary_grad(x, binary))
  }
  ar <- attr(lavcache, "latent_centring")
  if (!is.null(ar$gh)) {
    return(colSums(latent_ar_terms(x, ar, score = TRUE)))
  }
  lavmodel_x <- lavaan::lav_model_set_parameters(lavmodel, x)
  if (is.null(fiml)) {
    fiml <- fiml_setup(lavmodel, lavsamplestats, lavdata)
  }
  if (is.null(multilevel)) {
    multilevel <- multilevel_setup(lavmodel, lavsamplestats, lavdata, lavcache)
  }

  # Without a mean structure, the gradient of the marginalised log-likelihood
  # is lavaan's ML gradient at rescaled sample statistics (see
  # marginalised_samplestats()), so it costs no more than the profiled one.
  if (lavmodel@estimator == "ML" && marginalised_means_active(lavmodel)) {
    lavsamplestats <- marginalised_samplestats(lavsamplestats)
  }

  # Gradient of fit function F_ML (not loglik yet). lavaan weights each group by
  # its share of the sample only where the fit function averages over the
  # groups. Under FIML, and in two-level models, it already sums them (the rule
  # in lav_model_estimate()).
  group_weight <- !(isTRUE(lavsamplestats@missing.flag) ||
    lavdata@nlevels > 1L)
  grad_F <- NULL
  if (fiml$grad) {
    grad_F <- fiml_grad_samp(lavmodel_x, lavsamplestats, fiml$plan)
  } else if (!is.null(multilevel$rs)) {
    # Where the multilevel kernels are not defined (no Cholesky factor), the
    # log-likelihood is -1e40 and flat, so the gradient is zero
    grad_F <- if (!is.null(multilevel$rs$quad)) {
      rs_quad_grad(lavmodel_x, multilevel$rs)
    } else {
      rs_kernel_grad(lavmodel_x, multilevel$rs)
    }
    # nocov start
    if (is.null(grad_F)) {
      grad_F <- numeric(lavmodel_x@nx.free)
    }
    # nocov end
  } else if (multilevel$twolevel || !is.null(multilevel$twolevel_fiml)) {
    grad_F <- twolevel_kernel_grad(
      lavmodel_x,
      lavsamplestats,
      lavdata,
      multilevel$twolevel_fiml,
      panel = ar$shared
    )
    # nocov start
    if (is.null(grad_F)) {
      grad_F <- numeric(
        if (isTRUE(lavmodel_x@ceq.simple.only)) {
          lavmodel_x@nx.unco
        } else {
          lavmodel_x@nx.free
        }
      )
    }
    # nocov end
  }
  if (is.null(grad_F)) {
    grad_F <- lavaan___lav_model_grad(
      lavmodel = lavmodel_x,
      lavsamplestats = lavsamplestats,
      lavdata = lavdata,
      lavcache = lavcache,
      group_weight = group_weight
    )
  }

  # lavaan takes an early return for random-slope models and builds the
  # gradient from the packed free parameters, one entry per equality group,
  # where every other model returns one entry per free partable row. The
  # chain rule downstream expects the unpacked convention.
  if (rs_grad_is_packed(length(grad_F), lavmodel)) {
    grad_F <- rs_unpack_grad(grad_F, lavmodel)
  }
  # The covariate density of a random-slope fit with fixed.x = FALSE, whose
  # derivative is of log L, where grad_F is of -log L / N
  if (!is.null(multilevel$rs_x)) {
    g_x <- rs_x_grad(multilevel$rs_x, lavmodel_x)
    if (!is.null(g_x)) {
      grad_F <- grad_F - g_x / lavsamplestats@ntotal
    }
  }

  out <-
    if (lavmodel@estimator == "ML") {
      -1 * lavsamplestats@ntotal * grad_F
    } else {
      # nocov start
      0 * x
    } # nocov end

  out
}

# What a fit needs to know about the multilevel kernels, found once per model:
# the plan of the random-slope kernels (R/random-slope-kernels.R), or NULL, if
# the two-level kernels (R/twolevel-kernels.R) apply, and the plans of the
# two-level FIML kernels (R/twolevel-fiml-kernels.R), one per group, or NULL.
# Models that take none of them keep lavaan's code.
multilevel_setup <- function(lavmodel, lavsamplestats, lavdata, lavcache) {
  rs <- NULL
  if (rs_kernel_ok(lavmodel, lavdata, lavcache)) {
    rs_cache <- lavcache[[1L]]$rs
    rs <- if (isTRUE(rs_cache$info$nl.flag)) {
      rs_quad_plan(rs_cache, lavsamplestats@ntotal)
    } else {
      rs_kernel_plan(rs_cache, lavsamplestats@ntotal)
    }
  }
  twolevel_fiml <- NULL
  if (twolevel_fiml_ok(lavmodel, lavsamplestats, lavdata)) {
    twolevel_fiml <- twolevel_fiml_plans(lavdata, lavsamplestats)
  }
  list(
    rs = rs,
    # The covariate density of a random-slope fit with fixed.x = FALSE
    # (R/random-slope-covariates.R), or NULL
    rs_x = if (!is.null(rs)) {
      rs_x_setup(lavmodel, lavdata, lavsamplestats, lavcache)
    },
    twolevel = twolevel_kernel_ok(lavmodel, lavsamplestats, lavdata),
    twolevel_fiml = twolevel_fiml
  )
}

# Without a mean structure, lavaan's log-likelihood profiles the saturated
# means at the sample means -- a frequentist device with no Bayesian
# counterpart. The coherent reading assigns the saturated means flat priors
# and integrates them out; the integral is closed form and equals the
# profiled log-likelihood plus, per group,
#   (1/2) log|Sigma| + (p/2) log(2*pi/n).
# The correction below applies this to the loglik, and
# marginalised_samplestats() to the gradient, so the whole posterior (mode,
# Hessian, marginals, samples) is built from the marginalised likelihood.
# Under fixed.x the likelihood is that of y given x, so only the outcome
# intercepts are integrated and Sigma is replaced by the conditional
# covariance, with log|Sigma_y.x| = log|Sigma| - log|Sigma_xx|. Sigma_xx is
# fixed at the sample covariance, so it does not enter the gradient.
marginalised_means_active <- function(lavmodel) {
  !isTRUE(lavmodel@meanstructure) && !isTRUE(lavmodel@conditional.x)
}

# In theta, the marginalised log-likelihood of group g is
#   -(n_g - 1)/2 [log|Sigma| + tr(Sigma^{-1} S*_g)],
# with S*_g = n_g S_g / (n_g - 1). Up to a constant, this is the Wishart
# likelihood of the scatter matrix (n_g - 1) S*_g with n_g - 1 degrees of
# freedom, and lavaan's ML log-likelihood of n_g - 1 observations with
# covariance S*_g. So lavaan's ML gradient at these statistics is the gradient
# of the marginalised log-likelihood, with no Delta matrix to build. Under
# fixed.x the x block of S*_g differs from the fixed Sigma_xx, but only by a
# constant in theta. The inverse and log-determinant of S*_g follow from those
# of S_g in closed form. Under sampling weights lavaan's n_g is the sum of the
# normalised weights, and the marginalised likelihood is unbounded in |Sigma|
# when it is 1 or less.
marginalised_samplestats <- function(lavsamplestats) {
  for (g in seq_len(lavsamplestats@ngroups)) {
    n_g <- lavsamplestats@nobs[[g]]
    if (n_g <= 1) {
      cli_abort(c(
        "Marginalising the saturated means needs a sample size above 1 in
         every group.",
        "i" = "Group {g} has sample size {signif(n_g, 3)}, the sum of its
               normalised sampling weights.",
        "i" = "Use {.code sampling.weights.normalization = \"group\"}, the
               default, or fit with {.code meanstructure = TRUE}."
      ))
    }
    k <- n_g / (n_g - 1)
    lavsamplestats@cov[[g]] <- k * lavsamplestats@cov[[g]]
    lavsamplestats@icov[[g]] <- lavsamplestats@icov[[g]] / k
    lavsamplestats@cov.log.det[[g]] <- lavsamplestats@cov.log.det[[g]] +
      nrow(lavsamplestats@cov[[g]]) * log(k)
    lavsamplestats@nobs[[g]] <- n_g - 1L
  }
  lavsamplestats@ntotal <- sum(unlist(lavsamplestats@nobs))
  lavsamplestats
}

marginalised_means_loglik_corr <- function(lavimplied, lavsamplestats) {
  corr <- 0
  for (g in seq_len(lavsamplestats@ngroups)) {
    Sigma_g <- lavimplied$cov[[g]]
    n_g <- lavsamplestats@nobs[[g]]
    corr <- corr +
      0.5 * as.numeric(determinant(Sigma_g, logarithm = TRUE)$modulus) +
      0.5 * ncol(Sigma_g) * log(2 * pi / n_g)
    x_idx <- lavsamplestats@x.idx[[g]]
    if (length(x_idx) > 0L) {
      Sigma_xx <- Sigma_g[x_idx, x_idx, drop = FALSE]
      corr <- corr -
        0.5 * as.numeric(determinant(Sigma_xx, logarithm = TRUE)$modulus) -
        0.5 * length(x_idx) * log(2 * pi / n_g)
    }
  }
  corr
}

# One draw of the saturated means minus the sample means, from the posterior
# N(0, Sigma / n). Under fixed.x the covariate means are not parameters, so
# they stay at zero and the outcome means draw from Sigma_y.x / n. NULL when
# Sigma is not positive definite.
draw_marginalised_mean_shift <- function(Sigma, x_idx, n) {
  shift <- numeric(ncol(Sigma))
  y_idx <- setdiff(seq_len(ncol(Sigma)), x_idx)
  S <- Sigma[y_idx, y_idx, drop = FALSE]
  if (length(x_idx) > 0L) {
    S <- S -
      Sigma[y_idx, x_idx, drop = FALSE] %*%
        solve(
          Sigma[x_idx, x_idx, drop = FALSE],
          Sigma[x_idx, y_idx, drop = FALSE]
        )
  }
  ch <- tryCatch(chol(S), error = function(e) NULL)
  if (is.null(ch)) {
    return(NULL) # nocov
  }
  shift[y_idx] <- as.numeric(crossprod(ch, stats::rnorm(length(y_idx)))) /
    sqrt(n)
  shift
}

# Under fixed.x the evidence should be that of y given x, so the joint kernel
# must lose the covariate log-density. A two-level lavaan loglik subtracts its
# own saturated term (YLp loglik.x), which omits covariates that vary at both
# levels. This returns loglik.x less the frozen covariate log-density of every
# cluster, the amount to add to lavaan's loglik to make it conditional. It is
# theta-free, so it moves the marginal likelihood and DIC but not the
# posterior. Any x (lavaan-side, unpacked) gives the same value.
twolevel_fixedx_loglik_adj <- function(lavmodel, x, lavdata, lavsamplestats) {
  if (!isTRUE(lavmodel@fixed.x) || lavdata@nlevels < 2L) {
    return(0)
  }
  lavmodel_x <- lavaan::lav_model_set_parameters(lavmodel, x)
  out <- 0
  for (g in seq_len(lavdata@ngroups)) {
    # nocov start
    if (length(lavsamplestats@x.idx[[g]]) == 0L) {
      next
    }
    # nocov end
    Lp <- lavdata@Lp[[g]]
    ylp <- lavsamplestats@YLp[[g]][[2L]]
    info <- loo_fixedx_info_loco(
      list(lavdata = lavdata, lavsamplestats = lavsamplestats),
      list(Lp = Lp),
      loo_implied_moments(lavmodel_x, two_level = TRUE, g = g),
      g = g
    )
    X <- lavdata@X[[g]]
    cl <- Lp$cluster.idx[[2L]]
    c_sum <- sum(vapply(
      seq_len(Lp$nclusters[[2L]]),
      function(j) {
        loo_fixedx_const_raw(
          X[cl == j, , drop = FALSE],
          ylp$Y2[j, , drop = FALSE],
          info
        )
      },
      numeric(1)
    ))
    loglik_x <- if (is.null(ylp$loglik.x)) 0 else ylp$loglik.x # nocov
    out <- out + loglik_x - c_sum
  }
  out
}
