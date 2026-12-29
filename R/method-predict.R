get_SEM_param_matrix <- function(x, lavmodel) {
  nG <- lavmodel@ngroups
  lavmodel_x <- lavaan::lav_model_set_parameters(lavmodel, x)

  GLIST <- Map(
    function(mat, dn) {
      rownames(mat) <- dn[[1]]
      colnames(mat) <- dn[[2]]
      mat
    },
    lavmodel_x@GLIST,
    lavmodel_x@dimNames
  )

  uniq_names <- unique(names(GLIST))
  k <- length(uniq_names)
  out <- vector("list", nG)
  for (g in seq_len(nG)) {
    idx <- ((g - 1) * k + 1):(g * k)
    out[[g]] <- GLIST[idx]
    names(out[[g]]) <- uniq_names
    out[[g]] <- composite_as_lisrel(out[[g]])
  }

  out
}

# lavaan keeps a composite C <~ w'x outside the LISREL formulas: its column of
# Lambda is zero, its weights are in wmat, and the covariance T of its
# indicators is in Theta. Each composite becomes an ordinary latent variable
# here, so that the usual formulas give lavaan's implied moments. Its indicators
# load A = T W (W'TW)^-1 on it and keep the residual covariance T - A W'T, which
# is singular along W, so W'x is the composite exactly. Their intercepts drop by
# A E(C), which keeps the implied means. The composite columns are returned in
# attribute "composite_idx".
composite_as_lisrel <- function(glist) {
  W <- glist$wmat
  glist$wmat <- NULL
  if (is.null(W) || all(W == 0)) {
    return(glist)
  }
  ind_idx <- which(rowSums(W != 0) > 0L)
  comp_idx <- which(colSums(W != 0) > 0L)
  W <- W[, comp_idx, drop = FALSE]
  TW <- matrix(0, nrow(W), ncol(W))
  TW[ind_idx, ] <- glist$theta[ind_idx, ind_idx, drop = FALSE] %*%
    W[ind_idx, , drop = FALSE]
  A <- TW %*% solve(crossprod(W, TW))
  glist$lambda[, comp_idx] <- glist$lambda[, comp_idx] + A
  theta <- glist$theta - tcrossprod(A, TW)
  glist$theta[] <- (theta + t(theta)) / 2
  if (!is.null(glist$nu) && !is.null(glist$alpha)) {
    eeta <- if (is.null(glist$beta)) {
      glist$alpha
    } else {
      solve(diag(nrow(glist$beta)) - glist$beta, glist$alpha)
    }
    glist$nu[] <- glist$nu - A %*% eeta[comp_idx, , drop = FALSE]
  }
  attr(glist, "composite_idx") <- comp_idx
  glist
}

# For factor scores, there is the plugin marginal_method and sampling
# marginal_method.
#
# For plugin marginal_method, eta | y ~ N(mu(theta, y), V(theta)), where
# mu(theta,y) = E(eta | y,theta) = Phi Lambda Sigma^{-1} y
# V(theta) = Phi - Phi Lambda' Sigma^{-1} Lambda Phi
# Phi = (I - B)^{-1} Psi (I - B')^{-1}'
#
# For sampling marginal_method just sample from the above distribution.

# Indices of the latent variables that lavaan adds for observed covariates and
# observed endogenous variables in block g, with their observed columns.
dummy_lv_idx <- function(lavmodel, g) {
  list(
    lv = c(lavmodel@ov.y.dummy.lv.idx[[g]], lavmodel@ov.x.dummy.lv.idx[[g]]),
    ov = c(lavmodel@ov.y.dummy.ov.idx[[g]], lavmodel@ov.x.dummy.ov.idx[[g]])
  )
}

# Latent intercepts as a full vector. Without a mean structure, the dummy latent
# variables get the intercepts that reproduce the sample means of their observed
# variables and the others get zero, as in lavaan.
eta_intercepts <- function(alpha, glist, front, dummy, ybar) {
  alpha_vec <- rep_len(as.numeric(alpha), ncol(front))
  if (is.null(glist$alpha) && length(dummy$lv) > 0L) {
    alpha_vec[dummy$lv] <- solve(
      front[dummy$ov, dummy$lv, drop = FALSE],
      ybar[dummy$ov]
    )
  }
  alpha_vec
}

# A root L, with L L' = S, of a positive semi-definite covariance matrix S, used
# to draw from N(0, S). It is the lower Cholesky factor whenever chol()
# succeeds. A zero variance, such as a residual variance fixed to zero or a
# latent variable pinned down by its indicators, makes S singular, and then L
# comes from the eigendecomposition with negligible or negative eigenvalues set
# to zero. A matrix that is singular by design (singular = TRUE) skips chol(),
# which can succeed after rounding and then leak noise into the null space.
psd_root <- function(S, tol = sqrt(.Machine$double.eps), singular = FALSE) {
  if (!singular) {
    L <- tryCatch(t(chol(S)), error = function(e) NULL)
    if (!is.null(L)) {
      return(L)
    }
  }
  e <- eigen((S + t(S)) / 2, symmetric = TRUE)
  d <- e$values
  d[d < tol * max(d, 0)] <- 0
  sweep(e$vectors, 2, sqrt(d), "*")
}

# Draw each row of eta | y from N(mu_eta, V_eta). A dummy latent variable is its
# observed variable, and a composite (columns `composite`) is a weighted sum of
# its indicators, so both have zero conditional variance. Only the other columns
# are drawn. The composites keep their conditional mean and the dummy columns
# take the data values, as in lavaan.
draw_eta <- function(mu_eta, V_eta, y, dummy, composite = NULL) {
  keep <- setdiff(seq_len(ncol(mu_eta)), c(dummy$lv, composite))
  out <- mu_eta
  if (length(keep) > 0L) {
    chol_V <- psd_root(V_eta[keep, keep, drop = FALSE])
    n_obs <- nrow(mu_eta)
    nlv <- length(keep)
    Z <- matrix(rnorm(n_obs * nlv), nrow = nlv, ncol = n_obs)
    out[, keep] <- mu_eta[, keep, drop = FALSE] + t(chol_V %*% Z)
  }
  if (length(dummy$lv) > 0L) {
    out[, dummy$lv] <- y[, dummy$ov, drop = FALSE]
  }
  out
}

# Draw the residuals that ypred adds to n rows of block b, one column per
# observed variable of the block. lavaan keeps the residual variance of an
# observed outcome in Psi of its dummy latent variable, with zero Theta, so the
# indicators draw from Theta and the observed outcomes from Psi. Observed
# covariates get none. Theta is singular by design when it holds composite
# indicators (see composite_as_lisrel()).
draw_residuals <- function(n, Theta, Psi, lavmodel, b, singular = FALSE) {
  draw <- function(S, singular = FALSE) {
    k <- nrow(S)
    L <- psd_root(S, singular = singular)
    t(L %*% matrix(rnorm(n * k), nrow = k, ncol = n))
  }
  ov_y <- lavmodel@ov.y.dummy.ov.idx[[b]]
  lv_y <- lavmodel@ov.y.dummy.lv.idx[[b]]
  ov_x <- lavmodel@ov.x.dummy.ov.idx[[b]]
  ind <- setdiff(seq_len(nrow(Theta)), c(ov_y, ov_x))
  eps <- matrix(0, n, nrow(Theta))
  if (length(ind) > 0L) {
    eps[, ind] <- draw(Theta[ind, ind, drop = FALSE], singular)
  }
  if (length(lv_y) > 0L) {
    eps[, ov_y] <- draw(Psi[lv_y, lv_y, drop = FALSE])
  }
  eps
}

# Fill missing entries in a numeric matrix yg from the conditional normal
# distribution y_mis | y_obs ~ N(mu_cond, Sigma_cond) implied by mu_y and
# Sigma_y. Grouping rows by missingness pattern factors each pattern once and
# handles arbitrary patterns, including all-missing rows and patterns absent
# from the fitted data.
impute_conditional_normal <- function(yg, mu_y, Sigma_y) {
  na_mat <- is.na(yg)
  if (!any(na_mat)) {
    return(yg)
  }
  outg <- yg
  storage.mode(outg) <- "double"
  p <- ncol(yg)
  patterns <- apply(na_mat, 1, function(r) {
    paste(which(r), collapse = ",")
  })
  unique_patterns <- unique(patterns[patterns != ""])

  for (pat in unique_patterns) {
    mis_idx <- as.integer(strsplit(pat, ",", fixed = TRUE)[[1L]])
    obs_idx <- setdiff(seq_len(p), mis_idx)
    case_rows <- which(patterns == pat)
    n_mis <- length(mis_idx)
    n_cases <- length(case_rows)

    Sigma_mm <- Sigma_y[mis_idx, mis_idx, drop = FALSE]
    if (length(obs_idx) == 0L) {
      mu_cond <- matrix(
        mu_y[mis_idx],
        nrow = n_cases,
        ncol = n_mis,
        byrow = TRUE
      )
      Sigma_cond <- Sigma_mm
    } else {
      Sigma_oo <- Sigma_y[obs_idx, obs_idx, drop = FALSE]
      Sigma_mo <- Sigma_y[mis_idx, obs_idx, drop = FALSE]
      A <- Sigma_mo %*% solve(Sigma_oo)
      Sigma_cond <- Sigma_mm - A %*% t(Sigma_mo)
      y_obs_centred <- yg[case_rows, obs_idx, drop = FALSE] -
        matrix(
          mu_y[obs_idx],
          nrow = n_cases,
          ncol = length(obs_idx),
          byrow = TRUE
        )
      mu_cond <- matrix(
        mu_y[mis_idx],
        nrow = n_cases,
        ncol = n_mis,
        byrow = TRUE
      ) +
        y_obs_centred %*% t(A)
    }

    Sigma_cond <- (Sigma_cond + t(Sigma_cond)) / 2
    chol_cond <- psd_root(Sigma_cond)
    Z <- matrix(rnorm(n_cases * n_mis), nrow = n_mis, ncol = n_cases)
    outg[case_rows, mis_idx] <- mu_cond + t(chol_cond %*% Z)
  }

  outg
}

# With conditional.x = TRUE, lavaan keeps the covariate effects in Gamma, so the
# latent intercepts vary by row as alpha + Gamma x. Returns the n x m matrix
# Gamma x for group g, or NULL when the model has no Gamma.
gamma_x <- function(glist, x_exo, g) {
  if (is.null(glist$gamma)) {
    return(NULL)
  }
  tcrossprod(x_exo[[g]], glist$gamma)
}

# The group of each row of newdata. A group that is not in the fit has no
# parameters, so its rows stop the prediction and are not dropped.
newdata_groups <- function(newdata, lavdata) {
  grp <- lavdata@group
  labels <- lavdata@group.label
  groups <- as.character(newdata[[grp]])
  unknown <- setdiff(groups, labels)
  if (length(unknown) > 0L) {
    cli_abort(
      c(
        "{.arg newdata} has groups that the fit does not know.",
        "x" = "{.field {grp}} has {.val {unknown}}.",
        "i" = "It must be {.or {.val {labels}}}."
      ),
      call = NULL
    )
  }
  groups
}

# newdata must hold every variable of the model, as numbers. A variable that is
# a factor in the data of the fit takes its codes there. Any other text is an
# error, such as a column of a file that marks a missing value with a symbol.
numeric_newdata <- function(newdata, lavdata) {
  vars <- unique(unlist(c(lavdata@ov.names, lavdata@ov.names.x)))
  absent <- setdiff(vars, colnames(newdata))
  if (length(absent) > 0L) {
    cli_abort(
      "{.arg newdata} must have the variable{?s} {.field {absent}} of the
       model.",
      call = NULL
    )
  }
  newdata <- as.data.frame(newdata)
  for (v in vars) {
    x <- newdata[[v]]
    labels <- lavdata@ov$lnam[match(v, lavdata@ov$name)]
    labels <- strsplit(labels, "|", fixed = TRUE)[[1L]]
    by_label <- is.logical(x) && length(labels) > 0L
    if (is.character(x) || is.factor(x) || by_label) {
      newdata[[v]] <- match(x, labels)
      if (any(is.na(newdata[[v]]) & !is.na(x))) {
        cli_abort(
          if (length(labels) > 0L) {
            "{.field {v}} in {.arg newdata} must be {.or {.val {labels}}}, as in
             the data of the fit."
          } else {
            c(
              "{.arg newdata} must hold numbers.",
              "x" = "{.field {v}} is {if (is.factor(x)) 'a factor' else 'text'}.",
              "i" = "Write a missing value as {.code NA}."
            )
          },
          call = NULL
        )
      }
    }
  }
  newdata
}

# Helper: build data matrices from newdata, reusing metadata from lavdata
build_newdata <- function(newdata, lavdata) {
  newdata <- numeric_newdata(newdata, lavdata)
  nG <- lavdata@ngroups
  grp <- lavdata@group
  has_group <- length(grp) > 0L && nzchar(grp)

  if (has_group) {
    if (!grp %in% names(newdata)) {
      cli_abort(
        "{.arg newdata} must have the column {.field {grp}} of the fit."
      )
    }
    group_labels <- lavdata@group.label
    groups_in_data <- newdata_groups(newdata, lavdata)
    new_X <- vector("list", nG)
    new_eXo <- vector("list", nG)
    new_nobs <- vector("list", nG)
    for (g in seq_len(nG)) {
      rows_g <- which(groups_in_data == group_labels[g])
      ov_names_g <- lavdata@ov.names[[g]]
      new_X[[g]] <- data.matrix(newdata[rows_g, ov_names_g, drop = FALSE])
      x_names_g <- lavdata@ov.names.x[[g]]
      new_eXo[[g]] <- data.matrix(newdata[rows_g, x_names_g, drop = FALSE])
      new_nobs[[g]] <- length(rows_g)
    }
  } else {
    ov_names <- lavdata@ov.names[[1L]]
    new_X <- list(data.matrix(newdata[, ov_names, drop = FALSE]))
    x_names <- lavdata@ov.names.x[[1L]]
    new_eXo <- list(data.matrix(newdata[, x_names, drop = FALSE]))
    new_nobs <- list(nrow(newdata))
  }

  list(
    X = new_X,
    eXo = new_eXo,
    ngroups = nG,
    group.label = if (has_group) lavdata@group.label else character(0),
    nobs = new_nobs
  )
}

# The data of a two-level fit rebuilt for `newdata`: the rows of each group,
# their clusters and their missing-data patterns, from lavaan's own set-up code
# (as lavaan's lav_data_update() does), and the per-cluster statistics of a
# random-slope model. Everything else is kept from the fit. The model is not
# refitted, so the new clusters are scored with the fit's parameters.
build_newdata_ml <- function(newdata, lavdata, lavcache = NULL) {
  newdata <- as.data.frame(newdata)
  cluster <- lavdata@cluster
  grp <- lavdata@group
  has_group <- length(grp) > 0L && nzchar(grp)
  need <- c(cluster, if (has_group) grp)
  absent <- setdiff(need, names(newdata))
  if (length(absent) > 0L) {
    cli_abort(
      "{.arg newdata} must have the column{?s} {.field {absent}} of the fit."
    )
  }
  newdata <- numeric_newdata(newdata, lavdata)
  groups <- if (has_group) newdata_groups(newdata, lavdata)
  for (g in seq_len(lavdata@ngroups)) {
    rows <- if (has_group) {
      which(groups == lavdata@group.label[g])
    } else {
      seq_len(nrow(newdata))
    }
    ov <- lavdata@ov.names[[g]]
    X <- data.matrix(newdata[rows, ov, drop = FALSE])
    clus <- data.matrix(newdata[rows, cluster, drop = FALSE])
    lp <- lavaan___lav_data_cl_patterns(
      y = X,
      clus = clus,
      cluster = cluster,
      multilevel = TRUE,
      ov_names = unique(c(ov, lavdata@ov.names.x[[g]])),
      ov_names_x = lavdata@ov.names.x[[g]],
      ov_names_l = lavdata@ov.names.l[[g]]
    )
    lavdata@X[[g]] <- X
    lavdata@Lp[[g]] <- lp
    lavdata@nobs[[g]] <- length(rows)
    lavdata@norig[[g]] <- length(rows)
    lavdata@case.idx[[g]] <- rows
    if (!is.null(lavdata@Mp[[g]])) {
      lavdata@Mp[[g]] <- lavaan___lav_data_mi_patterns(
        X,
        sort_freq = TRUE,
        coverage = TRUE,
        lp = lp
      )
    }
    if (!is.null(lavdata@eXo[[g]])) {
      x_names <- lavdata@ov.names.x[[g]]
      lavdata@eXo[[g]] <- data.matrix(newdata[rows, x_names, drop = FALSE])
    }
  }
  if (!is.null(lavcache) && !is.null(lavcache[[1L]]$rs)) {
    lavcache[[1L]]$rs$stats <- lavaan___lav_mvn_cl_rs_stats(
      y1 = lavdata@X[[1L]],
      lp = lavdata@Lp[[1L]],
      rs_info = lavcache[[1L]]$rs$info
    )
  }
  list(lavdata = lavdata, lavcache = lavcache)
}

# nocov start
# Solve for a covariance matrix that may be singular
psd_solve <- function(S) {
  tryCatch(solve(S), error = function(e) ginv_base(S))
}

# Moments of the latent variables by block, with the raw loadings (dummy latent
# variables loading 1 on their observed variables), for drawing eta | y. A
# composite's indicators load on it as in composite_as_lisrel().
ml_moments <- function(lavmodel_x, lavsamplestats) {
  list(
    lambda = lavaan___lav_model_lambda(
      lavmodel = lavmodel_x,
      handle_dummy_lv = FALSE,
      use_wmat = TRUE
    ),
    veta = lavaan___lav_model_veta(lavmodel = lavmodel_x),
    eeta = lavaan___lav_model_eeta(
      lavmodel = lavmodel_x,
      lavsamplestats = lavsamplestats
    )
  )
}

# Draw each row of eta | y for one block from N(E(eta) + V Lambda' Sigma^-1
# (y - mu), V - V Lambda' Sigma^-1 Lambda V), with V = Var(eta).
draw_eta_given <- function(data, mu, Sigma, Lambda, eeta, veta) {
  n <- nrow(data)
  m <- ncol(veta)
  if (m == 0L) {
    return(matrix(0, n, 0L))
  }
  FSC <- veta %*% t(Lambda) %*% psd_solve(Sigma)
  mean <- t(FSC %*% (t(data) - mu) + as.numeric(eeta))
  V <- veta - FSC %*% Lambda %*% veta
  Z <- matrix(rnorm(n * m), nrow = m, ncol = n)
  mean + t(psd_root((V + t(V)) / 2) %*% Z)
}

# The parts of a two-level group that depend only on the data, made once for
# all draws. Each cluster contributes its observed between-only values and the
# mean of the rows of each missing-data pattern. Clusters with the same
# signature (the same observed between-only variables, and the same patterns
# with the same numbers of rows, in the same order) share the conditional
# covariance of u_j and the gain matrices, so draw_ml_group() treats them
# together (#38).
ml_group_plan <- function(y_g, Lp) {
  idx1 <- Lp$ov.idx[[1]]
  idx2 <- Lp$ov.idx[[2]]
  p1 <- length(idx1)
  p2 <- length(idx2)
  cl <- Lp$cluster.idx[[2]]
  n_cl <- Lp$nclusters[[2]]

  # A adds the between values u to the level-1 columns they belong to
  A <- matrix(0, p1, p2)
  shared <- match(idx1, idx2)
  A[cbind(which(!is.na(shared)), shared[!is.na(shared)])] <- 1
  z_pos <- which(!idx2 %in% idx1)
  y1 <- y_g[, idx1, drop = FALSE]
  key <- apply(is.na(y1), 1, function(r) paste(which(!r), collapse = ","))
  parse_key <- function(pat) {
    if (nzchar(pat)) {
      as.integer(strsplit(pat, ",", fixed = TRUE)[[1]])
    } else {
      integer(0L)
    }
  }

  rows_of <- split(seq_len(nrow(y_g)), factor(cl, levels = seq_len(n_cl)))
  clusters <- lapply(seq_len(n_cl), function(j) {
    rows <- rows_of[[j]]
    # Between-only variables are observed without error, once per cluster
    zj <- vapply(
      idx2[z_pos],
      function(k) {
        v <- y_g[rows, k]
        v <- v[!is.na(v)]
        if (length(v) > 0L) v[1L] else NA_real_
      },
      numeric(1)
    )
    z_obs <- z_pos[!is.na(zj)]
    pats <- setdiff(unique(key[rows]), "")
    n_pat <- vapply(pats, function(pat) sum(key[rows] == pat), integer(1))
    ybar <- lapply(pats, function(pat) {
      colMeans(y1[rows[key[rows] == pat], parse_key(pat), drop = FALSE])
    })
    list(
      z_obs = z_obs,
      zj = zj[!is.na(zj)],
      pats = pats,
      n_pat = n_pat,
      ybar = ybar,
      sig = paste(
        paste(z_obs, collapse = ","),
        paste(pats, n_pat, sep = "x", collapse = ";"),
        sep = "|"
      )
    )
  })

  sig <- vapply(clusters, `[[`, character(1), "sig")
  groups <- lapply(
    split(seq_len(n_cl), factor(sig, unique(sig))),
    function(js) {
      first <- clusters[[js[1L]]]
      list(
        js = js,
        z_obs = first$z_obs,
        zj = do.call(rbind, lapply(clusters[js], `[[`, "zj")),
        pats = lapply(seq_along(first$pats), function(k) {
          list(
            o = parse_key(first$pats[k]),
            n = first$n_pat[[k]],
            ybar = do.call(rbind, lapply(clusters[js], function(c) c$ybar[[k]]))
          )
        })
      )
    }
  )

  # Missing within values are drawn by pattern, over all rows of the group
  within <- lapply(unique(key), function(pat) {
    o <- parse_key(pat)
    list(o = o, mis = setdiff(seq_len(p1), o), rows = which(key == pat))
  })

  list(
    idx1 = idx1,
    idx2 = idx2,
    p1 = p1,
    p2 = p2,
    cl = cl,
    n_cl = n_cl,
    A = A,
    z_pos = z_pos,
    y_g = y_g,
    y1 = y1,
    groups = groups,
    within = within
  )
}

# One exact draw, given theta, of everything random in a two-level group: the
# between-level values u_j of each cluster (the between parts of the variables
# at both levels, and the between-only variables), the missing values, and the
# latent variables at both levels. Given u_j the rows of a cluster are
# independent, so u_j is drawn first by Gaussian updates over the cluster's
# rows, and the rest follows from the conditionals within each level. The
# updates run once for each signature of ml_group_plan(), on all its clusters
# at once.
draw_ml_group <- function(
  y_g,
  Lp,
  lavimplied,
  mom,
  lavmodel_x,
  g = 1L,
  plan = ml_group_plan(y_g, Lp)
) {
  b_w <- (g - 1L) * 2L + 1L
  b_b <- b_w + 1L
  p1 <- plan$p1
  p2 <- plan$p2
  cl <- plan$cl
  A <- plan$A
  z_pos <- plan$z_pos
  y1 <- plan$y1
  y_g <- plan$y_g
  idx1 <- plan$idx1
  idx2 <- plan$idx2
  mu_w <- as.numeric(lavimplied$mean[[b_w]])
  S_w <- lavimplied$cov[[b_w]]
  mu_b <- as.numeric(lavimplied$mean[[b_b]])
  S_b <- lavimplied$cov[[b_b]]

  # The standard normal draws of each cluster, in cluster order
  E <- matrix(rnorm(plan$n_cl * p2), p2, plan$n_cl)
  u <- matrix(0, plan$n_cl, p2)
  for (grp in plan$groups) {
    js <- grp$js
    z_obs <- grp$z_obs
    m <- matrix(mu_b, length(js), p2, byrow = TRUE)
    S <- S_b
    if (length(z_obs) > 0L) {
      K <- S[, z_obs, drop = FALSE] %*%
        psd_solve(S[z_obs, z_obs, drop = FALSE])
      m <- m + (grp$zj - m[, z_obs, drop = FALSE]) %*% t(K)
      S <- S - K %*% S[z_obs, , drop = FALSE]
    }
    # Each missingness pattern contributes the mean of its rows, with the
    # within covariance divided by their number
    for (pp in grp$pats) {
      o <- pp$o
      H <- A[o, , drop = FALSE]
      R <- S_w[o, o, drop = FALSE] / pp$n
      K <- S %*% t(H) %*% psd_solve(H %*% S %*% t(H) + R)
      resid <- sweep(pp$ybar, 2, mu_w[o]) - m %*% t(H)
      m <- m + resid %*% t(K)
      S <- S - K %*% H %*% S
    }
    L <- psd_root((S + t(S)) / 2)
    u[js, ] <- m + t(L %*% E[, js, drop = FALSE])
    u[js, z_obs] <- grp$zj
  }

  # Within parts: observed entries are y - A u, and missing ones are drawn
  # given the observed ones in their row
  w <- y1 - u[cl, , drop = FALSE] %*% t(A)
  for (pw in plan$within) {
    o <- pw$o
    mis <- pw$mis
    if (length(mis) == 0L) {
      next
    }
    rp <- pw$rows
    if (length(o) > 0L) {
      B <- S_w[mis, o, drop = FALSE] %*% psd_solve(S_w[o, o, drop = FALSE])
      mean <- sweep(w[rp, o, drop = FALSE], 2, mu_w[o]) %*% t(B)
      mean <- sweep(mean, 2, mu_w[mis], "+")
      V <- S_w[mis, mis, drop = FALSE] - B %*% S_w[o, mis, drop = FALSE]
    } else {
      mean <- matrix(mu_w[mis], length(rp), length(mis), byrow = TRUE)
      V <- S_w[mis, mis, drop = FALSE]
    }
    Z <- matrix(rnorm(length(rp) * length(mis)), nrow = length(mis))
    w[rp, mis] <- mean + t(psd_root((V + t(V)) / 2) %*% Z)
  }
  y_full <- y_g
  y_full[, idx1] <- w + u[cl, , drop = FALSE] %*% t(A)
  y_full[, idx2[z_pos]] <- u[cl, z_pos, drop = FALSE]
  y_full[!is.na(y_g)] <- y_g[!is.na(y_g)]

  eta_w <- draw_eta_given(
    w,
    mu_w,
    S_w,
    mom$lambda[[b_w]],
    mom$eeta[[b_w]],
    mom$veta[[b_w]]
  )
  eta_b <- draw_eta_given(
    u,
    mu_b,
    S_b,
    mom$lambda[[b_b]],
    mom$eeta[[b_b]],
    mom$veta[[b_b]]
  )
  # Dummy latent variables are their observed variables
  for (b in c(b_w, b_b)) {
    dlv <- c(
      lavmodel_x@ov.x.dummy.lv.idx[[b]],
      lavmodel_x@ov.y.dummy.lv.idx[[b]]
    )
    dov <- c(
      lavmodel_x@ov.x.dummy.ov.idx[[b]],
      lavmodel_x@ov.y.dummy.ov.idx[[b]]
    )
    if (b == b_w) {
      eta_w[, dlv] <- w[, dov, drop = FALSE]
    } else {
      eta_b[, dlv] <- u[, dov, drop = FALSE]
    }
  }

  list(
    y = y_full,
    u = u,
    eta_w = eta_w,
    eta_b = eta_b,
    A = A,
    z_pos = z_pos,
    mu_w = mu_w,
    mu_b = mu_b
  )
}
# nocov end

#' @exportS3Method predict inlavaan_internal
#' @keywords internal
predict.inlavaan_internal <- function(
  object,
  type = c("lv", "yhat", "ov", "ypred", "ydist", "ymis", "ovmis"),
  newdata = NULL,
  level = 1L,
  nsamp = 250,
  ymis_only = FALSE,
  summary = FALSE,
  horizon = NULL,
  ...
) {
  type <- match.arg(type)
  check_fit_layout(object, "predict")
  # Aliases: "ov"/"yhat" -> "yhat"; "ypred"/"ydist" -> "ypred";
  #          "ymis"/"ovmis" -> "ymis"
  if (type == "ov") {
    type <- "yhat"
  }
  if (type == "ydist") {
    type <- "ypred"
  }
  if (type == "ovmis") {
    type <- "ymis"
  }

  ar <- latent_ar_spec(object)
  check_horizon(horizon, type, ar)
  if (!is.null(ar)) {
    out <- predict_latent_panel(
      object,
      ar,
      type,
      newdata,
      level,
      nsamp,
      horizon
    )
    return(prediction_result(out, type, list(nrow(out[[1L]])), summary))
  }

  lavmodel <- object$lavmodel
  lavdata <- object$lavdata
  nlevels <- lavdata@nlevels

  if (is_binary_fit(object) && type != "lv") {
    abort_binary_method(
      paste0("`predict(type = \"", type, "\")`"),
      "Use {.code type = \"lv\"} for the factor scores."
    )
  }
  # The ordinal columns of newdata would need the coding of the fit
  if (!is.null(newdata) && !is_binary_fit(object)) {
    check_saved_ordinal_fit(object, "predict")
  }

  # Multilevel restrictions
  if (is_multilevel(lavdata)) {
    # nocov start
    if (!level %in% c(1L, 2L)) {
      cli_abort("{.arg level} must be {.val 1} or {.val 2}.")
    }
    # nocov end
    if (has_random_slopes(lavmodel) && !type %in% c("lv", "yhat", "ypred")) {
      cli_abort(
        c(
          "{.fn predict} has no {.val {type}} values for a random-slope
           model.",
          "i" = "Use {.code type = \"lv\"}, {.code \"yhat\"} or
                 {.code \"ypred\"}."
        ),
        class = "inlavaan_rs_predict"
      )
    }
  }

  # Handle newdata: rebuild lavdata matrices. A two-level fit takes the whole
  # data object of the new rows, with their clusters, and the code below runs
  # on it unchanged.
  if (!is.null(newdata) && is_multilevel(lavdata)) {
    new_ml <- build_newdata_ml(newdata, lavdata, object$lavcache)
    lavdata <- new_ml$lavdata
    object$lavdata <- lavdata
    object$lavcache <- new_ml$lavcache
    newdata <- NULL
  }
  if (!is.null(newdata) && !is_binary_fit(object)) {
    new_ld <- build_newdata(newdata, lavdata)
    y <- new_ld$X
    x_exo <- new_ld$eXo
    nG <- new_ld$ngroups
    group_labels <- new_ld$group.label
    nobs_out <- new_ld$nobs
  } else {
    y <- lavdata@X
    x_exo <- lavdata@eXo
    nG <- lavdata@ngroups
    group_labels <- lavdata@group.label
    nobs_out <- lavdata@nobs
  }

  # Saturated means for models without a mean structure: the implied mean
  # does not exist, but the conditioning kernels below still need one. The
  # sample means of the *fitted* data are the correct plug-in (they are
  # the saturated means the fit conditions on), also for newdata.
  ybar_fit <- lapply(lavdata@X, colMeans, na.rm = TRUE)

  # The parts of each two-level group that depend only on the data, made once
  # for all draws (#38)
  ml_plans <- NULL
  if (is_multilevel(lavdata) && !has_random_slopes(lavmodel)) {
    ml_plans <- lapply(seq_len(nG), function(g) {
      ml_group_plan(y[[g]], lavdata@Lp[[g]])
    })
  }

  # Draw exactly as the fit itself does, so the factor scores share a
  # dependence structure with the fit's own draws
  samp <- sample_params_posterior(object, nsamp = nsamp)
  x_samp <- samp$x_samp

  # ---- type = "lv": Posterior draws of latent variable scores ----
  if (is_binary_fit(object)) {
    out <- binary_predict_lv(object, x_samp, newdata)
  } else if (type == "lv") {
    if (is_multilevel(lavdata)) {
      # nocov start
      # ---- Multilevel path: use lavaan internals ----
      lavsamplestats <- object$lavsamplestats

      # A random-slope model has no single implied within-cluster
      # covariance to condition on, so its scores come from lavaan's own
      # empirical Bayes kernel, which carries the slopes among the level-2
      # latent variables. It gives the level-2 conditional means and
      # standard deviations, from which each level-2 variable is drawn on
      # its own. At level 1 it gives only the conditional means.
      spec <- rs_spec(object)
      sample_lv_rs <- function(xx) {
        lavmodel_x <- lavaan::lav_model_set_parameters(lavmodel, xx)
        eb <- rs_eb(
          lavmodel = lavmodel_x,
          lavdata = lavdata,
          lavcache = object$lavcache,
          se = level == 2L
        )
        FS <- if (level == 1L) {
          eb$l1
        } else {
          eb$l2 + eb$se2 * stats::rnorm(length(eb$l2))
        }
        rownames(FS) <- NULL
        FS
      }

      # Helper: get LV names from the psi dimNames for a given block
      get_lv_names <- function(lavmodel_x, block) {
        nmat <- lavmodel_x@nmat
        mm <- seq_len(nmat[block]) + cumsum(c(0, nmat))[block]
        psi_pos <- which(names(lavmodel_x@GLIST[mm]) == "psi")
        lavmodel_x@dimNames[[mm[psi_pos]]][[1]]
      }

      sample_lv_ml <- function(xx) {
        lavmodel_x <- lavaan::lav_model_set_parameters(lavmodel, xx)
        lavimplied <- lavaan::lav_model_implied(lavmodel_x)
        mom <- ml_moments(lavmodel_x, lavsamplestats)

        out <- vector("list", nG)
        names(out) <- group_labels

        for (g in seq_len(nG)) {
          dr <- draw_ml_group(
            y[[g]],
            lavdata@Lp[[g]],
            lavimplied,
            mom,
            lavmodel_x,
            g,
            plan = ml_plans[[g]]
          )
          FS.g <- if (level == 1L) dr$eta_w else dr$eta_b
          colnames(FS.g) <- get_lv_names(lavmodel_x, (g - 1) * nlevels + level)
          out[[g]] <- FS.g
        }

        if (nG == 1L) {
          out <- out[[1L]]
        } else {
          out <- do.call(
            rbind,
            Map(
              function(g, df) data.frame(group = rep(g, nrow(df)), df),
              names(out),
              out
            )
          )
        }
        rownames(out) <- NULL
        out
      }

      draw_lv <- if (is.null(spec)) sample_lv_ml else sample_lv_rs
      out <- lapply_progress(
        nsamp,
        function(i) draw_lv(x_samp[i, ]),
        "Sampling latent variables",
        paste0(
          "Obtained ",
          hl_count(nsamp),
          if (nsamp == 1) " draw" else " draws",
          " of the latent variables"
        )
      )
    } else {
      # nocov end
      # ---- Single-level path: full posterior draw ----
      sample_lv <- function(xx) {
        GLIST <- get_SEM_param_matrix(xx, lavmodel)
        out <- vector("list", nG)
        names(out) <- group_labels
        for (g in seq_len(nG)) {
          glist <- GLIST[[g]]
          Lambda <- glist$lambda
          Psi <- glist$psi
          Theta <- glist$theta
          B <- glist$beta
          alpha <- glist$alpha
          dummy <- dummy_lv_idx(lavmodel, g)

          if (is.null(alpha)) {
            alpha <- 0
          }

          if (is.null(B)) {
            Phi <- Psi
            front <- Lambda
          } else {
            IminB_inv <- solve(diag(nrow(B)) - B)
            Phi <- IminB_inv %*% Psi %*% t(IminB_inv)
            front <- Lambda %*% IminB_inv
          }

          Sigmay_inv <- solve(front %*% Psi %*% t(front) + Theta)
          PhiLtSinv <- Phi %*% t(Lambda) %*% Sigmay_inv

          # E(eta | y) = E(eta) + Phi Lambda' Sigma^{-1} (y - mu_y): centre
          # by the implied mean, or the saturated means without one
          alpha_vec <- eta_intercepts(alpha, glist, front, dummy, ybar_fit[[g]])
          mu_y <- if (!is.null(glist$nu)) {
            as.numeric(glist$nu + front %*% alpha_vec)
          } else {
            ybar_fit[[g]]
          }
          yc <- sweep(y[[g]], 2L, mu_y)
          eeta <- if (is.null(B)) alpha_vec else IminB_inv %*% alpha_vec
          gx <- gamma_x(glist, x_exo, g)
          if (!is.null(gx)) {
            eta_x <- if (is.null(B)) gx else tcrossprod(gx, IminB_inv)
            yc <- yc - tcrossprod(eta_x, Lambda)
          }
          mu_eta <- t(as.numeric(eeta) + PhiLtSinv %*% t(yc))
          if (!is.null(gx)) {
            mu_eta <- mu_eta + eta_x
          }

          V_eta <- Phi - PhiLtSinv %*% Lambda %*% Phi
          outg <- draw_eta(
            mu_eta,
            V_eta,
            y[[g]],
            dummy,
            attr(glist, "composite_idx")
          )

          out[[g]] <- outg
        }

        if (nG == 1L) {
          colnames(out[[1L]]) <- colnames(Psi)
          out <- out[[1L]]
        } else {
          out <- do.call(
            rbind,
            Map(
              function(g, df) data.frame(group = rep(g, nrow(df)), df),
              names(out),
              out
            )
          )
          colnames(out)[-1] <- colnames(Psi)
        }
        rownames(out) <- NULL
        out
      }

      out <- lapply_progress(
        nsamp,
        function(i) sample_lv(x_samp[i, ]),
        "Sampling latent variables",
        paste0(
          "Obtained ",
          hl_count(nsamp),
          if (nsamp == 1) " draw" else " draws",
          " of the latent variables"
        )
      )
    }

    # ---- type = "yhat": Predicted means E(y | eta, theta) ----
    # ---- type = "ypred": Predicted values y = E(y|eta,theta) + eps ----
  } else if (type %in% c("yhat", "ypred") && has_random_slopes(lavmodel)) {
    out <- rs_predict_y(object, lavmodel, lavdata, x_samp, type)
  } else if (type %in% c("yhat", "ypred")) {
    add_noise <- (type == "ypred")

    if (nlevels > 1L) {
      # nocov start
      # ---- Multilevel yhat/ypred ----
      lavsamplestats <- object$lavsamplestats

      sample_yhat_ml <- function(xx) {
        lavmodel_x <- lavaan::lav_model_set_parameters(lavmodel, xx)
        lavimplied <- lavaan::lav_model_implied(lavmodel_x)
        mom <- ml_moments(lavmodel_x, lavsamplestats)
        # Loadings that predict an observed outcome from its regressors
        LAMBDA <- lavaan___lav_model_lambda(lavmodel = lavmodel_x)
        nmat <- lavmodel_x@nmat

        out <- vector("list", nG)
        names(out) <- group_labels

        for (g in seq_len(nG)) {
          b_w <- (g - 1) * nlevels + 1 # within block
          b_b <- (g - 1) * nlevels + 2 # between block
          Lp <- lavdata@Lp[[g]]
          cl <- Lp$cluster.idx[[2]]
          ov.idx <- Lp$ov.idx
          n_obs <- nrow(y[[g]])
          p <- ncol(y[[g]])

          dr <- draw_ml_group(
            y[[g]],
            Lp,
            lavimplied,
            mom,
            lavmodel_x,
            g,
            plan = ml_plans[[g]]
          )
          eta_w_c <- sweep(dr$eta_w, 2, mom$eeta[[b_w]])
          yhat_w <- sweep(tcrossprod(eta_w_c, LAMBDA[[b_w]]), 2, dr$mu_w, "+")
          # The cluster's own between values u stay in both predictions. They
          # hold its random intercepts, which are between-level residuals and
          # so have no latent variable.
          if (add_noise) {
            mm_w <- seq_len(nmat[b_w]) + cumsum(c(0, nmat))[b_w]
            glist_w <- lavmodel_x@GLIST[mm_w]
            yhat_w <- yhat_w +
              draw_residuals(
                n_obs,
                glist_w$theta,
                glist_w$psi,
                lavmodel_x,
                b_w
              )
          }
          yhat <- matrix(0, n_obs, p)
          yhat[, ov.idx[[1]]] <- yhat_w +
            dr$u[cl, , drop = FALSE] %*% t(dr$A)
          # A between-only variable is predicted from its regressors, and only
          # "ypred" has a new residual for it.
          z_pos <- dr$z_pos
          if (length(z_pos) > 0L) {
            eta_b_c <- sweep(dr$eta_b, 2, mom$eeta[[b_b]])
            z_hat <- sweep(tcrossprod(eta_b_c, LAMBDA[[b_b]]), 2, dr$mu_b, "+")
            if (add_noise) {
              mm_b <- seq_len(nmat[b_b]) + cumsum(c(0, nmat))[b_b]
              glist_b <- lavmodel_x@GLIST[mm_b]
              z_hat <- z_hat +
                draw_residuals(
                  Lp$nclusters[[2]],
                  glist_b$theta,
                  glist_b$psi,
                  lavmodel_x,
                  b_b
                )
            }
            yhat[, ov.idx[[2]][z_pos]] <- z_hat[cl, z_pos, drop = FALSE]
          }

          cn <- colnames(y[[g]])
          if (is.null(cn)) {
            cn <- lavdata@ov.names[[g]]
          }
          colnames(yhat) <- cn
          out[[g]] <- yhat
        }

        if (nG == 1L) {
          out <- out[[1L]]
        } else {
          out <- do.call(
            rbind,
            Map(
              function(g, df) data.frame(group = rep(g, nrow(df)), df),
              names(out),
              out
            )
          )
        }
        rownames(out) <- NULL
        out
      }

      what <- if (add_noise) "predicted values" else "fitted values"
      out <- lapply_progress(
        nsamp,
        function(i) sample_yhat_ml(x_samp[i, ]),
        paste0("Sampling ", what),
        paste0(
          "Obtained ",
          hl_count(nsamp),
          if (nsamp == 1) " draw" else " draws",
          " of the ",
          what
        )
      )
    } else {
      # nocov end
      # ---- Single-level yhat/ypred ----
      sample_yhat <- function(xx) {
        GLIST <- get_SEM_param_matrix(xx, lavmodel)
        out <- vector("list", nG)
        names(out) <- group_labels

        for (g in seq_len(nG)) {
          glist <- GLIST[[g]]
          Lambda <- glist$lambda
          Psi <- glist$psi
          Theta <- glist$theta
          B <- glist$beta
          alpha <- glist$alpha
          nu <- glist$nu
          dummy <- dummy_lv_idx(lavmodel, g)

          if (is.null(alpha)) {
            alpha <- rep(0, ncol(Lambda))
          }
          if (is.null(nu)) {
            nu <- rep(0, nrow(Lambda))
          }

          if (is.null(B)) {
            Phi <- Psi
            front <- Lambda
          } else {
            IminB_inv <- solve(diag(nrow(B)) - B)
            Phi <- IminB_inv %*% Psi %*% t(IminB_inv)
            front <- Lambda %*% IminB_inv
          }

          Sigmay_inv <- solve(front %*% Psi %*% t(front) + Theta)
          PhiLtSinv <- Phi %*% t(Lambda) %*% Sigmay_inv

          # Posterior draw of eta | y, theta, centring by the implied mean
          # (or the saturated means when no mean structure exists)
          alpha_vec <- eta_intercepts(alpha, glist, front, dummy, ybar_fit[[g]])
          mu_y <- if (!is.null(glist$nu)) {
            as.numeric(glist$nu + front %*% alpha_vec)
          } else {
            ybar_fit[[g]]
          }
          yc <- sweep(y[[g]], 2L, mu_y)
          eeta <- if (is.null(B)) alpha_vec else IminB_inv %*% alpha_vec
          gx <- gamma_x(glist, x_exo, g)
          if (!is.null(gx)) {
            eta_x <- if (is.null(B)) gx else tcrossprod(gx, IminB_inv)
            yc <- yc - tcrossprod(eta_x, Lambda)
          }
          mu_eta <- t(as.numeric(eeta) + PhiLtSinv %*% t(yc))
          if (!is.null(gx)) {
            mu_eta <- mu_eta + eta_x
          }
          V_eta <- Phi - PhiLtSinv %*% Lambda %*% Phi
          eta_draw <- draw_eta(
            mu_eta,
            V_eta,
            y[[g]],
            dummy,
            attr(glist, "composite_idx")
          )
          n_obs <- nrow(mu_eta)

          # An observed endogenous variable carried as a dummy latent variable
          # is predicted from its regressors rather than copied from the data.
          ydum <- lavmodel@ov.y.dummy.lv.idx[[g]]
          if (length(ydum) > 0L) {
            pred <- matrix(alpha_vec[ydum], n_obs, length(ydum), byrow = TRUE)
            if (!is.null(B)) {
              pred <- pred + tcrossprod(eta_draw, B[ydum, , drop = FALSE])
            }
            if (!is.null(gx)) {
              pred <- pred + gx[, ydum, drop = FALSE]
            }
            eta_draw[, ydum] <- pred
          }

          # yhat = nu + Lambda eta = mu_y + Lambda (eta - E(eta))
          nu_eff <- mu_y - as.numeric(front %*% alpha_vec)
          yhat <- sweep(tcrossprod(eta_draw, Lambda), 2, nu_eff, "+")

          # Residual noise for ypred
          if (add_noise) {
            yhat <- yhat +
              draw_residuals(
                n_obs,
                Theta,
                Psi,
                lavmodel,
                g,
                singular = !is.null(attr(glist, "composite_idx"))
              )
          }

          out[[g]] <- yhat
        }

        if (nG == 1L) {
          cn <- colnames(y[[1L]])
          if (is.null(cn)) {
            cn <- lavdata@ov.names[[1L]]
          }
          colnames(out[[1L]]) <- cn
          out <- out[[1L]]
        } else {
          out <- do.call(
            rbind,
            Map(
              function(g, df) data.frame(group = rep(g, nrow(df)), df),
              names(out),
              out
            )
          )
          cn <- colnames(y[[1L]])
          if (is.null(cn)) {
            cn <- lavdata@ov.names[[1L]]
          }
          colnames(out)[-1] <- cn
        }
        rownames(out) <- NULL
        out
      }

      what <- if (add_noise) "predicted values" else "fitted values"
      out <- lapply_progress(
        nsamp,
        function(i) sample_yhat(x_samp[i, ]),
        paste0("Sampling ", what),
        paste0(
          "Obtained ",
          hl_count(nsamp),
          if (nsamp == 1) " draw" else " draws",
          " of the ",
          what
        )
      )
    }

    # ---- type = "ymis": Missing data imputation ----
  } else if (type == "ymis") {
    # nocov start
    # For each posterior draw of model parameters, compute the model-implied
    # covariance Sigma(theta) and mean mu(theta), then draw missing values
    # from their conditional distribution given observed values:
    #   y_mis | y_obs, theta ~ N(mu_cond, Sigma_cond)
    nlevels <- lavdata@nlevels

    sample_ymis <- function(xx) {
      lavmodel_x <- lavaan::lav_model_set_parameters(lavmodel, xx)
      lavimplied <- lavaan::lav_model_implied(lavmodel_x)

      out <- vector("list", nG)
      names(out) <- group_labels

      for (g in seq_len(nG)) {
        yg <- y[[g]]

        if (nlevels > 1L) {
          # nocov start
          # Two-level: draw the missing values jointly with each cluster's
          # between values (see draw_ml_group())
          mom <- ml_moments(lavmodel_x, object$lavsamplestats)
          out[[g]] <- draw_ml_group(
            yg,
            lavdata@Lp[[g]],
            lavimplied,
            mom,
            lavmodel_x,
            g,
            plan = ml_plans[[g]]
          )$y
          next
        } # nocov end

        if (!anyNA(yg)) {
          out[[g]] <- yg
          next
        }

        mom_g <- implied_block_moments(
          lavimplied,
          g,
          lavmodel,
          object$lavsamplestats
        )
        Sigma_y <- mom_g$cov
        mu_y <- if (!is.null(mom_g$mean)) {
          as.numeric(mom_g$mean)
        } else {
          # No mean structure: draw from the saturated-mean posterior
          # N(ybar, Sigma / n) of the fitted data, matching
          # sampling(type = "observed") when the means are marginalised.
          mu_fit <- ybar_fit[[g]]
          if (marginalised_means_active(lavmodel)) {
            shift <- draw_marginalised_mean_shift(
              Sigma_y,
              object$lavsamplestats@x.idx[[g]],
              nrow(lavdata@X[[g]])
            )
            if (!is.null(shift)) {
              mu_fit <- mu_fit + shift
            }
          }
          mu_fit
        }

        # Under conditional.x the covariates are not in yg. They come last in
        # the joint moments, so the imputation can condition on them.
        x_g <- if (isTRUE(lavmodel@conditional.x)) x_exo[[g]]
        yx <- impute_conditional_normal(cbind(yg, x_g), mu_y, Sigma_y)
        out[[g]] <- yx[, seq_len(ncol(yg)), drop = FALSE]
      }

      if (ymis_only) {
        # Return only the imputed cells as a named vector: "varname[rowindex]"
        row_offset <- 0L
        imp_list <- vector("list", nG)
        for (g in seq_len(nG)) {
          yg_orig <- y[[g]]
          var_nms <- colnames(yg_orig)
          if (is.null(var_nms)) {
            var_nms <- lavdata@ov.names[[g]]
          }
          na_pos <- which(is.na(yg_orig), arr.ind = TRUE)
          na_pos <- na_pos[order(na_pos[, 1L], na_pos[, 2L]), , drop = FALSE]
          if (nrow(na_pos) == 0L) {
            imp_list[[g]] <- numeric(0L)
          } else {
            vals <- out[[g]][na_pos]
            nms <- paste0(
              var_nms[na_pos[, 2L]],
              "[",
              na_pos[, 1L] + row_offset,
              "]"
            )
            names(vals) <- nms
            imp_list[[g]] <- vals
          }
          row_offset <- row_offset + nrow(yg_orig)
        }
        return(do.call(c, imp_list))
      }

      if (nG == 1L) {
        cn <- colnames(y[[1L]])
        if (is.null(cn)) {
          cn <- lavdata@ov.names[[1L]]
        }
        colnames(out[[1L]]) <- cn
        out <- out[[1L]]
      } else {
        out <- do.call(
          rbind,
          Map(
            function(g, df) data.frame(group = rep(g, nrow(df)), df),
            names(out),
            out
          )
        )
      }
      rownames(out) <- NULL
      out
    }

    out <- lapply_progress(
      nsamp,
      function(i) sample_ymis(x_samp[i, ]),
      "Imputing missing values",
      paste0(
        "Obtained ",
        hl_count(nsamp),
        if (nsamp == 1) " draw" else " draws",
        " of the missing values"
      )
    )
  } # nocov end

  if (is_binary_fit(object) && !is.null(newdata)) {
    nobs_out <- list(nrow(newdata))
  }
  prediction_result(out, type, nobs_out, summary)
}

prediction_result <- function(out, type, nobs_out, summary) {
  attr(out, "nobs") <- nobs_out
  attr(out, "type") <- type
  out <- structure(out, class = "predict.inlavaan_internal")
  if (isTRUE(summary)) {
    return(base::summary(out))
  }
  out
}

#' @exportS3Method print predict.inlavaan_internal
#' @keywords internal
print.predict.inlavaan_internal <- function(
  x,
  n = 10L,
  nd = 3L,
  ...
) {
  type <- attr(x, "type")
  cat("Predicted values from an INLAvaan model")
  if (!is.null(type)) {
    cat(sprintf(" (type = \"%s\")", type))
  }
  cat("\n")
  cat("Number of draws:", length(x), "\n")
  cat("First sample:\n")

  first <- x[[1L]]

  # Named vector (ymis_only output)
  if (is.numeric(first) && !is.matrix(first) && !is.data.frame(first)) {
    # nocov start
    n_total <- length(first)
    if (n_total > n) {
      print(first[seq_len(n)], digits = nd)
      cat(col_muted(paste0(
        "# ",
        symbol$info,
        " ",
        n_total - n,
        " more value",
        if (n_total - n == 1L) "" else "s",
        "\n"
      )))
      cat(col_muted(paste0(
        "# ",
        symbol$info,
        " Use `summary()` to see summary statistics\n"
      )))
    } else {
      print(first, digits = nd)
    }
    return(invisible(x))
  } # nocov end

  # Matrix / data frame output
  nr <- nrow(first)
  if (!is.null(nr) && nr > n) {
    print(as.data.frame(first[seq_len(n), , drop = FALSE]), digits = nd)
    cat(col_muted(paste0(
      "# ",
      symbol$info,
      " ",
      nr - n,
      " more row",
      if (nr - n == 1L) "" else "s",
      "\n"
    )))
    cat(col_muted(paste0(
      "# ",
      symbol$info,
      " Use `summary()` to see summary statistics\n"
    )))
  } else {
    print(as.data.frame(first), digits = nd)
  }
  invisible(x)
}

#' @exportS3Method summary predict.inlavaan_internal
#' @keywords internal
summary.predict.inlavaan_internal <- function(object, ...) {
  is_group <- FALSE
  if (!is.null(names(object[[1]])[1])) {
    is_group <- names(object[[1]])[1] == "group" &&
      is.character(object[[1]][, 1])
  }

  if (is_group) {
    # Remove the group column, assuming it's always the first column
    group_id <- object[[1]][, 1]
    object <- lapply(object, function(df) as.matrix(df[-1]))
  } else {
    group_id <- NULL
  }
  # simplify2array() would drop the dimensions of one case and one variable
  first <- as.matrix(object[[1L]])
  arr <- array(
    unlist(lapply(object, as.matrix), use.names = FALSE),
    c(dim(first), length(object)),
    c(dimnames(first) %||% list(NULL, NULL), list(NULL))
  )
  as_first <- function(x) matrix(x, nrow(first), dimnames = dimnames(first))

  Mean <- apply(arr, c(1, 2), mean)
  SD <- apply(arr, c(1, 2), sd)
  # A person can have no draws (see binary_predict_lv())
  Q <- apply(arr, c(1, 2), function(x) {
    if (anyNA(x)) rep(NA_real_, 3L) else quantile(x, c(0.025, 0.5, 0.975))
  })
  Mode <- apply(arr, c(1, 2), function(x) {
    if (length(x) < 2L || anyNA(x)) {
      return(NA_real_)
    }
    d <- density(x)
    d$x[which.max(d$y)]
  })

  res <- list(
    group_id = group_id,
    Mean = Mean,
    SD = SD,
    `2.5%` = as_first(Q[1, , ]),
    `50%` = as_first(Q[2, , ]),
    `97.5%` = as_first(Q[3, , ]),
    Mode = Mode
  )
  structure(res, class = "summary.predict.inlavaan_internal")
}

#' @exportS3Method print summary.predict.inlavaan_internal
#' @keywords internal
print.summary.predict.inlavaan_internal <- function(
  x,
  stat = "Mean",
  n = 10L,
  nd = 3L,
  ...
) {
  cat(paste0(stat, " of predicted values from an INLAvaan model\n\n"))
  mat <- x[[stat]]
  nr <- nrow(mat)
  if (!is.null(nr) && nr > n) {
    print(as.data.frame(mat[seq_len(n), , drop = FALSE]), digits = nd)
    cat(col_muted(paste0(
      "# ",
      symbol$info,
      " ",
      nr - n,
      " more row",
      if (nr - n == 1L) "" else "s",
      "\n"
    )))
  } else {
    print(as.data.frame(mat), digits = nd)
  }
}

# #' @exportS3Method plot predict.inlavaan_internal
# #' @keywords internal
# plot.predict.inlavaan_internal <- function(x, nrow = NULL, ncol = NULL, ...) {
#   summ <- summary(x)
#   nobs <- attr(x, "nobs")
#   nG <- length(nobs)
#   groups <- rep(seq_len(nG), times = nobs)
#
#   means <- summ$Mean
#   score <- rowSums(means)
#   ranks <- order(score, decreasing = TRUE)
#   summ <- lapply(summ, function(mat) cbind(group = groups, mat))
#
#   plot_df <-
#     bind_rows(lapply(summ, function(x) {
#       as.data.frame(x) |>
#         rownames_to_column("id")
#     }), .id = "statistic") |>
#     pivot_longer(-c(statistic, id, group), names_to = "var", values_to = "val") |>
#     pivot_wider(names_from = statistic, values_from = val) |>
#     mutate(
#       id = factor(id, levels = ranks),
#       group = factor(group, labels = attr(x, "group.label"))
#     )
#
#   if (nG > 1L) {
#     browser()
#     p <-
#       ggplot(plot_df) +
#       geom_pointrange(aes(x = id, y = Mean, ymin = `2.5%`, ymax = `97.5%`, col = group), size = 0)
#   } else {
#     p <-
#       ggplot(plot_df) +
#       geom_pointrange(aes(x = id, y = Mean, ymin = `2.5%`, ymax = `97.5%`), size = 0)
#   }
#
#   p +
#     facet_wrap(~ var, nrow = nrow, ncol = ncol) +
#     theme_minimal() +
#     theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1, size = 5)) +
#     labs(x = "Individual ID", y = "Value")
#
# }

#' Posterior Predictions for INLAvaan Models
#'
#' Compute posterior predictions from a fitted \code{INLAvaan} model,
#' including latent variable scores, predicted observed values, and imputed
#' missing data.
#'
#' @param object An object of class [INLAvaan].
#' @param type Character string specifying the type of prediction:
#'   \describe{
#'     \item{\code{"lv"}}{(default) Posterior draws of latent variable scores
#'       \eqn{\eta | y, \theta}. A composite (\code{<~}) score is the weighted
#'       sum of its indicators (centred without a mean structure).}
#'     \item{\code{"yhat"}, \code{"ov"}}{Predicted means for observed variables
#'       \eqn{E(y | \eta, \theta) = \nu + \Lambda \eta}; no residual noise. An
#'       observed outcome is predicted from its regressors, and an indicator of
#'       a composite from the composite.}
#'     \item{\code{"ypred"}, \code{"ydist"}}{Predicted observed values including
#'       residual noise \eqn{y = \nu + \Lambda \eta + \varepsilon},
#'       \eqn{\varepsilon \sim N(0, \Theta)}, with the residual variances that
#'       \code{lavInspect(fit, "theta")} reports (observed outcomes included,
#'       observed covariates excluded), except that the drawn indicators of a
#'       composite keep its weighted sum.}
#'     \item{\code{"ymis"}, \code{"ovmis"}}{Imputed values for missing
#'       observations, drawn from the conditional distribution
#'       \eqn{y_{mis} | y_{obs}, \theta}. Imputation assumes data are missing at
#'       random (MAR). Models with a mean structure use the implied mean at each
#'       draw. Models without a mean structure draw means from the
#'       saturated-mean posterior \eqn{N(\bar{y}, \Sigma / n)} of the fitted
#'       data at each draw.}
#'   }
#' @param newdata An optional data frame of new observations. If supplied,
#'   predictions are computed for \code{newdata} rather than the original
#'   training data. For \code{type = "ymis"} (and \code{"ovmis"}), any
#'   missing-data pattern is supported under the assumptions that values are
#'   missing at random (MAR) and the new rows come from the same population as
#'   the fitted data. For a two-level model \code{newdata} must hold the cluster
#'   variable (and the group variable of a multigroup fit), and its clusters are
#'   scored with the fitted parameters. For a fit with
#'   \code{latent_centring = TRUE}, \code{newdata} is in the original long
#'   format, and only the scores in it inform the effects of its people.
#' @param level Integer; for \code{type = "lv"} in two-level models, specifies
#'   whether level 1 or level 2 latent variables are desired. The default is
#'   \code{1L}, or \code{2L} for a fit with \code{latent_centring = TRUE}, where
#'   level 2 is the mean (and random slope) of each person and level 1 the
#'   deviations from the mean.
#'   Other types ignore it: for two-level models, \code{"yhat"} and
#'   \code{"ypred"} give the total within plus between prediction. Both keep the
#'   effects of the row's own cluster, drawn jointly given its data, so only the
#'   residuals of \code{"ypred"} are new. For any other random-slope model
#'   (see [inlavaan()]) they are available on the closed-form route only,
#'   and each level 2 latent variable of \code{"lv"}, slopes included, is drawn
#'   on its own, so its draws are independent given the parameters. Level 1
#'   values are then conditional means.
#' @param nsamp Integer; number of posterior samples to use for prediction.
#'   Defaults to \code{1000}.
#' @param ymis_only Logical; only applies when \code{type = "ymis"}. When
#'   \code{TRUE}, returns only the imputed values as a named numeric vector per
#'   sample (names of the form \code{"varname[rowindex]"}, matching the blavaan
#'   convention). When \code{FALSE} (default), returns the full data matrix with
#'   missing values filled in.
#' @param summary Logical. When \code{TRUE}, collapse the posterior draws with
#'   \code{summary()} and return summary statistics (mean, SD, quantiles, mode)
#'   instead of the raw draws -- equivalent to calling
#'   \code{summary(predict(object, ...))} but without materialising the
#'   intermediate draws object. Default \code{FALSE}.
#' @param horizon Positive integer, for a fit with \code{latent_centring =
#'   TRUE} (see [inlavaan()]). Forecasts this many occasions after the last
#'   complete one of each person, in rows named \code{ID[time]}. The default
#'   type is then \code{"ypred"}. Use \code{"yhat"} for the expected scores.
#' @param ... Currently unused.
#'
#' @returns A list of \code{nsamp} posterior draws, each a matrix (or data
#'   frame, for multiple groups) with rows corresponding to cases and columns
#'   to variables or latent factors. When \code{summary = TRUE}, instead
#'   returns a \code{summary.predict.inlavaan_internal} object with the
#'   posterior mean, SD, quantiles, and mode for each case/variable.
#'
#' @examples
#' \donttest{
#' HS.model <- "
#'   visual  =~ x1 + x2 + x3
#'   textual =~ x4 + x5 + x6
#'   speed   =~ x7 + x8 + x9
#' "
#' utils::data("HolzingerSwineford1939", package = "lavaan")
#' fit <- acfa(HS.model, HolzingerSwineford1939, std.lv = TRUE, nsamp = 100,
#'             test = "none", silent = TRUE)
#'
#' # Posterior latent variable scores
#' lv_scores <- predict(fit)
#' head(lv_scores)
#'
#' # Predicted observed variable means
#' yhat <- predict(fit, type = "yhat")
#' head(yhat)
#'
#' # Point estimates only, skipping the manual summary() step
#' predict(fit, type = "yhat", summary = TRUE)
#' }
#'
#' @seealso [sampling()], [simulate()], [summary()]
#'
#' @name predict
#' @rdname predict
#' @aliases predict,INLAvaan-method
#' @export
setMethod(
  "predict",
  "INLAvaan",
  function(
    object,
    type = c("lv", "yhat", "ov", "ypred", "ydist", "ymis", "ovmis"),
    newdata = NULL,
    level = 1L,
    nsamp = 1000,
    ymis_only = FALSE,
    summary = FALSE,
    horizon = NULL,
    ...
  ) {
    if (missing(type) && !is.null(horizon)) {
      type <- "ypred"
    }
    type <- match.arg(type)
    int <- object@external$inlavaan_internal
    if (missing(level) && !is.null(latent_ar_spec(int))) {
      level <- 2L
    }
    predict.inlavaan_internal(
      int,
      type = type,
      newdata = newdata,
      level = level,
      nsamp = nsamp,
      ymis_only = ymis_only,
      summary = summary,
      horizon = horizon,
      ...
    )
  }
)
