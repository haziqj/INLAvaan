# The model side of binary factor models (see R/binary-kernels.R for the
# likelihood): which calls take this route, what the model may hold, the
# parameter table, and the marginals and draws of the standardised loadings.

## ----- Which calls are binary factor models ----------------------------------

# The reasons why a call with ordinal data cannot be fitted as a binary factor
# model, as cli bullets in the environment `env`, or an empty vector. `rows` is
# the table of model rows, `ordinal_vars` the variables that the call marks as
# ordinal, and `arg` reads an argument of lavaan. What the syntax cannot show
# is left to check_binary_model().
binary_refusals <- function(rows, data, ordinal_vars, arg, env) {
  latent <- unique(rows$lhs[rows$op == "=~"])
  items <- setdiff(unique(rows$rhs[rows$op == "=~"]), latent)
  out <- character(0)
  if (length(latent) == 0L || any(rows$op %in% c("<~", "~", "~1", "~*~"))) {
    out <- c(
      out,
      "x" = "The model must be a factor model: factors with {.code =~}, and no
             regressions, composites, intercepts or scaling factors."
    )
  }
  if (!is.data.frame(data) && !is.matrix(data)) {
    out <- c(out, "x" = "The raw data are needed, in {.arg data}.")
  } else {
    data <- as.data.frame(data)
    env$not_ordinal <- setdiff(items, ordinal_vars)
    if (length(env$not_ordinal) > 0L) {
      out <- c(
        out,
        "x" = "{.var {not_ordinal}} {?is/are} not in {.arg ordered}, and a
               model with both kinds of items is not supported."
      )
    }
    n_cat <- vapply(
      data[intersect(items, names(data))],
      function(v) length(unique(v[!is.na(v)])),
      integer(1)
    )
    env$not_binary <- names(n_cat)[n_cat != 2L]
    if (length(env$not_binary) > 0L) {
      out <- c(
        out,
        "x" = "{.var {not_binary}} {?does/do} not have two categories."
      )
    }
  }
  given <- c(
    "groups" = !is.null(arg("group")),
    "clusters" = !is.null(arg("cluster")),
    "sampling weights" = !is.null(arg("sampling.weights")),
    "the theta parameterisation" = identical(
      tolower(arg("parameterization") %||% "delta"),
      "theta"
    )
  )
  env$not_yet <- names(given)[given]
  if (length(env$not_yet) > 0L) {
    out <- c(out, "x" = "The call asks for {not_yet}.")
  }
  out
}

# The link (lavaan's argument `link`), the inner integral and its nodes of a
# call. `inner` is NULL until check_binary_model() knows the number of factors.
binary_options <- function(lavargs, inner_int, inner_nodes) {
  keys <- arg_key(lavaan_arg_names(names(lavargs)))
  link <- lavargs[keys %in% "link"]
  link <- if (length(link) > 0L) tolower(link[[1L]]) else "default"
  link <- check_choice(link, c("default", "probit", "logit"), "link")
  if (!is.null(inner_int)) {
    inner_int <- check_choice(
      inner_int,
      c("quadrature", "laplace", "sn", "esn"),
      "inner_int"
    )
  }
  if (!is.null(inner_nodes)) {
    if (
      !is.numeric(inner_nodes) ||
        length(inner_nodes) != 1L ||
        !isTRUE(inner_nodes >= 11 && inner_nodes == round(inner_nodes))
    ) {
      cli_abort(
        "{.arg inner_nodes} must be a whole number of at least 11.",
        call = NULL
      )
    }
  }
  list(
    link = if (link == "logit") "logit" else "probit",
    inner = inner_int,
    nodes = inner_nodes
  )
}

# What a fit keeps of these options
binary_record <- function(bin) {
  list(
    link = bin$link,
    inner = bin$inner,
    nodes = if (bin$inner == "quadrature") {
      bin$grid$points
    } else if (bin$inner != "laplace") {
      bin$alt$nodes
    }
  )
}

# The arguments that make lavaan build a binary factor model. lavaan only
# builds the model and codes the data, and its pairwise estimator needs the
# least set-up for this. Under missing = "ml" the rows with a missing item
# stay, and the kernel leaves the missing items out.
binary_lavaan_args <- function(lavargs) {
  keys <- arg_key(lavaan_arg_names(names(lavargs)))
  missing_req <- lavargs[keys %in% "missing"]
  lavargs <- lavargs[
    !keys %in% c("missing", "estimator", "parameterization", "link")
  ]
  missing_req <- if (length(missing_req) > 0L) tolower(missing_req[[1L]])
  use_all <- c("ml", "fiml", "ml.x", "fiml.x", "direct", "available.cases")
  if (is.null(missing_req) || missing_req %in% c("default", "listwise")) {
    lavargs$missing <- "listwise"
  } else if (missing_req %in% use_all) {
    lavargs$missing <- "available.cases"
  } else {
    cli_abort(
      c(
        "{.code missing = \"{missing_req}\"} is not available for binary
         items.",
        "i" = "Use {.val ml} or {.val listwise}."
      ),
      class = "inlavaan_binary_scope",
      call = NULL
    )
  }
  lavargs$estimator <- "PML"
  lavargs$parameterization <- "delta"
  lavargs$test <- "none"
  lavargs
}

# Stop when the model that lavaan built is not one that the kernel fits.
# Returns the options of binary_options(), with the inner integral chosen.
check_binary_model <- function(fit0, opts) {
  lavmodel <- fit0@Model
  lavdata <- fit0@Data
  glist <- lavmodel@GLIST
  mats <- names(glist)
  free_at <- function(name) lavmodel@m.free.idx[[match(name, mats)]]
  stop_scope <- function(...) {
    cli_abort(
      c("INLAvaan cannot fit this model of binary items.", ...),
      class = c("inlavaan_binary_scope", "inlavaan_ordinal"),
      call = NULL,
      .envir = parent.frame()
    )
  }
  nlev <- lavdata@ov$nlev
  if (
    lavdata@ngroups != 1L ||
      lavdata@nlevels != 1L ||
      length(nlev) == 0L ||
      any(nlev != 2L) ||
      any(lavdata@ov$exo == 1L) ||
      !is.null(lavdata@weights[[1L]]) ||
      "beta" %in% mats ||
      lavmodel@parameterization != "delta"
  ) {
    stop_scope(
      "i" = "The model must be a factor model with binary items only, one
             group, one level and no covariates."
    )
  }
  if (isTRUE(lavmodel@ceq.simple.only) || isTRUE(lavmodel@eq.constraints)) {
    stop_scope("x" = "It has equality constraints.")
  }
  if (any(fit0@ParTable$op %in% c("<", ">"))) {
    stop_scope("x" = "It has inequality constraints.")
  }
  on_factor <- glist$lambda != 0
  on_factor[free_at("lambda")] <- TRUE
  q <- ncol(glist$lambda)
  if (nrow(glist$lambda) < 2L || any(rowSums(on_factor) != 1L)) {
    stop_scope(
      "x" = "Each item must load on exactly one factor. Cross-loadings and
             bifactor models are not supported yet."
    )
  }
  if (is.null(opts$inner)) {
    opts$inner <- if (q <= binary_max_factors) "quadrature" else "esn"
  }
  if (opts$inner == "quadrature" && q > binary_max_factors) {
    stop_scope(
      "x" = "It has {q} factors, and quadrature takes at most
             {binary_max_factors}.",
      "i" = "Use {.code inner_int = \"esn\"}, which is experimental."
    )
  }
  if (opts$inner != "quadrature" && anyNA(lavdata@X[[1L]])) {
    stop_scope(
      "x" = "{.code inner_int = \"{opts$inner}\"} needs complete data.",
      "i" = "Leave out {.arg missing}, or use
             {.code inner_int = \"quadrature\"}."
    )
  }
  diag_psi <- which(row(glist$psi) == col(glist$psi))
  if (any(free_at("psi") %in% diag_psi) || any(diag(glist$psi) != 1)) {
    stop_scope(
      "x" = "The variances of the factors must be 1.",
      "i" = "Add {.code std.lv = TRUE} to the call."
    )
  }
  off_theta <- glist$theta[row(glist$theta) != col(glist$theta)]
  if (length(free_at("theta")) > 0L || any(off_theta != 0)) {
    stop_scope("x" = "It has residual covariances between the items.")
  }
  if (length(free_at("delta")) > 0L || any(glist$delta != 1)) {
    stop_scope("x" = "It has scaling factors other than 1.")
  }
  if (opts$inner == "laplace") {
    cli_warn(
      c(
        "{.code inner_int = \"laplace\"} is for comparison only.",
        "i" = "Its estimates can be far off with few items for each factor,
               however large the sample. Use {.val quadrature}."
      ),
      class = "inlavaan_binary_laplace"
    )
  }
  if (q > binary_max_factors && opts$inner == "esn") {
    inform_msg(c(
      "i" = "Models of binary items with more than {binary_max_factors} factors
             are experimental and slow."
    ))
  }
  opts
}

# The fit measures of `test_req` that a model of binary items does not have,
# as a named vector of reasons. Asked for by name, they give a warning.
binary_skip_tests <- function(test_req, test, silent = FALSE) {
  gone <- intersect(test_req, c("ppp", "dic"))
  if (any(gone %in% test)) {
    cli_warn(
      c(
        "Dropping {.val {intersect(gone, test)}} from {.arg test}: not
         available for binary items.",
        "i" = "Use {.fn loo} or {.fn compare}."
      ),
      class = "inlavaan_binary_test"
    )
  }
  stats::setNames(
    rep("Not available for a model of binary items.", length(gone)),
    gone
  )
}

## ----- Parameter table -------------------------------------------------------

# The free loadings of a binary factor model are the correlations of the latent
# responses with their factors. They lie in (-1, 1), and the fit holds them as
# angles (lambda = sin(phi)), because the posterior of a strong loading does
# not vanish at 1. Their class is "lambda_std". The default prior of a loading,
# normal(0,10), becomes beta(1,1), the uniform prior on (-1, 1). Any other
# normal prior is cut to (-1, 1). lavaan can start a loading beyond 1, so the
# start values are held within the sine of 1.3.
binary_partable <- function(pt) {
  rows <- which(pt$mat %in% "lambda" & pt$free > 0L)
  pt$mat[rows] <- "lambda_std"
  prior <- gsub("\\s", "", pt$prior[rows])
  pt$prior[rows][prior %in% formals_prior("lambda")] <- "beta(1,1)"
  bad <- grepl("^gamma", prior)
  if (any(bad)) {
    cli_abort(
      c(
        "The loading of a binary item cannot have a {.code gamma} prior.",
        "x" = "{.code {pt$names[rows][bad]}}.",
        "i" = "Use {.code beta(a, b)} on (-1, 1), or {.code normal(m, s)}."
      ),
      class = "inlavaan_prior_scale",
      call = NULL
    )
  }
  funcs <- partable_transform_funcs("lambda_std")
  for (nm in names(funcs)) {
    pt[[nm]][rows] <- rep(list(funcs[[nm]]), length(rows))
  }
  start <- pmax(pmin(pt$start[rows], sin(1.3)), -sin(1.3))
  pt$parstart[rows] <- asin(start)
  pt
}

# The default prior string of a parameter type, without spaces
formals_prior <- function(type) {
  gsub("\\s", "", priors_for()[[type]])
}

## ----- Marginals of the angles -----------------------------------------------

# The marginal of an angle is a skew-normal cut to (-pi / 2, pi / 2). These are
# its quantiles.
qsnorm_angle <- function(p, xi, omega, alpha) {
  lo <- psnorm(-pi / 2, xi, omega, alpha)
  hi <- psnorm(pi / 2, xi, omega, alpha)
  out <- qsnorm(lo + p * (hi - lo), xi, omega, alpha)
  pmax(pmin(out, pi / 2), -pi / 2)
}

# The summary and the density of a standardised loading, as
# post_marg_skewnorm() gives them for the other parameters. A cut skew-normal
# can keep a small density at pi / 2, and the change to the loading divides it
# by cos(phi), which is zero there. That spike holds almost no mass and is not
# in the posterior, so the density is kept from rising again beyond its peak.
post_marg_angle <- function(xi, omega, alpha, n = 400L) {
  probs <- c(0.025, 0.25, 0.5, 0.75, 0.975)
  ends <- c(max(-pi / 2, xi - 10 * omega), min(pi / 2, xi + 10 * omega))
  gl <- .gauss_legendre(24L)
  breaks <- seq(ends[1L], ends[2L], length.out = 17L)
  half <- diff(breaks) / 2
  phi <- rep(breaks[-17L] + half, each = 24L) + rep(half, each = 24L) * gl$nodes
  wt <- rep(half, each = 24L) * gl$weights * dsnorm(phi, xi, omega, alpha)
  wt <- wt / sum(wt)
  lam_mean <- sum(wt * sin(phi))
  lam_sd <- sqrt(sum(wt * (sin(phi) - lam_mean)^2))

  # The density on a grid of angles, off the ends
  q_ends <- qsnorm_angle(c(1e-5, 1 - 1e-5), xi, omega, alpha)
  q_ends <- pmax(pmin(q_ends, pi / 2 - 0.01), -pi / 2 + 0.01)
  grid <- seq(q_ends[1L], q_ends[2L], length.out = n)
  y <- dsnorm(grid, xi, omega, alpha) / cos(grid)
  i <- seq_len(n - 2L) + 1L
  peaks <- i[y[i] >= y[i - 1L] & y[i] >= y[i + 1L]]
  top <- if (length(peaks) > 0L) peaks[which.max(y[peaks])] else which.max(y)
  y[top:n] <- cummin(y[top:n])
  y[top:1L] <- cummin(y[top:1L])
  x <- sin(grid)
  area <- sum((y[-1L] + y[-n]) / 2 * diff(x))

  res <- c(
    lam_mean,
    lam_sd,
    sin(qsnorm_angle(probs, xi, omega, alpha)),
    x[top]
  )
  names(res) <- c("Mean", "SD", "2.5%", "25%", "50%", "75%", "97.5%", "Mode")
  list(summary = res, pdf_data = data.frame(x = x, y = y / area))
}

# Draws of the angles, cut to (-pi / 2, pi / 2) as their marginals are. `theta`
# holds draws with the marginals `sn`, one column for each free parameter. A
# draw keeps its rank, so the copula does not change.
cut_angle_draws <- function(theta, sn, pt) {
  mat <- pt$mat[pt$free > 0L & !duplicated(pt$free)]
  for (j in which(mat %in% "lambda_std")) {
    s <- as.numeric(sn[j, c("xi", "omega", "alpha")])
    beyond <- psnorm(-pi / 2, s[1L], s[2L], s[3L]) +
      psnorm(pi / 2, s[1L], s[2L], s[3L], lower_tail = FALSE)
    if (beyond > 1e-10 || any(abs(theta[, j]) >= pi / 2)) {
      rank <- psnorm(theta[, j], s[1L], s[2L], s[3L])
      out <- qsnorm_angle(rank, s[1L], s[2L], s[3L])
      theta[, j] <- pmax(pmin(out, pi / 2 - 1e-6), -pi / 2 + 1e-6)
    }
  }
  theta
}

## ----- Methods for fits of binary items --------------------------------------

# Does the internal list of a fit hold a binary factor model?
is_binary_fit <- function(int) !is.null(int$binary)

# The grid kernel for a fit, rebuilt from its model and data. Every fit of one
# to three factors can use it, whatever its inner integral.
binary_of_fit <- function(int, what = "This method") {
  rec <- int$binary
  if (ncol(int$lavmodel@GLIST$lambda) > binary_max_factors) {
    abort_binary_method(paste(what, "with more than three factors"))
  }
  binary_setup(
    int$lavmodel,
    int$lavdata,
    if (rec$inner == "quadrature") rec$nodes,
    rec$link
  )
}

# Stop in a method that has no version for binary items
abort_binary_method <- function(what, hint = NULL) {
  cli_abort(
    c(
      "{what} is not available for a model of binary items yet.",
      "i" = hint
    ),
    class = c("inlavaan_binary_method", "inlavaan_ordinal"),
    call = NULL
  )
}

# lavaan's residuals compare the model with polychoric correlations and probit
# thresholds, which fit the probit link only. Casewise residuals would compare
# the codes of the items with the means of the latent responses.
check_binary_residuals <- function(object, type) {
  int <- object@external$inlavaan_internal
  if (!is_binary_fit(int)) {
    return(invisible(NULL))
  }
  if (int$binary$link == "logit") {
    abort_binary_method("`residuals()` under the logit link")
  }
  if (type %in% c("casewise", "case", "obs", "observations", "ov")) {
    abort_binary_method("`residuals(type = \"casewise\")`")
  }
  invisible(NULL)
}

# The casewise view of a fit for inlav_loo(): the rows to score, their
# log-likelihoods and scores at the packed theta, and a function that gives the
# scores at another theta. Rows with no observed item are left out.
binary_loo_view <- function(int, theta, units = NULL) {
  bin <- binary_of_fit(int, "`loo()`")
  n <- length(bin$pat_of_row)
  units <- check_loo_units(units, n, "cases")
  seen <- rowSums(bin$y1 + bin$y0) > 0
  units <- loo_drop_empty_units(
    units,
    seen[bin$pat_of_row[units]],
    "case",
    "no observed data"
  )
  pt <- int$partable
  map <- pars_to_x_map(pt)
  at <- function(th) {
    x <- pars_to_x(th, pt, map)
    case <- binary_casewise(x, bin)
    cache <- list(
      jcb_vec = pars_to_x_jcb(th, pt, map),
      sd1sd2 = attr(x, "sd1sd2"),
      jcb_mat = attr(x, "jcb_mat"),
      xcpc_jcb = cor_map_jacobians(attr(x, "xcpc"), map$xcpc)
    )
    list(
      loglik = case$loglik[units],
      scores = loo_chain_rule(case$scores[units, , drop = FALSE], cache)
    )
  }
  here <- at(theta)
  list(
    units = units,
    l_star = here$loglik,
    s_mat = here$scores,
    scores = function(th) at(th)$scores
  )
}

# The items of new data in lavaan's coding (1 and 2), by the category labels of
# the fit
binary_newdata <- function(newdata, lavdata) {
  vars <- lavdata@ov.names[[1L]]
  lost <- setdiff(vars, names(newdata))
  if (length(lost) > 0L) {
    cli_abort("{.arg newdata} has no column {.var {lost}}.", call = NULL)
  }
  labels <- strsplit(lavdata@ov$lnam[match(vars, lavdata@ov$name)], "|", TRUE)
  out <- vapply(
    seq_along(vars),
    function(j) {
      v <- as.character(newdata[[vars[j]]])
      code <- match(v, labels[[j]])
      if (any(is.na(code) & !is.na(v))) {
        cli_abort(
          c(
            "{.arg newdata} has values that the fit does not know.",
            "x" = "{.var {vars[j]}} must be {.or {.val {labels[[j]]}}}."
          ),
          call = NULL
        )
      }
      as.numeric(code)
    },
    numeric(nrow(newdata))
  )
  matrix(out, nrow(newdata), length(vars))
}

# Posterior draws of the factor scores: a list with one matrix (persons by
# factors) for each draw of the parameters
binary_predict_lv <- function(int, x_samp, newdata = NULL) {
  bin <- binary_of_fit(int, "`predict()`")
  if (!is.null(newdata)) {
    new <- binary_patterns(binary_newdata(as.data.frame(newdata), int$lavdata))
    bin[names(new)] <- new
    bin$memo <- new.env(parent = emptyenv())
  }
  lv <- colnames(get_SEM_param_matrix(x_samp[1L, ], int$lavmodel)[[1L]]$psi)
  nsamp <- nrow(x_samp)
  lapply_progress(
    nsamp,
    function(i) {
      eta <- binary_draw_eta(x_samp[i, ], bin)
      colnames(eta) <- lv
      eta
    },
    "Sampling latent variables",
    paste0(
      "Obtained ",
      hl_count(nsamp),
      if (nsamp == 1) " draw" else " draws",
      " of the latent variables"
    )
  )
}

# One data set of n rows from the model at lavaan's parameters x, in the
# category labels of the data (as numbers where they are numbers)
binary_simulate <- function(x, int, n) {
  glist <- get_SEM_param_matrix(x, int$lavmodel)[[1L]]
  lam <- glist$lambda
  p <- nrow(lam)
  eta <- matrix(rnorm(n * ncol(lam)), n) %*% chol(glist$psi)
  e <- if (int$binary$link == "logit") {
    stats::rlogis(n * p) / binary_link_scale("logit")
  } else {
    rnorm(n * p)
  }
  sig <- sqrt(1 - rowSums((lam %*% glist$psi) * lam))
  ystar <- tcrossprod(eta, lam) + matrix(e, n) * rep(sig, each = n)
  up <- ystar > rep(as.numeric(glist$tau), each = n)
  lavdata <- int$lavdata
  vars <- lavdata@ov.names[[1L]]
  labels <- strsplit(lavdata@ov$lnam[match(vars, lavdata@ov$name)], "|", TRUE)
  out <- lapply(seq_len(p), function(j) {
    utils::type.convert(labels[[j]][1L + up[, j]], as.is = TRUE)
  })
  as.data.frame(stats::setNames(out, vars))
}
