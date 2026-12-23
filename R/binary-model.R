# The model side of binary factor models (see R/binary-kernels.R for the
# likelihood): which calls take this route, what the model may hold, the
# parameter table, and the marginals and draws of the standardised loadings.

## ----- Which calls are binary factor models ----------------------------------

# The reasons why a call with ordinal data cannot be fitted as a binary factor
# model, as cli bullets in the environment `env`, or an empty vector. `rows` is
# the table of model rows, `ordinal_vars` the variables that the call marks as
# ordinal, and `arg` reads an argument of lavaan. What the syntax cannot show
# is left to check_binary_model(). So are the intercepts and scaling factors of
# a parameter table, which lists them when they are fixed too.
binary_refusals <- function(
  rows,
  data,
  ordinal_vars,
  arg,
  env,
  is_syntax = TRUE
) {
  latent <- unique(rows$lhs[rows$op == "=~"])
  items <- setdiff(unique(rows$rhs[rows$op == "=~"]), latent)
  out <- character(0)
  no_op <- c("<~", "~", if (is_syntax) c("~1", "~*~"))
  if (length(latent) == 0L || any(rows$op %in% no_op)) {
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
    if (length(items) == 1L) {
      out <- c(out, "x" = "The model needs at least two items.")
    }
    used <- data[intersect(items, names(data))]
    if (tolower(arg("missing") %||% "listwise") == "listwise") {
      used <- used[stats::complete.cases(used), , drop = FALSE]
    }
    n_cat <- vapply(
      used,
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
    "sampling weights" = !is.null(arg("sampling.weights"))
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
      c("quadrature", "laplace", "mvc", "sn", "esn"),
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
  scale <- lavargs[keys %in% "parameterization"]
  scale <- if (length(scale) > 0L) tolower(scale[[1L]]) else "default"
  scale <- check_choice(
    scale,
    c("default", "delta", "theta"),
    "parameterization"
  )
  list(
    link = if (link == "logit") "logit" else "probit",
    scale = if (scale == "theta") "theta" else "delta",
    inner = inner_int,
    nodes = inner_nodes
  )
}

# The arguments that only a model of binary items reads stop any other fit. A
# call without `ordered` would else fit 0/1 items as continuous data, with no
# word about them.
check_binary_only_args <- function(
  lavargs,
  inner_int,
  inner_nodes,
  loading_map = NULL
) {
  keys <- arg_key(lavaan_arg_names(names(lavargs)))
  link <- lavargs[keys %in% "link"]
  given <- c(
    "inner_int" = !is.null(inner_int),
    "inner_nodes" = !is.null(inner_nodes),
    "loading_map" = !is.null(loading_map),
    "link" = length(link) > 0L && !identical(link[[1L]], "default")
  )
  if (any(given)) {
    used <- names(given)[given]
    cli_abort(
      c(
        "{.arg {used}} {?is/are} for models of binary items only.",
        "i" = "To fit the items as binary, add {.code ordered = TRUE}, or name
               them in {.arg ordered}."
      ),
      class = "inlavaan_binary_args",
      call = NULL
    )
  }
  invisible(NULL)
}

# engine_call() for a model of binary items. In a small sample the angle of a
# strong loading can be less than two posterior SDs from pi / 2, and the points
# of the VB correction then fall beyond it, where the log-posterior is not
# defined. The fit goes on without the correction. The skew-normal marginals do
# not use it. The same bound gives an infinite ridge bend when a point of that
# check falls beyond it, which says nothing about the posterior, so the check
# counts as not done.
binary_engine_call <- function(..., vb_correction, map = "sphere") {
  core <- tryCatch(
    engine_call(..., vb_correction = vb_correction),
    inlavanilla_error = function(e) {
      text <- gsub("\\s+", " ", cli::ansi_strip(conditionMessage(e)))
      if (!grepl("correction of the posterior mean cannot be", text)) {
        stop(e)
      }
      NULL
    }
  )
  if (is.null(core)) {
    cli_warn(
      c(
        "The fit has no variational Bayes (VB) correction of the posterior
         mean.",
        "i" = "A loading is so close to 1 or -1 that the correction cannot be
               computed. This happens in small samples.",
        "i" = "The marginal posteriors do not use it. The marginal
               log-likelihood and {.fn loo} are a little less accurate."
      ),
      class = "inlavaan_binary_vb"
    )
    core <- engine_call(..., vb_correction = "none")
  }
  bend <- core$diagnostics$marginals$ridge_bend
  if (!is.null(bend) && map == "sphere") {
    core$diagnostics$marginals$ridge_bend[is.infinite(bend)] <- NA_real_
  }
  core
}

# What a fit keeps of these options. For the variational bounds ("mvc", "sn",
# "esn") it keeps too how many fits of a response pattern stopped before their
# gradient met the tolerance, over every evaluation of the fit, and the largest
# gradient left (binary_alt_eval()).
binary_record <- function(bin) {
  rec <- list(
    link = bin$link,
    inner = bin$inner,
    nodes = if (bin$inner == "quadrature") {
      bin$grid$points
    } else if (bin$inner != "laplace") {
      bin$alt$nodes
    }
  )
  if (bin$inner %in% c("mvc", "sn", "esn")) {
    rec$not_conv <- as.integer(bin$alt$not_conv %||% 0L)
    rec$grad_max <- bin$alt$grad_max %||% NA_real_
  }
  rec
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
check_binary_model <- function(fit0, opts, shared = FALSE) {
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
  if (
    shared ||
      isTRUE(lavmodel@ceq.simple.only) ||
      isTRUE(lavmodel@eq.constraints)
  ) {
    stop_scope("x" = "It has equality constraints.")
  }
  if (
    any(fit0@ParTable$op %in% c("<", ">")) ||
      length(unsupported_bounds(fit0@ParTable)) > 0L
  ) {
    stop_scope("x" = "It has inequality constraints.")
  }
  means <- intersect(c("alpha", "nu"), mats)
  if (
    any(lengths(lapply(means, free_at)) > 0L) ||
      any(unlist(glist[means]) != 0)
  ) {
    stop_scope(
      "x" = "It has means or intercepts that are free or not zero.",
      "i" = "The thresholds take their place. Use {.fn acfa}, with its default
             {.code int.lv.free = FALSE}."
    )
  }
  if (any(lengths(binary_labels(lavdata)) != 2L)) {
    stop_scope("x" = "The categories of an item have {.val |} in their names.")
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
  if (any(colSums(on_factor) == 0L)) {
    stop_scope("x" = "Each factor needs an item whose loading is not 0.")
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
      "x" = "Each factor needs a variance of 1, or a free variance and one
             marker item.",
      "i" = "Add {.code std.lv = TRUE} to the call."
    )
  }
  fixed_load <- glist$lambda
  fixed_load[free_at("lambda")] <- 0
  if (any(abs(fixed_load) >= 1)) {
    wall <- lavdata@ov.names[[1L]][rowSums(abs(fixed_load) >= 1) > 0]
    stop_scope(
      "x" = "The loading of {.var {wall}} is fixed at 1 or more, and the variance
             of its factor at 1.",
      "i" = "Add {.code std.lv = TRUE} to the call, or free the loading with
             {.code NA*}."
    )
  }
  psi_fixed <- glist$psi
  psi_fixed[free_at("psi")] <- 0
  bad_psi <- if (length(free_at("psi")) == 0L) {
    is.null(tryCatch(chol(psi_fixed), error = function(e) NULL))
  } else {
    any(abs(psi_fixed[row(psi_fixed) != col(psi_fixed)]) >= 1)
  }
  if (bad_psi) {
    stop_scope(
      "x" = "The fixed factor correlations do not make a positive definite
             matrix."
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

# The fit measures of `test_req` that a model of binary items with q factors
# does not have, as a named vector of reasons. The DIC needs the log-likelihood
# of each draw on the grid. Asked for by name, it gives a warning.
binary_skip_tests <- function(test_req, test, q) {
  if (q <= binary_max_factors || !"dic" %in% test_req) {
    return(character(0))
  }
  if ("dic" %in% test) {
    cli_warn(
      c(
        "Dropping {.val dic} from {.arg test}: the DIC of binary items needs at
         most {binary_max_factors} factors.",
        "i" = "Use {.fn compare}."
      ),
      class = "inlavaan_binary_test"
    )
  }
  c(
    dic = paste(
      "The DIC of binary items needs at most",
      binary_max_factors,
      "factors."
    )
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

# The category labels of each item, in lavaan's order
binary_labels <- function(lavdata) {
  vars <- lavdata@ov.names[[1L]]
  strsplit(
    lavdata@ov$lnam[match(vars, lavdata@ov$name)],
    "|",
    fixed = TRUE
  )
}

# The rows of the parameter table with the residual variances of the items of a
# binary fit. They are not parameters: in the delta parameterisation lavaan
# works them out from the loadings.
binary_residual_rows <- function(pt, int) {
  if (is_binary_fit(int)) {
    which(pt$mat %in% "theta_var" & pt$free == 0L)
  } else {
    integer(0)
  }
}

# The posterior of the residual variance 1 - lambda^2 = cos(phi)^2 of each item
# with a free loading, as its values at n evenly spaced quantiles of the angle.
# These stand in for draws, with no Monte Carlo error. A column for each item.
binary_residual_draws <- function(int, n = 4000L) {
  int <- binary_std(int)
  pt <- int$partable
  rows <- which(pt$mat %in% "lambda_std" & pt$free > 0L)
  marg <- binary_marginals(int)
  probs <- (seq_len(n) - 0.5) / n
  out <- vapply(
    pt$free[rows],
    function(j) cos(marg$angle(probs, j))^2,
    numeric(n)
  )
  colnames(out) <- paste0(pt$rhs[rows], "~~", pt$rhs[rows], recycle0 = TRUE)
  # With loading_map = "theta" a threshold is a function of two coordinates
  if (loading_map_name(pt) == "theta") {
    tau <- which(pt$mat %in% "tau" & pt$free > 0L)
    tau_q <- vapply(
      pt$free[tau],
      function(j) marg$tau(probs, j, "delta"),
      numeric(n)
    )
    colnames(tau_q) <- pt$names[tau]
    out <- cbind(out, tau_q)
  }
  out
}

# Add the residual variances of the items to the summary of a fit, and replace
# the thresholds where binary_residual_draws() gives them
binary_add_residuals <- function(int) {
  draws <- binary_residual_draws(int)
  # Every loading is fixed
  if (ncol(draws) == 0L) {
    return(int)
  }
  parts <- apply(draws, 2L, summarise_samples, simplify = FALSE)
  summ <- as.data.frame(do.call(rbind, lapply(parts, `[[`, "summary")))
  pdf_data <- lapply(parts, `[[`, "pdf_data")
  have <- intersect(rownames(summ), names(int$coefficients))
  int$summary[have, names(summ)] <- summ[have, ]
  int$coefficients[have] <- summ[have, "Mean"]
  int$pdf_data[have] <- pdf_data[have]
  new <- setdiff(rownames(summ), have)
  summ <- summ[new, ]
  summ[setdiff(names(int$summary), names(summ))] <- NA
  int$summary <- rbind(int$summary, summ[names(int$summary)])
  int$pdf_data <- c(int$pdf_data, pdf_data[new])
  int
}

# The default prior string of a parameter type, without spaces
formals_prior <- function(type) {
  gsub("\\s", "", priors_for()[[type]])
}

## ----- Marginals of the angles -----------------------------------------------

# The marginal of an angle is a skew-normal cut to (-pi / 2, pi / 2). These are
# its quantiles. Under the other maps of R/binary-map.R the skew-normal is that
# of the loading, cut to (-1, 1), or of the slope.
qsnorm_angle <- function(p, xi, omega, alpha, map = "sphere") {
  if (map == "theta") {
    return(atan(qsnorm(p, xi, omega, alpha)))
  }
  if (map == "delta") {
    lo <- psnorm(-1, xi, omega, alpha)
    hi <- psnorm(1, xi, omega, alpha)
    lam <- qsnorm(lo + p * (hi - lo), xi, omega, alpha)
    return(asin(pmax(pmin(lam, 1), -1)))
  }
  lo <- psnorm(-pi / 2, xi, omega, alpha)
  hi <- psnorm(pi / 2, xi, omega, alpha)
  out <- qsnorm(lo + p * (hi - lo), xi, omega, alpha)
  pmax(pmin(out, pi / 2), -pi / 2)
}

# The summary and the density of a standardised loading, as
# post_marg_skewnorm() gives them for the other parameters. A cut skew-normal
# can keep a small density at pi / 2, and the change to the loading divides it
# by cos(phi), which is zero there. That spike is not in the posterior, whose
# density in the loading is almost level next to 1. So the density is held
# level where the loading is above 0.995 in size, and is kept from rising again
# beyond a peak.
post_marg_angle <- function(xi, omega, alpha, n = 400L, map = "sphere") {
  if (map != "sphere") {
    q <- qsnorm_angle((seq_len(4000L) - 0.5) / 4000, xi, omega, alpha, map)
    return(summarise_samples(sin(q)))
  }
  probs <- c(0.025, 0.25, 0.5, 0.75, 0.975)
  # The mean and the SD are integrals over the cut marginal, so their ends are
  # its own quantiles. Ends at xi -/+ 10 omega, cut to (-pi / 2, pi / 2), were
  # reversed when the skew-normal was centred far beyond pi / 2 (a marginal
  # still rising at the edge), and the sum then ran over angles outside the
  # chart, where the sine folds back.
  ends <- qsnorm_angle(c(1e-9, 1 - 1e-9), xi, omega, alpha)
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
  inside <- which(cos(grid) >= 0.1)
  if (length(inside) > 0L) {
    y[seq_len(n) < inside[1L]] <- y[inside[1L]]
    y[seq_len(n) > max(inside)] <- y[max(inside)]
  }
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
  map <- loading_map_name(pt)
  if (map == "theta") {
    return(theta)
  }
  end <- if (map == "delta") 1 else pi / 2
  mat <- pt$mat[pt$free > 0L & !duplicated(pt$free)]
  for (j in which(mat %in% "lambda_std")) {
    s <- as.numeric(sn[j, c("xi", "omega", "alpha")])
    beyond <- psnorm(-end, s[1L], s[2L], s[3L]) +
      psnorm(end, s[1L], s[2L], s[3L], lower_tail = FALSE)
    if (beyond > 1e-10 || any(abs(theta[, j]) >= end)) {
      rank <- psnorm(theta[, j], s[1L], s[2L], s[3L])
      out <- qsnorm_angle(rank, s[1L], s[2L], s[3L], map)
      if (map == "delta") {
        out <- sin(out)
      }
      theta[, j] <- pmax(pmin(out, end - 1e-6), -end + 1e-6)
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
  int <- binary_std(int)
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

# lavaan's casewise fitted values are those of the latent responses, not of the
# items
check_binary_casewise <- function(object, fn, type) {
  casewise <- c("casewise", "case", "obs", "observations", "ov")
  if (is_binary_fit(object@external$inlavaan_internal) && type %in% casewise) {
    abort_binary_method(paste0("`", fn, "(type = \"", type, "\")`"))
  }
  invisible(NULL)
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
  if (grepl("^(standardized|normalized)", tolower(type))) {
    abort_binary_method(
      paste0("`residuals(type = \"", type, "\")`"),
      "Use {.code type = \"raw\"} or {.code type = \"cor\"}."
    )
  }
  check_binary_casewise(object, "residuals", type)
}

# The casewise view of a fit for inlav_loo(): the rows to score, their
# log-likelihoods and scores at the packed theta, and a function that gives the
# scores at another theta. Rows with no observed item are left out.
binary_loo_view <- function(int, theta, units = NULL) {
  int <- binary_std(int)
  bin <- binary_of_fit(int, "`loo()`")
  # `units` are case numbers, and `pos` their rows in the analysed data
  resolved <- loso_resolve_units(int$lavdata, units)
  pos <- resolved$pos[[1L]]
  seen <- (rowSums(bin$y1 + bin$y0) > 0)[bin$pat_of_row[pos]]
  units <- loo_drop_empty_units(
    resolved$ids,
    seen,
    "case",
    "no observed data"
  )
  pos <- pos[seen]
  pt <- int$partable
  map <- pars_to_x_map(pt)
  at <- function(th) {
    x <- pars_to_x(th, pt, map)
    case <- binary_casewise(x, bin)
    cache <- list(
      jcb_vec = pars_to_x_jcb(loading_to_base(th, map$loading), pt, map),
      sd1sd2 = attr(x, "sd1sd2"),
      jcb_mat = attr(x, "jcb_mat"),
      xcpc_jcb = cor_map_jacobians(attr(x, "xcpc"), map$xcpc)
    )
    list(
      loglik = case$loglik[pos],
      scores = loading_pull(
        loo_chain_rule(case$scores[pos, , drop = FALSE], cache),
        th,
        map$loading
      )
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
  labels <- binary_labels(lavdata)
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

# The rows of x_samp with admissible parameters. With three factors under the
# tanh map, a draw can have a Psi that is not positive definite.
binary_admissible <- function(x_samp, bin) {
  apply(x_samp, 1L, function(x) !is.null(binary_pars(x, bin)))
}

# Posterior draws of the factor scores: a list with one matrix (persons by
# factors) for each draw of the parameters. A draw of the parameters that is
# not admissible is replaced by a new one.
binary_predict_lv <- function(int, x_samp, newdata = NULL) {
  marker <- int$marker
  int <- binary_std(int)
  if (!is.null(marker)) {
    x_samp <- sample_params_posterior(int, nrow(x_samp))$x_samp
  }
  bin <- binary_of_fit(int, "`predict()`")
  if (!is.null(newdata)) {
    new <- binary_patterns(binary_newdata(as.data.frame(newdata), int$lavdata))
    bin[names(new)] <- new
    bin$memo <- new.env(parent = emptyenv())
  }
  lv <- colnames(get_SEM_param_matrix(x_samp[1L, ], int$lavmodel)[[1L]]$psi)
  nsamp <- nrow(x_samp)
  bad <- which(!binary_admissible(x_samp, bin))
  n_bad <- length(bad)
  for (round in seq_len(50L)) {
    if (length(bad) == 0L) {
      break
    }
    new <- sample_params_posterior(int, max(length(bad), 10L))$x_samp
    new <- new[binary_admissible(new, bin), , drop = FALSE]
    take <- seq_len(min(nrow(new), length(bad)))
    x_samp[bad[take], ] <- new[take, ]
    bad <- bad[!seq_along(bad) %in% take]
  }
  if (length(bad) > 0L) {
    cli_abort(c(
      "Almost no posterior draw has a valid factor correlation matrix.",
      "i" = "Fit the model again with
             {.code control = list(cor_map = \"xcpc\")}."
    ))
  }
  if (n_bad > 0L) {
    inform_msg(c(
      "i" = "{n_bad} of {nsamp} posterior draws had a factor correlation matrix
             that is not positive definite, and were drawn again. Fit with
             {.code control = list(cor_map = \"xcpc\")} to avoid this."
    ))
  }
  lapply_progress(
    nsamp,
    function(i) {
      eta <- binary_draw_eta(x_samp[i, ], bin)
      colnames(eta) <- lv
      # A theta report with std.lv = TRUE has no marker items
      if (length(marker$factors) > 0L) {
        s <- binary_marker_scale(x_samp[i, , drop = FALSE], marker)
        at <- match(marker$factors, lv)
        eta[, at] <- eta[, at, drop = FALSE] * rep(s, each = nrow(eta))
      }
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
# categories of the data. Items coded by two numbers in increasing order are
# numbers. Any other item is an ordered factor, so that a refit reads its
# categories in the same order.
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
  # On the theta scale the residuals have the standard distribution of the link
  sig <- if (isTRUE(int$marker$theta)) {
    rep(binary_link_scale(int$binary$link), p)
  } else {
    sqrt(1 - rowSums((lam %*% glist$psi) * lam))
  }
  ystar <- tcrossprod(eta, lam) + matrix(e, n) * rep(sig, each = n)
  up <- ystar > rep(as.numeric(glist$tau), each = n)
  labels <- binary_labels(int$lavdata)
  out <- lapply(seq_len(p), function(j) {
    lab <- labels[[j]]
    num <- suppressWarnings(as.numeric(lab))
    plain <- !anyNA(num) && identical(as.character(num), lab)
    if (plain && num[1L] < num[2L]) {
      num[1L + up[, j]]
    } else {
      factor(lab[1L + up[, j]], levels = lab, ordered = TRUE)
    }
  })
  as.data.frame(stats::setNames(out, int$lavdata@ov.names[[1L]]))
}
