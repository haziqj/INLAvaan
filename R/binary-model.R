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
  no_op <- c("<~", if (is_syntax) c("~1", "~*~"))
  if (length(latent) == 0L || any(rows$op %in% no_op)) {
    out <- c(
      out,
      "x" = "The model must be a factor model: factors with {.code =~}, and no
             composites, intercepts or scaling factors."
    )
  }
  covs <- binary_covariates(rows, latent, items)
  out <- c(
    out,
    binary_covariate_refusals(rows, data, covs, ordinal_vars, env, is_syntax)
  )
  if (length(covs) > 0L) {
    own_x <- c(
      "conditional.x" = isFALSE(arg("conditional.x")),
      "fixed.x" = isFALSE(arg("fixed.x"))
    )
    env$own_x <- names(own_x)[own_x]
    if (length(env$own_x) > 0L) {
      out <- c(
        out,
        "x" = "The model is for the items given the covariates, so
               {.arg {own_x}} cannot be {.code FALSE}."
      )
    }
    if (isTRUE(arg("std.ov"))) {
      out <- c(
        out,
        "x" = "{.code std.ov = TRUE} does not take covariates. Standardise them
               in {.arg data}, for example with {.fn scale}."
      )
    }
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
    used <- data[intersect(c(items, covs), names(data))]
    # A row with a missing covariate is never used
    whole <- if (tolower(arg("missing") %||% "listwise") == "listwise") {
      names(used)
    } else {
      intersect(covs, names(used))
    }
    if (length(whole) > 0L) {
      used <- used[stats::complete.cases(used[whole]), , drop = FALSE]
    }
    used <- used[intersect(items, names(used))]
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

# The covariates of a model: the predictors of a regression of a factor that are
# neither factors nor items
binary_covariates <- function(rows, latent, items) {
  setdiff(
    unique(rows$rhs[rows$op == "~" & rows$lhs %in% latent]),
    c(latent, items)
  )
}

# The bullets of binary_refusals() about regressions and covariates. The only
# regressions are those of a factor on covariates, which must be numeric.
binary_covariate_refusals <- function(
  rows,
  data,
  covs,
  ordinal_vars,
  env,
  is_syntax = TRUE
) {
  out <- character(0)
  latent <- unique(rows$lhs[rows$op == "=~"])
  items <- setdiff(unique(rows$rhs[rows$op == "=~"]), latent)
  reg <- rows$op == "~"
  code <- function(which) unique(paste(rows$lhs, "~", rows$rhs)[which])
  env$reg_lv <- code(reg & rows$lhs %in% latent & rows$rhs %in% latent)
  if (length(env$reg_lv) > 0L) {
    out <- c(
      out,
      "x" = "The model can have no regressions among the factors yet:
             {.code {reg_lv}}."
    )
  }
  env$reg_item <- code(reg & rows$lhs %in% items)
  if (length(env$reg_item) > 0L) {
    out <- c(
      out,
      "x" = "A covariate can have an effect on a factor only, and not directly
             on an item: {.code {reg_item}}."
    )
  }
  env$reg_other <- code(
    reg &
      !rows$lhs %in% items &
      !(rows$lhs %in% latent & rows$rhs %in% c(latent, covs))
  )
  if (length(env$reg_other) > 0L) {
    out <- c(
      out,
      "x" = "The only regressions are those of a factor on covariates, and not
             {.code {reg_other}}."
    )
  }
  # A parameter table lists the fixed moments of the covariates
  with_x <- is_syntax &
    rows$op == "~~" &
    (rows$lhs %in% covs | rows$rhs %in% covs)
  env$cov_x <- unique(paste(rows$lhs, "~~", rows$rhs)[with_x])
  if (length(env$cov_x) > 0L) {
    out <- c(
      out,
      "x" = "The covariates are fixed, so the model cannot have
             {.code {cov_x}}."
    )
  }
  if (is.data.frame(data)) {
    in_data <- intersect(covs, names(data))
    is_num <- vapply(
      data[in_data],
      function(v) is.numeric(v) || is.logical(v),
      logical(1)
    )
    env$not_num <- union(in_data[!is_num], intersect(covs, ordinal_vars))
    # A covariate that is also an outcome is refused above, whatever its type
    env$not_num <- setdiff(env$not_num, rows$lhs[reg])
    if (length(env$not_num) > 0L) {
      out <- c(
        out,
        "x" = "The covariate{?s} {.var {not_num}} must be numeric. Convert
               {?it/them} with {.fn as.numeric}, or to 0/1 indicators of the
               categories, and leave {?it/them} out of {.arg ordered}."
      )
    }
    not_fin <- vapply(
      data[in_data[is_num]],
      function(v) any(is.infinite(v)),
      logical(1)
    )
    env$not_fin <- names(not_fin)[not_fin]
    if (length(env$not_fin) > 0L) {
      out <- c(
        out,
        "x" = "The covariate{?s} {.var {not_fin}} {?has/have} infinite values."
      )
    }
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
  loading_map = NULL,
  threshold_prior = NULL
) {
  keys <- arg_key(lavaan_arg_names(names(lavargs)))
  link <- lavargs[keys %in% "link"]
  given <- c(
    "inner_int" = !is.null(inner_int),
    "inner_nodes" = !is.null(inner_nodes),
    "loading_map" = !is.null(loading_map),
    "threshold_prior" = !is.null(threshold_prior),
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

# What a fit keeps of these options. With covariates it keeps the half-width of
# the grid. For the variational bounds ("mvc", "sn",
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
  if (!is.null(bin$gamma0)) {
    rec$half <- bin$grid$half
  }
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
  is_x <- lavdata@ov$exo == 1L
  nlev <- lavdata@ov$nlev[!is_x]
  has_x <- "gamma" %in% mats
  if ("beta" %in% mats) {
    stop_scope(
      "x" = "It has regressions other than those of a factor on covariates.
             Regressions among the factors and direct effects of a covariate on
             an item are not supported yet.",
      "i" = if (!isTRUE(lavmodel@conditional.x) && any(is_x)) {
        "With covariates, {.arg conditional.x} must be {.code TRUE}."
      }
    )
  }
  if (
    lavdata@ngroups != 1L ||
      lavdata@nlevels != 1L ||
      length(nlev) == 0L ||
      any(nlev != 2L) ||
      (any(is_x) && !(has_x && isTRUE(lavmodel@conditional.x))) ||
      !is.null(lavdata@weights[[1L]]) ||
      lavmodel@parameterization != "delta"
  ) {
    stop_scope(
      "i" = "The model must be a factor model with binary items only, one
             group and one level. Covariates can predict the factors."
    )
  }
  if (
    shared ||
      isTRUE(lavmodel@ceq.simple.only) ||
      isTRUE(lavmodel@eq.constraints)
  ) {
    stop_scope("x" = "It has equality constraints.")
  }
  if (any(fit0@ParTable$op %in% c("<", ">"))) {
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
  if (has_x) {
    if (q > binary_max_factors) {
      stop_scope(
        "x" = "It has {q} factors, and a model with covariates takes at most
               {binary_max_factors}."
      )
    }
    if (!is.null(opts$inner) && opts$inner != "quadrature") {
      stop_scope(
        "x" = "{.code inner_int = \"{opts$inner}\"} does not take covariates.",
        "i" = "Use {.code inner_int = \"quadrature\"}, the default."
      )
    }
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
  if (has_x) {
    inform_binary_fixed_psi(fit0)
  }
  if (q > binary_max_factors && opts$inner == "esn") {
    inform_msg(c(
      "i" = "Models of binary items with more than {binary_max_factors} factors
             are experimental and slow."
    ))
  }
  opts
}

# lavaan frees the residual covariance of two factors that both have covariates,
# or of two that have none. It fixes that of a factor with covariates and one
# without at zero, which is easy to miss.
inform_binary_fixed_psi <- function(fit0) {
  pt <- fit0@ParTable
  latent <- unique(pt$lhs[pt$op == "=~"])
  has_x <- latent %in% pt$lhs[pt$op == "~"]
  pairs <- expand.grid(a = latent[has_x], b = latent[!has_x])
  key <- function(a, b) paste(pmin(a, b), pmax(a, b))
  known <- pt$op == "~~" & (pt$free > 0L | pt$user %in% 1L)
  pairs <- pairs[
    !key(as.character(pairs$a), as.character(pairs$b)) %in%
      key(pt$lhs[known], pt$rhs[known]),
  ]
  if (nrow(pairs) > 0L) {
    terms <- paste(pairs$a, "~~", pairs$b)
    inform_msg(
      c(
        "i" = "lavaan fixes the covariance of a factor with covariates and a
               factor without at 0. Add {.code {terms}} to the model to
               estimate it."
      ),
      class = "inlavaan_binary_fixed_psi"
    )
  }
  invisible(NULL)
}

# The fit measures of `test_req` that a model of binary items with q factors
# does not have, as a named vector of reasons. The DIC needs the log-likelihood
# of each draw on the grid. The M2 statistic of the PPP compares the margins and
# pairs of the items with one distribution for all persons, which a model with
# covariates (`has_x`) does not have. Asked for by name, each gives a warning.
binary_skip_tests <- function(test_req, test, q, has_x = FALSE) {
  out <- character(0)
  if (has_x && "ppp" %in% test_req) {
    if ("ppp" %in% test) {
      cli_warn(
        c(
          "Dropping {.val ppp} from {.arg test}: the PPP of binary items is not
           available for a model with covariates.",
          "i" = "Use {.fn compare} or {.fn loo}."
        ),
        class = "inlavaan_binary_test"
      )
    }
    out <- c(
      ppp = paste(
        "The PPP of binary items assumes one distribution of the items for all",
        "persons, and covariates give each person another."
      )
    )
  }
  if (q <= binary_max_factors || !"dic" %in% test_req) {
    return(out)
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
    out,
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

# The start values of a model with covariates, from lavaan's probit regression
# of each item on the covariates: its threshold is tau_j and its slopes are
# lambda_j Gamma_k. lavaan starts Gamma at 0, next to thresholds that are those
# at covariates of 0. These can be far from a good start when a covariate has a
# mean far from 0. So Gamma starts at the least squares fit to the slopes, and
# the thresholds keep the fitted margin of each item at the mean of the
# covariates. Start values in the model syntax stay. The means of the factors
# are held within 5 of their centre, because a slope can diverge when the
# covariates separate the answers to an item.
binary_covariate_start <- function(pt, lavmodel, lavsamplestats, lavdata) {
  slopes <- lavsamplestats@res.slopes[[1L]]
  th <- as.numeric(lavsamplestats@res.th[[1L]])
  mats <- names(lavmodel@GLIST)
  m_idx <- function(name) lavmodel@m.free.idx[[match(name, mats)]]
  x_idx <- function(name) lavmodel@x.free.idx[[match(name, mats)]]
  own <- pt$free > 0L & !is.na(pt$ustart)
  row_of <- function(x) match(x, pt$free)
  gam <- lavmodel@GLIST$gamma
  gam_rows <- row_of(x_idx("gamma"))
  p <- nrow(lavmodel@GLIST$lambda)
  if (
    length(gam_rows) == 0L ||
      !identical(dim(slopes), c(p, ncol(gam))) ||
      length(th) != p ||
      !all(is.finite(slopes), is.finite(th))
  ) {
    return(pt)
  }
  lambda <- lavmodel@GLIST$lambda
  lambda[m_idx("lambda")] <- sin(pt$parstart[row_of(x_idx("lambda"))])
  fit <- crossprod(lambda, slopes) / pmax(colSums(lambda^2), 1e-4)
  new <- gam
  new[m_idx("gamma")] <- fit[m_idx("gamma")]
  new[m_idx("gamma")][own[gam_rows]] <- pt$ustart[gam_rows][own[gam_rows]]
  x_bar <- colMeans(lavdata@eXo[[1L]])
  spread <- max(abs(tcrossprod(binary_centre_x(lavdata, x_bar), new)))
  if (spread > 5) {
    free <- m_idx("gamma")[!own[gam_rows]]
    new[free] <- new[free] * 5 / spread
  }
  pt$parstart[gam_rows] <- new[m_idx("gamma")]
  tau <- th - drop(slopes %*% x_bar) + drop(lambda %*% new %*% x_bar)
  tau_rows <- row_of(x_idx("tau"))
  keep <- !own[tau_rows]
  pt$parstart[tau_rows[keep]] <- tau[m_idx("tau")][keep]
  pt
}

# The fixed means of the covariates, from which the shift of the thresholds
# comes (R/centring.R), over the persons with at least one answer. Under
# missing = "ml" lavaan also counts persons with no answers. They add nothing to
# the likelihood, so they must not move the prior of the thresholds either.
binary_covariate_means <- function(pt, lavdata) {
  seen <- rowSums(!is.na(lavdata@X[[1L]])) > 0
  if (!all(seen)) {
    rows <- which(
      pt$op == "~1" & pt$free == 0L & pt$lhs %in% lavdata@ov.names.x[[1L]]
    )
    x <- lavdata@eXo[[1L]][seen, , drop = FALSE]
    pt$parstart[rows] <- colMeans(x)[
      match(pt$lhs[rows], lavdata@ov.names.x[[1L]])
    ]
  }
  pt
}

# The half-width of the grid at the start values of `pt`
binary_start_half <- function(pt, lavmodel, lavdata) {
  k <- match("gamma", names(lavmodel@GLIST))
  gam <- lavmodel@GLIST$gamma
  rows <- match(lavmodel@x.free.idx[[k]], pt$free)
  gam[lavmodel@m.free.idx[[k]]] <- pt$parstart[rows]
  x <- lavdata@eXo[[1L]]
  spread <- max(abs(tcrossprod(binary_centre_x(lavdata, colMeans(x)), gam)))
  binary_grid_half(ncol(lavmodel@GLIST$lambda), spread)
}

# What the prior of the thresholds, at covariates of 0 (the control entry
# threshold_prior = "zero"), does to the regression coefficients, a row for
# each: `shift` is how far the posterior mode of the coefficient moves without
# this prior, in posterior SDs, and `width` how many times as large its
# posterior SD then is. Both come from a quadratic log-likelihood at the mode
# `theta`, where Omega^-1 is the precision of the posterior. They are Inf when
# the precision that is left is not positive definite, as when the prior is
# nearly all that the fit knows of a direction. NULL when Omega has no inverse.
# The inverse goes through the Cholesky factor, whose accuracy does not depend
# on the scales of the covariates.
binary_prior_pull <- function(theta, Omega, pt) {
  root <- tryCatch(chol(Omega), error = function(e) NULL)
  if (is.null(root)) {
    return(NULL)
  }
  x <- pars_to_x(theta, pt)
  rows <- which(pt$free > 0L)
  tau <- which(pt$mat[rows] == "tau")
  reg <- which(pt$op[rows] == "~")
  prior <- lapply(pt$prior[rows[tau]], parse_prior_strings)
  normal <- vapply(prior, function(p) identical(p$family, "normal"), NA)
  tau <- tau[normal]
  mean <- vapply(prior[normal], `[[`, numeric(1), "p1")
  prec <- vapply(prior[normal], `[[`, numeric(1), "p2")^-2

  # The derivatives of the thresholds in theta, a row for each threshold
  jac <- diag(length(rows))[tau, , drop = FALSE]
  jcb <- attr(x, "centring_jcb")
  jcb <- jcb[jcb[, 2L] %in% tau, , drop = FALSE]
  jac[cbind(match(jcb[, 2L], tau), jcb[, 1L])] <- jcb[, 3L]
  jac <- loading_pull(jac, theta, attr(pt, "loading_map"))

  left <- chol2inv(root) - crossprod(jac, prec * jac)
  root <- tryCatch(chol((left + t(left)) / 2), error = function(e) NULL)
  shift <- width <- rep(Inf, length(reg))
  if (!is.null(root)) {
    cov <- chol2inv(root)
    sds <- sqrt(diag(Omega))[reg]
    move <- cov %*% crossprod(jac, prec * (x[tau] - mean))
    shift <- abs(move[reg]) / sds
    width <- sqrt(diag(cov))[reg] / sds
  }
  data.frame(covariate = pt$rhs[rows[reg]], shift = shift, width = width)
}

# Warn when the prior of the thresholds moves a regression coefficient by more
# than half a posterior SD, or makes its posterior SD smaller by a fifth, and
# the mean of the covariate is far from 0. This is for threshold_prior = "zero"
# only. The default prior is on the thresholds at the means of the covariates,
# so the origin of a covariate does not matter to it. The prior at 0 is on the
# thresholds of a person whose covariates are all 0. When a mean is far from 0,
# such a person is far from the data, the thresholds that the data need are
# large, and their prior does not expect them. The prior pulls each threshold to
# its own mean, so the coefficient goes to the value that puts the thresholds
# there. This can be away from 0, as when most answers to the items are the
# same. centring_spec() keeps the approximation right, but this is the posterior
# itself. In simulated data with 500 persons and an effect of 0.5 per SD of the
# covariate, the move passed half a posterior SD at a mean of 4 to 5 SDs from 0.
warn_binary_centre <- function(theta, Omega, pt, lavdata) {
  far <- binary_far_covariates(lavdata, limit = 1)
  if (length(far) == 0L) {
    return(invisible(NULL))
  }
  pull <- binary_prior_pull(theta, Omega, pt)
  moved <- far[far %in% pull$covariate[pull$shift > 0.5]]
  narrowed <- far[far %in% pull$covariate[pull$width > 1.25]]
  far <- far[far %in% c(moved, narrowed)]
  if (length(far) > 0L) {
    cli_warn(
      c(
        "The prior of the thresholds has a large effect on the regression
         coefficients of {.var {far}}.",
        "x" = if (length(moved) > 0L) {
          "It moves a coefficient of {.var {moved}} by more than half a
           posterior SD, towards 0 or away from it."
        },
        "x" = if (length(narrowed) > 0L) {
          "It makes the posterior SD of a coefficient of {.var {narrowed}}
           smaller by a fifth or more."
        },
        "x" = "The prior is on the thresholds of a person whose covariates are
               all 0, and the mean{cli::qty(length(far))}{?s} of {.var {far}}
               {?is/are} far from 0. The data then need thresholds that their
               prior does not expect.",
        "i" = "Leave {.code threshold_prior = \"zero\"} out of {.arg control}.
               By default the prior is at the means of the covariates.",
        "i" = "To keep the prior at covariates of 0, subtract the
               mean{cli::qty(length(far))}{?s} of {.var {far}} before the fit.",
        "i" = "Otherwise set a wider prior of the thresholds in {.arg dp}."
      ),
      class = "inlavaan_binary_centre"
    )
  }
  invisible(NULL)
}

# The covariates whose mean is more than `limit` SDs from 0
binary_far_covariates <- function(lavdata, limit = 3) {
  if (length(lavdata@ov.names.x[[1L]]) == 0L) {
    return(character(0))
  }
  x <- lavdata@eXo[[1L]]
  sds <- apply(x, 2L, stats::sd)
  lavdata@ov.names.x[[1L]][abs(colMeans(x)) > limit * sds]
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
    rec$link,
    half = rec$half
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
      centring_jcb = attr(x, "centring_jcb"),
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

# The covariates of new data less `x_bar`, the means in the data of the fit. A
# person needs every covariate. An interaction in the model syntax, such as
# x1:x2, is a covariate of that name, and is the product of its variables unless
# the new data have it.
binary_newdata_x <- function(newdata, lavdata, x_bar) {
  vars <- lavdata@ov.names.x[[1L]]
  for (v in setdiff(vars, names(newdata))) {
    parts <- strsplit(v, ":", fixed = TRUE)[[1L]]
    if (length(parts) > 1L && all(parts %in% names(newdata))) {
      newdata[[v]] <- Reduce(`*`, lapply(newdata[parts], as.numeric))
    }
  }
  lost <- setdiff(vars, names(newdata))
  if (length(lost) > 0L) {
    cli_abort("{.arg newdata} has no column {.var {lost}}.", call = NULL)
  }
  ok <- vapply(
    newdata[vars],
    function(v) (is.numeric(v) || is.logical(v)) && all(is.finite(v)),
    logical(1)
  )
  if (!all(ok)) {
    cli_abort(
      c(
        "The covariates in {.arg newdata} must be numbers, with no missing
         values.",
        "x" = "See {.var {vars[!ok]}}."
      ),
      call = NULL
    )
  }
  x <- matrix(
    unlist(lapply(newdata[vars], as.numeric)),
    nrow(newdata),
    length(vars)
  )
  x - rep(x_bar, each = nrow(x))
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
    newdata <- as.data.frame(newdata)
    new <- binary_patterns(
      binary_newdata(newdata, int$lavdata),
      if (!is.null(bin$gamma0)) {
        binary_newdata_x(newdata, int$lavdata, bin$x_bar)
      }
    )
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
  # New persons, or a draw in the tails, can need a wider grid than the fit. A
  # person whose mean is within 4 of the end of the widest one, or beyond it,
  # has no scores. Its row of covariates is put at the centre of the grid, and
  # its draws are then left out. For another person, a single draw of the
  # parameters can go as far, and the grid then stands around the posterior of
  # that person for this draw (binary_draw_far()). With correlated factors, the
  # answers to the items of one factor can also pull another factor further out
  # than its mean, so the persons in the rows `near` have their posterior modes
  # checked (binary_pulled_out()). Means within 2 of the centre are left to the
  # grid, whose width takes the pull of the answers in a model with no
  # covariates.
  no_score <- integer(0)
  beyond <- near <- matrix(FALSE, 0L, nsamp)
  if (!is.null(bin$gamma0)) {
    spread <- matrix(
      apply(x_samp, 1L, binary_row_spread, bin = bin),
      nrow(bin$x_rows)
    )
    far <- rowMeans(spread) + 4 > binary_max_half[bin$q]
    if (any(far)) {
      no_score <- which(bin$x_of_pat[bin$pat_of_row] %in% which(far))
      bin$x_rows[far, ] <- 0
      spread[far, ] <- 0
      warn_binary_far(no_score, new = !is.null(newdata))
    }
    beyond <- spread + 4 > binary_max_half[bin$q]
    half <- binary_grid_half(bin$q, max(spread))
    if (half > bin$grid$half) {
      steps <- ceiling((half - bin$grid$half) / bin$grid$step)
      bin$grid <- binary_grid(
        bin$q,
        bin$grid$points + 2L * as.integer(steps),
        bin$grid$half + steps * bin$grid$step
      )
    }
    near <- bin$q > 1L & spread > 2 & !beyond
  }
  lapply_progress(
    nsamp,
    function(i) {
      eta <- binary_draw_eta(x_samp[i, ], bin)
      for (r in which(beyond[, i])) {
        at <- bin$x_of_pat[bin$pat_of_row] == r
        eta[at, ] <- binary_draw_far(x_samp[i, ], bin, r)
      }
      for (p in binary_pulled_out(x_samp[i, ], bin, which(near[, i]))) {
        at <- bin$pat_of_row == p
        eta[at, ] <- binary_draw_far(x_samp[i, ], bin, bin$x_of_pat[p], p)
      }
      eta[no_score, ] <- NA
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

# binary_draw_eta() for the persons with row r of the covariates, each on a grid
# around the mode of their own posterior. The mean that the covariates give is
# no place for it, because the answers can pull the factors far from this mean.
# The posterior is log-concave, and at any distance from its mode it has fallen
# by at least as much as the normal density of the factors given the covariates.
# So the half-width of a grid with no covariates is enough. `pats` are the
# patterns of these persons.
binary_draw_far <- function(x, bin, r, pats = which(bin$x_of_pat == r)) {
  par <- binary_pars(x, bin)
  pat <- bin$pat_of_row[bin$pat_of_row %in% pats]
  mu <- drop(par$gamma %*% bin$x_rows[r, ])
  step <- bin$grid$step
  half <- ceiling(binary_base_half[bin$q] / step)
  z <- step * seq(-half, half)
  bin$grid <- list(x = z, step = step, points = length(z))
  eta <- matrix(0, length(pat), bin$q)
  for (p in unique(pat)) {
    sign <- bin$y1[p, ] - bin$y0[p, ]
    mode <- binary_score_mode(mu, sign, par, bin$fac)
    # The log of every term, as in binary_log_rows()
    term <- 0
    for (k in seq_len(bin$q)) {
      ll <- numeric(length(z))
      for (j in which(bin$fac == k & sign != 0)) {
        lin <- par$scale *
          (par$lam[j] * (mode[k] + z) - par$tau[j]) /
          par$sig[j]
        ll <- ll + binary_item_lp(sign[j] * lin, par$link)
      }
      term <- if (k == 1L) ll else outer(as.numeric(term), ll, "+")
    }
    term <- term + binary_log_weights(par, bin, centre = mu - mode)
    rows <- which(pat == p)
    cell <- sample.int(
      length(term),
      length(rows),
      replace = TRUE,
      prob = exp(term - max(term))
    )
    at <- arrayInd(cell, rep(length(z), bin$q))
    eta[rows, ] <- rep(mode, each = length(rows)) + z[at]
  }
  eta <- eta + (stats::runif(length(eta)) - 0.5) * step
  eta + rep(par$centre, each = nrow(eta))
}

# The patterns in the rows `rows` of the covariates whose posterior mode is
# within 4 of the end of the grid, or beyond it. Most modes need no search. The
# log posterior at the mode m is at least that at any point e. So with a(e) <= 0
# the log-likelihood of the answers at e,
#   (m - mu)' prec (m - mu) <= -2 a(e) + (e - mu)' prec (e - mu).
# The left side is at least the square of each element of m - mu, because the
# factors have unit variances. The points e are mu and the centre of the grid.
binary_pulled_out <- function(x, bin, rows) {
  pats <- which(bin$x_of_pat %in% rows)
  if (length(pats) == 0L) {
    return(integer(0))
  }
  par <- binary_pars(x, bin)
  mu <- binary_means(par, bin)[bin$x_of_pat[pats], , drop = FALSE]
  sign <- (bin$y1 - bin$y0)[pats, , drop = FALSE]
  fit <- function(eta) {
    z <- eta[, bin$fac, drop = FALSE] * rep(par$lam, each = nrow(eta))
    z <- z - rep(par$tau, each = nrow(eta))
    z <- par$scale * z / rep(par$sig, each = nrow(eta))
    rowSums((sign != 0) * binary_item_lp(sign * z, par$link))
  }
  pull <- pmin(
    -2 * fit(mu),
    -2 * fit(0 * mu) + rowSums((mu %*% par$prec) * mu)
  )
  end <- bin$grid$half - 4
  check <- which(binary_row_max(abs(mu)) + sqrt(pull) > end)
  out <- vapply(
    check,
    function(i) {
      max(abs(binary_score_mode(mu[i, ], sign[i, ], par, bin$fac))) > end
    },
    logical(1)
  )
  pats[check[out]]
}

# The posterior mode of the factors of a person with means `mu`, less their
# centre, and `sign` 1, -1 or 0 for an item in its second category, in its first
# or not observed. Newton's method with halved steps, on a log-concave density.
# The mode is the centre of a grid, so a rough one is enough.
binary_score_mode <- function(mu, sign, par, fac) {
  slope <- sign * par$scale * par$lam / par$sig
  cut <- sign * par$scale * par$tau / par$sig
  value <- function(eta) {
    lp <- binary_item_lp(slope * eta[fac] - cut, par$link)
    sum(lp) - sum((eta - mu) * (par$prec %*% (eta - mu))) / 2
  }
  by_factor <- function(v) {
    vapply(seq_along(mu), function(k) sum(v[fac == k]), numeric(1))
  }
  eta <- mu
  here <- value(eta)
  for (iter in seq_len(100L)) {
    z <- slope * eta[fac] - cut
    item <- binary_item(z, binary_item_lp(z, par$link), par$link)
    # The probit loses the digits of w and d1 where z is very negative
    if (par$link == "probit") {
      low <- which(z < -1e3)
      item$d1[low] <- -z[low] - 1 / z[low]
      item$w[low] <- 1
    }
    score <- by_factor(slope * item$d1) - drop(par$prec %*% (eta - mu))
    info <- par$prec + diag(by_factor(slope^2 * item$w), length(mu))
    move <- solve(info, score)
    there <- value(eta + move)
    while (there < here && max(abs(move)) > 1e-3) {
      move <- move / 2
      there <- value(eta + move)
    }
    if (max(abs(move)) <= 1e-3) {
      break
    }
    eta <- eta + move
    here <- there
  }
  eta
}

# Warn that the persons in `rows` of the data have no factor scores
warn_binary_far <- function(rows, new) {
  cli_warn(
    c(
      "The covariates of {length(rows)} person{?s} move the mean of a factor too
       far from the data of the fit, so {?this/these} person{?s} {?has/have} no
       factor scores.",
      "x" = "See row{cli::qty(length(rows))}{?s} {rows} of
             {if (new) 'the new data' else 'the data of the fit'}.",
      "i" = if (new) {
        "The covariates in {.arg newdata} must be on the scale of those in the
         fit. If the fit had centred covariates, subtract the same means."
      } else {
        "Look for outliers in the covariates."
      }
    ),
    class = "inlavaan_binary_far"
  )
}

# One data set of n rows from the model at lavaan's parameters x, in the
# categories of the data. With covariates, the rows have the covariates of the
# persons of the fit, in their order, or those of persons drawn with replacement
# when n is another number. Items coded by two numbers in increasing order are
# numbers. Any other item is an ordered factor, so that a refit reads its
# categories in the same order.
binary_simulate <- function(x, int, n) {
  glist <- get_SEM_param_matrix(x, int$lavmodel)[[1L]]
  lam <- glist$lambda
  p <- nrow(lam)
  eta <- matrix(rnorm(n * ncol(lam)), n) %*% chol(glist$psi)
  cov_x <- NULL
  if (!is.null(glist$gamma)) {
    used <- which(rowSums(!is.na(int$lavdata@X[[1L]])) > 0)
    if (n != length(used)) {
      used <- used[sample.int(length(used), n, replace = TRUE)]
    }
    cov_x <- int$lavdata@eXo[[1L]][used, , drop = FALSE]
    eta <- eta + tcrossprod(cov_x, glist$gamma)
    colnames(cov_x) <- int$lavdata@ov.names.x[[1L]]
  }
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
  out <- as.data.frame(stats::setNames(out, int$lavdata@ov.names[[1L]]))
  if (is.null(cov_x)) out else cbind(out, as.data.frame(cov_x))
}
