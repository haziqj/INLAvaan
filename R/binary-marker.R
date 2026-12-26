# Binary factor models scaled by a marker item (std.lv = FALSE). The fit is
# always that of factors with variance 1, whose loadings are held as angles (see
# R/binary-model.R). It is the same model on another scale. If factor k has its
# marker loading fixed at c, and the standardised loading of the marker is
# lambda_1k, then with s_k = lambda_1k / c the parameters on the marker scale are
#   lambda_jk / s_k,  psi_kk = s_k^2,  psi_kl = rho_kl s_k s_l,
# and the thresholds do not change. A regression of factor k on covariates has
# its coefficients times s_k. The marker scale is used for reports only.
# The marginals of the thresholds, the factor variances and the loadings come
# from the marginals of the angles and their copula by a change of variables,
# with a sum over the angle of the marker for a loading. The covariances of the
# factors, the := parameters and vcov() come from converted posterior draws.
#
# A report on another scale than that of the fit gives posterior medians in
# place of means, and scaled MADs in place of SDs. Some of its parameters divide
# by something that can be zero: the loading of a marker, or on the theta scale
# the residual SD of an item. The posterior of such a ratio has tails so heavy
# that its mean or its SD does not exist, and the number that a sum over
# quantiles or draws gives only shows where the sum stops. The other parameters
# of the report follow the same rule, so that one table has one kind of estimate.
#
# parameterization = "theta" is another scale of the same model, where the
# residuals have the standard distribution of the link: normal with variance 1,
# or logistic with variance pi^2 / 3. So a loading is the probit or the logit
# slope. The fitted loadings and thresholds are first multiplied by c / sqrt(1 -
# lambda^2), with c the scale of the link, and the markers then act as above.
#
# The internal list of such a fit holds the parameter table, the model and the
# summary on the marker scale, and its field `marker` the table and the model of
# the fit with the conversion. binary_std() puts the fitted ones back.

# The number of draws that the summary on the marker scale uses at least
binary_marker_nsamp <- 10000L

## ----- The default of std.lv -------------------------------------------------

# A model of binary items has std.lv = TRUE unless the call gives std.lv, so
# that the default report is on the scale of the fit. Syntax that sets the scale
# of a factor itself, by a fixed loading or a row for the variance of the
# factor, keeps lavaan's default, and so do lavaan() models and parameter tables.
binary_default_std_lv <- function(lavargs, model, model_type) {
  given <- "std.lv" %in% arg_key(lavaan_arg_names(names(lavargs)))
  if (given || !is.character(model) || identical(model_type, "lavaan")) {
    return(lavargs)
  }
  # Positional arguments: their names differ across lavaan versions. The table
  # holds the fixed values as text.
  rows <- with_decimal_point(lavaan::lavParseModelString(
    paste(model, collapse = "\n"),
    TRUE,
    "old"
  ))
  load <- rows$op == "=~"
  fixed <- suppressWarnings(as.numeric(rows$fixed))
  own_scale <- any(load & !is.na(fixed) & fixed != 0) ||
    any(rows$op == "~~" & rows$lhs == rows$rhs & rows$lhs %in% rows$lhs[load])
  if (!own_scale) {
    lavargs$std.lv <- TRUE
  }
  lavargs
}

## ----- The model that is fitted ----------------------------------------------

# The parameter table of the same model with factor variances of 1, or NULL when
# no factor has a marker. A factor has one when its variance is free and one of
# its loadings is fixed at a value that is not zero. Models outside the scope
# are left to check_binary_model().
binary_std_table <- function(pt) {
  if (any(pt$op %in% c("==", "<", ">"))) {
    return(NULL)
  }
  latent <- unique(pt$lhs[pt$op == "=~"])
  is_var <- pt$op == "~~" & pt$lhs == pt$rhs
  marker <- scaled <- integer(0)
  for (f in latent) {
    v <- which(is_var & pt$lhs == f & pt$free > 0L)
    l <- which(pt$op == "=~" & pt$lhs == f & pt$free == 0L)
    l <- l[!is.na(pt$ustart[l]) & pt$ustart[l] != 0]
    if (length(v) == 1L && length(l) == 1L) {
      marker <- c(marker, l)
      scaled <- c(scaled, v)
    }
  }
  if (length(marker) == 0L) {
    return(NULL)
  }
  fixed_cov <- pt$op == "~~" &
    !is_var &
    pt$free == 0L &
    !is.na(pt$ustart) &
    pt$ustart != 0 &
    (pt$lhs %in% pt$lhs[scaled] | pt$rhs %in% pt$lhs[scaled])
  if (any(fixed_cov)) {
    cli_abort(
      c(
        "A covariance of two factors cannot be fixed at a value other than 0
         when the factors are scaled by a marker item.",
        "i" = "Use {.code std.lv = TRUE}."
      ),
      class = c("inlavaan_binary_scope", "inlavaan_ordinal"),
      call = NULL
    )
  }
  fixed_reg <- pt$op == "~" &
    pt$free == 0L &
    !is.na(pt$ustart) &
    pt$ustart != 0 &
    pt$lhs %in% pt$lhs[scaled]
  if (any(fixed_reg)) {
    cli_abort(
      c(
        "A regression coefficient of a factor cannot be fixed at a value other
         than 0 when the factor is scaled by a marker item.",
        "i" = "Use {.code std.lv = TRUE}, and free a loading that the model
               syntax fixes, such as {.code 1*y1}."
      ),
      class = c("inlavaan_binary_scope", "inlavaan_ordinal"),
      call = NULL
    )
  }
  has_prior <- !is.null(pt$prior) &&
    any(!is.na(pt$prior[scaled]) & nzchar(pt$prior[scaled]))
  if (has_prior) {
    cli_abort(
      c(
        "The variance of a factor of binary items cannot have a prior.",
        "i" = "The priors are on the standardised loadings."
      ),
      class = "inlavaan_prior_scale",
      call = NULL
    )
  }
  # It would be on the coefficient in residual SDs, and not on the one reported
  if (!is.null(pt$prior)) {
    reg <- pt$op == "~" & pt$free > 0L & pt$lhs %in% pt$lhs[scaled]
    if (any(!is.na(pt$prior[reg]) & nzchar(pt$prior[reg]))) {
      cli_abort(
        c(
          "A regression coefficient of a factor cannot have a prior when the
           factor is scaled by a marker item.",
          "i" = "Use {.code std.lv = TRUE}, and free a loading that the model
                 syntax fixes, such as {.code 1*y1}. The coefficient, and its
                 prior, are then in residual SDs of the factor."
        ),
        class = "inlavaan_prior_scale",
        call = NULL
      )
    }
  }
  values <- pt$ustart[marker]
  pt <- as.list(pt)
  new_free <- pt$free > 0L
  new_free[marker] <- TRUE
  new_free[scaled] <- FALSE
  # Loadings start at 0.6, with the sign that lavaan gives them
  loads <- pt$op == "=~" & new_free
  way <- sign(pt$start)
  way[is.na(way) | way == 0] <- 1
  pt$start[loads] <- 0.6 * way[loads]
  pt$start[scaled] <- 1
  pt$start[pt$op == "~~" & pt$lhs != pt$rhs & new_free] <- 0
  # A shared label keeps its shared index, which check_binary_model() refuses
  shared <- pt$free > 0L & duplicated(pt$free)
  pt$free <- ifelse(new_free, cumsum(new_free), 0L)
  pt$ustart[new_free] <- NA
  pt$ustart[scaled] <- 1
  pt$est <- pt$se <- NULL
  keep <- pt$op != ":="
  out <- lapply(pt, function(col) {
    if (length(col) == length(keep)) col[keep] else col
  })
  list(
    table = out,
    factors = pt$lhs[marker],
    items = pt$rhs[marker],
    values = values,
    shared = any(shared)
  )
}

# On the theta scale every loading and threshold must be free, but for the
# markers: a value fixed there is another model than the same value on the
# scale of the fit
check_binary_theta <- function(pt) {
  fixed <- pt$free == 0L & !is.na(pt$ustart) & pt$ustart != 0
  latent <- unique(pt$lhs[pt$op == "=~"])
  var_free <- pt$op == "~~" & pt$lhs == pt$rhs & pt$free > 0L
  has_marker <- pt$lhs %in% intersect(latent, pt$lhs[var_free])
  bad <- (pt$op == "=~" & fixed & !has_marker) |
    (pt$op == "|" & pt$free == 0L)
  if (any(bad)) {
    cli_abort(
      c(
        "{.code parameterization = \"theta\"} does not take fixed loadings or
         thresholds, other than a marker item.",
        "i" = "Use the delta parameterisation, the default."
      ),
      class = c("inlavaan_binary_scope", "inlavaan_ordinal"),
      call = NULL
    )
  }
  # lavaan fixes the residual variances at 1. Another value would be ignored.
  resid <- pt$op == "~~" &
    pt$lhs == pt$rhs &
    !pt$lhs %in% latent &
    !pt$exo %in% 1L
  if (any(resid & (pt$free > 0L | !(pt$ustart %in% 1)))) {
    cli_abort(
      c(
        "The residual variances of binary items cannot be set in the model.",
        "i" = "{.code parameterization = \"theta\"} fixes them at the variance
               of the link."
      ),
      class = c("inlavaan_binary_scope", "inlavaan_ordinal"),
      call = NULL
    )
  }
  invisible(NULL)
}

# The model of a report on the theta scale, with the residual variances of the
# link. lavaan fixes them at 1.
binary_theta_residuals <- function(fit0, link) {
  value <- binary_link_scale(link)^2
  pt <- fit0@ParTable
  rows <- pt$op == "~~" &
    pt$lhs == pt$rhs &
    !pt$lhs %in% pt$lhs[pt$op == "=~"] &
    !pt$exo %in% 1L
  for (col in intersect(c("ustart", "start", "est"), names(pt))) {
    pt[[col]][rows] <- value
  }
  fit0@ParTable <- pt
  diag(fit0@Model@GLIST$theta) <- value
  fit0
}

## ----- The conversion --------------------------------------------------------

# Where each free parameter of the marker table `pt` comes from in the fitted
# table `pt_std`
binary_marker_spec <- function(
  std,
  pt,
  pt_std,
  lavmodel_std,
  theta = FALSE,
  link = "probit"
) {
  loads <- which(pt_std$mat %in% "lambda_std" & pt_std$free > 0L)
  tau <- match(paste(pt_std$rhs[loads], "|"), paste(pt_std$lhs, pt_std$op))
  key <- function(tab) paste(tab$lhs, tab$op, tab$rhs)
  rows <- which(pt$free > 0L)
  rows <- rows[order(pt$free[rows])]
  at_factor <- function(name) match(name, std$factors)
  op <- pt$op[rows]
  is_load <- op == "=~"
  is_psi <- op == "~~"
  is_reg <- op == "~"
  list(
    partable = pt_std,
    lavmodel = lavmodel_std,
    theta = theta,
    link_scale = binary_link_scale(link),
    load_x = pt_std$free[loads],
    tau_x = pt_std$free[tau],
    factors = std$factors,
    values = std$values,
    marker_x = pt_std$free[match(
      paste(
        std$factors,
        rep("=~", length(std$factors)),
        std$items,
        recycle0 = TRUE
      ),
      key(pt_std)
    )],
    # 0 for a factor variance, which is not free in the fitted model
    from = as.integer(pt_std$free[match(key(pt)[rows], key(pt_std))]),
    by = ifelse(is_load, at_factor(pt$lhs[rows]), NA_integer_),
    times1 = ifelse(is_psi | is_reg, at_factor(pt$lhs[rows]), NA_integer_),
    times2 = ifelse(is_psi, at_factor(pt$rhs[rows]), NA_integer_)
  )
}

# Draws x of the fitted parameters on the theta scale, with factor variances of
# 1. Unchanged when the report is on the delta scale.
binary_to_theta <- function(x, spec) {
  if (spec$theta) {
    sig <- sqrt(1 - x[, spec$load_x, drop = FALSE]^2) / spec$link_scale
    x[, spec$load_x] <- x[, spec$load_x] / sig
    x[, spec$tau_x] <- x[, spec$tau_x] / sig
  }
  x
}

# The scales s_k of draws x of the fitted parameters, a column for each factor
# with a marker
binary_marker_scale <- function(x, spec) {
  x <- binary_to_theta(x, spec)
  x[, spec$marker_x, drop = FALSE] / rep(spec$values, each = nrow(x))
}

# Draws x of the fitted parameters on the marker scale
binary_to_marker <- function(x, spec) {
  s <- binary_marker_scale(x, spec)
  x <- binary_to_theta(x, spec)
  out <- matrix(1, nrow(x), length(spec$from))
  for (j in seq_along(spec$from)) {
    if (spec$from[j] > 0L) {
      out[, j] <- x[, spec$from[j]]
    }
    if (!is.na(spec$by[j])) {
      out[, j] <- out[, j] / s[, spec$by[j]]
    }
    for (k in c(spec$times1[j], spec$times2[j])) {
      if (!is.na(k)) {
        out[, j] <- out[, j] * s[, k]
      }
    }
  }
  out
}

# The internal list of a fit with the table and the model that were fitted
binary_std <- function(int) {
  if (!is.null(int$marker)) {
    int$partable <- int$marker$partable
    int$lavmodel <- int$marker$lavmodel
    int$marker <- NULL
  }
  int
}

## ----- Marginals by a change of variables -------------------------------------

# The quantiles at `probs` of X / Y, for X and Y given by their quantile
# functions (Y as a function of its normal score may be any function of it), and
# joined by a Gaussian copula with correlation rho. Given the normal score z_y,
# the ratio is at most r when X is on one side of r Y, so
#   P(X / Y <= r) = E[pnorm(+-(z_x(r Y) - rho z_y) / sqrt(1 - rho^2))],
# a sum over z_y. It is found on a grid of r that is fine near the middle and
# reaches far into the tails, and inverted there. When Y can change sign, the
# probability jumps at the score z0 where Y is 0, so the sum takes each side of
# z0 apart, with points that crowd towards it.
binary_ratio_quantile <- function(probs, x_fun, y_fun, rho) {
  zy <- seq(-6, 6, by = 0.05)
  w <- dnorm(zy)
  if (prod(sign(y_fun(pnorm(c(-6, 6))))) < 0) {
    z0 <- stats::uniroot(
      function(z) y_fun(pnorm(z)),
      c(-6, 6),
      tol = 1e-10
    )$root
    at <- (seq_len(120L) - 0.5) / 120
    zy <- c(z0 - (z0 + 6) * at^2, z0 + (6 - z0) * at^2)
    w <- dnorm(zy) * c((z0 + 6) * at, (6 - z0) * at)
  }
  w <- w / sum(w)
  y <- y_fun(pnorm(zy))
  # The normal score of X as a function of X
  zx <- seq(-6, 6, by = 0.01)
  x <- x_fun(pnorm(zx))
  once <- !duplicated(x)
  score <- function(v) {
    stats::approx(x[once], zx[once], v, yleft = -40, yright = 40)$y
  }
  mid_x <- x_fun(c(0.25, 0.5, 0.75))
  mid_y <- y_fun(c(0.25, 0.5, 0.75))
  iqr_x <- mid_x[3L] - mid_x[1L]
  iqr_y <- abs(mid_y[3L] - mid_y[1L])
  if (abs(mid_y[2L]) > 0.5 * iqr_y) {
    centre <- mid_x[2L] / mid_y[2L]
    width <- (iqr_x + abs(centre) * iqr_y) / abs(mid_y[2L])
  } else {
    # Y is around 0, and the ratio of the medians says nothing
    centre <- 0
    width <- (abs(mid_x[2L]) + iqr_x) / iqr_y
  }
  u <- seq(-10, 10, by = 0.02)
  grid <- centre + width * sinh(u)
  z <- (matrix(score(outer(grid, y)), length(grid)) -
    rep(rho * zy, each = length(grid))) /
    sqrt(1 - rho^2)
  cdf <- drop(pnorm(z * rep(ifelse(y > 0, 1, -1), each = length(grid))) %*% w)
  cdf <- cummax(cdf)
  keep <- !duplicated(cdf)
  at <- stats::approx(cdf[keep], u[keep], probs, rule = 2)$y
  centre + width * sinh(at)
}

# The quantile functions of the fitted parameters, by free index j: `angle` of a
# loading, and `tau` of a threshold on the delta or the theta scale. `corr` has
# the copula correlations. They hold for every loading_map. The marginal of a
# centred threshold (R/centring.R) is that of its centred coordinate, so its
# quantiles are those of the raw values in a draw of their own.
binary_marginals <- function(int) {
  int <- binary_std(int)
  pt <- int$partable
  map <- loading_map_name(pt)
  sn <- sample_params_marginals(
    int$theta_star,
    int$Omega,
    int$marginal_method,
    int$approx_data
  )
  corr <- stats::cov2cor(int$Omega)
  free_rows <- which(pt$free > 0L)
  free_rows <- free_rows[order(pt$free[free_rows])]
  q <- function(probs, j) {
    qsnorm(probs, sn[[j, "xi"]], sn[[j, "omega"]], sn[[j, "alpha"]])
  }
  angle <- function(probs, j) {
    qsnorm_angle(probs, sn[[j, "xi"]], sn[[j, "omega"]], sn[[j, "alpha"]], map)
  }
  moved <- pt$free[centring_summary_rows(pt)]
  own <- NULL
  # Draws of centred threshold j, over the residual SD on the theta scale. They
  # are made once, when a quantile needs them.
  tau_draws <- function(j, row, scale) {
    if (is.null(own)) {
      theta <- centring_own_draw(sn, corr, pt, centring_nsamp)
      own <<- list(theta = theta, tau = centring_draws(theta, NULL, pt)$draws)
    }
    out <- own$tau[, match(j, moved)]
    if (scale == "theta" && length(row) > 0L) {
      phi <- own$theta[, match(pt$free[row], centring_draw_cols(pt))]
      out <- out / pmax(cos(phi), 1e-8)
    }
    out
  }
  tau <- function(probs, j, scale) {
    item <- pt$lhs[free_rows[j]]
    row <- which(pt$mat %in% "lambda_std" & pt$free > 0L & pt$rhs == item)
    if (j %in% moved) {
      return(stats::quantile(tau_draws(j, row, scale), probs, names = FALSE))
    }
    if (length(row) == 0L || (map == "theta") == (scale == "theta")) {
      return(q(probs, j))
    }
    j1 <- pt$free[row]
    # The fitted t is tau / sigma under the theta map, and tau under the others
    by <- function(p) {
      sig <- cos(angle(p, j1))
      if (scale == "theta") pmax(sig, 1e-8) else 1 / pmax(sig, 1e-8)
    }
    binary_ratio_quantile(probs, function(p) q(p, j), by, corr[j, j1])
  }
  list(
    angle = angle,
    tau = tau,
    corr = corr,
    mat = pt$mat[free_rows]
  )
}

# The columns of `draws` (the free parameters on the scale of the report) that
# have a marginal by a change of variables, replaced by its quantiles at evenly
# spaced probabilities. A column then has its exact mean, SD and quantiles up to
# the spacing, but the rows are no longer joint draws.
binary_marker_marginals <- function(draws, out, spec) {
  n <- nrow(draws)
  probs <- (seq_len(n) - 0.5) / n
  marg <- binary_marginals(out)
  # A fitted loading on the scale of the report, before the markers
  load_q <- function(j) {
    function(p) {
      phi <- marg$angle(p, j)
      if (spec$theta) spec$link_scale * tan(phi) else sin(phi)
    }
  }
  scale_q <- function(k) {
    function(p) load_q(spec$marker_x[k])(p) / spec$values[k]
  }
  for (i in seq_len(ncol(draws))) {
    j <- spec$from[i]
    k <- spec$by[i]
    if (j == 0L) {
      # A factor variance
      draws[, i] <- sort(scale_q(spec$times1[i])(probs)^2)
    } else if (marg$mat[j] == "lambda_std" && !is.na(k)) {
      rho <- marg$corr[j, spec$marker_x[k]]
      draws[, i] <- binary_ratio_quantile(probs, load_q(j), scale_q(k), rho)
    } else if (marg$mat[j] == "lambda_std") {
      draws[, i] <- load_q(j)(probs)
    } else if (marg$mat[j] == "tau") {
      scale <- if (spec$theta) "theta" else "delta"
      draws[, i] <- marg$tau(probs, j, scale) *
        if (spec$theta) spec$link_scale else 1
    }
  }
  draws
}

## ----- The report ------------------------------------------------------------

# Warn when the scale of the report divides by something that can be near zero:
# the loading of a marker, or on the theta scale the residual SD of an item
warn_binary_scale <- function(out, spec, items) {
  marg <- binary_marginals(out)
  probs <- (seq_len(10000L) - 0.5) / 10000
  weak <- vapply(
    spec$marker_x,
    function(j) {
      s <- sin(marg$angle(probs, j))
      centre <- s[5000L]
      mean(s * sign(centre) <= 0.1 * abs(centre)) > 0.001
    },
    logical(1)
  )
  if (any(weak)) {
    weak_items <- items[weak]
    cli_warn(
      c(
        "The loading of the marker {cli::qty(weak_items)}item{?s}
         {.var {weak_items}} can be close to zero, and the estimates on the
         scale of the marker are not reliable.",
        "i" = "Use {.code std.lv = TRUE}, or another marker item."
      ),
      class = "inlavaan_binary_marker"
    )
  }
  if (spec$theta) {
    strong <- vapply(
      spec$load_x,
      function(j) mean(abs(sin(marg$angle(probs, j))) > 0.995) > 0.001,
      logical(1)
    )
    if (any(strong)) {
      pt <- spec$partable
      strong_items <- pt$rhs[match(spec$load_x[strong], pt$free)]
      cli_warn(
        c(
          "The standardised loading of {.var {strong_items}} can be close to 1
           or -1, and {cli::qty(strong_items)}{?its estimate/their estimates} on
           the theta scale {?is/are} not reliable.",
          "i" = "Use the delta parameterisation, the default."
        ),
        class = "inlavaan_binary_theta"
      )
    }
  }
  invisible(NULL)
}

# The internal list `out` of the fitted model, with its reports on the marker
# scale. `fit0` is lavaan's object of the model as the user wrote it, and `pt`
# its parameter table.
binary_marker_report <- function(out, fit0, pt, std) {
  theta <- fit0@Model@parameterization == "theta"
  spec <- binary_marker_spec(
    std,
    pt,
    out$partable,
    out$lavmodel,
    theta,
    out$binary$link
  )
  n <- max(out$nsamp, binary_marker_nsamp)
  x_std <- sample_params_posterior(out, n)$x_samp
  warn_binary_scale(out, spec, std$items)
  draws <- binary_to_marker(x_std, spec)
  free <- which(pt$free > 0L)
  free <- free[order(pt$free[free])]
  colnames(draws) <- pt$names[free]
  defs <- NULL
  if (any(pt$op == ":=")) {
    found <- get_defpars(draws, pt, fit0@Model)
    out$def_undefined <- attr(found, "undefined")
    defs <- attr(found, "draws")
    colnames(defs) <- pt$names[pt$op == ":="]
  }
  all_draws <- cbind(binary_marker_marginals(draws, out, spec), defs)
  parts <- apply(
    all_draws,
    2L,
    function(y) summarise_samples(y[is.finite(y)]),
    simplify = FALSE
  )
  old <- out$summary
  summ <- as.data.frame(do.call(rbind, lapply(parts, `[[`, "summary")))
  # Medians and scaled MADs (see the top of this file), and the rank
  # correlations of the draws, which always exist
  summ$Mean <- summ$`50%`
  summ$SD <- apply(all_draws, 2L, function(y) stats::mad(y[is.finite(y)]))
  sds <- summ$SD[seq_len(ncol(draws))]
  vcov_x <- stats::cor(draws, method = "spearman") * outer(sds, sds)
  summ$kld <- summ$vb_shift_sigma <- NA_real_
  # The priors of the loadings and correlations are on the standardised scale,
  # so only those of the thresholds are shown
  summ$Prior <- NA_character_
  tau <- intersect(pt$names[pt$op == "|"], rownames(old))
  if (!theta) {
    summ[tau, "Prior"] <- old[tau, "Prior"]
  }
  resid <- !theta & rownames(old) %in% pt$names[binary_residual_rows(pt, out)]
  if (any(resid)) {
    resid_names <- rownames(old)[resid]
    resid_draws <- binary_residual_draws(out)[, resid_names, drop = FALSE]
    old$Mean[resid] <- old$`50%`[resid]
    old$SD[resid] <- apply(resid_draws, 2L, stats::mad)
  }
  out$summary <- rbind(summ[names(old)], old[resid, ])
  out$pdf_data <- c(
    lapply(parts, `[[`, "pdf_data"),
    out$pdf_data[rownames(old)[resid]]
  )
  out$coefficients <- stats::setNames(
    summ$Mean[seq_len(ncol(draws))],
    colnames(draws)
  )
  out$vcov_x <- vcov_x
  out$summary_draws <- all_draws
  out$partable <- pt
  out$lavmodel <- fit0@Model
  out$marker <- spec
  out
}
