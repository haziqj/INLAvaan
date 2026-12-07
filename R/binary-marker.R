# Binary factor models scaled by a marker item (std.lv = FALSE). The fit is
# always that of factors with variance 1, whose loadings are held as angles (see
# R/binary-model.R). It is the same model on another scale. If factor k has its
# marker loading fixed at c, and the standardised loading of the marker is
# lambda_1k, then with s_k = lambda_1k / c the parameters on the marker scale are
#   lambda_jk / s_k,  psi_kk = s_k^2,  psi_kl = rho_kl s_k s_l,
# and the thresholds do not change. The marker scale is used for reports only:
# the posterior draws are converted and summarised.
#
# The internal list of such a fit holds the parameter table, the model and the
# summary on the marker scale, and its field `marker` the table and the model of
# the fit with the conversion. binary_std() puts the fitted ones back.

# The number of draws that the summary on the marker scale uses at least
binary_marker_nsamp <- 10000L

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

## ----- The conversion --------------------------------------------------------

# Where each free parameter of the marker table `pt` comes from in the fitted
# table `pt_std`
binary_marker_spec <- function(std, pt, pt_std, lavmodel_std) {
  key <- function(tab) paste(tab$lhs, tab$op, tab$rhs)
  rows <- which(pt$free > 0L)
  rows <- rows[order(pt$free[rows])]
  at_factor <- function(name) match(name, std$factors)
  op <- pt$op[rows]
  is_load <- op == "=~"
  is_psi <- op == "~~"
  list(
    partable = pt_std,
    lavmodel = lavmodel_std,
    factors = std$factors,
    values = std$values,
    marker_x = pt_std$free[match(
      paste(std$factors, "=~", std$items),
      key(pt_std)
    )],
    # 0 for a factor variance, which is not free in the fitted model
    from = pt_std$free[match(key(pt)[rows], key(pt_std))],
    by = ifelse(is_load, at_factor(pt$lhs[rows]), NA_integer_),
    times1 = ifelse(is_psi, at_factor(pt$lhs[rows]), NA_integer_),
    times2 = ifelse(is_psi, at_factor(pt$rhs[rows]), NA_integer_)
  )
}

# The scales s_k of draws x of the fitted parameters, a column for each factor
# with a marker
binary_marker_scale <- function(x, spec) {
  x[, spec$marker_x, drop = FALSE] / rep(spec$values, each = nrow(x))
}

# Draws x of the fitted parameters on the marker scale
binary_to_marker <- function(x, spec) {
  s <- binary_marker_scale(x, spec)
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

## ----- The report ------------------------------------------------------------

# The internal list `out` of the fitted model, with its reports on the marker
# scale. `fit0` is lavaan's object of the model as the user wrote it, and `pt`
# its parameter table.
binary_marker_report <- function(out, fit0, pt, std) {
  spec <- binary_marker_spec(std, pt, out$partable, out$lavmodel)
  n <- max(out$nsamp, binary_marker_nsamp)
  x_std <- sample_params_posterior(out, n)$x_samp
  s <- binary_marker_scale(x_std, spec)
  centre <- apply(s, 2L, stats::median)
  # A marker whose loading can be near zero or of either sign
  weak <- colMeans(
    s * rep(sign(centre), each = n) < 0.1 * rep(abs(centre), each = n)
  )
  if (any(weak > 0.001)) {
    weak_items <- std$items[weak > 0.001]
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
  draws <- binary_to_marker(x_std, spec)
  free <- which(pt$free > 0L)
  free <- free[order(pt$free[free])]
  colnames(draws) <- pt$names[free]
  vcov_x <- stats::cov(draws)
  defs <- NULL
  if (any(pt$op == ":=")) {
    found <- get_defpars(draws, pt, fit0@Model)
    out$def_undefined <- attr(found, "undefined")
    defs <- attr(found, "draws")
    colnames(defs) <- pt$names[pt$op == ":="]
  }
  all_draws <- cbind(draws, defs)
  parts <- apply(
    all_draws,
    2L,
    function(y) summarise_samples(y[is.finite(y)]),
    simplify = FALSE
  )
  old <- out$summary
  summ <- as.data.frame(do.call(rbind, lapply(parts, `[[`, "summary")))
  summ$kld <- summ$vb_shift_sigma <- NA_real_
  # The priors of the loadings and correlations are on the standardised scale,
  # so only those of the thresholds are shown
  summ$Prior <- NA_character_
  tau <- intersect(pt$names[pt$op == "|"], rownames(old))
  summ[tau, "Prior"] <- old[tau, "Prior"]
  resid <- rownames(old) %in% pt$names[binary_residual_rows(pt, out)]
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
