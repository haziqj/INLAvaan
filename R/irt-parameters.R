#' Item response theory parameters of binary items
#'
#' Gives the discrimination and the difficulty of each item of a factor model
#' of binary items, from the posterior of its standardised loadings and
#' thresholds.
#'
#' @param object A fit of class [INLAvaan] whose items are all binary (see the
#'   section "Ordinal and binary data" of [inlavaan()]).
#' @param level The level of the credible intervals. Default 0.95.
#' @param nsamp The number of posterior draws. Default 4000.
#'
#' @details
#' For item \eqn{j}, with standardised loading \eqn{\lambda_j} and threshold
#' \eqn{\tau_j}, the parameters are
#' \deqn{a_j = \frac{c \lambda_j}{\sqrt{1 - \lambda_j^2}}, \quad
#'   b_j = \frac{\tau_j}{\lambda_j},}
#' so that the probability of the second category is
#' \eqn{F\{a_j (\eta - b_j)\}}, for a factor \eqn{\eta} with mean 0 and
#' variance 1. In a model with covariates of the factors, the variance of 1 is the
#' residual one, and the mean is 0 for a person whose covariates are all 0. Under
#' the probit link \eqn{F} is the normal
#' distribution function and \eqn{c = 1}: the two-parameter normal ogive model.
#' With `link = "logit"` \eqn{F} is the logistic distribution function and
#' \eqn{c = \pi / \sqrt{3}}: the two-parameter logistic (2PL) model.
#'
#' The estimates are posterior medians, where [summary()] gives posterior means.
#' A difficulty divides by the loading, so it has no posterior mean when the
#' loading can be zero, however unlikely that is. A discrimination has the same
#' problem when the loading can reach 1. An average of draws is then ruled by
#' the few most extreme ones, while the median and the interval are stable.
#'
#' @returns A data frame with a row for each item and the columns `item`,
#'   `factor`, `a` (the discrimination), `a.lower`, `a.upper`, `b` (the
#'   difficulty), `b.lower` and `b.upper`.
#'
#' @seealso [inlavaan()], [parameterestimates()]
#'
#' @example inst/examples/ex-irt-parameters.R
#'
#' @export
irt_parameters <- function(object, level = 0.95, nsamp = 4000) {
  if (!is(object, "INLAvaan")) {
    cli_abort("{.arg object} must be an {.cls INLAvaan} object.")
  }
  int <- check_fit_layout(object@external$inlavaan_internal, "irt_parameters")
  if (!is_binary_fit(int)) {
    cli_abort("{.fn irt_parameters} needs a model of binary items.")
  }
  check_pe_level(level)
  int <- binary_std(int)
  bin <- binary_setup(
    int$lavmodel,
    int$lavdata,
    11L,
    int$binary$link,
    "laplace"
  )
  x <- sample_params_posterior(int, nsamp)$x_samp
  # Draws by items, with the fixed loadings and thresholds in place
  lam <- matrix(bin$lambda0, nrow(x), bin$p, byrow = TRUE)
  lam[, bin$lam_j] <- x[, bin$lam_x]
  tau <- matrix(bin$tau0, nrow(x), bin$p, byrow = TRUE)
  tau[, bin$tau_j] <- x[, bin$tau_x]
  slope <- binary_link_scale(bin$link) / sqrt(1 - lam^2)
  draws <- list(a = slope * lam, b = tau / lam)
  probs <- c((1 - level) / 2, (1 + level) / 2)
  lv <- colnames(get_SEM_param_matrix(x[1L, ], int$lavmodel)[[1L]]$psi)
  out <- data.frame(
    item = int$lavdata@ov.names[[1L]],
    factor = lv[bin$fac]
  )
  for (par in names(draws)) {
    z <- draws[[par]]
    q <- apply(z, 2L, stats::quantile, c(0.5, probs), names = FALSE)
    out[[par]] <- q[1L, ]
    out[[paste0(par, ".lower")]] <- q[2L, ]
    out[[paste0(par, ".upper")]] <- q[3L, ]
  }
  structure(out, level = level, class = c("inlavaan_irt", "data.frame"))
}

#' @exportS3Method print inlavaan_irt
print.inlavaan_irt <- function(x, digits = 3L, ...) {
  out <- as.data.frame(x)
  class(out) <- "data.frame"
  num <- vapply(out, is.numeric, logical(1))
  out[num] <- lapply(out[num], formatC, digits = digits, format = "f")
  print(out, row.names = FALSE, right = TRUE, ...)
  level <- attr(x, "level")
  # A part of the table keeps no level
  if (!is.null(level)) {
    cat(col_muted(paste0(
      "# ",
      symbol$info,
      " Posterior medians, with ",
      format(100 * level),
      "% credible intervals\n"
    )))
  }
  invisible(x)
}
