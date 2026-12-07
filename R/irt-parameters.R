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
#'   b_j = \frac{\tau_j}{\lambda_j}, \quad d_j = -a_j b_j,}
#' so that the probability of the second category is
#' \eqn{F\{a_j (\eta - b_j)\} = F(a_j \eta + d_j)}, for a factor \eqn{\eta}
#' with mean 0 and variance 1. Under the probit link \eqn{F} is the normal
#' distribution function and \eqn{c = 1}: the two-parameter normal ogive model.
#' With `link = "logit"` \eqn{F} is the logistic distribution function and
#' \eqn{c = \pi / \sqrt{3}}: the two-parameter logistic (2PL) model.
#'
#' The estimate is the posterior median, and `mad` is the median absolute
#' deviation, scaled to the SD of a normal distribution. Means and SDs are not
#' given: a loading near 1 gives a very large discrimination, and a loading
#' near 0 a very large difficulty of either sign.
#'
#' @returns A data frame with three rows for each item (`par` is `"a"`, the
#'   discrimination, `"b"`, the difficulty, or `"d"`, the intercept), and the
#'   columns `item`, `factor`, `par`, `est`, `mad`, `ci.lower` and `ci.upper`.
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
  draws <- list(a = slope * lam, b = tau / lam, d = -slope * tau)
  probs <- c((1 - level) / 2, (1 + level) / 2)
  lv <- colnames(get_SEM_param_matrix(x[1L, ], int$lavmodel)[[1L]]$psi)
  out <- lapply(seq_len(bin$p), function(j) {
    one <- vapply(
      draws,
      function(z) {
        c(
          stats::median(z[, j]),
          stats::mad(z[, j]),
          stats::quantile(z[, j], probs, names = FALSE)
        )
      },
      numeric(4)
    )
    data.frame(
      item = int$lavdata@ov.names[[1L]][j],
      factor = lv[bin$fac[j]],
      par = names(draws),
      est = one[1L, ],
      mad = one[2L, ],
      ci.lower = one[3L, ],
      ci.upper = one[4L, ]
    )
  })
  out <- do.call(rbind, out)
  rownames(out) <- NULL
  out
}
