#' Deviance for INLAvaan Models
#'
#' Extract the (Bayesian) deviance of a fitted \code{INLAvaan} model. Unlike
#' \pkg{lavaan}, which has no \code{deviance()} method, this follows the
#' BUGS/JAGS/Stan convention: "deviance" is \eqn{-2} times the log-likelihood,
#' summarised over the posterior.
#'
#' @param object An object of class [INLAvaan].
#' @param type Character. \code{"mean"} (default) returns the posterior mean
#'   deviance \eqn{\bar{D} = E[-2\log p(y \mid \theta)]}, averaged over
#'   posterior draws. \code{"plugin"} returns the deviance evaluated at the
#'   centre of the posterior approximation,
#'   \eqn{\hat{D} = -2\log p(y \mid \hat\theta)} (matching
#'   \code{-2 * logLik(object, type = "plugin")}). INLAvaan approximates the
#'   posterior on a transformed scale (variances on the log scale, for
#'   example), and \eqn{\hat\theta} is the mean after the VB correction on
#'   that scale, or the mode with \code{vb_correction = "none"}, mapped back to
#'   the model parameters. It is close to the posterior means that
#'   \code{coef(object)} returns, but it is not the same point. Both require the
#'   model to have been fitted with a \code{test} that includes
#'   \code{"dic"} (the default \code{"standard"} does).
#' @param ... Currently unused.
#'
#' @returns A length-one numeric of class \code{inlavaan_deviance}, with the
#'   effective number of parameters (\code{pD}) and \code{DIC} attached as
#'   attributes.
#'
#' @details
#' \eqn{\bar{D}} and \eqn{\hat{D}} are the two ingredients of the Deviance
#' Information Criterion, \eqn{DIC = \bar{D} + p_D} where
#' \eqn{p_D = \bar{D} - \hat{D}} is the effective number of parameters. Use
#' [compare()] to compare models by DIC (or Bayes factors, or LOO/WAIC)
#' rather than comparing raw deviances directly.
#'
#' This \eqn{p_D} is estimated from the posterior draws. [loo()] reaches the
#' same quantity in closed form as `pd_trace`, the trace
#' \eqn{\mathrm{tr}(\Sigma \mathcal{I})}; the two routes estimate one target
#' but do not agree exactly in a finite sample. Neither is `p_loo`, which
#' estimates something else entirely (see [loo()]).
#'
#' @seealso [logLik()], [compare()]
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
#'             test = "standard", silent = TRUE)
#'
#' deviance(fit)
#' attr(deviance(fit), "DIC")
#' }
#'
#' @importFrom stats deviance
#' @exportS3Method deviance INLAvaan
#' @name deviance
deviance.INLAvaan <- function(object, type = c("mean", "plugin"), ...) {
  type <- match.arg(type)
  int <- get_inlavaan_internal(object)
  if (is_binary_fit(int)) {
    abort_binary_method("`deviance()`", "Use {.fn loo} or {.fn compare}.")
  }
  if (!has_test(int, "dic")) {
    cli_abort(
      "{.fn deviance} requires DIC components. Refit with {.arg test}
       including {.val dic} (the default {.val standard} does)."
    )
  }
  val <- if (type == "mean") int$DIC$Dbar else int$DIC$Dhat
  structure(
    val,
    pD = int$DIC$pD,
    DIC = int$DIC$dic,
    class = "inlavaan_deviance"
  )
}

#' @exportS3Method print inlavaan_deviance
print.inlavaan_deviance <- function(x, digits = 3L, ...) {
  cat(sprintf("Deviance: %s\n", format(round(unclass(x), digits))))
  cat(col_muted(paste0(
    "# ",
    symbol$info,
    " pD = ",
    format(round(attr(x, "pD"), digits)),
    ", DIC = ",
    format(round(attr(x, "DIC"), digits)),
    "\n"
  )))
  invisible(x)
}
