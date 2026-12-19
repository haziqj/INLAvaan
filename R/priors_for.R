#' Specify priors for a SEM
#'
#' Specify priors for a SEM, similar to how [blavaan::dpriors()] works.
#'
#' This function provides a convenient way to specify prior distributions for
#' different types of parameters in a structural equation model (SEM). It uses a
#' registry of default priors for common lavaan parameter types (e.g., loadings,
#' regressions, residuals, etc.) and allows users to override these defaults by
#' passing named arguments.
#'
#' The parameter names, and default settings, are:
#' \itemize{
#'   \item \code{nu = "normal(0,32)"}: Observed variable intercepts
#'   \item \code{alpha = "normal(0,10)"}: Latent variable intercepts
#'   \item \code{lambda = "normal(0,10)"}: Factor loadings
#'   \item \code{beta = "normal(0,10)"}: Regression coefficients
#'   \item \code{wmat = "normal(0,10)"}: Composite weights (\code{<~})
#'   \item \code{theta = "gamma(1,.5)[sd]"}: Residual variances (prior on the
#'     standard deviation)
#'   \item \code{psi = "gamma(1,.5)[sd]"}: Latent variable variances (prior on
#'     the standard deviation)
#'   \item \code{rho = "beta(1,1)"}: Correlations (both latent and observed)
#'   \item \code{tau = "normal(0,1.5)"}: Thresholds of binary items. With
#'     covariates of the factors, the prior is on the thresholds at the means of
#'     the covariates, also when you set it here or with \code{prior()}. The
#'     entry \code{threshold_prior = "zero"} of [inlavaan_control()] puts it at
#'     covariates of 0. The loadings of binary items are correlations, and the
#'     default prior of \code{lambda} becomes \code{"beta(1,1)"} for them (see
#'     the section "Ordinal and binary data" of [inlavaan()])
#' }
#'
#' Note that the normal distributions are parameterised using standard
#' deviations, and not variances. For example, \code{normal(0,10)} means a
#' normal distribution with mean 0 and standard deviation 10 (not variance 10).
#'
#' @section Scale qualifiers:
#' A prior on a variance parameter (\code{theta}, \code{psi}) is a
#' \code{normal} or a \code{gamma} distribution. A qualifier after it states
#' the scale that the prior is on:
#' \itemize{
#'   \item \code{[var]}: Prior is on the variance \eqn{\sigma^2}. Example:
#'     \code{"gamma(1,0.5)[var]"} places a Gamma(1, 0.5) prior on the variance.
#'     A prior with no qualifier is also on the variance.
#'   \item \code{[sd]}: Prior is on the standard deviation \eqn{\sigma}.
#'     Example: \code{"gamma(1,0.5)[sd]"} places a Gamma(1, 0.5) prior on
#'     \eqn{\sigma = \sqrt{\text{variance}}}.
#'   \item \code{[prec]}: Prior is on the precision \eqn{\tau = 1/\sigma^2}.
#'     Example: \code{"gamma(1,1)[prec]"} places a Gamma(1, 1) prior on
#'     \eqn{\tau = 1/\text{variance}}. This corresponds to an Inverse-Gamma
#'     prior on the variance.
#' }
#' The necessary Jacobian adjustment is applied automatically.
#'
#' A \code{normal} prior on a variance, a standard deviation or a precision is
#' truncated at zero, so that it is a proper distribution on the positive
#' values. For example, \code{"normal(0,1)[sd]"} is a half-normal prior on the
#' standard deviation.
#'
#' The qualifiers apply to priors on variances only. A qualifier on any other
#' parameter (a loading, a regression coefficient, an intercept, a threshold,
#' a correlation or covariance, or a composite weight) is an error. A
#' \code{beta} prior is for correlations (\code{rho}), and a \code{beta}
#' prior on a variance is an error.
#'
#' blavaan reads a \code{gamma} prior with no qualifier as a prior on the
#' precision, whereas INLAvaan reads it as a prior on the variance. The
#' qualifiers \code{[var]}, \code{[sd]} and \code{[prec]} mean the same in both
#' packages, so use one of them when the same syntax is fitted with both.
#' INLAvaan shows a message, once per session, when a \code{gamma} prior on a
#' variance has no qualifier.
#'
#' @section Priors on correlations:
#' A prior on a covariance, set with \code{rho} or in the model syntax, is a
#' prior on the correlation. The usual choice is \code{beta(a,b)}, stretched
#' to \eqn{(-1, 1)}, and \code{beta(1,1)} is uniform. A \code{normal} prior
#' is also possible, and is cut to \eqn{(-1, 1)}. For example,
#' \code{"normal(0.3,0.2)"} favours correlations around 0.3, while
#' \code{"normal(0,1)"} is nearly flat. A \code{gamma} prior allows positive
#' correlations only, and needs a positive starting value, for example
#' \code{f1 ~~ start(0.3)*f2}.
#'
#' The cut takes away part of the mass of the prior (32% for
#' \code{"normal(0,1)"}). The posterior does not depend on this constant, but
#' the marginal log-likelihood does. With \code{cor_map = "xcpc"} (see
#' [inlavaan_control()]) it is corrected for a correlation that is in no
#' equality constraint. With the default \code{"tanh"} it is not, so a Bayes
#' factor for or against such a correlation is off by that mass.
#'
#' @param ... Named arguments specifying prior distributions for lavaan
#'   parameter types.
#'
#' @returns A named character vector of prior specifications, where names
#'   correspond to lavaan parameter types (e.g., "lambda", "beta", "theta",
#'   etc.) and values are character strings specifying the prior distribution
#'   (e.g., \code{"normal(0,10)"}, \code{"gamma(1,0.5)[sd]"},
#'   \code{"gamma(1,1)[prec]"}, etc.).
#'
#' @seealso [inlavaan()], [acfa()], [asem()], [agrowth()]
#'
#' @export
#'
#' @examples
#' priors_for(nu = "normal(0,10)", lambda = "normal(0,1)", rho = "beta(3,3)")
#'
#' # Precision-scale prior for residual variances (blavaan-style)
#' priors_for(theta = "gamma(1,1)[prec]")
#'
#' # Half-normal prior on the standard deviations of the latent variables
#' priors_for(psi = "normal(0,1)[sd]")
priors_for <- function(...) {
  userspec <- list(...)

  # Ensure the user didn't just pass strings without names
  if (length(userspec) > 0 && is.null(names(userspec))) {
    cli_abort(c(
      "Every argument of {.fn priors_for} must be named.",
      "i" = "For example: {.code priors_for(lambda = \"normal(0,1)\")}."
    ))
  }

  # The prior distribution dictionary
  # fmt: skip
  out <- list(
    nu     = "normal(0,32)",     # Intercepts
    alpha  = "normal(0,10)",     # Latent intercepts
    lambda = "normal(0,10)",     # Loadings
    beta   = "normal(0,10)",     # Regressions
    wmat   = "normal(0,10)",     # Composite weights
    theta  = "gamma(1,.5)[sd]",  # Residual SDs
    psi    = "gamma(1,.5)[sd]",  # Latent SDs
    rho    = "beta(1,1)",        # Correlations
    tau    = "normal(0,1.5)"     # Thresholds
  )

  # Merge: user specifications overwrite the registry
  if (length(userspec) > 0) {
    for (name in names(userspec)) {
      out[[name]] <- userspec[[name]]
    }
  }

  unlist(out)
}
