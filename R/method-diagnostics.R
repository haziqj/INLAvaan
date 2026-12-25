#' Convergence and Approximation Diagnostics for INLAvaan Models
#'
#' Extract convergence and approximation-quality diagnostics from a fitted
#' \code{INLAvaan} model.
#'
#' @param object An object of class [INLAvaan].
#' @param type Character. \code{"global"} (default) returns a named numeric
#'   vector of scalar diagnostics. \code{"param"} returns a data frame with one
#'   row per free parameter containing per-parameter diagnostics.
#'   \code{"flagged"} returns the parameters and the checks that the fit-time
#'   warning flags. An intercept that the fit centres is described in its
#'   centred coordinate (see \code{centring} in [inlavaan_control()]).
#' @param ... Currently unused.
#'
#' @details
#' The diagnostics are those of the engine that fits the model (the files of
#' inlavanilla that INLAvaan copies), in its order and under its names. Then
#' come the diagnostics that INLAvaan adds for structural equation models, and
#' last the names that INLAvaan 0.4.0 deprecates. Read the values by name, not
#' by position. A posterior SD here is the Laplace SD at the mode, \eqn{s_j},
#' the square root of the diagonal of \eqn{\Omega}, the covariance matrix of
#' the Laplace approximation. Values that a fit did not compute are
#' \code{NA}: the VB quantities with \code{vb_correction = "none"}, and the
#' scan quantities with Gaussian marginals (\code{marginal_method =
#' "gaussian"}) and for the intercepts of a saturated mean structure, whose
#' marginals are Gaussian, centred at the VB mean, and have no scan. The
#' \code{mean_gap} of such an intercept is \code{NA} too: its marginal is only
#' as accurate as the VB correction, and no scan checks its centre.
#'
#' \strong{Global diagnostics} (\code{type = "global"}):
#' \describe{
#'   \item{\code{npar}}{Number of free parameters.}
#'   \item{\code{converged}}{1 if the optimiser converged, 0 otherwise.}
#'   \item{\code{iterations}}{Number of optimiser iterations. When the
#'     gradient at the first mode is too large, the optimiser runs again from
#'     there, and this is the total of both runs.}
#'   \item{\code{grad_inf}}{L-infinity norm of the analytic gradient at the mode
#'     (max |grad|). Should be ~0 at convergence.}
#'   \item{\code{grad_inf_rel}}{Relative L-infinity norm of the analytic gradient
#'     (max |grad| / (|par| + 1e-6)).}
#'   \item{\code{grad_l2}}{L2 (Euclidean) norm of the analytic gradient at the mode.}
#'   \item{\code{mode_shift_max}}{Maximum, across parameters, of the Newton
#'     step at the reported mode in posterior-SD units
#'     (max |\eqn{\Omega} grad| / s). Unlike the raw gradient norms
#'     this is scale-free: it estimates how far the reported mode sits from
#'     the true posterior mode relative to the posterior uncertainty. Should
#'     be ~0 at convergence.}
#'   \item{\code{hess_cond}}{Condition number of the Hessian at the mode, the
#'     ratio of the largest to the smallest eigenvalue of \eqn{\Omega}. It
#'     depends on the units of the parameters.}
#'   \item{\code{hess_cond_cor}}{The same for the posterior correlation
#'     matrix, with each parameter in its own posterior-SD units, so it is
#'     free of units. Large values mean that some combination of the
#'     parameters is weakly identified. The fit-time check reads this one.}
#'   \item{\code{vb_applied}}{1 if VB correction was applied, 0 otherwise.}
#'   \item{\code{vb_shift_max}}{Maximum, across parameters, of the absolute
#'     VB correction in posterior-SD units (max |\code{vb_shift_sigma}|).}
#'   \item{\code{vb_kld_global}}{KL divergence between the Laplace Gaussian
#'     and its VB-shifted copy, \eqn{\frac12 \delta^\top \Omega^{-1}
#'     \delta}{delta' Omega^-1 delta / 2}, which is also the VB term of the
#'     marginal log-likelihood.}
#'   \item{\code{kld_max}}{Maximum per-parameter KL divergence from the VB correction.}
#'   \item{\code{kld_mean}}{Mean per-parameter KL divergence.}
#'   \item{\code{nmad_max}}{Maximum normalised max-absolute-deviation across
#'     the scanned marginals.}
#'   \item{\code{nmad_mean}}{Mean NMAD across the scanned marginals.}
#'   \item{\code{unscanned_mass_max}}{Maximum, across parameters, of
#'     \code{unscanned_mass} (see below). Before INLAvaan 0.4.0 it was
#'     \code{scan_end_mass_max}.}
#'   \item{\code{grad_gap_max}}{Maximum \code{grad_gap} (see below). Should be
#'     ~0.}
#'   \item{\code{vb_fallback}}{1 if the VB correction handed over to its
#'     fallback optimiser, 0 otherwise. It is recorded only: the fallback is a
#'     route of the solver, and the other VB checks judge where it lands.}
#'   \item{\code{vb_step_max}}{Maximum \code{vb_step_sigma} (see below).}
#'   \item{\code{vb_lhat}, \code{vb_j0}, \code{vb_j1}}{The check of the
#'     one-step VB correction, from a second pass of its rule at the step. The
#'     step is the first iterate of a fixed-point map whose fixed point is the
#'     VB mean, and it is close to that mean only where the map is a
#'     contraction. \code{vb_lhat} is the size of the residual of the VB
#'     equation at the step over its size at the mode. \code{vb_j0} and
#'     \code{vb_j1} are the slope of the map along the step, at the mode and
#'     at the step. The check passes when \code{vb_lhat} is below 1 and both
#'     slopes lie between -1 and 1, and a value that is not finite fails it.
#'     \code{NA} with \code{vb_correction = "full"}, and when the step was
#'     below \code{vb_tol} (see [inlavaan_control()]) in every parameter,
#'     which is too small to check.}
#'   \item{\code{vb_solve}}{1 if the check of the one-step VB correction
#'     failed, 0 if it passed, \code{NA} if it did not run. After a failed
#'     check the fit solves the VB equation instead, from the mode, at no more
#'     cost than the search for the mode and the Hessian took, and the
#'     fit-time warning says that the posterior is far from Gaussian along the
#'     mean correction (see below). \code{summary()} then gives the VB
#'     correction as \code{ONESTEP+SOLVE}.}
#'   \item{\code{mean_gap_max}}{Maximum, across parameters, of
#'     |\code{mean_gap}| (see below).}
#'   \item{\code{ridge_bend_max}}{Maximum \code{ridge_bend} (see below).}
#'   \item{\code{n_heavy_tails}}{Number of marginals with heavy tails, those
#'     whose \code{tails} is \code{FALSE}.}
#'   \item{\code{nsamp}}{Number of posterior samples drawn.}
#'   \item{\code{psi_npd_share}}{Share of the posterior draws in which the
#'     covariance matrix of the latent variables (\code{psi}) of some block is
#'     not positive definite. Each correlation is kept in (-1, 1) on its own,
#'     but a block of several free correlations can still leave the matrix
#'     indefinite, and the likelihood guards only the model-implied
#'     covariance matrix. Zero when no \code{psi} matrix has a free
#'     covariance.}
#'   \item{\code{theta_npd_share}}{The same share for the residual covariance
#'     matrix of the observed variables (\code{theta}).}
#'   \item{\code{inner_not_conv}}{For a model of binary items fitted with
#'     \code{inner_int = "esn"}, \code{"sn"} or \code{"mvc"}: the number of
#'     fits of a response pattern, over every evaluation of the fit, that
#'     stopped before their gradient met the tolerance. A pattern fit that does
#'     not converge gives an inexact log-likelihood. \code{NA} for other
#'     fits.}
#'   \item{\code{inner_grad_max}}{The largest gradient left by these pattern
#'     fits. \code{NA} for other fits.}
#'   \item{\code{vb_mcse_max}, \code{vb_mcse_mean}}{Deprecated, and always
#'     \code{NA}: the VB correction uses a deterministic rule, which has no
#'     quadrature error. They will be removed in INLAvaan 0.5.0.}
#' }
#'
#' \strong{Per-parameter diagnostics} (\code{type = "param"}):
#' A data frame with columns:
#' \describe{
#'   \item{\code{names}}{Parameter name.}
#'   \item{\code{grad}}{Analytic gradient of the negative log-posterior at the
#'     mode. Should be ~0 at convergence.}
#'   \item{\code{grad_abs}}{Absolute analytic gradient.}
#'   \item{\code{grad_rel}}{Relative analytic gradient |grad| / (|par| + 1e-6),
#'     with par the posterior mean on the internal scale.}
#'   \item{\code{mode_shift_sigma}}{Newton step at the reported mode in
#'     posterior-SD units. Should be ~0 at convergence.}
#'   \item{\code{kld}}{KL divergence between the Laplace Gaussian marginal and
#'     its VB-shifted copy, \code{vb_shift_sigma^2 / 2}.}
#'   \item{\code{vb_shift}}{VB correction shift (on the internal scale).}
#'   \item{\code{vb_shift_sigma}}{VB shift in units of posterior SD.}
#'   \item{\code{nmad}}{Normalised max-absolute-deviation of the skew-normal
#'     fit from the scanned posterior.}
#'   \item{\code{alpha}}{Shape parameter of the fitted skew-normal marginal,
#'     on the internal scale. Zero is a Gaussian marginal, and the sign gives
#'     the direction of the skew.}
#'   \item{\code{unscanned_mass}}{Mass the fitted marginal puts outside the
#'     window that was scanned to fit it,
#'     \eqn{F(\hat\theta_j - 4 s_j) + 1 - F(\hat\theta_j + 4 s_j)}, where
#'     \eqn{F} is the fitted skew-normal distribution function and
#'     \eqn{\hat\theta_j} the posterior mode. The marginal is fitted inside
#'     that window only, so mass outside it is extrapolation, and when this is
#'     large the 2.5\% and 97.5\% credible limits are the numbers to distrust.
#'     A Gaussian marginal gives \eqn{2\Phi(-4)} = 6.3e-05, and healthy fits
#'     sit between 1e-03 and 1e-02. Before INLAvaan 0.4.0 it was
#'     \code{scan_end_mass}.}
#'   \item{\code{grad_gap}}{How far the analytic gradient is from central
#'     differences of the log-posterior at the mode: the larger of the gap in
#'     slope per conditional posterior SD (about how far a wrong gradient
#'     moves the mode, in posterior SDs) and half the relative gap in
#'     curvature (about the relative error it makes in a posterior SD).
#'     Should be ~0.}
#'   \item{\code{vb_step_sigma}}{The step still to go at the VB mean, in
#'     posterior-SD units, as \code{mode_shift_sigma} is for the mode.
#'     \code{NA} after the default one-step VB correction when its check
#'     passed. When the check failed (\code{vb_solve}), it is the step still
#'     to go where the solve stopped: at \code{vb_tol}, at \code{vb_maxit}
#'     or at the cap on its cost that \code{vb_budget} sets (see
#'     [inlavaan_control()]). It is then not a check of its own, but the
#'     bullet on the failed check says how far the solve stopped short when it
#'     is above 0.1. With \code{vb_budget = 0} the fit stays at the mode, and
#'     it is the first step of the fixed-point rule from the mode. That step
#'     can be much larger than the distance from the mode to the VB mean, so
#'     it then overstates how far the solve stopped short.}
#'   \item{\code{mean_gap}}{Gap between the mean of the skew-normal marginal
#'     and the VB mean, in posterior-SD units. Both estimate the shift from the
#'     mode to the posterior mean, so a large gap says that the posterior is
#'     far from Gaussian along this parameter.}
#'   \item{\code{gamma1}}{The volume correction of the scan: the slope, per
#'     posterior SD, added to the scanned log-posterior for the changing
#'     volume of the other parameters.}
#'   \item{\code{tails}}{\code{FALSE} when the density at an end of the scan is
#'     still above 5\% of its peak: the tail is heavy there, and the
#'     skew-normal extrapolates it.}
#'   \item{\code{ridge_bend}}{The log-density, in nats, that the straight scan
#'     misses at 2 posterior SDs either side of the mode, where the ridge of
#'     high posterior density bends away from it. A large value means that
#'     the marginal may be too narrow: 0.25 is a posterior SD about 10\% too
#'     small. Above 1 the fit-time warning names the parameter (see below).
#'     With \code{marginal_scan = "laplace"} the scan follows the ridge, and
#'     the value is reported but not flagged.}
#'   \item{\code{grad_num}, \code{grad_diff}, \code{vb_mcse_sigma}}{Deprecated,
#'     and always \code{NA}: \code{grad_gap} checks the analytic gradient in
#'     place of \code{grad_num} and \code{grad_diff}, and the VB shift has no
#'     quadrature error. They will be removed in INLAvaan 0.5.0.}
#' }
#'
#' \strong{Fit-time warnings}: [inlavaan()] runs these checks once at the end
#' of every fit and emits a single consolidated warning (condition class
#' \code{"inlavaan_diagnostics_warning"}) when any of them looks off:
#' \itemize{
#'   \item the posterior mode lies at the edge of the positive definite
#'     correlation matrices (\code{cor_map = "tanh"} only): the smallest
#'     eigenvalue of the latent and residual correlation matrices at the mode
#'     is below 0.001. The warning suggests \code{cor_map = "xcpc"}, and
#'     leaves out \code{grad_gap} and the ridge bend, which the edge explains;
#'   \item the optimiser did not converge;
#'   \item any parameter with \code{grad_gap} above 0.1;
#'   \item \code{mode_shift_max} above 0.1 posterior SDs;
#'   \item the VB correction did not converge: \code{vb_step_max} above 0.1
#'     posterior SDs, except after the solve that follows a failed one-step
#'     check;
#'   \item the one-step VB correction failed its check (\code{vb_solve} is
#'     1): the posterior is far from Gaussian along the mean correction. The
#'     warning names the parameter that the one step moved furthest, and when
#'     the solve that followed stopped with \code{vb_step_max} above 0.1
#'     posterior SDs, it says so;
#'   \item any marginal with \code{nmad} above 0.1;
#'   \item any marginal with \code{unscanned_mass} above 0.05;
#'   \item any marginal with heavy tails. When one of them is a loading of a
#'     factor that a marker identifies, the warning suggests
#'     \code{std.lv = TRUE}, because a marker that loads weakly gives the
#'     other loadings of its factor such tails;
#'   \item any marginal with \code{ridge_bend} above 1, in a fit with
#'     another scan than \code{marginal_scan = "laplace"}. The warning suggests
#'     that scan, which follows the ridge and takes longer. For binary items
#'     it does not, because at small sample sizes that scan moves the posterior
#'     means further from MCMC: it advises comparing with MCMC instead;
#'   \item \code{vb_shift_max} above 1 posterior SD;
#'   \item \code{hess_cond_cor} above 1e8. The warning suggests checking that
#'     the model is identified, or more informative priors;
#'   \item the latent or residual covariance matrix is not positive definite
#'     at the posterior estimates (the check that \pkg{lavaan} runs after a
#'     fit);
#'   \item \code{psi_npd_share} or \code{theta_npd_share} above 0.01;
#'   \item \code{inner_not_conv} above 0.
#' }
#' When the optimiser did not converge, the warning says what to try: to raise
#' \code{mode_maxit} or \code{mode_maxeval} in [inlavaan_control()] when it
#' stopped at one of these limits, and other starting values otherwise.
#' When \code{mode_shift_max} is above 1, or a marginal puts more than 0.9 of
#' its mass outside its scan, the warning also says that the mode may be far
#' from the posterior mass. When the VB correction did not converge, or shifted
#' a parameter by more than 1 posterior SD, in a fit with skew-normal marginals
#' and the intercepts of a saturated mean structure, the warning also says
#' that the Gaussian marginals of those intercepts are centred on the VB mean.
#' After a failed one-step check it lists their posterior means with what else
#' to treat with care. Each of the two names only the intercepts whose own VB
#' shift, or step still to go, is over 0.1 posterior SDs, and says nothing of
#' the intercepts when there are none. The mean gap never warns.
#' Three of these checks have calibration behind them. Over 1,046 simulated
#' fits with MCMC references, the Spearman correlation with the worst-case
#' posterior-mean discrepancy was 0.64 for the VB shift in SD units, 0.59 for
#' the unscanned mass and 0.48 for the NMAD. The other checks are rules of
#' thumb. Every number above is a package default, chosen so that a healthy
#' fit stays silent, and not a calibrated cut-off: a tripped check is a prompt
#' to look again, and silence is not a certificate of accuracy. Silence the
#' check with \code{suppressWarnings()}, or selectively by handling the
#' condition class.
#'
#' \strong{Flagged parameters} (\code{type = "flagged"}): a data frame of what
#' the fit-time warning flags, with a row for each flagged parameter and a
#' column for each flagged check, under the names of \code{type = "param"}. It
#' lists every flagged parameter, where the warning names at most three of a
#' check. Values that are not flagged are kept for comparison. In the console
#' the flagged ones are bold, and a line below says what each check is flagged
#' for. A flagged check of the whole fit is a column too, with its value in a
#' last row whose \code{names} is \code{NA} (printed as \code{(whole fit)}):
#' \code{converged}, \code{hess_cond_cor}, \code{vb_solve},
#' \code{psi_npd_share}, \code{theta_npd_share} and \code{inner_not_conv} as
#' above, \code{cor_min_eigen} (the smallest eigenvalue of the edge check),
#' and \code{psi_pd} and \code{theta_pd} (\code{FALSE} for a covariance matrix
#' that is not positive definite at the posterior estimates). A cell is
#' \code{NA} where its check does not apply, as for a check of the whole fit
#' in the row of a parameter. A fit with no flagged check gives no rows. The
#' checks of the model, below, are not in the table.
#'
#' \strong{Checks of the model}: [inlavaan()] also runs three checks that are
#' about the model and the data, not the approximation, and emits them in a
#' warning of their own (condition class \code{"inlavaan_model_warning"}):
#' \itemize{
#'   \item the data do not identify the model: the expected (Fisher)
#'     information at the posterior mode, which does not depend on the prior,
#'     has a condition number above 1e10 on the correlation scale. The
#'     warning names the parameters that move along the flattest direction.
#'     This check runs on single-level fits without random slopes or
#'     \code{conditional.x}, and not with \code{wiggle}, whose priors
#'     identify the model on purpose. For binary items the information is
#'     that of the continuous responses behind the items;
#'   \item a variance is at zero (a Heywood case): the posterior median of a
#'     free variance is below 0.5\% of the model-implied variance of its
#'     variable at the mode. The posterior is valid; the warning suggests an
#'     informative prior where the analyst believes the value is. This check
#'     does not run on fits with random slopes;
#'   \item the effective number of parameters \eqn{p_D} of the DIC is
#'     negative, so the DIC is not reliable for the fit.
#' }
#' On a study of 58 models (textbook models and a zoo of harder cases), no
#' healthy fit raised any of the three. The levels are package defaults, not
#' calibrated cut-offs.
#'
#' @returns For \code{type = "global"}, a named numeric vector (class
#'   \code{"diagnostics.INLAvaan"}). For \code{type = "param"}, a data frame
#'   (class \code{c("diagnostics.INLAvaan.param", "data.frame")}). For
#'   \code{type = "flagged"}, a data frame (class
#'   \code{c("diagnostics.INLAvaan.flagged", "data.frame")}).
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
#' # Global convergence summary
#' diagnostics(fit)
#'
#' # Per-parameter table
#' diagnostics(fit, type = "param")
#'
#' # What the fit-time warning flags. One factor on 60 cases gives a posterior
#' # that is far from Gaussian.
#' fit_small <- acfa("visual =~ x1 + x2 + x3", HolzingerSwineford1939[1:60, ],
#'                   nsamp = 100, test = "none", silent = TRUE)
#' diagnostics(fit_small, type = "flagged")
#' }
#'
#' @seealso [timing()], [fitmeasures()], [plot()]
#'
#' @export
setGeneric("diagnostics", function(object, ...) standardGeneric("diagnostics"))

#' @name diagnostics
#' @rdname diagnostics
#' @aliases diagnostics,INLAvaan-method
#' @export
setMethod(
  "diagnostics",
  "INLAvaan",
  function(object, type = c("global", "param", "flagged"), ...) {
    type <- check_choice(type, c("global", "param", "flagged"), "type")
    int <- check_fit_layout(object@external$inlavaan_internal, "diagnostics")
    if (type == "flagged") {
      return(flagged_table(int))
    }
    dg <- diagnostics_fit(int)
    if (type == "global") {
      dg$global
    } else {
      dg$param
    }
  }
)

# Shared computation behind diagnostics() and the fit-time warning; works on
# the internal list so it can run before the S4 object exists. The engine's
# diagnostics_internal() computes the numbers from the engine's record of the
# fit, with the VB mean as `pars`, as INLAvaan's own did. INLAvaan appends
# nsamp and the shares of draws with a latent or residual covariance matrix
# that is not positive definite, and then the names deprecated in 0.4.0, which
# are NA. The engine's list itself is returned too, as `engine`, for
# diagnostic_problems().
diagnostics_fit <- function(int) {
  ed <- int$engine$diagnostics
  dg <- diagnostics_internal(
    ed$optim,
    ed$vb,
    ed$marginals,
    pars = int$theta_star
  )
  # Fits saved before this check existed carry no cov_pd
  cov_pd <- int$cov_pd
  npd_share <- function(mm) {
    if (is.null(cov_pd)) NA_real_ else cov_pd$npd_share[[mm]]
  }

  global <- c(
    unclass(dg$global),
    nsamp = int$nsamp,
    psi_npd_share = npd_share("psi"),
    theta_npd_share = npd_share("theta"),
    inner_not_conv = int$binary$not_conv %||% NA_real_,
    inner_grad_max = int$binary$grad_max %||% NA_real_,
    # Deprecated in 0.4.0, to be removed in 0.5.0
    vb_mcse_max = NA_real_,
    vb_mcse_mean = NA_real_
  )
  class(global) <- c("diagnostics.INLAvaan", "numeric")

  param <- dg$param
  class(param) <- "data.frame"
  # Deprecated in 0.4.0, to be removed in 0.5.0
  param$grad_num <- NA_real_
  param$grad_diff <- NA_real_
  param$vb_mcse_sigma <- NA_real_
  class(param) <- c("diagnostics.INLAvaan.param", "data.frame")

  list(global = global, param = param, engine = dg)
}

# Positive definiteness of the latent (psi) and residual (theta) covariance
# matrices of every block. Each tanh map keeps one correlation in (-1, 1), but
# not a block of several correlations jointly positive definite, and the
# likelihood guards only the model-implied covariance matrix. This checks the
# posterior estimates x_est, as lavaan's post-fit check does, and the share of
# posterior draws x_samp in which the matrix is not positive definite. Only
# matrices with a free off-diagonal element are checked, since a diagonal
# matrix of variances is always positive (semi-)definite. The tolerance is
# lavaan's, so a singular matrix with a variance fixed at zero passes.
cov_pd_check <- function(x_est, x_samp, lavmodel) {
  out <- list(
    est_ok = c(psi = TRUE, theta = TRUE),
    npd_share = c(psi = 0, theta = 0)
  )
  mats <- names(lavmodel@GLIST)
  blk <- rep(seq_len(lavmodel@nblocks), times = lavmodel@nmat)
  check_idx <- which(
    mats %in%
      c("psi", "theta") &
      vapply(
        seq_along(mats),
        function(k) {
          ij <- arrayInd(lavmodel@m.free.idx[[k]], dim(lavmodel@GLIST[[k]]))
          any(ij[, 1] != ij[, 2])
        },
        logical(1)
      )
  )
  if (length(check_idx) == 0L) {
    return(out)
  }

  is_psd <- function(mat) {
    eig <- eigen(mat, symmetric = TRUE, only.values = TRUE)$values
    all(is.finite(eig)) &&
      !any(eig < -.Machine$double.eps^(3 / 4) * max(1, abs(eig[1L])))
  }
  # For each checked matrix, whether it is positive definite at x
  pd_at <- function(x) {
    glist <- lavaan::lav_model_set_parameters(lavmodel, as.numeric(x))@GLIST
    vapply(
      check_idx,
      function(k) {
        mat <- glist[[k]]
        if (mats[k] == "theta") {
          num_idx <- lavmodel@num.idx[[blk[k]]]
          mat <- mat[num_idx, num_idx, drop = FALSE]
        }
        nrow(mat) == 0L || is_psd(mat)
      },
      logical(1)
    )
  }

  check_mats <- mats[check_idx]
  ok_est <- if (is.null(x_est)) rep(TRUE, length(check_idx)) else pd_at(x_est)
  ok_samp <- matrix(
    apply(x_samp, 1, pd_at),
    nrow = length(check_idx)
  )
  for (mm in unique(check_mats)) {
    rows <- check_mats == mm
    out$est_ok[[mm]] <- all(ok_est[rows])
    out$npd_share[[mm]] <- mean(!apply(ok_samp[rows, , drop = FALSE], 2, all))
  }
  out
}

# The smallest eigenvalue of the correlation matrices of the latent (psi) and
# residual (theta) blocks with a free covariance, at the parameters x (the
# posterior mode). Under the tanh map each correlation is kept in (-1, 1) on its
# own, and where a block of three or more is not positive definite the
# log-posterior is -1e40. The search for the mode can stop against that edge,
# and the Laplace approximation, the gradient check, the ridge bend and the
# grid check are then all off. NA when no block has a free covariance.
cor_edge_min_eigen <- function(x, lavmodel) {
  mats <- names(lavmodel@GLIST)
  blk <- rep(seq_len(lavmodel@nblocks), times = lavmodel@nmat)
  glist <- tryCatch(
    lavaan::lav_model_set_parameters(lavmodel, as.numeric(x))@GLIST,
    error = function(e) NULL
  )
  if (is.null(glist)) {
    return(NA_real_)
  }
  eig_min <- vapply(
    seq_along(mats),
    function(k) {
      ij <- arrayInd(lavmodel@m.free.idx[[k]], dim(lavmodel@GLIST[[k]]))
      if (!mats[k] %in% c("psi", "theta") || !any(ij[, 1] != ij[, 2])) {
        return(NA_real_)
      }
      mat <- glist[[k]]
      if (mats[k] == "theta") {
        num_idx <- lavmodel@num.idx[[blk[k]]]
        mat <- mat[num_idx, num_idx, drop = FALSE]
      }
      sd <- sqrt(diag(mat))
      keep <- is.finite(sd) & sd > 0
      if (sum(keep) < 2L) {
        return(NA_real_)
      }
      cor <- mat[keep, keep, drop = FALSE] / outer(sd[keep], sd[keep])
      min(eigen(cor, symmetric = TRUE, only.values = TRUE)$values)
    },
    numeric(1)
  )
  if (all(is.na(eig_min))) NA_real_ else min(eig_min, na.rm = TRUE)
}

# The smallest eigenvalue of cor_edge_min_eigen() below which the mode counts
# as lying at the edge of the positive definite correlation matrices.
cor_edge_level <- 1e-3

# The wording of the engine's diagnostic_problems() for INLAvaan's users (see
# advice_entries in R/vanilla-diagnostics.R): the arguments of inlavaan() that
# act on each problem, and, in `help`, the help page that explains the checks.
# INLAvaan always gives the engine the analytic gradient, so `no_grad`, the
# advice for a fit without one, is empty, and the engine then gives none.
inlavaan_advice <- list(
  grad_gap = "The analytic gradient does not match the log-posterior",
  no_grad = "",
  vb_none = "{.code vb_correction = \"none\"}",
  mode_limit = paste(
    "Raise {.code mode_maxit} or {.code mode_maxeval} in",
    "{.fn inlavaan_control}."
  ),
  mode_retry = paste(
    "Try other starting values, such as {.code start(1)*x1} in the model",
    "syntax, and check that the model is identified."
  ),
  funnel = paste(
    "Check that the model is identified, and that the priors keep each",
    "variance away from zero."
  ),
  weak_id = paste(
    "Check that the model is identified, or set more informative priors with",
    "{.arg dp}."
  ),
  help = "{.code ?diagnostics}"
)

# The level of the ridge bend from which the fit-time warning names a marginal.
# The engine flags a bend above 0.25 in its own summary (summary_levels in
# R/vanilla-utils.R) and never warns on it. Common models have bends above that
# level and below 1 at the default scan, with posterior SDs about 10% too
# small. Above 1 the posterior SD is typically far more than 10% too small.
ridge_bend_warn <- 1

# The share of the posterior draws with a latent or residual covariance matrix
# that is not positive definite above which the fit-time warning names the
# matrix.
npd_share_warn <- 0.01

# Whether a marginal with heavy tails belongs to a free loading of a factor
# that a marker identifies, which is a loading fixed at a value other than
# zero. When the marker loads weakly, the scale of its factor is poorly
# determined, and the other loadings of that factor get heavy tails. With
# std.lv = TRUE the variance of the factor is fixed instead. `heavy` holds the
# names of the flagged parameters, and `pt` is the parameter table of the fit.
heavy_marker_loading <- function(heavy, pt) {
  if (length(heavy) == 0L || is.null(pt)) {
    return(FALSE)
  }
  loading <- pt$op == "=~"
  factor_id <- paste(pt$lhs, pt$block)
  marker <- loading & pt$free == 0L & !is.na(pt$ustart) & pt$ustart != 0
  flagged <- loading & pt$free > 0L & pt$names %in% heavy
  any(factor_id[flagged] %in% factor_id[marker])
}

# Fit-time diagnostics check, called once at the end of inlavaan(). Emits a
# single consolidated warning when the checks reported by diagnostics() look
# off. The bullets of the engine's checks, and their levels, come from the
# engine's diagnostic_problems(), in INLAvaan's words (inlavaan_advice).
# INLAvaan adds two checks of its own: the return code of nlminb(), which the
# engine leaves out, first, and the latent and residual covariance matrices
# that are not positive definite, last. The check of the one-step VB correction
# is the engine's, but the engine raises it in a warning of its own, which
# engine_call() muffles, so its bullet is worded here, after the engine's
# bullets. The bullet on the ridge bend is INLAvaan's too, at its own level
# (ridge_bend_warn), and follows the engine's bullets. Only the "x" bullets
# count as issues: the engine adds "i" lines with advice, and INLAvaan adds one
# after the bullet on heavy tails (see heavy_marker_loading()) and one after
# the bullet on the ridge bend.
warn_fit_diagnostics <- function(int) {
  dg <- diagnostics_fit(int)
  glob <- dg$global
  gaussian <- int$marginal_method != "skewnorm"
  # A mode at the edge of the positive definite correlation matrices (tanh
  # map, see cor_edge_min_eigen()) explains a gradient check that steps over
  # the edge and a ridge bend against it, so their bullets are left out and one
  # bullet on the edge comes first
  at_edge <- isTRUE(int$cor_edge$at_edge)
  if (at_edge) {
    dg$engine$param$grad_gap[] <- NA_real_
  }
  # A fit made before has_grad was recorded had a gradient
  problems <- diagnostic_problems(
    dg$engine,
    gaussian = gaussian,
    has_grad = !isFALSE(int$engine$has_grad),
    advice = inlavaan_advice
  )
  # The templates of the bullets are filled in from this environment
  env <- attr(problems, "envir")
  flags <- check_flags(dg$engine, gaussian)

  issues <- character(0)
  if (glob[["converged"]] == 0) {
    # When the mode is flagged too, the engine's bullet on the mode gives the
    # message of nlminb() and the advice, so they are not repeated here.
    msg <- dg$engine$message
    mode_flagged <- flags[["mode"]]
    env$conv_message <- msg
    issues <- c(
      "x" = if (!is.null(msg) && nzchar(msg) && !mode_flagged) {
        "The optimiser did not converge: {conv_message}."
      } else {
        "The optimiser did not converge."
      }
    )
    if (!mode_flagged) {
      issues <- c(
        issues,
        "i" = if (isTRUE(grepl("limit", msg))) {
          inlavaan_advice$mode_limit
        } else {
          inlavaan_advice$mode_retry
        }
      )
    }
  }
  # INLAvaan's hint for the engine's bullet on heavy tails, when one of its
  # parameters is a loading of a factor with a marker. It goes right after
  # that bullet, or last if the engine words the bullet in another way.
  if (flags[["tails"]]) {
    p <- dg$engine$param
    heavy <- p$names[check_ran(p$tails) & !p$tails %in% TRUE]
    if (heavy_marker_loading(heavy, int$partable)) {
      at <- which(names(problems) == "x" & startsWith(problems, "Heavy tails"))
      problems <- append(
        problems,
        c(
          "i" = paste0(
            "A loading with heavy tails can mean that the marker of its ",
            "factor loads weakly; try {.code std.lv = TRUE}."
          )
        ),
        after = if (length(at) > 0L) at[1L] else length(problems) # nocov
      )
    }
  }
  issues <- c(issues, problems)
  if (at_edge) {
    issues <- c(
      "x" = paste0(
        "The posterior mode lies at the edge of the positive definite ",
        "correlation matrices, so the posterior summaries are not reliable."
      ),
      "i" = paste0(
        "Fit the model again with ",
        "{.code control = list(cor_map = \"xcpc\")}, which keeps every ",
        "correlation matrix positive definite."
      ),
      issues
    )
  }

  # The ridge bend: the straight scan left a curved ridge of the posterior, and
  # the marginal is then too narrow. A marginal scanned at its conditional
  # modes (marginal_scan = "laplace") follows the ridge, so its bend is not
  # flagged, and flagged_list() leaves it out too. A Gaussian marginal has no
  # scan. The hint names the scan that follows the ridge.
  bend <- dg$engine$param$ridge_bend
  bent <- !gaussian &
    !at_edge &
    check_ran(bend) &
    off_level(bend, ridge_bend_warn) &
    !scanned_laplace(dg$engine)
  if (any(bent)) {
    issues <- c(
      issues,
      "x" = paste0(
        "The posterior SD is probably too small for ",
        flagged_list(env, "bend", dg$engine, "ridge_bend", ridge_bend_warn, 3L),
        ": the posterior curves away from the default scan (ridge bend > ",
        ridge_bend_warn,
        ")."
      ),
      # For binary items at small sample sizes a Laplace scan moves the
      # posterior means further from MCMC, so it is not advised there. Covariates
      # with means far from 0 make a ridge when the thresholds are not centred.
      "i" = if (
        is_binary_fit(int) &&
          length(int$centred) == 0L &&
          length(binary_far_covariates(int$lavdata)) > 0L
      ) {
        paste0(
          "Subtract the means of the covariates before the fit, or refit ",
          "without {.code centring = FALSE} in {.arg control}."
        )
      } else if (is_binary_fit(int)) {
        paste0(
          "For binary items a Laplace scan does not improve these SDs at ",
          "small sample sizes. Treat the SDs and credible limits with care, ",
          "and compare with MCMC if they matter."
        )
      } else {
        paste0(
          "Refit with {.code marginal_scan = \"laplace\"} for more accurate ",
          "posterior SDs. It is slower. ",
          "{.code marginal_laplace_fallback = TRUE} rescans only the bent ",
          "marginals."
        )
      }
    )
  }

  # The check of the one step failed, and the fit solved the VB equation
  # instead. The solve stops at vb_tol, at vb_maxit or at the cap on its sweeps
  # that vb_budget sets, and the engine does not flag where it stopped. So the
  # bullet says that the equation was solved only when the step still to go is
  # within the level at which the VB correction settles, and otherwise how far
  # the solve stopped short. The hint lists what rests on the VB mean. The
  # skew-normal marginals do not, because they are scanned around the mode.
  # Every Gaussian marginal is centred on it: all of them in a Gaussian fit,
  # and in a skew-normal fit those of the parameters with no scan, which are
  # the intercepts of the saturated-means fast path. Of these intercepts the
  # hint names the posterior means of those that the VB correction moved, the
  # most affected first, by the rule of the engine's line on their marginals
  # (vb_moved_unscanned()), and in the singular when there is one. Where it
  # moved none of them, the hint reads as in a fit with no mean structure.
  if (flags[["vb_check"]]) {
    env$vbc_worst <- int$engine$diagnostics$vb$check_worst
    step_sigma <- dg$param$vb_step_sigma
    step_max <- glob[["vb_step_max"]]
    solved <- is.na(step_max) || step_max <= warn_levels$vb_step
    if (!solved) {
      env$vbc_stop <- dg$param$names[worst_first(step_sigma)[1L]]
      env$vbc_step <- fmt_g3(step_max)
    }
    moved <- vb_moved_unscanned(dg$engine, gaussian)
    vb_means <- if (gaussian) {
      "the posterior means, "
    } else if (length(moved) == 1L) {
      paste0(
        "the posterior mean of the intercept ",
        list_template(env, "vbc_gauss", dg$param$names[moved]),
        ", "
      )
    } else if (length(moved) > 1L) {
      paste0(
        "the posterior means of the intercepts (",
        list_template(env, "vbc_gauss", dg$param$names[moved]),
        "), "
      )
    } else {
      ""
    }
    issues <- c(
      issues,
      "x" = paste0(
        "The fast variational Bayes (VB) correction of the posterior mean ",
        "failed its accuracy check, because the posterior is far from ",
        "Gaussian",
        if (length(env$vbc_worst) == 1L && !is.na(env$vbc_worst)) {
          ", most of all for {.code {vbc_worst}}"
        },
        if (solved) {
          ". INLAvaan used the slower iterative VB correction instead."
        } else {
          paste0(
            ". The slower iterative VB correction that followed also stopped ",
            "early: one more step would move {.code {vbc_stop}} by {vbc_step}",
            sd_unit(),
            "."
          )
        }
      ),
      "i" = paste0(
        "This reflects the model, the data or the priors, not a numerical ",
        "failure. Check that the model is identified and that the priors are ",
        "sensible."
      ),
      "i" = paste0(
        "Treat ",
        vb_means,
        "the marginal log-likelihood, the DIC, the LOO and the WAIC with ",
        "care, and compare with MCMC if they matter."
      )
    )
  }

  cov_labels <- c(
    psi = "covariance matrix of the latent variables ({.code psi})",
    theta = "residual covariance matrix ({.code theta})"
  )
  est_ok <- int$cov_pd$est_ok
  if (is.null(est_ok)) {
    est_ok <- c(psi = TRUE, theta = TRUE)
  }
  for (mm in names(est_ok)[!est_ok]) {
    issues <- c(
      issues,
      "x" = paste0(
        "The ",
        cov_labels[[mm]],
        " is not positive definite at the posterior estimates."
      )
    )
  }
  npd_share <- c(
    psi = glob[["psi_npd_share"]],
    theta = glob[["theta_npd_share"]]
  )
  for (mm in names(npd_share)[which(npd_share > npd_share_warn)]) {
    issues <- c(
      issues,
      "x" = paste0(
        "The ",
        cov_labels[[mm]],
        " is not positive definite in ",
        formatC(100 * npd_share[[mm]], digits = 1, format = "f"),
        "% of the posterior draws; summaries computed from the draws include
         them."
      )
    )
  }

  # The fits of the response patterns under a variational bound (binary items)
  not_conv <- glob[["inner_not_conv"]]
  if (!is.na(not_conv) && not_conv > 0) {
    env$inner_not_conv <- as.integer(not_conv)
    env$inner_grad <- signif(glob[["inner_grad_max"]], 2)
    issues <- c(
      issues,
      "x" = paste0(
        "{inner_not_conv} fit{?s} of a response pattern did not converge ",
        "(largest gradient left {inner_grad}), so the log-likelihood is ",
        "inexact there."
      ),
      "i" = paste0(
        "With three factors or fewer, fit again with ",
        "{.code inner_int = \"quadrature\"}. Otherwise compare with MCMC if ",
        "the results matter."
      )
    )
  }

  env$n_issues <- sum(names(issues) == "x")
  if (env$n_issues > 0L) {
    cli_warn(
      c(
        paste0(
          "The diagnostic checks flagged {n_issues} potential issue{?s}, ",
          "which concern{?s/} the posterior approximation:"
        ),
        issues,
        # The spaces inside the call are non-breaking, so that the call is not
        # broken over two lines. cli writes them as ordinary spaces.
        "i" = paste0(
          "For details run {.fn diagnostics} on the fit, for example ",
          "{.code diagnostics(fit,\u00a0type\u00a0=\u00a0\"flagged\")}; ",
          inlavaan_advice$help,
          " explains each check."
        )
      ),
      class = "inlavaan_diagnostics_warning",
      .envir = env
    )
  }
  invisible(issues)
}

# The checks that the fit-time warning counts as issues, with the level of
# each, in the order of the columns of the flagged table: the checks of a
# parameter in the order of their bullets, and then those of the whole fit. A
# check that is a yes or a no has no level.
warning_levels <- function() {
  c(
    grad_gap = warn_levels$grad_gap,
    mode_shift_sigma = warn_levels$mode_shift,
    vb_step_sigma = warn_levels$vb_step,
    nmad = warn_levels$nmad,
    unscanned_mass = warn_levels$unscanned_mass,
    tails = NA_real_,
    vb_shift_sigma = warn_levels$vb_shift,
    ridge_bend = ridge_bend_warn,
    cor_min_eigen = cor_edge_level,
    converged = NA_real_,
    hess_cond_cor = warn_levels$hess_cond,
    vb_solve = NA_real_,
    psi_pd = NA_real_,
    theta_pd = NA_real_,
    psi_npd_share = npd_share_warn,
    theta_npd_share = npd_share_warn,
    inner_not_conv = 0
  )
}

# What the fit-time warning flags, from the internal list of a fit. `param` is
# a logical matrix with a row for each parameter and a column for each check of
# a parameter, and `values` holds the diagnostics of the parameters, with NA
# where a value is not a check. `whole` and `whole_flag` are the values and the
# flags of the checks of the whole fit. Each flagged column of `param` and each
# flagged entry of `whole_flag` is one "x" bullet of warn_fit_diagnostics(),
# which a test keeps in step with this rule. The rule is the engine's flags at
# the levels of the warning (param_flags()), with INLAvaan's own level for the
# ridge bend, no mean gap, and neither the gradient check nor the ridge bend
# when the mode lies at the edge of the positive definite correlation matrices.
warning_flags <- function(int) {
  dg <- diagnostics_fit(int)
  eng <- dg$engine
  glob <- dg$global
  gaussian <- int$marginal_method != "skewnorm"
  at_edge <- isTRUE(int$cor_edge$at_edge)
  if (at_edge) {
    eng$param$grad_gap[] <- NA_real_
  }
  # The ridge bend is no check at the edge, or after a scan that follows the
  # ridge.
  bend <- eng$param$ridge_bend
  bend[at_edge | scanned_laplace(eng)] <- NA_real_
  flags <- param_flags(eng, gaussian)
  flags[, "ridge_bend"] <- !gaussian &
    check_ran(bend) &
    off_level(bend, ridge_bend_warn)
  checks <- intersect(names(warning_levels()), colnames(flags))
  values <- as.data.frame(unclass(eng$param))
  values$ridge_bend <- bend

  # Fits saved before these checks existed carry no cov_pd and no cor_edge
  est_ok <- c(psi = TRUE, theta = TRUE)
  saved <- int$cov_pd$est_ok
  saved <- saved[intersect(names(saved), names(est_ok))]
  est_ok[names(saved)] <- saved
  min_eigen <- int$cor_edge$min_eigen
  whole <- list(
    cor_min_eigen = if (is.null(min_eigen)) NA_real_ else min_eigen,
    converged = glob[["converged"]],
    hess_cond_cor = glob[["hess_cond_cor"]],
    vb_solve = glob[["vb_solve"]],
    psi_pd = est_ok[["psi"]],
    theta_pd = est_ok[["theta"]],
    psi_npd_share = glob[["psi_npd_share"]],
    theta_npd_share = glob[["theta_npd_share"]],
    inner_not_conv = glob[["inner_not_conv"]]
  )
  whole_flag <- c(
    cor_min_eigen = at_edge,
    converged = glob[["converged"]] == 0,
    hess_cond_cor = off_level(glob[["hess_cond_cor"]], warn_levels$hess_cond),
    vb_solve = vb_solved(eng),
    psi_pd = !est_ok[["psi"]],
    theta_pd = !est_ok[["theta"]],
    psi_npd_share = isTRUE(glob[["psi_npd_share"]] > npd_share_warn),
    theta_npd_share = isTRUE(glob[["theta_npd_share"]] > npd_share_warn),
    inner_not_conv = isTRUE(glob[["inner_not_conv"]] > 0)
  )
  list(
    param = flags[, checks, drop = FALSE],
    values = values,
    whole = whole,
    whole_flag = whole_flag
  )
}

# The flagged parameters as a data frame: the rows and the columns of the
# diagnostics of the parameters in which warning_flags() has a flag. The values
# that are not flagged are kept, for comparison. A flagged check of the whole
# fit adds a column, with its value in a last row whose name is NA. The flagged
# cells can be told from the values alone (see flagged_table_cells()), because
# a value that is not a check is NA, and a flagged value of a fit is never NA.
flagged_table <- function(int) {
  fl <- warning_flags(int)
  cols <- colnames(fl$param)[colSums(fl$param) > 0]
  out <- fl$values[rowSums(fl$param) > 0, c("names", cols), drop = FALSE]
  whole <- names(fl$whole_flag)[fl$whole_flag]
  if (length(whole) > 0L) {
    for (check in whole) {
      # NA of the type of the value, for the rows of the parameters
      out[[check]] <- rep(fl$whole[[check]][NA_integer_], nrow(out))
    }
    last <- out[NA_integer_, , drop = FALSE]
    last[whole] <- fl$whole[whole]
    out <- rbind(out, last)
  }
  rownames(out) <- NULL
  class(out) <- c("diagnostics.INLAvaan.flagged", "data.frame")
  out
}

# Which cells of a flagged table are flagged: a logical matrix with a column
# for each check. It reads the values, so it also holds for some of the rows or
# columns of the table.
flagged_table_cells <- function(x) {
  checks <- setdiff(names(x), "names")
  levels <- warning_levels()
  out <- vapply(
    checks,
    function(check) {
      value <- x[[check]]
      level <- levels[[check]]
      switch(
        check,
        tails = ,
        psi_pd = ,
        theta_pd = value %in% FALSE,
        converged = value %in% 0,
        vb_solve = value %in% 1,
        cor_min_eigen = !is.na(value) & value < level,
        psi_npd_share = ,
        theta_npd_share = ,
        inner_not_conv = !is.na(value) & value > level,
        vb_shift_sigma = check_ran(value) & off_level(abs(value), level),
        check_ran(value) & off_level(value, level)
      )
    },
    logical(nrow(x))
  )
  matrix(out, nrow(x), length(checks), dimnames = list(NULL, checks))
}

# The line under a flagged table: what each of its checks is flagged for,
# wrapped to the width of the table. A non-breaking space keeps a check and its
# level on one line, and cli writes it as an ordinary space.
flagged_table_note <- function(checks) {
  old <- options(cli.width = out_width())
  on.exit(options(old))
  levels <- warning_levels()
  why <- vapply(
    checks,
    function(check) {
      switch(
        check,
        tails = "heavy tails",
        converged = "converged = 0",
        vb_solve = "vb_solve = 1",
        psi_pd = "psi not positive definite",
        theta_pd = "theta not positive definite",
        cor_min_eigen = paste(check, "<", fmt_num(levels[[check]])),
        vb_shift_sigma = paste0("|", check, "| > ", fmt_num(levels[[check]])),
        paste(check, ">", fmt_num(levels[[check]]))
      )
    },
    character(1)
  )
  why <- gsub(" ", "\u00a0", why, fixed = TRUE)
  note_lines(paste0("Flagged: ", paste(why, collapse = ", "), "."))
}

#' @exportS3Method print diagnostics.INLAvaan
print.diagnostics.INLAvaan <- function(x, ...) {
  nm <- names(x)
  int_names <- c(
    "npar",
    "nsamp",
    "converged",
    "iterations",
    "vb_applied",
    "vb_fallback",
    "vb_solve",
    "n_heavy_tails",
    "inner_not_conv"
  )
  # Quantities that span orders of magnitude, or sit far below the four
  # decimals of the fixed format, are printed in scientific notation.
  sci_names <- c(
    "hess_cond",
    "hess_cond_cor",
    "mode_shift_max",
    "unscanned_mass_max",
    "inner_grad_max"
  )
  formatted <- vapply(
    seq_along(x),
    function(i) {
      val <- x[i]
      name <- nm[i]

      if (is.na(val)) {
        "NA"
      } else if (name %in% int_names) {
        as.character(as.integer(round(val)))
      } else if (startsWith(name, "grad_") || name %in% sci_names) {
        formatC(val, digits = 2, format = "e")
      } else {
        formatC(val, digits = 4, format = "f", drop0trailing = FALSE)
      }
    },
    character(1)
  )
  names(formatted) <- nm
  print(formatted, quote = FALSE, right = TRUE)
  invisible(x)
}

#' @exportS3Method print diagnostics.INLAvaan.param
print.diagnostics.INLAvaan.param <- function(x, digits = 4, ...) {
  # The logical column tails is left as it is
  num_cols <- names(x)[vapply(x, is.numeric, logical(1))]
  for (nm in num_cols) {
    # A healthy unscanned mass is smaller than the last of the four decimals,
    # so round() would print it as zero.
    x[[nm]] <- if (nm == "unscanned_mass") {
      signif(x[[nm]], 3)
    } else {
      round(x[[nm]], digits)
    }
  }
  print.data.frame(x, ...)
  invisible(x)
}

# Printed with the layout of the engine's tables (cat_cells()): the flagged
# values in bold and in the colour of a failure, and the levels in a line below.
# Every number of a column has the same decimals: two, or more where the level
# needs them for two significant figures.
#' @exportS3Method print diagnostics.INLAvaan.flagged
print.diagnostics.INLAvaan.flagged <- function(x, digits = 2, ...) {
  if (nrow(x) == 0L) {
    cat("No flagged parameters.\n")
    return(invisible(x))
  }
  checks <- setdiff(names(x), "names")
  levels <- warning_levels()
  # Some of the columns, or others, print as a data frame
  if (
    !"names" %in% names(x) ||
      length(checks) == 0L ||
      !all(checks %in% names(levels))
  ) {
    return(NextMethod())
  }
  # The cells are split at the decimal point, whatever the option OutDec is
  old <- options(OutDec = ".")
  on.exit(options(old))
  cells <- styled <- matrix("", nrow(x), length(checks))
  for (j in seq_along(checks)) {
    check <- checks[j]
    ran <- check_ran(x[[check]])
    if (!any(ran)) {
      next
    }
    value <- x[[check]][ran]
    text <- switch(
      check,
      tails = ifelse(value, "ok", "heavy"),
      psi_pd = ,
      theta_pd = ifelse(value, "yes", "no"),
      converged = ,
      vb_solve = ,
      inner_not_conv = format(value, scientific = FALSE, trim = TRUE),
      cor_min_eigen = ,
      hess_cond_cor = vapply(value, fmt_num, character(1)),
      {
        places <- digits - 1 - floor(log10(levels[[check]]))
        format_decimals(value, max(places, digits))
      }
    )
    # A numeric column comes with its styling, which greys the leading zeros
    if (is.list(text)) {
      cells[ran, j] <- text$plain
      styled[ran, j] <- text$styled
    } else {
      cells[ran, j] <- styled[ran, j] <- text
    }
  }
  flag <- flagged_table_cells(x)
  styled[flag] <- cli::style_bold(col_fail(cells[flag]))
  # A row with no name is that of the whole fit when it has a value. A filter
  # on a column also leaves a row of NA, which keeps the name of a data frame.
  whole_fit <- is.na(x$names) & rowSums(cells != "") > 0
  rn <- ifelse(
    whole_fit,
    "(whole fit)",
    ifelse(is.na(x$names), "<NA>", x$names)
  )
  cat_cells(cells, styled, checks, rn, rowid = TRUE)
  cat("\n")
  writeLines(flagged_table_note(checks))
  invisible(x)
}
