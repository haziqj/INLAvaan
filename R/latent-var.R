# A bivariate VAR(1) with a shared transition matrix A. The two random
# person means are jointly Gaussian, as are the two innovations. Every
# transition uses both lagged values on the same time grid.
latent_var_plan <- function(data, pt, lag, y, x, bad_model) {
  if (any(nzchar(pt$rv[lag]))) {
    cli_abort(
      c(
        "A bivariate VAR(1) with latent centring requires shared slopes.",
        "i" = "Remove {.code rv()} from the lagged paths. Random slopes on
               raw lags model person-specific regression intercepts."
      ),
      class = "inlavaan_latent_centring_model"
    )
  }

  # The 12 slots are vec(A) by columns, the two means, then the two
  # covariance matrices in lower triangle order. Missing paths and
  # covariances stay zero. Match by name, including either spelling of ~~.
  row <- function(level, lhs, op, rhs = "") {
    i <- which(pt$level == level & pt$lhs == lhs & pt$op == op & pt$rhs == rhs)
    if (length(i) > 1L) {
      bad_model()
    }
    if (length(i)) i else NA_integer_
  }
  covariance <- function(level) {
    off <- row(level, y[1], "~~", y[2])
    if (is.na(off)) {
      off <- row(level, y[2], "~~", y[1])
    }
    c(row(level, y[1], "~~", y[1]), off, row(level, y[2], "~~", y[2]))
  }
  paths <- rep(NA_integer_, 4L)
  paths[rs_at(match(pt$lhs[lag], y), match(pt$rhs[lag], x), 2L)] <- lag
  rows <- c(
    paths,
    row(2, y[1], "~1"),
    row(2, y[2], "~1"),
    covariance(1L),
    covariance(2L)
  )
  within <- which(pt$level == 1L & pt$op == "~1" & pt$lhs %in% y)
  exo <- which(pt$level == 1L & pt$lhs %in% x & pt$exo == 1L)
  if (
    anyNA(rows[c(5, 6, 7, 9, 10, 12)]) ||
      any(pt$start[within] != 0) ||
      length(setdiff(which(pt$level > 0L), c(rows, within, exo))) ||
      length(setdiff(which(pt$free > 0L), rows))
  ) {
    bad_model()
  }
  par <- numeric(12L)
  par[!is.na(rows)] <- pt$start[rows[!is.na(rows)]]
  # The conditional bivariate density needs both outcomes at each retained
  # occasion. Never discard a partially observed pair under FIML.
  obs <- rowSums(!is.na(data@X[[1L]][, match(y, data@ov.names[[1L]])]))
  if (any(obs == 1L)) {
    cli_abort(
      "Latent-centred VAR(1) needs both responses at each retained occasion.
       Use {.code missing = 'listwise'} for complete transitions."
    )
  }
  stats <- latent_panel_stats(data, c(y, x))
  # Each row of ss stores vec(S_i), the within-person sum of cross-products
  # of the current and lagged outcomes about their respective averages.
  z <- stats$z
  j <- seq_len(4L)
  ss <- rowsum(z[, rep(j, 4L)] * z[, rep(j, each = 4L)], stats$id)
  list(
    bivariate = TRUE,
    par = par,
    active = match(which(pt$free > 0L), rows),
    free = pt$free[pt$free > 0L],
    n = stats$n,
    y = stats$means[, 1:2, drop = FALSE],
    x = stats$means[, 3:4, drop = FALSE],
    ss = ss
  )
}

# With B = I - A, y_t - A x_t = B m_i + e_t, m_i ~ N(mu, U), e_t ~ N(0, V).
# The n - 1 orthogonal contrasts have covariance V. The remaining coordinate
# sqrt(n) * (ybar - A xbar) has mean sqrt(n) * B mu and covariance
# W_i = V + n B U B'. Both person means integrate out exactly. All matrices
# that depend on the person are stored one row per person, by columns.
latent_var_terms <- function(par, plan, score) {
  n <- plan$n
  failed <- function() {
    if (score) {
      return(matrix(0, length(n), length(plan$active)))
    }
    rep(-Inf, length(n))
  }
  A <- matrix(par[1:4], 2L)
  B <- diag(2L) - A
  mu <- par[5:6]
  V <- matrix(par[c(7, 8, 8, 9)], 2L)
  U <- matrix(par[c(10, 11, 11, 12)], 2L)
  if (
    any(!is.finite(par)) || any(diag(U) < 0) || U[1, 1] * U[2, 2] < U[1, 2]^2
  ) {
    return(failed())
  }
  ch <- tryCatch(chol(V), error = function(e) NULL)
  if (is.null(ch)) {
    return(failed())
  }
  P <- chol2inv(ch)
  D <- cbind(diag(2L), -A)
  PD <- P %*% D
  W <- outer(n, as.vector(B %*% U %*% t(B))) + rep(V, each = length(n))
  e <- plan$y - plan$x %*% t(A) - rep(B %*% mu, each = length(n))
  if (!score) {
    mean_part <- rs_batch_chol_quad(W, sqrt(n) * e, 2L)
    if (is.null(mean_part)) {
      return(failed())
    }
    quad <- as.vector(plan$ss %*% as.vector(crossprod(D, PD)))
    return(
      -0.5 *
        (2 *
          n *
          log(2 * pi) +
          (n - 1) * 2 * sum(log(diag(ch))) +
          quad +
          mean_part$logdet +
          mean_part$quad)
    )
  }

  # Score of the mean coordinate with respect to its predicted average and
  # W_i. The score of A has contributions from both, and from the contrasts.
  Q <- rs_batch_inverse(W, 2L)
  if (is.null(Q)) {
    return(failed())
  }
  g <- n * rs_batch_mv(Q, e, 2L)
  gw <- (g[, c(1, 2, 1, 2)] * g[, c(1, 1, 2, 2)] / n - Q) / 2
  xm <- plan$x - rep(mu, each = length(n))
  gx <- g[, c(1, 2, 1, 2)] * xm[, c(1, 1, 2, 2)]
  # vec(C S D') = (D %x% C) vec(S)
  lag <- cbind(matrix(0, 2L, 2L), diag(2L))
  ga <- plan$ss %*%
    t(kronecker(lag, PD)) +
    gx -
    2 * n * gw %*% kronecker(B %*% U, diag(2L))
  gu <- n * gw %*% kronecker(B, B)
  gv <- gw + (plan$ss %*% t(kronecker(PD, PD)) - outer(n - 1, as.vector(P))) / 2
  # Both off-diagonal entries move with the single covariance parameter.
  pack <- function(m) cbind(m[, 1], m[, 2] + m[, 3], m[, 4])
  grad <- cbind(ga, g %*% B, pack(gv), pack(gu))
  grad[, plan$active, drop = FALSE]
}
