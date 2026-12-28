# The transitions of new series. As in lavaan's long panel, a usable lag belongs
# to the same person and exactly the preceding occasion. Transitions stay in
# input order, including those with a missing response, which are predictions.
# For a forecast, every person with a complete score counts, also without a
# transition.
latent_panel_newdata <- function(newdata, panel, outcomes, forecast = FALSE) {
  series <- panel_series(newdata, panel, outcomes, "newdata")
  if (series$dropped > 0L) {
    cli_warn("Omitting rows of {.arg newdata} with missing ID or time.")
  }
  usable <- stats::complete.cases(series$values)[series$prev] %in% TRUE
  last <- panel_last(series)
  if (forecast && length(last$labels) == 0L) {
    cli_abort("{.arg newdata} has no complete score to forecast from.")
  }
  if (!forecast && !any(usable)) {
    cli_abort(
      "No usable lags in {.arg newdata}. Supply consecutive occasions for
       the same person with all previous scores observed."
    )
  }
  id <- series$labels[series$person[usable]]
  labels <- if (forecast) last$labels else unique(id)
  list(
    x = series$values[series$prev[usable], , drop = FALSE],
    y = series$values[usable, , drop = FALSE],
    id = match(id, labels),
    labels = labels,
    rows = series$rows[usable],
    last = last
  )
}

# The scores 1 to `horizon` occasions after each person's last complete score.
# Each step takes the score of the step before as its lag.
latent_panel_forecast <- function(person, last, horizon, noise) {
  mu <- as.matrix(person$mu)
  delta <- last$y - mu
  out <- array(0, c(nrow(mu), ncol(mu), horizon))
  for (h in seq_len(horizon)) {
    delta <- if (is.matrix(person$phi)) {
      tcrossprod(delta, person$phi)
    } else {
      person$phi * delta
    }
    if (noise) {
      delta <- delta + latent_panel_noise(delta, person$innovation)
    }
    out[,, h] <- mu + delta
  }
  # One row per person and occasion, the occasions of a person together
  out <- matrix(aperm(out, c(3L, 1L, 2L)), ncol = ncol(mu))
  time <- rep(last$time, each = horizon) + seq_len(horizon)
  who <- rep(as.character(last$labels), each = horizon)
  dimnames(out) <- list(paste0(who, "[", time, "]"), colnames(last$y))
  out
}

latent_panel_noise <- function(like, innovation) {
  matrix(stats::rnorm(length(like)), nrow(like)) %*% innovation
}

check_horizon <- function(horizon, type, ar) {
  if (is.null(horizon)) {
    return(invisible(NULL))
  }
  if (is.null(ar)) {
    cli_abort(
      "{.arg horizon} needs a model fitted with {.arg panel} and
       {.code latent_centring = TRUE}.",
      class = "inlavaan_horizon"
    )
  }
  if (!type %in% c("yhat", "ypred")) {
    cli_abort(
      "{.arg horizon} needs {.code type = \"ypred\"} or {.code \"yhat\"}.",
      class = "inlavaan_horizon"
    )
  }
  check_count(horizon, "horizon")
}

check_count <- function(x, arg) {
  ok <- is.numeric(x) && length(x) == 1L && is.finite(x) && x >= 1
  if (!ok || x != round(x)) {
    cli_abort("{.arg {arg}} must be a positive integer.", call = NULL)
  }
}

# For n complete transitions, ybar - Phi xbar has loading A = I - Phi on
# the person's latent mean and noise covariance W/n. This is the Gaussian
# score update already used for multilevel SEM. It needs no inverse of A.
latent_panel_draw <- function(x, model, plan, stats, order) {
  model <- lavaan::lav_model_set_parameters(model, x)
  imp <- latent_panel_moments(model, lavaan::lav_model_implied(model), plan)
  if (is.null(imp)) {
    return(NULL)
  }
  A <- imp$panel$lambda
  B <- imp$panel$psi
  mu <- as.numeric(imp$panel$alpha)
  q <- length(mu)
  phi <- diag(q) - A
  # The within block includes the observed lags. Removing their regression
  # from the responses recovers the joint innovation covariance.
  C <- cbind(diag(q), -phi)
  W <- tcrossprod(C %*% imp$cov[[1L]][order, order, drop = FALSE], C)
  innovation <- tryCatch(chol(W), error = function(e) NULL)
  if (is.null(innovation)) {
    return(NULL)
  }
  m <- matrix(0, length(stats$n), q)
  z <- stats$y - tcrossprod(stats$x, phi)
  for (js in stats$groups) {
    n <- stats$n[js[1L]]
    if (n == 0L) {
      Z <- matrix(stats::rnorm(length(js) * q), q)
      m[js, ] <- t(mu + psd_root(B) %*% Z)
    } else {
      m[js, ] <- draw_eta_given(
        z[js, , drop = FALSE],
        as.numeric(imp$mean[[2L]]),
        imp$cov[[2L]] + W / n,
        A,
        mu,
        B
      )
    }
  }
  list(mu = m, phi = phi, innovation = innovation)
}

# Draw the person effects jointly for each posterior parameter draw. All
# transitions of a person use the same draw. Only ypred adds fresh noise.
predict_latent_panel <- function(
  object,
  ar,
  type,
  newdata,
  level,
  nsamp,
  horizon = NULL
) {
  if (type == "ymis") {
    cli_abort(
      c(
        "Missing-value imputation is unavailable with latent centring.",
        "i" = "To predict later occasions, use {.arg horizon}."
      ),
      class = "inlavaan_latent_centring_method"
    )
  }
  if (type == "lv" && !level %in% c(1L, 2L)) {
    cli_abort("{.arg level} must be {.val 1} or {.val 2}.")
  }
  check_count(nsamp, "nsamp")
  lavdata <- object$lavdata
  outcomes <- lavdata@ov.names.l[[1L]][[2L]]
  data <- if (is.null(newdata)) {
    latent_panel_data(lavdata, outcomes)
  } else {
    latent_panel_newdata(newdata, ar$panel, outcomes, !is.null(horizon))
  }
  if (is.null(newdata) && !is.null(horizon)) {
    # The people of the fit, then those without a transition
    at <- order(match(ar$last$labels, data$labels))
    data$labels <- ar$last$labels[at]
    data$last <- list(
      labels = data$labels,
      time = ar$last$time[at],
      y = ar$last$y[at, , drop = FALSE]
    )
  }
  random <- !is.null(ar$gh)
  if (random) {
    stats <- latent_panel_stats(data, random = TRUE)
    ar[names(stats)] <- stats
    # The nodes of the likelihood are half a posterior SD apart in long series,
    # too coarse to draw the slopes from.
    grid <- seq(-6, 6, by = 0.1)
    ar$gh <- list(x = grid, w = stats::dnorm(grid))
    pt <- object$partable
    slope <- pt$rv[pt$op == "~"]
    draw <- function(x) latent_ar_draw(x, ar)
  } else {
    stats <- latent_panel_stats(data)
    stats$groups <- split(seq_along(stats$n), stats$n)
    order <- match(
      c(outcomes, paste0(outcomes, ".lag1")),
      lavdata@ov.names.l[[1L]][[1L]]
    )
    draw <- function(x) {
      latent_panel_draw(x, object$lavmodel, ar$shared, stats, order)
    }
  }

  samples <- sample_params_posterior(object, nsamp)$x_samp
  # A Gaussian approximation can occasionally put a draw outside the
  # covariance support, e.g. with a nonzero covariance held fixed.
  rejected <- 0L
  one <- function(i) {
    person <- draw(samples[i, ])
    while (is.null(person)) {
      rejected <<- rejected + 1L
      if (rejected > max(50L, nsamp)) {
        cli_abort(
          "Too many invalid posterior draws for panel prediction.
           Check the innovation and person-effect covariance matrices."
        )
      }
      person <- draw(sample_params_posterior(object, 1L)$x_samp[1L, ])
    }
    if (!is.null(horizon)) {
      return(latent_panel_forecast(
        person,
        data$last,
        horizon,
        noise = type == "ypred"
      ))
    }
    mu <- as.matrix(person$mu)
    if (type == "lv" && level == 2L) {
      scores <- if (random) cbind(mu, person$phi) else mu
      dimnames(scores) <- list(
        as.character(data$labels),
        c(outcomes, if (random) slope)
      )
      return(scores)
    }

    m <- mu[data$id, , drop = FALSE]
    if (type == "lv") {
      within <- data$y - m
      rownames(within) <- data$rows
      return(within)
    }
    delta <- data$x - m
    pred <- if (random) {
      m + person$phi[data$id] * delta
    } else {
      m + tcrossprod(delta, person$phi)
    }
    if (type == "ypred") {
      pred <- pred + latent_panel_noise(pred, person$innovation)
    }
    dimnames(pred) <- list(data$rows, outcomes)
    pred
  }
  out <- lapply_progress(
    nsamp,
    one,
    "Sampling panel predictions",
    paste0(
      "Obtained ",
      hl_count(nsamp),
      " panel prediction draw",
      if (nsamp > 1L) "s"
    )
  )
  if (rejected) {
    cli_warn(
      "Replaced {rejected} posterior draw{?s} outside the covariance support
       during panel prediction."
    )
  }
  out
}
