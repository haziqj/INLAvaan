# As in lavaan's long panel, a usable lag belongs to the same person and
# exactly the preceding occasion. Keep transitions in input order, including
# a row with a missing response so a supplied history can end in a forecast.
latent_panel_newdata <- function(newdata, panel, outcomes) {
  if (is.null(panel)) {
    cli_abort("Refit the model to store the panel columns for {.arg newdata}.")
  }
  panel <- unlist(panel)
  if (any(nzchar(names(panel)))) {
    panel <- panel[match(c("id", "time"), tolower(names(panel)))]
  }
  d <- as.data.frame(newdata)
  absent <- setdiff(c(panel[1:2], outcomes), names(d))
  if (length(absent)) {
    cli_abort("{.arg newdata} must have the column{?s} {.field {absent}}.")
  }
  id <- d[[panel[[1L]]]]
  time <- d[[panel[[2L]]]]
  if (is.factor(time)) {
    time <- as.character(time)
  }
  keep <- which(!is.na(id) & !is.na(time))
  if (length(keep) < nrow(d)) {
    cli_warn("Omitting rows of {.arg newdata} with missing ID or time.")
  }
  time <- suppressWarnings(as.numeric(time[keep]))
  if (
    any(
      !is.finite(time) |
        time < 0 |
        time > .Machine$integer.max |
        time != round(time)
    )
  ) {
    cli_abort("{.field {panel[[2L]]}} must contain non-negative integers.")
  }
  person <- match(id[keep], unique(id[keep]))
  key <- paste(person, time)
  if (anyDuplicated(key)) {
    cli_abort("{.arg newdata} must have at most one row per person and time.")
  }

  values <- as.matrix(d[outcomes])
  if (!is.numeric(values) || any(is.infinite(values))) {
    cli_abort(
      "The outcomes in {.arg newdata} must be numeric and finite or missing."
    )
  }
  rownames(values) <- NULL
  prev <- keep[match(paste(person, time - 1), key)]
  usable <- stats::complete.cases(values[prev, , drop = FALSE])
  rows <- keep[usable]
  if (!length(rows)) {
    cli_abort(
      "No usable lags in {.arg newdata}. Supply consecutive occasions for
       the same person with all previous scores observed."
    )
  }
  labels <- unique(id[rows])
  list(
    x = values[prev[usable], , drop = FALSE],
    y = values[rows, , drop = FALSE],
    id = match(id[rows], labels),
    labels = labels,
    rows = rows
  )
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
predict_latent_panel <- function(object, ar, type, newdata, level, nsamp) {
  if (type == "ymis") {
    cli_abort(
      c(
        "Missing-value imputation is unavailable with latent centring.",
        "i" = "For a one-step prediction, use {.code type = 'ypred'} with
               the history and the next occasion in {.arg newdata}."
      ),
      class = "inlavaan_latent_centring_method"
    )
  }
  if (type == "lv" && !level %in% c(1L, 2L)) {
    cli_abort("{.arg level} must be {.val 1} or {.val 2}.")
  }
  if (
    length(nsamp) != 1L ||
      !is.numeric(nsamp) ||
      !is.finite(nsamp) ||
      nsamp < 1 ||
      nsamp != floor(nsamp)
  ) {
    cli_abort("{.arg nsamp} must be a positive integer.")
  }
  lavdata <- object$lavdata
  outcomes <- lavdata@ov.names.l[[1L]][[2L]]
  data <- if (is.null(newdata)) {
    latent_panel_data(lavdata, outcomes)
  } else {
    latent_panel_newdata(newdata, ar$panel, outcomes)
  }
  random <- !is.null(ar$gh)
  if (random) {
    if (!is.null(newdata)) {
      stats <- latent_panel_stats(data, random = TRUE)
      ar[names(stats)] <- stats
    }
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
      noise <- matrix(stats::rnorm(length(pred)), nrow(pred))
      pred <- pred + noise %*% person$innovation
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
