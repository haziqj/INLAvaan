ar_panel <- c(id = "id", time = "t")
ar_fixed <- "
  level: 1
    y ~ p*prior('normal(0,2)')*y[t-1]
    y ~~ v*y
  level: 2
    y ~ mu*1
    y ~~ a*y
  tau := sqrt(a)
"
ar_random <- "
  level: 1
    y ~ rv('phi')*y[t-1]
    y ~~ v*y
  level: 2
    y ~ mu*1
    phi ~ p*prior('normal(0,2)')*1
    y ~~ a*y
    phi ~~ b*phi
    phi ~~ k*y
  rho := k / sqrt(a*b)
"

# A small panel with unequal series lengths, a gap and shuffled rows.
ar_data <- function() {
  set.seed(498)
  d <- do.call(
    rbind,
    lapply(seq_len(30L), function(i) {
      n <- 25L + i %% 7L
      mu <- rnorm(1, 1.5, 0.7)
      p <- rnorm(1, 0.35, 0.12)
      y <- rnorm(n)
      for (j in 2:n) {
        y[j] <- y[j] + p * y[j - 1L]
      }
      data.frame(id = i, t = seq_len(n), y = mu + y)
    })
  )
  d <- d[-5L, ]
  d[sample(nrow(d)), ]
}

fit_centred <- function(model, data, ...) {
  cheap_fit(
    model,
    data,
    fun = asem,
    panel = ar_panel,
    latent_centring = TRUE,
    integration.ngh = 45,
    ...
  )
}

test_that("latent centring is optional and keeps priors and definitions", {
  d <- ar_data()
  fit <- fit_centred(ar_fixed, d, test = "standard")
  int <- get_inlavaan_internal(fit)
  expect_equal(nobs(fit), nrow(d) - 31L)
  expect_true(all(is.finite(coef(fit))))
  expect_true("tau" %in% rownames(int$summary))
  expect_equal(int$summary["p", "Prior"], "normal(0,2)")
  expect_equal(int$test$computed, "dic")
  expect_true("ppp" %in% names(int$test$skipped))
  expect_true(is.finite(as.numeric(logLik(fit, type = "plugin"))))
  raw <- asem(
    ar_fixed,
    d,
    panel = ar_panel,
    silent = TRUE,
    nsamp = 3,
    vb_correction = "none",
    marginal_method = "gaussian",
    test = "none"
  )
  expect_null(latent_ar_spec(get_inlavaan_internal(raw)))
  labelled <- sub(
    "level: 2",
    "level: between",
    sub("level: 1", "level: within", ar_fixed)
  )
  named_fit <- fit_centred(labelled, d)
  expect_true(all(is.finite(coef(named_fit))))
  skip_on_cran()
  refit <- update(raw, latent_centring = TRUE, integration.ngh = 45)
  expect_equal(coef(refit), coef(fit), tolerance = 1e-4)
  expect_equal(coef(named_fit), coef(fit), tolerance = 1e-4)
  expect_gt(coef(fit)[["mu"]], coef(raw)[["mu"]] + 0.2)
})

test_that("the likelihood agrees with direct integration and the scores differentiate it", {
  skip_lavaan_internals()
  d <- ar_data()
  # Only pairs a unit apart enter the conditional response density.
  lag <- match(paste(d$id, d$t - 1L), paste(d$id, d$t))
  pairs <- na.omit(data.frame(id = d$id, x = d$y[lag], y = d$y))
  by_id <- split(pairs, pairs$id)
  for (model in list(ar_fixed, ar_random)) {
    fit <- fit_centred(model, d)
    int <- get_inlavaan_internal(fit)
    ar <- latent_ar_spec(int)
    p <- 0.37
    mu <- 1.4
    v <- 0.85
    a <- 0.5
    b <- 0.018
    k <- -0.04
    x <- c(p = p, mu = mu, v = v, a = a, b = b, k = k)[names(coef(fit))]
    # Given the slope, integrate the random mean with a dense Gaussian
    # covariance, then integrate the standardised slope by adaptive quadrature.
    ref <- vapply(
      by_id,
      function(g) {
        log_density <- function(z) {
          varying <- !is.null(ar$gh)
          phi <- if (varying) p + sqrt(b) * z else p
          m <- if (varying) mu + k * z / sqrt(b) else mu
          var <- if (varying) a - k^2 / b else a
          r <- g$y - phi * g$x - (1 - phi) * m
          u <- chol(diag(v, nrow(g)) + (1 - phi)^2 * var)
          q <- sum(backsolve(u, r, transpose = TRUE)^2)
          -0.5 * (length(r) * log(2 * pi) + q) - sum(log(diag(u)))
        }
        base <- log_density(0)
        if (is.null(ar$gh)) {
          return(base)
        }
        density <- function(z) {
          exp(vapply(z, log_density, numeric(1)) - base) * dnorm(z)
        }
        base + log(integrate(density, -10, 10, rel.tol = 1e-9)$value)
      },
      numeric(1)
    )
    per_id <- if (is.null(ar$gh)) {
      theta <- x
      theta[c("a", "v")] <- log(x[c("a", "v")])
      loo(fit, theta = theta, second_order = FALSE)$per_unit$l_star
    } else {
      latent_ar_terms(x, ar)
    }
    expect_equal(sort(unname(per_id)), sort(unname(ref)), tolerance = 1e-7)
    likelihood <- function(z) {
      inlav_model_loglik(
        z,
        fit@Model,
        fit@SampleStats,
        fit@Data,
        fit@Options,
        fit@Cache
      )
    }
    expect_equal(likelihood(x), sum(ref), tolerance = 1e-7)
    score <- inlav_model_grad(
      x,
      fit@Model,
      fit@SampleStats,
      fit@Data,
      fit@Cache
    )
    numerical <- vapply(
      seq_along(x),
      function(j) {
        h <- rep(0, length(x))
        h[j] <- 1e-6
        (likelihood(x + h) - likelihood(x - h)) / 2e-6
      },
      numeric(1)
    )
    expect_equal(unname(score), numerical, tolerance = 1e-5)
  }
})

test_that("LOO and the plug-in likelihood score the same transitions", {
  skip_on_cran()
  d <- ar_data()
  for (model in list(ar_fixed, ar_random)) {
    fit <- fit_centred(model, d, test = c("dic", "loo"))
    res <- loo(fit)
    expect_equal(res$type, "loco")
    expect_equal(res$n_units, 30)
    expect_equal(sum(res$per_unit$nobs), nobs(fit))
    expect_equal(
      sum(res$per_unit$l_star),
      as.numeric(logLik(fit, type = "plugin")),
      tolerance = 1e-7
    )
    expect_error(
      loo(fit, type = "loso"),
      class = "inlavaan_latent_centring_loso"
    )
    expect_error(fitted(fit), class = "inlavaan_latent_centring_method")
    expect_error(residuals(fit), class = "inlavaan_latent_centring_method")
    expect_error(simulate(fit), class = "inlavaan_latent_centring_method")
    expect_error(
      suppressMessages(predict(fit, type = "ymis")),
      class = "inlavaan_latent_centring_method"
    )
    expect_true(all(is.finite(sampling(fit, nsamp = 3))))
  }
})

test_that("latent centring refuses unsupported models", {
  d <- ar_data()
  expect_error(
    cheap_fit(ar_fixed, d, fun = asem, latent_centring = TRUE),
    class = "inlavaan_latent_centring_panel"
  )
  expect_error(
    cheap_fit(ar_fixed, d, fun = asem, panel = ar_panel, latent_centring = NA),
    "latent_centring"
  )
  expect_error(fit_centred(ar_fixed, d, fixed.x = FALSE), "fixed.x")
  expect_error(fit_centred(ar_fixed, d, std.ov = TRUE), "std.ov")
  expect_error(
    fit_centred(sub("y[t-1]", "y[t-2]", ar_fixed, fixed = TRUE), d),
    class = "inlavaan_latent_centring_model"
  )
  d$x <- sin(d$t)
  expect_error(
    fit_centred(sub("y[t-1]", "y[t-1] + x", ar_fixed, fixed = TRUE), d),
    class = "inlavaan_latent_centring_model"
  )
})

test_that("a new series is scored from its own observed transitions", {
  d <- ar_data()
  for (model in list(ar_fixed, ar_random)) {
    fit <- fit_centred(model, d)
    scores <- function(data) {
      set.seed(617)
      suppressMessages(predict(
        fit,
        newdata = data,
        type = "lv",
        level = 2L,
        nsamp = 4
      ))
    }
    # The shuffled panel, gaps included, reproduces the training posteriors.
    expect_equal(scores(d), scores(NULL), tolerance = 1e-4)

    # Appending a future target leaves the person's history unchanged.
    history <- data.frame(id = "new", t = 1:3, y = c(2, 0, 3))
    future <- rbind(history, data.frame(id = "new", t = 4, y = NA_real_))
    expect_equal(scores(future), scores(history), tolerance = 1e-4)
    pred <- suppressMessages(predict(
      fit,
      newdata = future,
      type = "yhat",
      nsamp = 2
    ))
    expect_equal(nrow(pred[[1]]), 3L)
    expect_equal(rownames(pred[[1]]), c("2", "3", "4"))
    expect_true(all(is.finite(pred[[1]])))

    # Only the initial lag is available, so the person effects have
    # their population distribution conditional on each parameter draw.
    one <- future[3:4, ]
    means <- scores(one)
    expect_equal(nrow(means[[1]]), 1L)
    expect_true(all(is.finite(means[[1]])))
    sim <- suppressMessages(predict(
      fit,
      newdata = one,
      type = "ypred",
      nsamp = 2
    ))
    expect_equal(nrow(sim[[1]]), 1L)
    expect_true(all(is.finite(sim[[1]])))
  }
})
