# Different cross-lags, innovations and person means make transposing the
# transition matrix or exchanging the outcomes detectable.
var_model <- "
  level: 1
    y ~ yx*x[t-1] + yy*y[t-1]
    x ~ xx*x[t-1] + xy*prior('normal(0,2)')*y[t-1]
    y ~~ vy*y + vxy*x
    x ~~ vx*x
  level: 2
    x ~ mx*1
    y ~ my*1
    x ~~ bx*x + bxy*y
    y ~~ by*y
"

var_data <- function() {
  set.seed(496)
  phi <- matrix(c(0.35, 0.27, -0.26, 0.15), 2L)
  people <- lapply(seq_len(36L), function(i) {
    n <- 17L + i %% 6L
    mu <- c(1.7, -0.8) + c(0.7, 0.9) * rnorm(2L)
    z <- matrix(rnorm(2L * n), n)
    z[, 2L] <- z[, 2L] + 0.3 * z[, 1L]
    for (j in 2:n) {
      z[j, ] <- z[j, ] + phi %*% z[j - 1L, ]
    }
    data.frame(
      id = i,
      t = seq_len(n),
      x = z[, 1L] + mu[1L],
      y = z[, 2L] + mu[2L]
    )
  })
  # One gap costs both the missing observation and the next transition.
  d <- do.call(rbind, people)[-5L, ]
  d[sample(nrow(d)), ]
}

fit_var <- function(d, model = var_model, ...) {
  cheap_fit(
    model,
    d,
    fun = asem,
    panel = c(id = "id", time = "t"),
    latent_centring = TRUE,
    ...
  )
}

test_that("bivariate lag paths retain their direction on a shuffled panel", {
  d <- var_data()
  fit <- fit_var(d)
  expect_equal(nobs(fit), nrow(d) - 37L)
  expect_true(all(is.finite(coef(fit))))
  expect_equal(
    get_inlavaan_internal(fit, "summary")["xy", "Prior"],
    "normal(0,2)"
  )
  skip_on_cran()
  expect_gt(coef(fit)[["yx"]], 0.1)
  expect_lt(coef(fit)[["xy"]], -0.1)
  ordered <- fit_var(d[order(d$id, d$t), ])
  expect_equal(
    get_inlavaan_internal(fit, "theta_star"),
    get_inlavaan_internal(ordered, "theta_star"),
    tolerance = 1e-4
  )
})

# Stack the two outcomes at each transition. The same latent mean appears
# at every occasion with loading I - Phi. Integrate it by forming the full
# 2n by 2n covariance, independently of the sufficient-statistic code.
var_dense <- function(p, d) {
  phi <- matrix(p[c("xx", "yx", "xy", "yy")], 2L)
  v <- matrix(p[c("vx", "vxy", "vxy", "vy")], 2L)
  b <- matrix(p[c("bx", "bxy", "bxy", "by")], 2L)
  w <- diag(2L) - phi
  m <- drop(w %*% p[c("mx", "my")])
  a <- w %*% b %*% t(w)
  vapply(
    split(d, d$id),
    function(g) {
      prev <- match(g$t - 1L, g$t)
      y <- t(as.matrix(g[c("x", "y")]))
      r <- y[, !is.na(prev)] - phi %*% y[, na.omit(prev)] - m
      n <- ncol(r)
      s <- kronecker(diag(n), v) + kronecker(matrix(1, n, n), a)
      u <- chol(s)
      q <- sum(backsolve(u, as.vector(r), transpose = TRUE)^2)
      -n * log(2 * pi) - sum(log(diag(u))) - q / 2
    },
    numeric(1)
  )
}

test_that("the VAR(1) likelihood and scores agree with the dense Gaussian model", {
  skip_lavaan_internals()
  d <- var_data()
  fit <- fit_var(d)
  p <- c(
    xx = 0.4,
    xy = -0.15,
    yx = 0.3,
    yy = 0.1,
    mx = 1.6,
    my = -0.7,
    vx = 0.9,
    vxy = 0.2,
    vy = 1.2,
    bx = 0.5,
    bxy = -0.16,
    by = 0.8
  )[names(coef(fit))]
  ll <- inlav_model_loglik(
    p,
    fit@Model,
    fit@SampleStats,
    fit@Data,
    fit@Options,
    fit@Cache
  )
  expect_equal(ll, sum(var_dense(p, d)), tolerance = 1e-8)
  score <- inlav_model_grad(p, fit@Model, fit@SampleStats, fit@Data, fit@Cache)
  numerical <- vapply(
    seq_along(p),
    function(j) {
      h <- rep(0, length(p))
      h[j] <- 1e-6
      sum(var_dense(p + h, d) - var_dense(p - h, d)) / 2e-6
    },
    numeric(1)
  )
  expect_equal(unname(score), numerical, tolerance = 1e-5)
})

test_that("bivariate LOO scores each person's transitions jointly", {
  skip_on_cran()
  d <- var_data()
  fit <- fit_var(d, test = c("dic", "loo"))
  res <- loo(fit)
  expect_equal(res$type, "loco")
  expect_equal(res$n_units, 36L)
  expect_equal(sum(res$per_unit$nobs), nobs(fit))
  int <- get_inlavaan_internal(fit)
  p <- pars_to_x(int$theta_star, int$partable)
  names(p) <- names(coef(fit))
  ids <- as.character(unique(lavaan::lavInspect(fit, "cluster.label")))
  ref <- var_dense(p, d)
  # The semi-analytic Hessian also needs the moment map at nearby values.
  units <- c(4, 1, 9)
  direct <- withr::with_options(
    list(inlavaan.loo_hessian = "differences"),
    loo(fit, units = units)
  )
  expect_equal(
    res$per_unit$log_cpo_2[units],
    direct$per_unit$log_cpo_2,
    tolerance = 1e-7
  )
  expect_equal(res$per_unit$l_star, unname(ref[ids]), tolerance = 1e-7)
  expect_equal(
    sum(res$per_unit$l_star),
    as.numeric(logLik(fit, type = "plugin")),
    tolerance = 1e-7
  )
})

test_that("latent VAR(1) rejects random lag coefficients and longer lags", {
  d <- var_data()
  random <- sub("yx*x[t-1]", "rv('phi')*x[t-1]", var_model, fixed = TRUE)
  second <- sub("yy*y[t-1]", "yy*y[t-1] + y[t-2]", var_model, fixed = TRUE)
  for (m in list(random, second)) {
    expect_error(fit_var(d, m), class = "inlavaan_latent_centring_model")
  }
})

test_that("a zero cross-lag agrees with omitting that path", {
  d <- var_data()
  fixed <- sub("yx*x[t-1]", "0*x[t-1]", var_model, fixed = TRUE)
  omitted <- sub("yx*x[t-1] + ", "", var_model, fixed = TRUE)
  fit <- fit_var(d, fixed)
  expect_false("yx" %in% names(coef(fit)))
  skip_on_cran()
  expect_equal(
    get_inlavaan_internal(fit, "theta_star"),
    get_inlavaan_internal(fit_var(d, omitted), "theta_star"),
    tolerance = 1e-4
  )
})

test_that("a gap or a partly observed pair needs listwise deletion", {
  d <- var_data()
  cls <- "inlavaan_latent_centring_missing"
  expect_error(fit_var(d, missing = "ml"), class = cls)
  skip_on_cran()
  whole <- d[d$id != 1L, ]
  expect_s4_class(fit_var(whole, missing = "ml"), "INLAvaan")
  d$x[d$id == 3L & d$t == 4L] <- NA_real_
  expect_error(fit_var(d[d$id != 1L, ], missing = "ml"), class = cls)
  expect_equal(nobs(fit_var(d, missing = "listwise")), nrow(d) - 39L)
})

test_that("new bivariate panels pair both lags and score complete histories", {
  d <- var_data()
  fit <- fit_var(d)
  draw <- function(newdata, type = "yhat") {
    set.seed(119)
    suppressMessages(predict(
      fit,
      type = type,
      level = 2L,
      newdata = newdata,
      nsamp = 3
    ))
  }
  # The between-level and lag variables are in different orders here.
  new <- draw(d)
  expect_equal(
    lapply(new, unname),
    lapply(draw(NULL), unname),
    tolerance = 1e-4
  )
  one <- data.frame(id = "new", t = 1:2, x = c(0, NA), y = c(-1, NA))
  expect_equal(nrow(draw(one)[[1]]), 1L)
  expect_true(all(is.finite(draw(one)[[1]])))
  partial <- one
  partial$x[2] <- 4
  expect_equal(draw(partial, "lv"), draw(one, "lv"), tolerance = 1e-4)
})
