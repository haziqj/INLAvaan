# A zero person-mean covariance need not imply zero intercept covariance.
# Evaluate a separate uncentred fit with all intercept moments free.
check_panel_gaussian <- function(centred, raw, p, transform) {
  set.seed(321)
  d <- expand.grid(t = 1:12, id = 1:24)
  d$x <- rnorm(24)[d$id] + rnorm(nrow(d))
  d$y <- 1 + rnorm(24)[d$id] + rnorm(nrow(d))
  fit <- function(model, centre) {
    cheap_fit(
      model,
      d,
      fun = asem,
      panel = c(id = "id", time = "t"),
      latent_centring = centre
    )
  }
  a <- fit(centred, TRUE)
  b <- fit(raw, FALSE)
  ll <- function(f, z) {
    inlav_model_loglik(
      z[names(coef(f))],
      f@Model,
      f@SampleStats,
      f@Data,
      f@Options,
      f@Cache
    )
  }
  p <- p[names(coef(a))]
  reference <- function(z) ll(b, transform(z))
  expect_equal(ll(a, p), reference(p), tolerance = 1e-10)
  numerical <- vapply(
    seq_along(p),
    function(j) {
      h <- numeric(length(p))
      h[j] <- 1e-6
      (reference(p + h) - reference(p - h)) / 2e-6
    },
    numeric(1)
  )
  score <- inlav_model_grad(p, a@Model, a@SampleStats, a@Data, a@Cache)
  expect_equal(unname(score), numerical, tolerance = 1e-5)
}

test_that("a shared AR slope transforms both intercept moments", {
  skip_lavaan_internals()
  model <- "
    level: 1
      y ~ phi*y[t-1]
      y ~~ v*y
    level: 2
      y ~ m*1
      y ~~ u*y
  "
  p <- c(phi = -0.3, v = 1.1, m = 1.5, u = 0.4)
  check_panel_gaussian(model, model, p, function(z) {
    z[c("m", "u")] <- z[c("m", "u")] * (1 - z["phi"])^c(1, 2)
    z
  })
})

test_that("VAR cross-lags transform fixed person means and covariances", {
  skip_lavaan_internals()
  model <- "
    level: 1
      y ~ yx*x[t-1] + yy*y[t-1]
      x ~ xy*y[t-1] + xx*x[t-1]
      y ~~ vy*y + vxy*x
      x ~~ vx*x
    level: 2
      x ~ 0*1
      y ~ my*1
      y ~~ by*y + 0*x
      x ~~ bx*x
  "
  raw <- sub(
    "0*1",
    "mx*1",
    sub("0*x", "bxy*x", model, fixed = TRUE),
    fixed = TRUE
  )
  p <- c(
    xx = 0.2,
    yx = 0.3,
    xy = -0.1,
    yy = 0.4,
    my = 1.2,
    bx = 0.5,
    by = 0.8,
    vx = 0.7,
    vxy = 0.1,
    vy = 1.3
  )
  check_panel_gaussian(model, raw, p, function(z) {
    a <- diag(2) - matrix(z[c("xx", "yx", "xy", "yy")], 2)
    b <- a %*% diag(z[c("bx", "by")]) %*% t(a)
    z[c("mx", "my")] <- a[, 2] * z["my"]
    z[c("bx", "bxy", "by")] <- b[c(1, 2, 4)]
    z
  })
})
