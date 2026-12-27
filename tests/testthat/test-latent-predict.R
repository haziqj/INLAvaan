# Derive the retained transitions from the raw panel, independently of lavaan.
# Shuffling and a gap distinguish a unit lag from the preceding row.
panel_pred_data <- function() {
  set.seed(321)
  d <- expand.grid(t = 1:12, id = 1:24)
  d$x <- rnorm(24)[d$id] + rnorm(nrow(d))
  d$y <- 1 + rnorm(24)[d$id] + rnorm(nrow(d))
  d <- d[-5L, ]
  d <- d[sample(nrow(d)), ]
  prev <- match(paste(d$id, d$t - 1L), paste(d$id, d$t))
  keep <- !is.na(prev)
  list(dat = d, now = d[keep, ], lag = d[prev[keep], ])
}

panel_pred_fit <- function(model, d) {
  cheap_fit(
    model,
    d$dat,
    fun = asem,
    panel = c(id = "id", time = "t"),
    latent_centring = TRUE
  )
}

# Hold population parameters fixed to isolate person effects and innovations.
panel_pred_at <- function(fit, pars, type = "lv", nsamp = 3L, ...) {
  x <- pars[names(coef(fit))]
  local_mocked_bindings(
    sample_params_posterior = function(int, nsamp) {
      list(x_samp = matrix(x, nsamp, length(x), byrow = TRUE))
    }
  )
  set.seed(301)
  suppressMessages(predict(fit, type = type, nsamp = nsamp, ...))
}

# Standardise joint draws by each person's reference moments before pooling.
expect_joint_scores <- function(lv, id, vars, moments) {
  z <- lapply(split(seq_along(id), id), function(i) {
    ref <- moments(i)
    s <- vapply(lv, function(x) x[id[i[1]], vars], numeric(2))
    t(backsolve(chol(ref$cov), s - ref$center, transpose = TRUE))
  })
  expect_lt(max(abs(vapply(z, colMeans, numeric(2)))), 0.4)
  expect_lt(max(abs(cov(do.call(rbind, z)) - diag(2))), 0.1)
}

test_that("AR(1) scores are person means and within-person deviations", {
  d <- panel_pred_data()
  model <- "
    level: 1
      y ~ phi*y[t-1]
      y ~~ v*y
    level: 2
      y ~ mu*1
      y ~~ a*y
  "
  fit <- panel_pred_fit(model, d)
  set.seed(4)
  draws <- suppressMessages(predict(fit, level = 2, nsamp = 5))
  set.seed(4)
  short <- suppressMessages(predict(fit, summary = TRUE, nsamp = 5))
  expect_s3_class(short, "summary.predict.inlavaan_internal")
  expect_equal(colnames(short$Mean), "y")
  expect_setequal(rownames(short$Mean), as.character(unique(d$now$id)))
  expect_true(all(is.finite(short$Mean)))
  expect_error(predict(fit, nsamp = 0), "positive integer")
  expect_error(predict(fit, level = 3), "level")
  only <- suppressMessages(predict(fit, nsamp = 1, summary = TRUE))
  expect_true(all(is.finite(only$Mean)))
  expect_true(all(is.na(only$Mode)))
  skip_on_cran()
  expect_equal(short, summary(draws), tolerance = 1e-4)

  pars <- c(phi = 0.6, v = 0.8, mu = 1.2, a = 0.65)
  # With a unit slope the person mean drops out of the transition equation.
  unit <- panel_pred_at(fit, replace(pars, "phi", 1), "yhat")[[1]]
  expect_equal(unname(unit[, "y"]), d$lag$y, tolerance = 1e-4)

  lv <- panel_pred_at(fit, pars, level = 2, nsamp = 120)
  id <- as.character(d$now$id)
  # Posterior from y - phi * lag = (1 - phi) * mu_i + error.
  z <- vapply(
    split(seq_along(id), id),
    function(i) {
      r <- d$now$y[i] - 0.6 * d$lag$y[i]
      s2 <- 1 / (1 / 0.65 + length(i) * 0.4^2 / 0.8)
      m <- s2 * (1.2 / 0.65 + 0.4 * sum(r) / 0.8)
      scores <- vapply(lv, function(x) x[id[i[1]], "y"], numeric(1))
      (scores - m) / sqrt(s2)
    },
    numeric(length(lv))
  )
  expect_lt(max(abs(colMeans(z))), 0.4)
  expect_lt(abs(mean(z^2) - 1), 0.12)

  m <- panel_pred_at(fit, pars, level = 2)[[1]][id, "y"]
  within <- panel_pred_at(fit, pars, level = 1)[[1]]
  hat <- panel_pred_at(fit, pars, "ov")[[1]]
  expect_equal(colnames(hat), "y")
  expect_equal(unname(within[, "y"]), unname(d$now$y - m), tolerance = 1e-4)
  expect_equal(
    unname(hat[, "y"]),
    unname(m + 0.6 * (d$lag$y - m)),
    tolerance = 1e-4
  )
})

test_that("random AR(1) slopes and means follow the joint person posterior", {
  d <- panel_pred_data()
  model <- "
    level: 1
      y ~ rv('phi_i')*y[t-1]
      y ~~ v*y
    level: 2
      y ~ mu*1
      phi_i ~ phi*1
      y ~~ a*y
      phi_i ~~ b*phi_i + k*y
  "
  fit <- panel_pred_fit(model, d)
  pars <- c(phi = 0.35, v = 0.8, mu = 1.2, a = 0.9, b = 0.04, k = 0.11)
  lv <- panel_pred_at(fit, pars, level = 2)
  expect_setequal(colnames(lv[[1]]), c("y", "phi_i"))
  id <- as.character(d$now$id)
  m <- lv[[1]][id, "y"]
  phi <- lv[[1]][id, "phi_i"]
  hat <- panel_pred_at(fit, pars, "yhat")[[1]]
  expect_equal(nrow(hat), nrow(d$now))
  expect_true(all(is.finite(hat)))
  skip_on_cran()
  expect_equal(
    unname(hat[, "y"]),
    unname(m + phi * (d$lag$y - m)),
    tolerance = 1e-4
  )

  # Integrate both effects on a fine grid, without using the fitted quadrature.
  grid <- expand.grid(y = seq(-4, 6, 0.08), phi_i = seq(-1, 1.5, 0.025))
  B <- matrix(c(0.9, 0.11, 0.11, 0.04), 2)
  prior <- -stats::mahalanobis(grid, c(1.2, 0.35), B) / 2
  lv <- panel_pred_at(fit, pars, level = 2, nsamp = 150)
  expect_joint_scores(lv, id, names(grid), function(i) {
    logw <- prior
    for (j in i) {
      yhat <- grid$y + grid$phi_i * (d$lag$y[j] - grid$y)
      logw <- logw + dnorm(d$now$y[j], yhat, sqrt(0.8), log = TRUE)
    }
    stats::cov.wt(grid, wt = exp(logw - max(logw)), method = "ML")
  })
})

test_that("VAR(1) predictions centre both lags and add joint innovations", {
  d <- panel_pred_data()
  model <- "
    level: 1
      y ~ yx*x[t-1] + yy*y[t-1]
      x ~ xx*x[t-1] + xy*y[t-1]
      y ~~ vy*y + vxy*x
      x ~~ vx*x
    level: 2
      x ~ mx*1
      y ~ my*1
      x ~~ bx*x + bxy*y
      y ~~ by*y
  "
  fit <- panel_pred_fit(model, d)
  pars <- c(
    xx = 0.4,
    xy = -0.15,
    yx = 0.3,
    yy = 0.1,
    mx = 1.6,
    my = -0.7,
    vx = 0.9,
    vxy = 0.3,
    vy = 1.2,
    bx = 0.5,
    bxy = -0.16,
    by = 0.8
  )
  phi <- matrix(c(0.4, 0.3, -0.15, 0.1), 2L)
  W <- matrix(c(0.9, 0.3, 0.3, 1.2), 2L)
  vars <- c("x", "y")
  id <- as.character(d$now$id)
  lag <- as.matrix(d$lag[vars])
  lv <- panel_pred_at(fit, pars, level = 2)
  expect_setequal(colnames(lv[[1]]), vars)
  m <- lv[[1]][id, vars]
  hat <- panel_pred_at(fit, pars, "yhat")[[1]]
  expect_setequal(colnames(hat), vars)
  noisy <- panel_pred_at(fit, pars, "ydist")[[1]]
  expect_equal(dim(noisy), dim(hat))
  expect_true(all(is.finite(noisy)))
  skip_on_cran()
  expect_equal(
    unname(hat[, vars]),
    unname(m + (lag - m) %*% t(phi)),
    tolerance = 1e-4
  )

  # Person means are the coefficients in a Gaussian regression with design A.
  A <- diag(2) - phi
  B <- matrix(c(0.5, -0.16, -0.16, 0.8), 2)
  r <- as.matrix(d$now[vars]) - lag %*% t(phi)
  lv <- panel_pred_at(fit, pars, level = 2, nsamp = 150)
  expect_joint_scores(lv, id, vars, function(i) {
    V <- solve(solve(B) + length(i) * t(A) %*% solve(W, A))
    h <- solve(B, c(1.6, -0.7)) + t(A) %*% solve(W, colSums(r[i, ]))
    list(center = drop(V %*% h), cov = V)
  })

  # Differences within a person remove their means and have covariance 2W.
  ypred <- panel_pred_at(fit, pars, "ypred", nsamp = 120)
  first <- match(unique(id), id)
  last <- length(id) + 1L - match(unique(id), rev(id))
  contrasts <- lapply(ypred, function(x) {
    r <- x[, vars] - lag %*% t(phi)
    r[first, ] - r[last, ]
  })
  expect_lt(max(abs(cov(do.call(rbind, contrasts)) / 2 - W)), 0.13)
})

test_that("new panels use complete lags and preserve transition order", {
  # People, times, panel arguments and outcomes are deliberately unordered.
  d <- data.frame(
    person = c("A", "B", "B", "A", "A", "B", "A"),
    day = factor(c(1, 4, 3, 5, 2, 2, 4)),
    x = c(1, NA, 30, NA, 2, 20, 4),
    y = c(-1, NA, -30, -5, -2, -20, -4)
  )
  obj <- latent_panel_newdata(d, list(time = "day", id = "person"), c("y", "x"))
  expect_equal(obj$labels, c("B", "A"))
  expect_equal(obj$rows, c(2, 3, 4, 5))
  expect_equal(obj$id, c(1, 1, 2, 2))
  expect_equal(obj$x[, "x"], c(30, 20, 4, 1))
  expect_equal(obj$y[, "y"], c(NA, -30, -5, -2))
  expect_equal(
    latent_panel_newdata(d, c("person", "day"), c("y", "x")),
    obj
  )
})

test_that("invalid new panel indices are diagnosed", {
  d <- data.frame(i = 1, t = c(1, 2), y = 1:2)
  prepare <- function(d) latent_panel_newdata(d, c("i", "t"), "y")
  expect_error(prepare(d["y"]), "column")
  expect_error(prepare(rbind(d, d)), "one row")
  expect_error(prepare(transform(d, t = t / 2)), "integer")
  expect_error(prepare(transform(d, t = c(1, 3))), "consecutive")
  expect_error(prepare(transform(d, y = c("a", "b"))), "numeric")
  expect_warning(
    expect_equal(prepare(rbind(d, c(NA, 3, 4))), prepare(d)),
    "missing"
  )
})
