# Two-level models with a lagged outcome of a long panel as a predictor
lag_model <- "
  level: 1
    y ~ phi*y[t-1]
  level: 2
    y ~~ y
"

lag_data <- function(n_id = 40L, n_time = 18L) {
  set.seed(812)
  d <- expand.grid(time = seq_len(n_time), id = seq_len(n_id))
  e <- matrix(rnorm(nrow(d)), n_time)
  for (j in 2:n_time) {
    e[j, ] <- e[j, ] + 0.4 * e[j - 1L, ]
  }
  d$y <- as.vector(e) + rnorm(n_id)[d$id]
  d$x <- rnorm(nrow(d))
  d
}

fit_lag <- function(model, d, ...) {
  cheap_fit(model, d, fun = asem, panel = c("id", "time"), ...)
}

test_that("a panel is dynamic when a lagged variable is also an outcome", {
  pt <- list(
    lhs = c("y", "x", "f"),
    op = c("~", "~", "=~"),
    rhs = c("x.lag1", "z", "w"),
    lag = c(1L, NA, NA),
    user = rep(1L, 3L)
  )
  expect_equal(lagged_outcomes(pt), "x")
  pt$rhs[1] <- "w.lag2"
  expect_equal(lagged_outcomes(pt), "w")
  pt$rhs[1] <- "u.lag1"
  expect_length(lagged_outcomes(pt), 0L)
  # The parameter table of an earlier version has no column `lag`
  expect_length(lagged_outcomes(pt[1:3]), 0L)

  # A lead, and an outcome that is related to its lag by a covariance
  found <- function(lhs, op, rhs, user = 1L) {
    lagged_outcomes(list(lhs = lhs, op = op, rhs = rhs, lag = 1L, user = user))
  }
  expect_equal(found("y.lead1", "~", "y"), "y")
  expect_equal(found("y", "~", "y.lead1"), "y")
  expect_equal(found("y", "~~", "y.lag1"), "y")
  expect_length(found("x", "~~", "x.lag1", user = 0L), 0L)
  # An outcome with such a name of its own
  expect_equal(found("hr.lag1", "~", "hr.lag1.lag1"), "hr.lag1")
})

test_that("a lagged outcome drops the measures of a saturated model", {
  d <- lag_data()
  fit <- fit_lag(lag_model, d, test = "standard")
  fm <- fitmeasures(fit)
  expect_false(any(c("ppp", "BRMSEA", "BCFI") %in% names(fm)))
  expect_true(all(c("margloglik", "dic") %in% names(fm)))
  cls <- "inlavaan_dynamic_panel"
  expect_error(fitmeasures(fit, "BRMSEA"), class = cls)
  expect_error(bfit_indices(fit), class = cls)
  expect_error(simulate(fit), class = cls)
  expect_error(loo(fit, type = "loso"), class = cls)

  skip_on_cran()
  # A lagged covariate is a covariate like any other
  fit <- fit_lag(sub("y[t-1]", "x[t-1]", lag_model, fixed = TRUE), d)
  expect_length(simulate(fit, silent = TRUE), 1L)
  res <- suppressWarnings(loo(fit, type = "loso"))
  expect_true(all(is.finite(res$estimates[, "Estimate"])))

  # The occasions of a wide panel are ordinary variables
  fit <- fit_lag("y[t in 2:4] ~ p*y[t-1]", d, test = "standard")
  expect_true(all(c("ppp", "BRMSEA") %in% names(fitmeasures(fit))))
})

test_that("arguments that need another data layout are refused", {
  skip_on_cran()
  d <- lag_data()
  expect_error(
    fit_lag(lag_model, d, std.ov = TRUE),
    class = "inlavaan_dynamic_panel"
  )
  mod <- sub("phi*y[t-1]", "a*y[t-1] + b*x[t-1]", lag_model, fixed = TRUE)
  expect_error(
    fit_lag(paste0("a == b\n", mod), d),
    class = "inlavaan_panel_table"
  )
  mod <- sub("phi*y[t-1]", "a*y[t-1] + a*x[t-1]", lag_model, fixed = TRUE)
  expect_error(fit_lag(mod, d, wiggle = "a"), class = "inlavaan_panel_table")
  # A bound that always holds is accepted, and any other is explained
  mod <- sub("level: 2", "y ~~ lower(0)*y\nlevel: 2", lag_model)
  expect_s4_class(fit_lag(mod, d), "INLAvaan")
  mod <- sub("phi*", "upper(1)*", lag_model, fixed = TRUE)
  expect_error(fit_lag(mod, d), "inequality constraints are not supported")
})

test_that("an observed lag gives the moments of a hand-made lag column", {
  d <- lag_data()
  fit <- fit_lag(lag_model, d)
  expect_true(all(is.finite(standardisedsolution(fit, nsamp = 5)$est.std)))
  expect_named(fitted(fit), c("within", "id"))
  skip_on_cran()
  d$lag <- ave(d$y, d$id, FUN = function(y) c(NA, y[-length(y)]))
  manual <- cheap_fit(
    sub("y[t-1]", "lag", lag_model, fixed = TRUE),
    d[d$time > 1, ],
    fun = asem,
    cluster = "id"
  )
  same <- function(f) {
    values <- lapply(list(fit, manual), function(x) {
      set.seed(5)
      unname(unlist(f(x)))
    })
    expect_equal(values[[1]], values[[2]], tolerance = 1e-5)
  }
  same(function(x) standardisedsolution(x, nsamp = 5)$est.std)
  same(function(x) lavaan::lavInspect(x, "rsquare"))
  same(fitted)
  same(residuals)
  expect_output(
    summary(fit, standardised = TRUE, rsquare = TRUE),
    "R-Square"
  )
})

test_that("transitions and their runs are counted at the lag of the model", {
  runs <- function(data, lag = "y.lag1", vars = c("y", lag)) {
    pt <- list(lhs = "y", op = "~", rhs = lag, lag = 1L, user = 1L)
    panel_runs(pt, vars, data, c(time = "time", id = "id"))
  }
  d <- lag_data(n_time = 60L)
  expect_equal(runs(d), c(n = 59, run = 59, lag = 1))
  # Every fourth score is missing, so each run has two transitions
  d$y[d$time %% 4 == 0] <- NA
  expect_equal(runs(d), c(n = 30, run = 2, lag = 1))
  expect_equal(runs(d[!is.na(d$y), ]), c(n = 30, run = 2, lag = 1))
  # A missing covariate interrupts the series too
  d <- lag_data(n_time = 80L)
  d$x[d$time %% 4 != 1] <- NA
  expect_equal(runs(d, vars = c("y", "y.lag1", "x"))[["run"]], 1)
  # Waves two units apart, with a lag of two
  d <- transform(lag_data(), time = 2 * time)
  expect_equal(runs(d, "y.lag2"), c(n = 17, run = 17, lag = 2))
  # A column of the data is not a lag, whatever its name
  names(d)[names(d) == "y"] <- "y.lag2"
  expect_equal(runs(d, "x", "y.lag2")[["n"]], 18)
})

test_that("short, interrupted or persistent series give a warning", {
  has_warning <- function(fit) {
    any(grepl("lagged slopes may", get_inlavaan_internal(fit)$warnings))
  }
  d <- lag_data(n_time = 30L)
  fit <- fit_lag(lag_model, d)
  expect_false(has_warning(fit))
  int <- get_inlavaan_internal(fit)
  expect_equal(panel_persistence(int, d), coef(fit)[["phi"]])
  # The same series with a slope near one
  int$coefficients[["phi"]] <- 0.9
  expect_warning(
    warn_short_series(int, d, c("id", "time")),
    class = "inlavaan_short_series"
  )
  expect_true(has_warning(fit_lag(lag_model, d[d$time <= 8, ])))
  waves <- transform(d, time = 2 * time)
  fit <- fit_lag(sub("t-1", "t-2", lag_model, fixed = TRUE), waves)
  expect_false(has_warning(fit))
  # A missing item of another outcome keeps the row with missing = "ml"
  skip_on_cran()
  d$x[d$time %% 3 != 1] <- NA
  model <- sub("level: 2", "x ~ y\n level: 2\n x ~~ x", lag_model)
  fit <- fit_lag(model, d, missing = "ml")
  expect_false(has_warning(fit))
})

test_that("the persistence uses the mean of a random slope", {
  skip_on_cran()
  d <- lag_data(n_time = 30L)
  d$w <- 40 + rnorm(40)[d$id]
  model <- "
    level: 1
      y ~ rv('s')*y[t-1]
    level: 2
      y ~~ y
      s ~ 1 + w
      s ~~ s
  "
  fit <- fit_lag(model, d)
  phi <- panel_persistence(get_inlavaan_internal(fit), d)
  expect_equal(phi, 0.4, tolerance = 0.25)
})

test_that("the first score as a predictor removes the bias of short series", {
  skip_on_cran()
  set.seed(5)
  y <- matrix(0, 300, 5)
  mu <- rnorm(300)
  y[, 1] <- mu + rnorm(300) / sqrt(1 - 0.3^2)
  for (t in 2:5) {
    y[, t] <- mu + 0.3 * (y[, t - 1] - mu) + rnorm(300)
  }
  d <- data.frame(id = rep(1:300, 5), time = rep(1:5, each = 300), y = c(y))
  d$y1 <- y[d$id, 1]
  biased <- fit_lag(lag_model, d)
  fit <- fit_lag(sub("y ~~ y", "y ~ y1", lag_model, fixed = TRUE), d)
  expect_gt(coef(biased)[["phi"]], 0.5)
  expect_equal(coef(fit)[["phi"]], 0.3, tolerance = 0.3)
})

test_that("a lag that no two occasions have is explained", {
  waves <- transform(lag_data(), time = 2 * time)
  # lavaan prints a table of the variables
  utils::capture.output(expect_error(
    fit_lag(lag_model, waves),
    class = "inlavaan_panel_step"
  ))
})

test_that("the last complete score and the gaps of a panel are found", {
  d <- data.frame(
    id = c("b", "a", "b", "b", "a", "c"),
    time = c(3, 1, 1, 2, 2, 7),
    x = c(NA, 1, 2, 3, 4, 5),
    y = c(9, 1, 2, 3, 4, 5)
  )
  s <- panel_series(d, c("id", "time"), c("x", "y"))
  last <- panel_last(s)
  expect_equal(last$labels, c("b", "a", "c"))
  expect_equal(last$time, c(2, 2, 7))
  expect_equal(last$y[, "y"], c(3, 4, 5))
  expect_true(panel_has_gaps(s))
  expect_false(panel_has_gaps(panel_series(d[-1, ], c("id", "time"), "x")))
  expect_true(panel_has_gaps(panel_series(d[-4, ], c("id", "time"), "y")))
})
