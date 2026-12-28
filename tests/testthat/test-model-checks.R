hs <- lavaan::HolzingerSwineford1939
hs_model <- "
  visual  =~ x1 + x2 + x3
  textual =~ x4 + x5 + x6
  speed   =~ x7 + x8 + x9
"

# Fit quietly, keeping the warnings: silent = TRUE would hide them too
fit_quietly <- function(...) suppressMessages(acfa(...))

# ---- Public behaviour ----

test_that("a model that the data do not identify warns, and says why", {
  set.seed(1)
  expect_warning(
    fit_quietly("f =~ x1 + x2", data = hs, nsamp = 200),
    "do not identify the model",
    class = "inlavaan_model_warning"
  ) |>
    suppressWarnings(classes = "inlavaan_diagnostics_warning")
})

test_that("a negative pD is named in the warning of the model checks", {
  set.seed(1)
  w <- tryCatch(
    suppressWarnings(
      fit_quietly("f =~ x1 + x2", data = hs, nsamp = 200),
      classes = "inlavaan_diagnostics_warning"
    ),
    inlavaan_model_warning = function(w) w
  )
  expect_s3_class(w, "inlavaan_model_warning")
  expect_match(conditionMessage(w), "pD = -")
})

test_that("a residual variance at zero warns, and names the variables", {
  set.seed(20261201)
  near <- data.frame(x1 = rnorm(100), x2 = rnorm(100), x3 = rnorm(100))
  near$x2 <- near$x1 + 0.01 * near$x2
  near$x3 <- 0.8 * near$x1 + 30 * (near$x2 - near$x1) + 0.6 * near$x3
  w <- tryCatch(
    suppressWarnings(
      fit_quietly("f =~ x1 + x2 + x3", data = near, nsamp = 100),
      classes = "inlavaan_diagnostics_warning"
    ),
    inlavaan_model_warning = function(w) w
  )
  expect_s3_class(w, "inlavaan_model_warning")
  msg <- conditionMessage(w)
  expect_match(msg, "residual variances")
  expect_match(msg, "x1")
  expect_match(msg, "x2")
  expect_match(msg, "Heywood")
})

test_that("a healthy model gives no warning of the model checks", {
  skip_on_cran()
  set.seed(1)
  expect_no_warning(
    suppressWarnings(
      fit_quietly(hs_model, data = hs, nsamp = 100),
      classes = "inlavaan_diagnostics_warning"
    ),
    class = "inlavaan_model_warning"
  )
})

test_that("equality constraints across groups do not look unidentified", {
  skip_on_cran()
  set.seed(1)
  expect_no_warning(
    suppressWarnings(
      fit_quietly(
        hs_model,
        data = hs,
        group = "school",
        group.equal = "loadings",
        nsamp = 100
      ),
      classes = "inlavaan_diagnostics_warning"
    ),
    class = "inlavaan_model_warning"
  )
})

# ---- Internal pins (depend on the internal list of a fit) ----

test_that("the expected information is singular only without identification", {
  skip_on_cran()
  set.seed(1)
  int_bad <- get_inlavaan_internal(suppressWarnings(
    fit_quietly("f =~ x1 + x2", data = hs, nsamp = 10, test = "none")
  ))
  int_ok <- get_inlavaan_internal(suppressWarnings(
    fit_quietly(hs_model, data = hs, nsamp = 10, test = "none")
  ))
  expect_gt(int_bad$model_checks$info_cond, 1e10)
  expect_lt(int_ok$model_checks$info_cond, 1e3)
  expect_true(all(
    int_bad$model_checks$info_params %in% c("x1~~x1", "x2~~x2", "f~~f", "f=~x2")
  ))
  # Without draws for the DIC, pD is NA and does not warn
  expect_true(is.na(int_ok$model_checks$pD))
})

test_that("the warning words a latent variance at zero", {
  skip_on_cran()
  checks <- list(
    info_cond = 10,
    info_params = character(0),
    var_at_zero = c("y1", "f2"),
    var_at_zero_latent = c(FALSE, TRUE),
    pD = 5
  )
  w <- tryCatch(warn_model_checks(checks), warning = function(w) w)
  expect_s3_class(w, "inlavaan_model_warning")
  msg <- conditionMessage(w)
  expect_match(msg, "residual variance of")
  expect_match(msg, "variance of the latent variable")
  expect_match(msg, "1 potential issue")
})

test_that("checks that pass raise no warning", {
  skip_on_cran()
  checks <- list(
    info_cond = 10,
    info_params = character(0),
    var_at_zero = character(0),
    var_at_zero_latent = logical(0),
    pD = 5
  )
  expect_no_warning(warn_model_checks(checks))
  checks$info_cond <- NA_real_
  checks$pD <- NA_real_
  expect_no_warning(warn_model_checks(checks))
})
