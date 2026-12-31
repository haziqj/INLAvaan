# loo() and waic() refuse a fit with sampling weights. The fit weights the
# log-likelihood of each case, and the casewise scores have no weights, so they
# would score another model. Every route to the scores refuses: loo(), waic(),
# add_loo(), compare(loo = TRUE), and `test` at fit time, which skips them with
# a warning. lavaan takes sampling weights for single-level fits only.

w_dat <- lavaan::HolzingerSwineford1939[c(paste0("x", 1:6), "school")]
set.seed(3)
w_dat$w <- stats::runif(nrow(w_dat), 0.5, 2)
w_mod <- "visual =~ x1 + x2 + x3"

# The mean structure is set in the weighted and the unweighted fits, because
# lavaan after 0.7-4 adds it by default to a fit with sampling weights only, and
# compare() warns when just one of the fits has it.
fit_w <- function(model = w_mod, test = "none", ...) {
  suppressMessages(acfa(
    model,
    w_dat,
    sampling.weights = "w",
    meanstructure = TRUE,
    verbose = FALSE,
    nsamp = 3,
    test = test,
    vb_correction = FALSE,
    marginal_method = "gaussian",
    ...
  ))
}

# Fit and collect the warnings, without silent = TRUE, which hides them
fit_w_warns <- function(test) {
  warns <- character(0)
  fit <- withCallingHandlers(
    fit_w(hs40_mod, test = test),
    warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  list(fit = fit, warns = warns)
}

test_that("has_sampling_weights() reads the weights of lavaan's data", {
  skip_lavaan_internals()
  fit <- fit_w()
  expect_true(INLAvaan:::has_sampling_weights(fit@Data))
  fit_u <- suppressMessages(acfa(
    w_mod,
    w_dat,
    meanstructure = TRUE,
    verbose = FALSE,
    nsamp = 3,
    test = "none",
    vb_correction = FALSE,
    marginal_method = "gaussian"
  ))
  expect_false(INLAvaan:::has_sampling_weights(fit_u@Data))
})

test_that("loo() and waic() refuse a fit with sampling weights", {
  fit <- fit_w()
  expect_error(loo(fit), class = "inlavaan_loo_weights")
  expect_error(loo(fit), "sampling weights")
  expect_error(loo(fit, units = 1:5), class = "inlavaan_loo_weights")
  expect_error(loo(fit, second_order = FALSE), class = "inlavaan_loo_weights")
  expect_error(waic(fit), class = "inlavaan_loo_weights")
  expect_error(
    waic(fit, second_order = FALSE),
    class = "inlavaan_loo_weights"
  )
  expect_error(
    loo(get_inlavaan_internal(fit)),
    class = "inlavaan_loo_weights"
  )
})

test_that("the refusal's hint refits the model without weights", {
  skip_lavaan_internals()
  fit <- suppressMessages(acfa(
    w_mod,
    w_dat,
    sampling.weights = "w",
    verbose = FALSE,
    nsamp = 3,
    test = "none",
    vb_correction = FALSE,
    marginal_method = "gaussian"
  ))
  expect_error(loo(fit), "update(fit, sampling.weights = NULL)", fixed = TRUE)
  fit_u <- suppressMessages(update(fit, sampling.weights = NULL))
  expect_false(INLAvaan:::has_sampling_weights(fit_u@Data))
  expect_s3_class(loo(fit_u), "inlavaan_loo")
})

test_that("add_loo() and compare(loo = TRUE) give the same refusal", {
  fit <- fit_w()
  expect_error(add_loo(fit), class = "inlavaan_loo_weights")
  fit_2 <- fit_w("visual =~ x1 + a*x2 + a*x3")
  expect_error(compare(fit, fit_2, loo = TRUE), class = "inlavaan_loo_weights")
  # One weighted fit is enough
  fit_u <- suppressMessages(acfa(
    w_mod,
    w_dat,
    meanstructure = TRUE,
    verbose = FALSE,
    nsamp = 3,
    test = "none",
    vb_correction = FALSE,
    marginal_method = "gaussian"
  ))
  expect_error(compare(fit_u, fit, loo = TRUE), class = "inlavaan_loo_weights")
})

test_that("fitMeasures() and compare() say why the LOO measures are missing", {
  fit <- fit_w()
  # Value and warnings of an expression
  with_warns <- function(expr) {
    warns <- character(0)
    value <- withCallingHandlers(
      expr,
      warning = function(w) {
        warns <<- c(warns, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    list(value = value, warns = warns)
  }

  # Other measures are kept, and one warning gives the reason
  res <- with_warns(fitMeasures(fit, c("npar", "looic", "waic")))
  expect_named(res$value, "npar")
  expect_length(res$warns, 1L)
  expect_match(res$warns, "looic")
  expect_match(res$warns, "left out")
  expect_match(res$warns, "sampling weights")
  # With nothing else asked for, the refusal is the error
  expect_error(fitMeasures(fit, "looic"), class = "inlavaan_loo_weights")
  expect_error(
    fitMeasures(fit, c("waic", "p_waic")),
    class = "inlavaan_loo_weights"
  )

  fit_u <- suppressMessages(acfa(
    w_mod,
    w_dat,
    meanstructure = TRUE,
    verbose = FALSE,
    nsamp = 3,
    test = "none",
    vb_correction = FALSE,
    marginal_method = "gaussian"
  ))
  for (fm in list("looic", c("npar", "looic"))) {
    res <- with_warns(compare(fit_u, fit, fit.measures = fm))
    expect_length(res$warns, 1L)
    expect_match(res$warns, "sampling weights")
    looic <- setNames(res$value$looic, res$value$Model)
    expect_false(is.na(looic[["fit_u"]]))
    expect_true(is.na(looic[["fit"]]))
  }
})

test_that("a multigroup fit with sampling weights is refused", {
  skip_lavaan_internals()
  fit <- fit_w(group = "school")
  expect_identical(fit@Data@ngroups, 2L)
  expect_error(loo(fit), class = "inlavaan_loo_weights")
  expect_error(waic(fit), class = "inlavaan_loo_weights")
})

test_that("test = 'loo', 'waic' or 'full' skips the LOO and WAIC with a warning", {
  skip_on_cran()
  for (test in c("loo", "waic", "full")) {
    res <- fit_w_warns(test)
    expect_length(grep("Skipping the LOO and WAIC", res$warns), 1L)
    expect_length(grep("sampling weights", res$warns), 1L)
    rec <- get_inlavaan_internal(res$fit, "test")
    expect_named(rec$skipped, c("loo", "waic"))
    # The record keeps the whole reason, on one line
    expect_match(rec$skipped[["loo"]], "sampling weights")
    expect_match(rec$skipped[["loo"]], "fit it again without")
    expect_no_match(rec$skipped[["loo"]], "{.", fixed = TRUE)
    expect_false(grepl("\n", rec$skipped[["loo"]], fixed = TRUE))
    expect_null(get_inlavaan_internal(res$fit, "loo"))
    expect_null(get_inlavaan_internal(res$fit, "waic"))
    expect_false(any(c("loo", "waic") %in% rec$computed))
  }
  # The rest of the fit is computed
  expect_identical(rec$computed, c("ppp", "dic"))
  expect_false("waic" %in% names(fitMeasures(res$fit)))
})

test_that("a stored or cached result of an older version is not reused", {
  skip_on_cran()
  # A fit saved by a version before the refusal can hold a LOO and a WAIC from
  # test = "full" or add_loo(), and a default pass in its cache. A result of an
  # unweighted fit of the same model stands in for them.
  fit_u <- suppressMessages(acfa(
    w_mod,
    w_dat,
    meanstructure = TRUE,
    verbose = FALSE,
    nsamp = 3,
    test = "none",
    vb_correction = FALSE,
    marginal_method = "gaussian"
  ))
  res_loo <- loo(fit_u)
  res_waic <- waic(fit_u)

  old <- fit_w()
  old@external$inlavaan_internal$loo <- res_loo
  old@external$inlavaan_internal$waic <- res_waic
  expect_error(loo(old), class = "inlavaan_loo_weights")
  expect_error(waic(old), class = "inlavaan_loo_weights")
  expect_error(compare(old, old, loo = TRUE), class = "inlavaan_loo_weights")
  fm <- fitMeasures(old)
  expect_false(any(c("looic", "waic") %in% names(fm)))

  cached <- fit_w()
  int <- get_inlavaan_internal(cached)
  env <- int$loo_cache
  env$key <- INLAvaan:::loo_cache_key(int)
  env$res <- res_loo
  env$conds <- list()
  expect_error(loo(cached), class = "inlavaan_loo_weights")
  expect_error(waic(cached), class = "inlavaan_loo_weights")
  expect_error(add_loo(cached), class = "inlavaan_loo_weights")
})
