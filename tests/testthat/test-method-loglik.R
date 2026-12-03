dat <- lavaan::HolzingerSwineford1939
mod <- "
  visual  =~ x1 + x2 + x3
  textual =~ x4 + x5 + x6
"

# Two cheap fits: one with no tests (no DIC components) and one with DIC only
fit_none <- acfa(
  mod,
  dat,
  silent = TRUE,
  nsamp = 3,
  test = "none",
  marginal_method = "gaussian",
  vb_correction = FALSE
)
fit_dic <- acfa(
  mod,
  dat,
  silent = TRUE,
  nsamp = 3,
  test = "dic",
  marginal_method = "gaussian",
  vb_correction = FALSE
)
fit_lav <- lavaan::cfa(mod, dat)

test_that("logLik(type = 'marginal') returns the marginal log-likelihood", {
  ll <- logLik(fit_none)
  expect_s3_class(ll, "inlavaan_logLik")
  expect_equal(as.numeric(ll), get_inlavaan_internal(fit_none)$mloglik)
  expect_no_error(capture.output(print(ll)))
})

test_that("logLik(type = 'plugin') is AIC/BIC-compatible", {
  ll <- logLik(fit_dic, type = "plugin")
  expect_s3_class(ll, "logLik")
  expect_equal(attr(ll, "df"), length(coef(fit_dic)))
  expect_equal(attr(ll, "nobs"), nobs(fit_dic))
  expect_no_error(AIC(ll))
  expect_no_error(BIC(ll))
})

test_that("logLik(type = 'plugin') and deviance() error without DIC components", {
  expect_error(logLik(fit_none, type = "plugin"), "DIC")
  expect_error(deviance(fit_none), "DIC")
})

test_that("AIC()/BIC() on an INLAvaan fit redirect instead of computing", {
  expect_error(AIC(fit_dic), "plugin")
  expect_error(BIC(fit_dic), "plugin")
})

test_that("anova() on one or two INLAvaan fits redirects to compare()", {
  expect_error(anova(fit_none), "compare")
  expect_error(anova(fit_none, fit_none), "compare")
})

test_that("deviance(type = 'mean') returns posterior mean deviance with pD/DIC attrs", {
  dev <- deviance(fit_dic)
  int <- get_inlavaan_internal(fit_dic)
  expect_s3_class(dev, "inlavaan_deviance")
  expect_equal(as.numeric(dev), int$DIC$Dbar)
  expect_equal(attr(dev, "pD"), int$DIC$pD)
  expect_equal(attr(dev, "DIC"), int$DIC$dic)
  expect_no_error(capture.output(print(dev)))
})

test_that("deviance(type = 'plugin') matches -2 * logLik(type = 'plugin')", {
  expect_equal(
    as.numeric(deviance(fit_dic, type = "plugin")),
    as.numeric(-2 * logLik(fit_dic, type = "plugin"))
  )
})

test_that("plain lavaan fits are unaffected by the INLAvaan overrides", {
  expect_s3_class(logLik(fit_lav), "logLik")
  expect_no_error(anova(fit_lav))
  expect_error(deviance(fit_lav))
})
