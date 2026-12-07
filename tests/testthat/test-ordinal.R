# Ordinal data are refused, on every route by which lavaan reads an observed
# variable as ordinal, unless the model is a factor model of binary items
# (test-binary.R).

hs <- lavaan::HolzingerSwineford1939
xs <- c("x1", "x2", "x3")
hs_int <- hs
for (v in xs) {
  hs_int[[v]] <- as.integer(cut(hs[[v]], 3))
}
hs_ord <- hs_int
for (v in xs) {
  hs_ord[[v]] <- ordered(hs_int[[v]])
}
mod <- "visual =~ x1 + x2 + x3"

# The error of a refused call, which must be of class inlavaan_ordinal
ordinal_error <- function(expr) {
  expect_error(expr, class = "inlavaan_ordinal")
}

test_that("the error says what is refused, why, and what to use instead", {
  err <- ordinal_error(acfa(mod, hs_ord))
  msg <- conditionMessage(err)
  expect_match(msg, "cannot fit this model of ordinal or binary data")
  expect_match(msg, "`x1`, `x2`, and `x3` do not have two categories")
  expect_match(msg, "`x1`, `x2`, and `x3` are ordered factors in `data`")
  expect_match(msg, "later release")
  expect_match(msg, "lavaan")
  expect_match(msg, "blavaan")
  # Indicators cannot be used by their codes, so there is no such hint
  expect_no_match(msg, "as.numeric", fixed = TRUE)
  expect_snapshot(acfa(mod, hs_ord), error = TRUE)
})

test_that("ordered factors in the data are refused, whatever the options", {
  # lavaan stops on its own with these options, so the check comes first
  err <- ordinal_error(acfa(mod, hs_ord, estimator = "ML"))
  expect_match(conditionMessage(err), "ordered factors")
  ordinal_error(acfa(mod, hs_ord, missing = "ml"))
  ordinal_error(acfa(mod, hs_ord, group = "school"))
  ordinal_error(
    asem("visual =~ x1 + x2 + x3\nvisual ~ ageyr", hs_ord, conditional.x = TRUE)
  )
  ordinal_error(inlavaan(mod, hs_ord, model.type = "lavaan", auto.var = TRUE))
  # A composite model stops at the same check
  ordinal_error(acfa("comp <~ x1 + x2 + x3\nvisual =~ x4 + x5 + x6", hs_ord))
})

test_that("an ordered covariate is refused", {
  # lavaan scores an ordered covariate by its polyserial correlations, so a
  # fit would not use the numeric codes.
  hs_x <- hs
  hs_x$age3 <- ordered(cut(hs$ageyr, 3, labels = FALSE))
  err <- ordinal_error(asem("visual =~ x1 + x2 + x3\nvisual ~ age3", hs_x))
  expect_match(conditionMessage(err), "`age3` is an ordered factor")
  expect_match(
    conditionMessage(err),
    "To use `age3` by its codes, convert it with `as.numeric()`",
    fixed = TRUE
  )
  # Not for a variable that is also an outcome
  err <- ordinal_error(asem(
    "visual =~ x1 + x2 + x3\nvisual ~ age3\nage3 ~ sex",
    hs_x
  ))
  expect_no_match(conditionMessage(err), "as.numeric", fixed = TRUE)
})

test_that("ordered factors in two-level and growth models are refused", {
  dat_2l <- lavaan::Demo.twolevel
  dat_2l$y1 <- ordered(cut(dat_2l$y1, 3, labels = FALSE))
  ordinal_error(asem(
    "level: 1\n fw =~ y1 + y2 + y3\n level: 2\n fb =~ y1 + y2 + y3",
    dat_2l,
    cluster = "cluster"
  ))
  dat_growth <- lavaan::Demo.growth
  dat_growth$t1 <- ordered(cut(dat_growth$t1, 3, labels = FALSE))
  ordinal_error(agrowth(
    "i =~ 1*t1 + 1*t2 + 1*t3 + 1*t4\n s =~ 0*t1 + 1*t2 + 2*t3 + 3*t4",
    dat_growth
  ))
})

test_that("an ordered column that the model does not use is no problem", {
  hs_unused <- hs
  hs_unused$school <- ordered(hs_unused$school)
  fit <- acfa(
    "visual =~ x4 + x5 + x6",
    hs_unused,
    silent = TRUE,
    nsamp = 3,
    test = "none",
    marginal_method = "gaussian"
  )
  expect_s4_class(fit, "INLAvaan")
})

test_that("the argument ordered is refused", {
  err <- ordinal_error(acfa(mod, hs_int, ordered = c("x1", "x2")))
  expect_match(conditionMessage(err), "`ordered` names `x1` and `x2`")
  # Only the names that the model uses are given
  err <- ordinal_error(acfa(mod, hs_int, ordered = names(hs_int)))
  expect_match(conditionMessage(err), "`ordered` names `x1`, `x2`, and `x3`.")
  err <- ordinal_error(acfa(mod, hs_int, ordered = TRUE))
  expect_match(conditionMessage(err), "ordered = TRUE")
  # A name that the model does not use is refused too, as lavaan reads it as
  # a call for ordinal data.
  ordinal_error(acfa(mod, hs_int, ordered = "zz"))
})

test_that("thresholds in the model are refused", {
  err <- ordinal_error(acfa(paste(mod, "\nx1 | t1 + t2"), hs_int))
  expect_match(conditionMessage(err), "thresholds (`|`) for `x1`", fixed = TRUE)
  # A parameter table with threshold rows
  pt <- lavaan::parTable(
    lavaan::cfa(mod, hs_int, ordered = xs, do.fit = FALSE)
  )
  err <- ordinal_error(acfa(pt, hs_int))
  expect_match(conditionMessage(err), "`x1`, `x2`, and `x3`")
})

test_that("sample thresholds are refused", {
  err <- ordinal_error(acfa(
    mod,
    sample.cov = stats::cov(hs[xs]),
    sample.nobs = 301,
    sample.th = c(-0.5, 0.5)
  ))
  expect_match(conditionMessage(err), "sample.th")
  ordinal_error(acfa(
    mod,
    sample_cov = stats::cov(hs[xs]),
    sample_nobs = 301,
    sample_th = c(-0.5, 0.5)
  ))
})

test_that("estimators for ordinal data are refused", {
  for (est in c("PML", "WLSMV", "DWLS", "ULSMV", "catML", "wlsmv", "MML")) {
    err <- ordinal_error(acfa(mod, hs, estimator = est))
    expect_match(conditionMessage(err), est, fixed = TRUE)
    expect_match(conditionMessage(err), "normal likelihood")
  }
  # With continuous data the estimator is the only reason. The error says what
  # to do in either case, and does not suggest the estimator that was given.
  err <- expect_error(
    acfa(mod, hs, estimator = "WLSMV", ordered = FALSE),
    class = "inlavaan_estimator"
  )
  expect_s3_class(err, "inlavaan_ordinal")
  expect_match(conditionMessage(err), "If the data are continuous")
  expect_no_match(conditionMessage(err), "for example", fixed = TRUE)
  # With ordinal data the estimator is named as one more reason
  err <- ordinal_error(acfa(mod, hs_ord, estimator = "PML"))
  expect_false(inherits(err, "inlavaan_estimator"))
  expect_match(conditionMessage(err), "ordered factors")
  expect_match(conditionMessage(err), "`estimator = \"PML\"`", fixed = TRUE)
})

test_that("other estimators than ML are refused, and ML in any case is fine", {
  err <- expect_error(
    acfa(mod, hs, estimator = "MLR"),
    class = "inlavaan_estimator"
  )
  expect_match(conditionMessage(err), "normal likelihood")
  expect_error(acfa(mod, hs, estimator = "GLS"), class = "inlavaan_estimator")
  fit_ml <- function(est) {
    acfa(
      mod,
      hs,
      estimator = est,
      silent = TRUE,
      nsamp = 3,
      test = "none",
      marginal_method = "gaussian"
    )
  }
  # Two fits can differ in the last digits under another BLAS, so the
  # estimates are compared to a tolerance.
  ref <- coef(fit_ml("ML"))
  expect_equal(coef(fit_ml("ml")), ref, tolerance = 1e-4)
  # lavaan's own default value, which is ML for continuous data
  expect_equal(coef(fit_ml("default")), ref, tolerance = 1e-4)
})

test_that("a lavaan fit, its table and abbreviated names are refused first", {
  skip_lavaan_internals()
  setup <- lavaan::cfa(mod, hs_int, ordered = xs, do.fit = FALSE)
  # lavaan stops on its own with estimator = "ML" or missing = "ml", so these
  # routes are checked before lavaan sees them.
  for (opt in list(list(), list(estimator = "ML"), list(missing = "ml"))) {
    refused <- function(...) ordinal_error(do.call(acfa, c(list(...), opt)))
    err <- refused(setup, hs_int)
    expect_match(
      conditionMessage(err),
      "thresholds (`|`) for `x1`",
      fixed = TRUE
    )
    refused(mod, hs, slotParTable = setup@ParTable)
    refused(mod, hs, slot_par_table = setup@ParTable)
    # R completes `ord` to lavaan's argument `ordered`
    err <- refused(mod, hs_int, ord = xs)
    expect_match(conditionMessage(err), "`ordered` names")
    refused(
      mod,
      sample.cov = stats::cov(hs[xs]),
      sample.nobs = 301,
      sample_t = c(-0.5, 0.5)
    )
  }
})

test_that("a route that only lavaan sees is refused after the lavaan setup", {
  skip_lavaan_internals()
  setup <- lavaan::cfa(mod, hs_int, ordered = xs, do.fit = FALSE)
  # The stored data or the stored options of a lavaan fit
  err <- ordinal_error(acfa(mod, data = NULL, slotData = setup@Data))
  expect_match(conditionMessage(err), "lavaan reads `x1`, `x2`, and `x3`")
  err <- ordinal_error(
    suppressWarnings(acfa(mod, hs_int, slotOptions = setup@Options))
  )
  expect_match(conditionMessage(err), "one for ordinal data")
})

test_that("a fit saved with ordinal data by an earlier version is refused", {
  skip_lavaan_internals()
  # Such a fit has lavaan's flag of ordinal data and the estimator PML. Here
  # they are set on a fit of continuous data.
  fit <- acfa(
    mod,
    hs,
    silent = TRUE,
    nsamp = 3,
    test = "none",
    marginal_method = "gaussian"
  )
  saved <- function(categorical, estimator) {
    int <- fit@external$inlavaan_internal
    int$lavmodel@categorical <- categorical
    int$lavmodel@estimator <- estimator
    fit@external$inlavaan_internal <- int
    fit
  }
  old <- saved(TRUE, "PML")
  err <- ordinal_error(parameterestimates(old))
  expect_match(conditionMessage(err), "parameterestimates")
  expect_match(conditionMessage(err), "pairwise likelihood")
  ordinal_error(parameterestimates(old, level = 0.9))
  ordinal_error(summary(old))
  ordinal_error(suppressMessages(predict(old, newdata = hs, nsamp = 3)))
  ordinal_error(loo(old))
  ordinal_error(waic(old))
  ordinal_error(bfit_indices(old))
  ordinal_error(fitMeasures(old))
  ordinal_error(logLik(old))
  ordinal_error(compare(fit, old))
  # The methods whose numbers do not depend on the ordinal data still work
  expect_s3_class(
    suppressMessages(predict(old, nsamp = 3)),
    "predict.inlavaan_internal"
  )
  # Either sign of such a fit is enough
  ordinal_error(parameterestimates(saved(TRUE, "ML")))
  ordinal_error(parameterestimates(saved(FALSE, "PML")))
  expect_no_error(parameterestimates(saved(FALSE, "ML")))
})
