dat <- lavaan::HolzingerSwineford1939
mod <- "
  visual  =~ x1 + x2 + x3
  textual =~ x4 + x5 + x6
"

# A refit must give the fit of a fresh call. A warm start ends the search for
# the mode close to, not at, the mode of a fresh fit, so it needs a looser
# tolerance.
expect_same_fit <- function(fit, expected, tolerance = 1e-6) {
  expect_identical(names(coef(fit)), names(coef(expected)))
  for (field in c("theta_star_novbc", "mloglik")) {
    expect_equal(
      get_inlavaan_internal(fit, field),
      get_inlavaan_internal(expected, field),
      tolerance = tolerance
    )
  }
}

test_that("update() records the call and returns an INLAvaan fit", {
  fit <- acfa(mod, dat, silent = TRUE, nsamp = 3, test = "none")
  expect_false(is.null(get_inlavaan_internal(fit, "call")))

  fit2 <- update(fit, silent = TRUE)
  expect_s4_class(fit2, "INLAvaan")
  # A no-op update reproduces the (deterministic) posterior mode
  expect_equal(
    get_inlavaan_internal(fit2, "theta_star_novbc"),
    get_inlavaan_internal(fit, "theta_star_novbc"),
    tolerance = 1e-3
  )
})

test_that("update() overrides arguments and preserves expressions", {
  fit <- acfa(mod, dat, silent = TRUE, nsamp = 3, test = "none")

  cl <- update(fit, dp = priors_for(lambda = "normal(0,1)"), evaluate = FALSE)
  expect_true(is.call(cl))
  # The dot argument is kept as its literal expression, not a `..1` placeholder
  expect_equal(cl$dp, quote(priors_for(lambda = "normal(0,1)")))
  # warm-start `start` never leaks into the returned call
  expect_false("start" %in% names(as.list(cl)))
})

test_that("update() applies a changed prior", {
  skip_on_cran()
  fit <- acfa(mod, dat, silent = TRUE, nsamp = 3, test = "none")
  fit_tight <- update(
    fit,
    dp = priors_for(lambda = "normal(0,0.3)"),
    silent = TRUE
  )
  # A tight loading prior shrinks loadings towards zero
  expect_lt(coef(fit_tight)["visual=~x2"], coef(fit)["visual=~x2"])
})

test_that("update(add=) extends the model structure", {
  skip_on_cran()
  fit <- acfa(mod, dat, silent = TRUE, nsamp = 3, test = "none")
  # nsamp = 3 can trip the marginal-fit diagnostic; irrelevant to structure here
  fit_add <- suppressWarnings(update(fit, add = "x1 ~~ x2", silent = TRUE))
  expect_s4_class(fit_add, "INLAvaan")
  expect_equal(length(coef(fit_add)), length(coef(fit)) + 1L)
})

test_that("warm start reaches the same posterior mode as a cold fit", {
  skip_on_cran()
  fit <- acfa(mod, dat, silent = TRUE, nsamp = 3, test = "none")
  dp2 <- priors_for(lambda = "normal(0,0.3)")
  fit_warm <- update(fit, dp = dp2, silent = TRUE)
  fit_cold <- acfa(
    mod,
    dat,
    dp = dp2,
    silent = TRUE,
    nsamp = 3,
    test = "none"
  )
  # Compare the deterministic optimiser target (the mode), not sample-based
  # summaries which carry Monte Carlo noise at nsamp = 3.
  expect_equal(
    get_inlavaan_internal(fit_warm, "theta_star_novbc"),
    get_inlavaan_internal(fit_cold, "theta_star_novbc"),
    tolerance = 1e-3
  )
})

test_that("update() errors on a call-less fit", {
  fit <- acfa(mod, dat, silent = TRUE, nsamp = 3, test = "none")
  fit@external$inlavaan_internal$call <- NULL
  expect_error(update(fit), "did not record its call")
})

test_that("start of wrong length is rejected", {
  expect_error(
    acfa(mod, dat, silent = TRUE, nsamp = 3, test = "none", start = 1:3),
    "free parameter"
  )
})

test_that("update() re-parses a recorded test = c('standard', 'loo') call", {
  skip_on_cran()
  fit <- suppressWarnings(acfa(
    mod,
    dat,
    meanstructure = TRUE,
    silent = TRUE,
    nsamp = 3,
    test = c("standard", "loo")
  ))
  fit2 <- suppressWarnings(update(fit, nsamp = 5, silent = TRUE))
  computed <- get_inlavaan_internal(fit2, "test")$computed
  expect_true(all(c("loo", "waic") %in% computed))
})

test_that("update() swaps verbose = TRUE and silent = TRUE", {
  one_factor <- "visual =~ x1 + x2 + x3"
  suppressMessages(
    fit_v <- acfa(one_factor, dat, verbose = TRUE, nsamp = 3, test = "none")
  )
  cl <- update(fit_v, silent = TRUE, evaluate = FALSE)
  expect_null(cl$verbose)
  expect_true(cl$silent)
  expect_silent(fit_s <- update(fit_v, silent = TRUE))
  expect_s4_class(fit_s, "INLAvaan")
  # The reverse, with the value in a variable
  loud <- TRUE
  cl <- update(fit_s, verbose = loud, evaluate = FALSE)
  expect_null(cl$silent)
  expect_identical(cl$verbose, quote(loud))
  # silent = FALSE keeps verbose = TRUE
  cl <- update(fit_v, silent = FALSE, evaluate = FALSE)
  expect_true(cl$verbose)
  # Both asked for still gives the error of inlavaan()
  expect_error(update(fit_v, silent = TRUE, verbose = TRUE), "cannot both be")
})

test_that("the warm start is used only when the parameters keep their names", {
  one_factor <- "visual =~ x1 + x2 + x3"
  fit_one <- function(...) {
    acfa(one_factor, dat, silent = TRUE, nsamp = 3, test = "none", ...)
  }
  iterations <- function(fit) get_inlavaan_internal(fit, "opt")$iterations
  fit <- fit_one()
  # The same parameters: the search for the mode starts at the mode
  n_warm <- iterations(update(fit, nsamp = 5))
  expect_lt(n_warm, iterations(fit))
  # start = NULL gives a cold search, with many more iterations than a warm one
  fit_cold <- update(fit, start = NULL)
  expect_gt(iterations(fit_cold), 5L * n_warm)
  # More parameters: no warm start, and no error about its length
  fit_ms <- update(fit, meanstructure = TRUE)
  expect_length(coef(fit_ms), length(coef(fit)) + 3L)
  # The checks below ask for the fit of a cold start to the last digit and
  # the same count of iterations. Another BLAS can change the last digits of
  # two fits, so they do not run on CRAN.
  skip_on_cran()
  # start = NULL turns the warm start off
  expect_identical(
    get_inlavaan_internal(fit_cold, "theta_star_novbc"),
    get_inlavaan_internal(fit, "theta_star_novbc")
  )
  expect_identical(iterations(fit_cold), iterations(fit))
  # Other data: no warm start, so the fit of a fresh call
  dd <- dat[dat$school == "Pasteur", ]
  expect_identical(
    get_inlavaan_internal(update(fit, data = dd), "theta_star_novbc"),
    get_inlavaan_internal(
      acfa(one_factor, dd, silent = TRUE, nsamp = 3, test = "none"),
      "theta_star_novbc"
    )
  )
  # As many parameters, under other names: the fit of a cold start
  expect_identical(
    get_inlavaan_internal(update(fit, std.lv = TRUE), "theta_star_novbc"),
    get_inlavaan_internal(fit_one(std.lv = TRUE), "theta_star_novbc")
  )
})

test_that("update() drops an argument given as NULL", {
  fit <- acfa(mod, dat, silent = TRUE, nsamp = 3, test = "none")
  cl <- update(fit, silent = NULL, evaluate = FALSE)
  expect_false("silent" %in% names(cl))
  # Before, NULL for an argument that the call does not have failed with an
  # error of base R.
  cl <- update(fit, ordered = NULL, evaluate = FALSE)
  expect_true("ordered" %in% names(cl))
  expect_null(cl$ordered)
})

test_that("update() replaces an argument given under another spelling", {
  fit <- acfa(
    "visual =~ x1 + x2 + x3",
    dat,
    std.ov = TRUE,
    silent = TRUE,
    nsamp = 3,
    test = "none",
    vb_correction = "none",
    marginal_method = "gaussian"
  )
  cl <- update(fit, std_ov = FALSE, evaluate = FALSE)
  expect_false("std.ov" %in% names(cl))
  expect_false(cl$std_ov)
  # Before, lavaan stopped on std.ov and std_ov given together
  fit_new <- update(fit, std_ov = FALSE)
  expect_true(lavaan::lavInspect(fit, "options")$std.ov)
  expect_false(lavaan::lavInspect(fit_new, "options")$std.ov)
})

test_that("update() stops with a clear error when it cannot find the data", {
  dd <- dat[dat$school == "Pasteur", ]
  fit <- acfa(
    "visual =~ x1 + x2 + x3",
    dd,
    silent = TRUE,
    nsamp = 3,
    test = "none",
    vb_correction = "none",
    marginal_method = "gaussian"
  )
  dd_given <- dd
  rm(dd)
  err <- expect_error(update(fit), class = "inlavaan_update_data_not_found")
  msg <- gsub("\\s+", " ", cli::ansi_strip(conditionMessage(err)))
  expect_match(msg, "cannot find the data `dd`", fixed = TRUE)
  expect_match(msg, "update(fit, data = dd)", fixed = TRUE)
  expect_match(msg, "inlavaan()", fixed = TRUE)
  expect_error(
    update(fit, add = "x1 ~~ x2"),
    class = "inlavaan_update_data_not_found"
  )
  # The call can still be inspected, and the data given again refit
  expect_true(is.call(update(fit, evaluate = FALSE)))
  fit_new <- update(fit, data = dd_given)
  expect_equal(lavaan::lavInspect(fit_new, "nobs"), 156L)
  expect_same_fit(fit_new, fit)
})

test_that("update() counts data named after a function as not found", {
  # In a new session, data named `df` find stats::df(), which lavaan cannot
  # read as data.
  df <- dat[dat$school == "Pasteur", ]
  fit <- acfa(
    "visual =~ x1 + x2 + x3",
    df,
    silent = TRUE,
    nsamp = 3,
    test = "none",
    marginal_method = "gaussian"
  )
  rm(df)
  expect_true(is.function(df))
  expect_error(
    update(fit),
    "cannot find the data `df`",
    class = "inlavaan_update_data_not_found"
  )
})

test_that("update() does not evaluate a data call before the refit", {
  one_factor <- "visual =~ x1 + x2 + x3"
  fit_sim <- function() {
    acfa(
      one_factor,
      data = lavaan::simulateData(one_factor, sample.nobs = 100),
      silent = TRUE,
      nsamp = 3,
      test = "none",
      vb_correction = "none",
      marginal_method = "gaussian"
    )
  }
  set.seed(1)
  fit <- fit_sim()
  # The data call runs once, so the refit gets the data of a fresh fit
  set.seed(2)
  fit_new <- update(fit)
  set.seed(2)
  fit_fresh <- fit_sim()
  # Equal to rounding: simulateData() goes through eigen(), which another
  # BLAS can round differently. Data drawn twice would differ by far more.
  expect_equal(
    lavaan::lavInspect(fit_new, "sampstat"),
    lavaan::lavInspect(fit_fresh, "sampstat"),
    tolerance = 1e-8
  )
  # Such a call can give other data, so the refit starts cold
  expect_same_fit(fit_new, fit_fresh)
  # An error inside the data call is the error of the call itself
  path <- tempfile(fileext = ".rds")
  saveRDS(dat, path)
  fit <- acfa(
    one_factor,
    data = readRDS(path),
    silent = TRUE,
    nsamp = 3,
    test = "none",
    vb_correction = "none",
    marginal_method = "gaussian"
  )
  unlink(path)
  err <- expect_error(suppressWarnings(update(fit)))
  expect_false(inherits(err, "inlavaan_update_data_not_found"))
  # Symbols of a call that are not objects, such as `school`, are not checked
  dd <- dat
  fit <- acfa(
    one_factor,
    data = subset(dd, school == "Pasteur"),
    silent = TRUE,
    nsamp = 3,
    test = "none",
    vb_correction = "none",
    marginal_method = "gaussian"
  )
  expect_equal(lavaan::lavInspect(update(fit), "nobs"), 156L)
  # The object at the root of a data call is checked
  rm(dd)
  expect_error(update(fit), class = "inlavaan_update_data_not_found")
})

test_that("update() names a model or sample statistics that are not found", {
  one_factor <- "visual =~ x1 + x2 + x3"
  args <- list(
    silent = TRUE,
    nsamp = 3,
    test = "none",
    vb_correction = "none",
    marginal_method = "gaussian"
  )
  not_found_msg <- function(expr) {
    err <- expect_error(expr, class = "inlavaan_update_data_not_found")
    gsub("\\s+", " ", cli::ansi_strip(conditionMessage(err)))
  }
  mm <- one_factor
  dd <- dat
  fit <- do.call(acfa, c(list(quote(mm), data = quote(dd)), args))
  rm(mm, dd)
  msg <- not_found_msg(update(fit))
  expect_match(
    msg,
    "cannot find the model `mm` and the data `dd`",
    fixed = TRUE
  )
  expect_match(msg, "update(fit, model = mm, data = dd)", fixed = TRUE)
  # `add` reads the recorded model, so it stops before it reads a lost model
  msg <- not_found_msg(update(fit, add = "x1 ~~ x2", evaluate = FALSE))
  expect_match(msg, "the model `mm`", fixed = TRUE)
  # Objects that update() is given are not checked
  msg <- not_found_msg(update(fit, model = one_factor))
  expect_no_match(msg, "mm", fixed = TRUE)
  fit_new <- update(fit, model = one_factor, data = dat)
  expect_s4_class(fit_new, "INLAvaan")
  # The sample statistics of a fit to summary data
  S <- lavaan::lavInspect(lavaan::cfa(one_factor, dat), "sampstat")$cov
  n <- 301L
  fit <- do.call(
    acfa,
    c(list(one_factor, sample.cov = quote(S), sample.nobs = quote(n)), args)
  )
  S_given <- S
  rm(S, n)
  msg <- not_found_msg(update(fit))
  expect_match(
    msg,
    "update(fit, sample.cov = S, sample.nobs = n)",
    fixed = TRUE
  )
  fit_new <- update(fit, sample.cov = S_given, sample.nobs = 301L)
  expect_equal(lavaan::lavInspect(fit_new, "nobs"), 301L)
})

test_that("update() with a new model gives the fit of a fresh call", {
  skip_on_cran()
  args <- list(
    data = dat,
    silent = TRUE,
    nsamp = 3,
    test = "none",
    vb_correction = "none",
    marginal_method = "gaussian"
  )
  # Other exogenous variables
  fit <- do.call(asem, c(list("x1 ~ x2 + x3"), args))
  expect_same_fit(
    update(fit, model = "x2 ~ x1 + x3"),
    do.call(asem, c(list("x2 ~ x1 + x3"), args))
  )
  # The variables in the order of the data, with conditional.x = TRUE
  extra <- list(ov.order = "data", conditional.x = TRUE)
  fit <- do.call(asem, c(list("x1 ~ x2 + x3"), args, extra))
  expect_same_fit(
    update(fit, model = "x2 ~ x1 + x3"),
    do.call(asem, c(list("x2 ~ x1 + x3"), args, extra))
  )
})

test_that("update() of a parameter table is a fresh fit", {
  skip_on_cran()
  hs_items <- dat[, c("x1", "x2", "x3")]
  pt <- lavaan::parTable(lavaan::cfa(
    "visual =~ x1 + x2 + x3",
    hs_items,
    do.fit = FALSE
  ))
  # The variances that lavaan adds have user = 0
  expect_true(all(pt$user[pt$op == "~~"] == 0L))
  fit_pt <- function(model) {
    acfa(
      model,
      hs_items,
      silent = TRUE,
      nsamp = 3,
      test = "none",
      vb_correction = "none",
      marginal_method = "gaussian"
    )
  }
  # Fitted here: a fit in fit_pt() would record its argument `model`
  fit <- acfa(
    pt,
    hs_items,
    silent = TRUE,
    nsamp = 3,
    test = "none",
    vb_correction = "none",
    marginal_method = "gaussian"
  )
  expect_same_fit(update(fit), fit_pt(pt), tolerance = 1e-4)
  expect_same_fit(update(fit, start = NULL), fit_pt(pt))
  # A changed parameter table, with the second loading fixed
  pt2 <- pt
  x2_loading <- pt2$op == "=~" & pt2$rhs == "x2"
  pt2$free[x2_loading] <- 0L
  pt2$ustart[x2_loading] <- 1
  pt2$free[pt2$free > 0] <- seq_len(sum(pt2$free > 0))
  expect_same_fit(update(fit, model = pt2), fit_pt(pt2))
  # The data are recorded by name, so update() checks that they are found
  rm(hs_items)
  expect_error(update(fit), class = "inlavaan_update_data_not_found")
})

test_that("update() under ov.order = 'data' and conditional.x is a fresh fit", {
  skip_on_cran()
  dd <- dat[, c("x3", "x2", "x1")]
  fit_cx <- function(model) {
    asem(
      model,
      dd,
      ov.order = "data",
      conditional.x = TRUE,
      silent = TRUE,
      nsamp = 3,
      test = "none",
      vb_correction = "none",
      marginal_method = "gaussian"
    )
  }
  # Fitted here: a fit in fit_cx() would record its argument `model`
  fit <- asem(
    "x1 ~ x2 + x3",
    dd,
    ov.order = "data",
    conditional.x = TRUE,
    silent = TRUE,
    nsamp = 3,
    test = "none",
    vb_correction = "none",
    marginal_method = "gaussian"
  )
  expect_same_fit(update(fit), fit_cx("x1 ~ x2 + x3"), tolerance = 1e-4)
  expect_same_fit(update(fit, start = NULL), fit_cx("x1 ~ x2 + x3"))
  expect_same_fit(
    update(fit, model = "x2 ~ x1 + x3"),
    fit_cx("x2 ~ x1 + x3")
  )
})

test_that("update() stops on an abbreviated argument name", {
  fit <- acfa(
    "visual =~ x1 + x2 + x3",
    dat,
    silent = TRUE,
    marginal_method = "gaussian",
    vb_correction = "none",
    test = "none",
    nsamp = 3
  )
  expect_error(
    update(fit, dat = dat[1:150, ]),
    class = "inlavaan_update_abbreviated"
  )
  err <- tryCatch(update(fit, marg = "skewnorm"), error = identity)
  msg <- cli::ansi_strip(conditionMessage(err))
  expect_match(msg, "marginal_method")
  expect_match(msg, "marginal_scan")
  # A deprecated argument is never suggested
  expect_no_match(msg, "marginal_correction")
  # Full names under either spelling pass, before any refit
  expect_true(is.call(
    update(fit, data = dat[1:150, ], std_lv = TRUE, evaluate = FALSE)
  ))
})

test_that("add needs a model given as lavaan syntax", {
  # Fitted in the test body: update() re-reads the recorded call
  pt <- lavaan::lavaanify(hs40_mod, auto = TRUE)
  fit_pt <- acfa(
    pt,
    hs40,
    silent = TRUE,
    nsamp = 3,
    test = "none",
    marginal_method = "gaussian",
    vb_correction = "none"
  )
  expect_error(update(fit_pt, add = "x1 ~~ x2"), "lavaan syntax")
})

test_that("data read with :: and [ keep the warm start of update()", {
  fit_ns <- acfa(
    hs40_mod,
    lavaan::HolzingerSwineford1939[1:60, ],
    silent = TRUE,
    nsamp = 3,
    test = "none",
    marginal_method = "gaussian",
    vb_correction = "none"
  )
  expect_s4_class(update(fit_ns, nsamp = 3), "INLAvaan")
})
