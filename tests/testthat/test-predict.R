dat <- lavaan::HolzingerSwineford1939
sem_dat <- lavaan::PoliticalDemocracy
NSAMP <- 3

mod <- "
  visual  =~ x1 + x2 + x3
  textual =~ x4 + x5 + x6
"
sem_mod <- "
  ind60 =~ x1 + x2 + x3
  dem60 =~ y1 + y2 + y3 + y4
  dem60 ~ ind60
"

# Fit once; reused across all tests below (fast defaults)
fit_cfa <- acfa(
  mod,
  dat,
  silent = TRUE,
  nsamp = NSAMP,
  vb_correction = FALSE,
  test = "none",
  marginal_method = "gaussian"
)
fit_mg <- acfa(
  mod,
  dat,
  silent = TRUE,
  nsamp = NSAMP,
  group = "school",
  vb_correction = FALSE,
  test = "none",
  marginal_method = "gaussian"
)
fit_sem <- asem(
  sem_mod,
  sem_dat,
  silent = TRUE,
  nsamp = NSAMP,
  vb_correction = FALSE,
  test = "none",
  marginal_method = "gaussian"
)

# ---- CFA: type = "lv" (default) -----------------------------------------

test_that("type = 'lv' returns correctly-shaped latent predictions", {
  prd <- suppressMessages(predict(fit_cfa, nsamp = NSAMP))
  summ <- summary(prd)
  expect_no_error(capture.output(print(prd)))
  expect_no_error(capture.output(print(summ)))
  expect_equal(length(prd), NSAMP)
  expect_equal(nrow(summ$Mean), nrow(dat))
})

# ---- CFA: type = "yhat" / "ov" and "ypred" / "ydist" -------------------

test_that("type = 'yhat' and alias 'ov' return n x p fitted-mean matrices", {
  prd_yhat <- suppressMessages(predict(fit_cfa, type = "yhat", nsamp = NSAMP))
  prd_ov <- suppressMessages(predict(fit_cfa, type = "ov", nsamp = NSAMP))
  expect_equal(length(prd_yhat), NSAMP)
  expect_equal(nrow(prd_yhat[[1]]), nrow(dat))
  expect_equal(ncol(prd_yhat[[1]]), 6L)
  expect_equal(dim(prd_ov[[1]]), dim(prd_yhat[[1]]))
})

test_that("type = 'ypred' and alias 'ydist' return n x p predicted matrices", {
  prd_ypred <- suppressMessages(predict(fit_cfa, type = "ypred", nsamp = NSAMP))
  prd_ydist <- suppressMessages(predict(fit_cfa, type = "ydist", nsamp = NSAMP))
  expect_equal(length(prd_ypred), NSAMP)
  expect_equal(nrow(prd_ypred[[1]]), nrow(dat))
  expect_equal(ncol(prd_ypred[[1]]), 6L)
  expect_equal(dim(prd_ydist[[1]]), dim(prd_ypred[[1]]))
})

# ---- SEM (B-matrix path): lv, yhat, ypred --------------------------------

test_that("SEM predict covers lv, yhat, and ypred types", {
  prd_lv <- suppressMessages(predict(fit_sem, nsamp = NSAMP))
  prd_yhat <- suppressMessages(predict(fit_sem, type = "yhat", nsamp = NSAMP))
  prd_ypred <- suppressMessages(predict(fit_sem, type = "ypred", nsamp = NSAMP))
  n <- nrow(sem_dat)
  expect_equal(nrow(summary(prd_lv)$Mean), n)
  expect_equal(nrow(prd_yhat[[1]]), n)
  expect_equal(ncol(prd_yhat[[1]]), 7L)
  expect_equal(nrow(prd_ypred[[1]]), n)
})

# ---- newdata -------------------------------------------------------------

test_that("newdata works for lv, yhat, and ypred types", {
  newdat <- dat[1:5, ]
  expect_equal(
    nrow(suppressMessages(predict(
      fit_cfa,
      type = "lv",
      newdata = newdat,
      nsamp = NSAMP
    ))[[1]]),
    5L
  )
  expect_equal(
    nrow(suppressMessages(predict(
      fit_cfa,
      type = "yhat",
      newdata = newdat,
      nsamp = NSAMP
    ))[[1]]),
    5L
  )
  expect_equal(
    nrow(suppressMessages(predict(
      fit_cfa,
      type = "ypred",
      newdata = newdat,
      nsamp = NSAMP
    ))[[
      1
    ]]),
    5L
  )
})

test_that("type = 'ymis' and 'ovmis' accept newdata with new patterns", {
  dat_mis <- dat
  set.seed(42)
  dat_mis$x1[sample(nrow(dat_mis), 12)] <- NA
  fit_mis <- acfa(
    mod,
    dat_mis,
    missing = "ML",
    silent = TRUE,
    nsamp = NSAMP,
    vb_correction = FALSE,
    test = "none",
    marginal_method = "gaussian"
  )

  # Holes absent from the fitted data: multi-variable and all-missing rows
  newdat <- dat_mis[1:6, ]
  newdat[2, c("x2", "x4")] <- NA
  newdat[4, paste0("x", 1:6)] <- NA
  ov <- paste0("x", 1:6)
  obs_mask <- !is.na(as.matrix(newdat[, ov]))
  n_na <- sum(!obs_mask)

  pred <- suppressMessages(predict(
    fit_mis,
    type = "ymis",
    newdata = newdat,
    nsamp = NSAMP
  ))
  expect_length(pred, NSAMP)
  expect_equal(dim(pred[[1L]]), c(6L, 6L))
  expect_equal(colnames(pred[[1L]]), ov)
  expect_false(anyNA(pred[[1L]]))
  expect_true(all(is.finite(pred[[1L]])))
  expect_equal(
    pred[[1L]][obs_mask],
    as.matrix(newdat[, ov])[obs_mask],
    tolerance = 1e-8
  )

  pred_ov <- suppressMessages(predict(
    fit_mis,
    type = "ovmis",
    newdata = newdat,
    nsamp = 1L
  ))
  expect_false(anyNA(pred_ov[[1L]]))

  pred_only <- suppressMessages(predict(
    fit_mis,
    type = "ymis",
    newdata = newdat,
    nsamp = NSAMP,
    ymis_only = TRUE
  ))
  expect_true(is.numeric(pred_only[[1L]]))
  expect_length(pred_only[[1L]], n_na)
  expect_true(all(is.finite(pred_only[[1L]])))

  # All-NA newdata frame (logical storage mode before imputation)
  all_na <- newdat[1:2, ]
  all_na[, ov] <- NA
  pred_all_na <- suppressMessages(predict(
    fit_mis,
    type = "ymis",
    newdata = all_na,
    nsamp = 1L
  ))
  expect_equal(dim(pred_all_na[[1L]]), c(2L, 6L))
  expect_false(anyNA(pred_all_na[[1L]]))
  expect_true(all(is.finite(pred_all_na[[1L]])))
})

test_that("type = 'ymis' with newdata matches the fitted-data path", {
  skip_on_cran()
  dat_mis <- dat
  set.seed(42)
  dat_mis$x1[sample(nrow(dat_mis), 12)] <- NA
  dat_mis$x4[c(1, 5)] <- NA
  fit_mis <- acfa(
    mod,
    dat_mis,
    missing = "ML",
    silent = TRUE,
    nsamp = NSAMP,
    vb_correction = FALSE,
    test = "none",
    marginal_method = "gaussian"
  )

  for (ymis_only in c(FALSE, TRUE)) {
    set.seed(99)
    from_fit <- suppressMessages(predict(
      fit_mis,
      type = "ymis",
      nsamp = NSAMP,
      ymis_only = ymis_only
    ))
    set.seed(99)
    from_new <- suppressMessages(predict(
      fit_mis,
      type = "ymis",
      newdata = dat_mis,
      nsamp = NSAMP,
      ymis_only = ymis_only
    ))
    set.seed(99)
    from_ov <- suppressMessages(predict(
      fit_mis,
      type = "ovmis",
      newdata = dat_mis,
      nsamp = NSAMP,
      ymis_only = ymis_only
    ))
    expect_equal(from_new, from_fit, tolerance = 1e-10)
    expect_equal(from_ov, from_fit, tolerance = 1e-10)
  }
})

test_that("type = 'ymis' newdata draws saturated means if unmodelled", {
  newdat <- dat[1:5, ]
  newdat[1, c("x1", "x5")] <- NA
  newdat[3, paste0("x", 1:6)] <- NA
  ov <- paste0("x", 1:6)
  obs_mask <- !is.na(as.matrix(newdat[, ov]))

  pred <- suppressMessages(predict(
    fit_cfa,
    type = "ymis",
    newdata = newdat,
    nsamp = NSAMP
  ))
  expect_equal(dim(pred[[1L]]), c(5L, 6L))
  expect_false(anyNA(pred[[1L]]))
  expect_true(all(is.finite(pred[[1L]])))
  expect_equal(
    pred[[1L]][obs_mask],
    as.matrix(newdat[, ov])[obs_mask],
    tolerance = 1e-8
  )

  # Multigroup fit, omitting one group
  one <- dat[dat$school == "Grant-White", ][1:4, ]
  one$x2[c(1, 3)] <- NA
  pred_mg <- suppressMessages(predict(
    fit_mg,
    type = "ymis",
    newdata = one,
    nsamp = 2L
  ))
  expect_equal(pred_mg[[1L]]$group, rep("Grant-White", 4L))
  expect_false(anyNA(pred_mg[[1L]]))

  skip_on_cran()
  # Small fit so Sigma / n clearly inflates the variance of the row mean
  # across all-missing rows relative to a fixed plug-in sample mean.
  sub_dat <- dat[1:15, ]
  fit_small <- acfa(
    mod,
    sub_dat,
    silent = TRUE,
    nsamp = NSAMP,
    vb_correction = FALSE,
    test = "none",
    marginal_method = "gaussian"
  )
  int <- get_inlavaan_internal(fit_small)
  x_fix <- coef(fit_small)
  all_na <- sub_dat[rep(1L, 40L), ]
  all_na[, ov] <- NA
  ns <- 120L
  local_mocked_bindings(
    sample_params_posterior = function(int, nsamp, ...) {
      list(x_samp = matrix(x_fix, nsamp, length(x_fix), byrow = TRUE))
    }
  )
  set.seed(123)
  draws <- suppressMessages(predict(
    fit_small,
    type = "ymis",
    newdata = all_na,
    nsamp = ns
  ))
  lavmodel_x <- lavaan::lav_model_set_parameters(int$lavmodel, x_fix)
  Sigma <- lavaan::lav_model_implied(lavmodel_x)$cov[[1L]]
  # Variance of the mean of 40 draws sharing mu ~ N(ybar, Sigma / 15)
  # is diag(Sigma) * (1/15 + 1/40), versus diag(Sigma) / 40 for plug-in ybar.
  row_means <- t(vapply(draws, colMeans, numeric(length(ov))))
  emp_var <- apply(row_means, 2L, var)
  plugin_var <- diag(Sigma) / nrow(all_na)
  expect_true(all(emp_var > 2 * plugin_var))
})

test_that("type = 'ymis' uses the covariates under conditional.x", {
  skip_on_cran()
  fit_x <- asem(
    "visual =~ x1 + x2 + x3\n visual ~ ageyr",
    dat,
    group = "school",
    conditional.x = TRUE,
    silent = TRUE,
    nsamp = NSAMP,
    vb_correction = FALSE,
    test = "none",
    marginal_method = "gaussian"
  )
  # One row of each group, without outcomes
  newdat <- dat[c(1, 200), c("x1", "x2", "x3", "ageyr", "school")]
  newdat[, 1:3] <- NA
  newdat$ageyr <- c(11, 16)

  # At one value of the parameters and with every random number equal to 1, a
  # row gets the mean of the outcomes given its own covariate, plus the row sums
  # of the Cholesky factor of their covariance.
  x_fix <- coef(fit_x)
  local_mocked_bindings(
    sample_params_posterior = function(int, nsamp, ...) {
      list(x_samp = matrix(x_fix, nsamp, length(x_fix), byrow = TRUE))
    },
    rnorm = function(n, ...) rep(1, n)
  )
  pred <- suppressMessages(predict(
    fit_x,
    type = "ymis",
    newdata = newdat,
    nsamp = 1L
  ))
  lavmodel <- get_inlavaan_internal(fit_x)$lavmodel
  imp <- lavaan::lav_model_implied(
    lavaan::lav_model_set_parameters(lavmodel, x_fix)
  )
  for (g in 1:2) {
    mean_g <- imp$res.int[[g]] + imp$res.slopes[[g]] * newdat$ageyr[g]
    noise_g <- colSums(chol(imp$res.cov[[g]]))
    expect_equal(
      as.numeric(pred[[1L]][g, -1]),
      as.numeric(mean_g) + as.numeric(noise_g),
      tolerance = 1e-8
    )
  }
  expect_error(predict(fit_x, newdata = newdat[-4]), "the variable ageyr")
})

# ---- Multigroup: lv, yhat, newdata ---------------------------------------
test_that("newdata may lack some groups of a multigroup fit", {
  one <- dat[dat$school == "Grant-White", ][1:3, ]
  for (type in c("lv", "yhat", "ypred")) {
    p <- suppressMessages(
      predict(fit_mg, type = type, newdata = one, nsamp = NSAMP)
    )
    expect_equal(p[[1]]$group, rep("Grant-White", 3))
  }
  expect_error(
    suppressMessages(
      predict(fit_mg, newdata = one[names(one) != "school"], nsamp = NSAMP)
    ),
    "school"
  )
})

test_that("newdata with a group that is not in the fit stops", {
  # The rows of the unknown group were dropped with no message
  new <- dat[c(1:2, 200:201), ]
  new$school <- as.character(new$school)
  for (school in c("Elsewhere", NA)) {
    new$school[2] <- school
    expect_error(
      suppressMessages(predict(fit_mg, newdata = new, nsamp = NSAMP)),
      "groups that the fit does not know"
    )
  }
})

test_that("newdata without a variable, or with text, stops with its name", {
  absent <- dat[1:3, names(dat) != "x3"]
  text <- transform(dat[1:3, ], x3 = c("1.5", ".", "2"))
  for (type in c("lv", "ymis")) {
    predict_new <- function(newdata) {
      suppressMessages(
        predict(fit_cfa, type = type, newdata = newdata, nsamp = 1)
      )
    }
    expect_error(predict_new(absent), "must have the variable x3")
    expect_error(predict_new(text), "x3 is text")
    # As read.csv(stringsAsFactors = TRUE) gives it
    text_factor <- transform(text, x3 = factor(x3))
    expect_error(predict_new(text_factor), "x3 is a factor")
  }
  # Text that is missing everywhere is no text
  expect_no_error(numeric_newdata(
    transform(dat[1:3, ], x3 = NA_character_),
    get_inlavaan_internal(fit_cfa)$lavdata
  ))
})

test_that("newdata takes a factor of the fit by its labels", {
  skip_on_cran()
  dat_f <- transform(
    dat,
    gender = factor(sex, labels = c("boy", "girl")),
    age = as.difftime(ageyr, units = "days")
  )
  fit_f <- acfa(
    "visual =~ x1 + x2 + x3\n visual ~ gender + age",
    dat_f,
    silent = TRUE,
    nsamp = NSAMP,
    vb_correction = FALSE,
    test = "none",
    marginal_method = "gaussian"
  )
  girls <- dat_f[dat_f$gender == "girl", ][1:3, ]
  girls$x1[1] <- NA
  for (type in c("lv", "yhat", "ypred", "ymis")) {
    predict_new <- function(newdata) {
      set.seed(1)
      suppressMessages(
        predict(fit_f, type = type, newdata = newdata, nsamp = 1)
      )
    }
    codes <- predict_new(transform(girls, gender = 2, age = ageyr))
    expect_equal(predict_new(girls), codes, tolerance = 1e-10)
    # With one level left, the factor's own code is 1
    expect_equal(predict_new(droplevels(girls)), codes, tolerance = 1e-10)
    girls_text <- transform(girls, gender = as.character(gender))
    expect_equal(predict_new(girls_text), codes, tolerance = 1e-10)
  }
  expect_error(
    predict(fit_f, newdata = transform(girls, gender = "Girl")),
    "gender.*must be"
  )
  # A logical column for a factor with the levels FALSE and TRUE
  lavdata <- get_inlavaan_internal(fit_f)$lavdata
  lavdata@ov$lnam <- sub(
    "boy|girl",
    "FALSE|TRUE",
    lavdata@ov$lnam,
    fixed = TRUE
  )
  logical_new <- numeric_newdata(transform(girls, gender = TRUE), lavdata)
  expect_equal(logical_new$gender, rep(2, 3))
})

test_that("type = 'ymis' imputes every missing value of a single-level fit", {
  dat_mis <- dat
  set.seed(42)
  dat_mis$x1[sample(nrow(dat_mis), 12)] <- NA
  fit_mis <- acfa(
    mod,
    dat_mis,
    missing = "ML",
    silent = TRUE,
    nsamp = NSAMP,
    vb_correction = FALSE,
    test = "none",
    marginal_method = "gaussian"
  )
  pred <- suppressMessages(predict(fit_mis, type = "ymis", nsamp = 1))
  expect_equal(nrow(pred[[1]]), nrow(dat_mis))
  expect_false(anyNA(pred[[1]]))
  pred_only <- suppressMessages(predict(
    fit_mis,
    type = "ymis",
    nsamp = 1,
    ymis_only = TRUE
  ))
  expect_true(is.numeric(pred_only[[1]]))
  expect_length(pred_only[[1]], 12L)
  # summary() stopped on the named vectors of ymis_only
  imp <- suppressMessages(predict(
    fit_mis,
    type = "ymis",
    nsamp = 3,
    ymis_only = TRUE
  ))
  expect_equal(summary(imp)$Mean[, 1], rowMeans(simplify2array(imp)))
})

test_that("multigroup predict works for lv, yhat, and newdata", {
  skip_on_cran()
  prd <- suppressMessages(predict(fit_mg, nsamp = NSAMP))
  prd_yhat <- suppressMessages(predict(fit_mg, type = "yhat", nsamp = NSAMP))
  newdat <- rbind(
    dat[dat$school == "Pasteur", ][1:3, ],
    dat[dat$school == "Grant-White", ][1:2, ]
  )
  prd_new <- suppressMessages(predict(
    fit_mg,
    type = "lv",
    newdata = newdat,
    nsamp = NSAMP
  ))
  expect_equal(nrow(summary(prd)$Mean), nrow(dat))
  expect_equal(nrow(summary(prd_yhat)$Mean), nrow(dat))
  expect_equal(nrow(summary(prd_new)$Mean), 5L)
})

test_that("ymis_only counts the rows sorted by group", {
  newdat <- dat[c(200, 1, 201, 2), ]
  newdat$x1[1] <- NA
  # Rows 1 and 3 are of Grant-White. Pasteur is the first group of the fit.
  expect_equal(as.character(newdat$school[c(1, 3)]), rep("Grant-White", 2))
  imp <- suppressMessages(predict(
    fit_mg,
    type = "ymis",
    newdata = newdat,
    nsamp = 1,
    ymis_only = TRUE
  ))
  expect_named(imp[[1]], "x1[3]")
})

test_that("type = 'ymis' names the variables of every group", {
  imp <- suppressMessages(predict(fit_mg, type = "ymis", nsamp = 1))[[1]]
  expect_named(imp, c("group", paste0("x", 1:6)))

  skip_on_cran()
  # The values were placed by position when the groups list the variables in
  # another order or have others
  mods <- c(order = "x3 + x2 + x1", other = "x4 + x5 + x6")
  for (m in names(mods)) {
    fit_m <- acfa(
      paste0(
        "group: Pasteur\n visual =~ x1 + x2 + x3\n",
        "group: Grant-White\n visual =~ ",
        mods[[m]]
      ),
      dat,
      group = "school",
      silent = TRUE,
      nsamp = NSAMP,
      vb_correction = FALSE,
      test = "none",
      marginal_method = "gaussian"
    )
    imp <- suppressMessages(predict(fit_m, type = "ymis", nsamp = 1))[[1]]
    second <- imp$group == "Grant-White"
    expect_equal(imp$x1[!second], dat$x1[dat$school == "Pasteur"])
    if (m == "order") {
      expect_equal(imp$x1[second], dat$x1[dat$school == "Grant-White"])
    } else {
      expect_equal(imp$x4[second], dat$x4[dat$school == "Grant-White"])
      expect_true(all(is.na(imp$x1[second])))
    }
  }
})

test_that("the groups are stacked by the names of their columns", {
  out <- bind_groups(list(cbind("x:w" = 1, y = 2), cbind(y = 3)), c("a", "b"))
  expect_named(out, c("group", "x:w", "y"))
  expect_equal(out[["x:w"]], c(1, NA))
  expect_equal(out$y, 2:3)
})

test_that("factor scores keep their names when groups order the factors", {
  skip_on_cran()
  visual <- "visual =~ x1 + x2 + x3\n"
  textual <- "textual =~ x4 + x5 + x6\n"
  fit_o <- acfa(
    paste0(
      "group: Pasteur\n",
      visual,
      textual,
      "group: Grant-White\n",
      textual,
      visual
    ),
    dat,
    group = "school",
    silent = TRUE,
    nsamp = NSAMP,
    vb_correction = FALSE,
    test = "none",
    marginal_method = "gaussian"
  )
  set.seed(1)
  scores <- suppressMessages(predict(fit_o, type = "lv", nsamp = 1))[[1]]
  for (school in unique(dat$school)) {
    rows <- scores$group == school
    items <- dat[dat$school == school, ]
    with_visual <- cor(items$x1 + items$x2 + items$x3, scores[rows, -1])
    with_textual <- cor(items$x4 + items$x5 + items$x6, scores[rows, -1])
    expect_gt(with_visual[, "visual"], with_visual[, "textual"])
    expect_gt(with_textual[, "textual"], with_textual[, "visual"])
  }
})

# ---- summary = TRUE shortcut ---------------------------------------------

test_that("predict(summary = TRUE) matches summary(predict(...))", {
  skip_on_cran()
  set.seed(1)
  a <- suppressMessages(predict(
    fit_cfa,
    type = "yhat",
    nsamp = NSAMP,
    summary = TRUE
  ))
  set.seed(1)
  b <- summary(suppressMessages(predict(fit_cfa, type = "yhat", nsamp = NSAMP)))
  expect_s3_class(a, "summary.predict.inlavaan_internal")
  expect_equal(a, b)
})

test_that("predict() default (summary = FALSE) still returns raw draws", {
  prd <- suppressMessages(predict(fit_cfa, type = "yhat", nsamp = NSAMP))
  expect_s3_class(prd, "predict.inlavaan_internal")
  expect_equal(length(prd), NSAMP)
})

# ---- Regression: predict() draws exactly as the fit does -----------------

test_that("predict() draws with the marginals of the fit", {
  skip_on_cran()
  local_deprecation_warnings()
  orig <- sample_params
  args <- NULL
  local_mocked_bindings(
    sample_params = function(...) {
      args <<- list(...)
      orig(...)
    }
  )
  for (method in c("skewnorm", "gaussian")) {
    fit_m <- acfa(
      mod,
      dat,
      silent = TRUE,
      nsamp = NSAMP,
      vb_correction = "none",
      test = "none",
      marginal_method = method
    )
    args <- NULL
    suppressMessages(predict(fit_m, nsamp = NSAMP))
    expect_identical(args$method, method)
  }
  # The deprecated samp_copula and samp_norta of the fit change nothing
  fit_nc <- acfa(
    mod,
    dat,
    silent = TRUE,
    nsamp = NSAMP,
    vb_correction = "none",
    test = "none",
    samp_copula = FALSE,
    samp_norta = TRUE
  )
  int_nc <- get_inlavaan_internal(fit_nc)
  expect_null(int_nc$R_star)
  expect_true(int_nc$samp_copula)
  expect_false(int_nc$samp_norta)
  args <- NULL
  suppressMessages(predict(fit_nc, nsamp = NSAMP))
  expect_identical(args$method, "skewnorm")
})

# ---- Observed covariates and observed endogenous variables ----------------

# lavaan carries these as dummy latent variables, which are known given the
# data and so have zero conditional variance.
cov_mod <- "
  visual =~ x1 + x2 + x3
  visual ~ x4 + sex
"
xs <- c("x4", "sex")
fit_quick <- function(model, data = dat, ...) {
  asem(
    model,
    data,
    ...,
    silent = TRUE,
    nsamp = NSAMP,
    vb_correction = FALSE,
    test = "none",
    marginal_method = "gaussian"
  )
}

# Average of the predict() draws with every posterior draw pinned at x
predict_at <- function(fit, x, type = "lv", nsamp = 200, ...) {
  local_mocked_bindings(
    sample_params_posterior = function(int, nsamp, ...) {
      list(x_samp = matrix(x, nsamp, length(x), byrow = TRUE))
    }
  )
  set.seed(1)
  Reduce(
    `+`,
    unclass(suppressMessages(predict(fit, type = type, nsamp = nsamp, ...)))
  ) /
    nsamp
}
rel_err <- function(a, b) max(abs(a - b)) / sd(b)

test_that("predict() works for every type with observed covariates", {
  newdat <- dat[1:5, ]
  for (fx in c(TRUE, FALSE)) {
    fit <- fit_quick(cov_mod, fixed.x = fx)
    for (nd in list(NULL, newdat)) {
      x_data <- unname(as.matrix(if (is.null(nd)) dat[, xs] else nd[, xs]))
      lv <- suppressMessages(predict(
        fit,
        type = "lv",
        newdata = nd,
        nsamp = NSAMP
      ))
      set.seed(1)
      yhat <- suppressMessages(predict(
        fit,
        type = "yhat",
        newdata = nd,
        nsamp = NSAMP
      ))
      set.seed(1)
      ypred <- suppressMessages(predict(
        fit,
        type = "ypred",
        newdata = nd,
        nsamp = NSAMP
      ))
      expect_equal(colnames(lv[[1]]), c("visual", xs))
      expect_equal(colnames(yhat[[1]]), c("x1", "x2", "x3", xs))
      expect_equal(colnames(ypred[[1]]), c("x1", "x2", "x3", xs))
      for (prd in list(lv, yhat, ypred)) {
        expect_equal(unname(prd[[2]][, xs]), x_data)
      }
      expect_false(isTRUE(all.equal(lv[[1]][, 1], lv[[2]][, 1])))
      # Same seed, same factor scores: ypred adds noise to the indicators only
      noise <- ypred[[1]][, 1:3] - yhat[[1]][, 1:3]
      expect_true(all(abs(noise) > 0))
    }
  }
})

test_that("predict() works with observed covariates in several groups", {
  skip_lavaan_internals()
  fit <- fit_quick(cov_mod, group = "school")
  newdat <- rbind(
    dat[dat$school == "Pasteur", ][1:3, ],
    dat[dat$school == "Grant-White", ][1:2, ]
  )
  # Rows come group by group
  by_group <- dat[
    order(match(dat$school, lavaan::lavInspect(fit, "group.label"))),
    xs
  ]
  for (tp in c("lv", "yhat", "ypred")) {
    prd <- suppressMessages(predict(fit, type = tp, nsamp = NSAMP))
    expect_equal(nrow(prd[[1]]), nrow(dat))
    expect_equal(unname(as.matrix(prd[[1]][, xs])), unname(as.matrix(by_group)))
    prd_new <- suppressMessages(predict(
      fit,
      type = tp,
      newdata = newdat,
      nsamp = NSAMP
    ))
    expect_equal(nrow(prd_new[[1]]), 5L)
  }
})

test_that("Predictions with observed covariates match lavaan", {
  skip_lavaan_internals()
  for (ms in c(FALSE, TRUE)) {
    fit <- fit_quick(cov_mod, meanstructure = ms)
    fit_lav <- lavaan::sem(cov_mod, dat, meanstructure = ms)
    expect_equal(names(coef(fit)), names(coef(fit_lav)))
    x_lav <- lavaan::lav_model_get_parameters(fit_lav@Model)
    fs <- predict_at(fit, x_lav)
    yhat <- predict_at(fit, x_lav, "yhat")
    fs_lav <- lavaan::lavPredict(fit_lav)
    yhat_lav <- lavaan::lavPredict(fit_lav, type = "ov")
    expect_lt(rel_err(fs[, "visual"], fs_lav[, "visual"]), 0.25)
    for (v in c("x1", "x2", "x3")) {
      expect_lt(rel_err(yhat[, v], yhat_lav[, v]), 0.25)
    }
  }
})

test_that("predict() uses the covariates with conditional.x = TRUE", {
  skip_lavaan_internals()
  # lavaan keeps their effects in Gamma rather than in dummy latent variables
  fit <- fit_quick(cov_mod, conditional.x = TRUE)
  fit_lav <- lavaan::sem(cov_mod, dat, conditional.x = TRUE)
  x_lav <- lavaan::lav_model_get_parameters(fit_lav@Model)
  newdat <- dat[1:20, ]
  for (nd in list(NULL, newdat)) {
    fs <- predict_at(fit, x_lav, newdata = nd)
    yhat <- predict_at(fit, x_lav, "yhat", newdata = nd)
    nd_lav <- if (is.null(nd)) dat else nd
    fs_lav <- lavaan::lavPredict(fit_lav, newdata = nd_lav)
    yhat_lav <- lavaan::lavPredict(fit_lav, type = "ov", newdata = nd_lav)
    expect_equal(colnames(fs), "visual")
    expect_lt(rel_err(fs[, "visual"], fs_lav[, "visual"]), 0.25)
    for (v in c("x1", "x2", "x3")) {
      expect_lt(rel_err(yhat[, v], yhat_lav[, v]), 0.25)
    }
  }
})

test_that("Observed endogenous variables are predicted from their regressors", {
  skip_lavaan_internals()
  mods <- list(
    x4 = "visual =~ x1 + x2 + x3\n x4 ~ visual + ageyr",
    x1 = "visual =~ x1 + x2 + x3\n x1 ~ ageyr"
  )
  for (v in names(mods)) {
    fit <- fit_quick(mods[[v]], meanstructure = TRUE)
    fit_lav <- lavaan::sem(mods[[v]], dat, meanstructure = TRUE)
    x_lav <- lavaan::lav_model_get_parameters(fit_lav@Model)
    yhat <- predict_at(fit, x_lav, "yhat")
    est <- coef(fit_lav)
    fs_lav <- lavaan::lavPredict(fit_lav)[, "visual"]
    slope <- if (v == "x1") 1 else est[["x4~visual"]]
    y_hat <- est[[paste0(v, "~1")]] +
      slope * fs_lav +
      est[[paste0(v, "~ageyr")]] * dat$ageyr
    expect_lt(rel_err(yhat[, v], y_hat), 0.25)
    # Their residual variance is drawn in ypred
    noise <- predict_at(fit, x_lav, "ypred", nsamp = 1) -
      predict_at(fit, x_lav, "yhat", nsamp = 1)
    expect_equal(
      sd(noise[, v]),
      sqrt(est[[paste0(v, "~~", v)]]),
      tolerance = 0.25
    )
  }
  # No latent variables at all
  fit <- fit_quick("x4 ~ x1 + ageyr")
  for (tp in c("lv", "yhat", "ypred")) {
    expect_equal(
      nrow(suppressMessages(predict(fit, type = tp, nsamp = NSAMP))[[1]]),
      nrow(dat)
    )
  }
})

test_that("Fitted values of a latent regression match lavaan", {
  skip_lavaan_internals()
  # Regression test: yhat applied (I - B)^{-1} to factor scores that already
  # carry the structural effects.
  fit_lav <- lavaan::sem(sem_mod, sem_dat)
  x_lav <- lavaan::lav_model_get_parameters(fit_lav@Model)
  yhat <- predict_at(fit_sem, x_lav, "yhat")
  yhat_lav <- lavaan::lavPredict(fit_lav, type = "ov")
  for (v in colnames(yhat_lav)) {
    expect_lt(rel_err(yhat[, v], yhat_lav[, v]), 0.25)
  }
})

# ---- Zero variances ------------------------------------------------------

test_that("psd_root() is the Cholesky factor, or a root of a singular matrix", {
  S <- crossprod(matrix(c(2, 1, 0, 1, 3, 1, 0, 1, 2), 3))
  expect_identical(psd_root(S), t(chol(S)))
  S0 <- matrix(c(0.4, 0, 0.2, 0, 0, 0, 0.2, 0, 1.3), 3)
  expect_error(chol(S0))
  expect_equal(tcrossprod(psd_root(S0)), S0)
  expect_equal(psd_root(matrix(0)), matrix(0))
})

test_that("predict() works when a residual variance is fixed to zero", {
  # x4 has no residual, so f is known given the data: f - E(f) = x4 - E(x4)
  fit <- fit_quick("visual =~ x1 + x2 + x3\n f =~ x4\n x4 ~~ 0*x4\n visual ~ f")
  for (nd in list(NULL, dat[1:5, ])) {
    x4 <- if (is.null(nd)) dat$x4 else nd$x4
    lv <- suppressMessages(predict(
      fit,
      type = "lv",
      newdata = nd,
      nsamp = NSAMP
    ))
    yhat <- suppressMessages(predict(
      fit,
      type = "yhat",
      newdata = nd,
      nsamp = NSAMP
    ))
    ypred <- suppressMessages(predict(
      fit,
      type = "ypred",
      newdata = nd,
      nsamp = NSAMP
    ))
    for (i in seq_len(NSAMP)) {
      expect_equal(lv[[i]][, "f"], x4 - mean(dat$x4), tolerance = 1e-6)
      expect_equal(unname(yhat[[i]][, "x4"]), x4, tolerance = 1e-6)
      expect_equal(unname(ypred[[i]][, "x4"]), x4, tolerance = 1e-6)
    }
    expect_false(isTRUE(all.equal(lv[[1]][, "visual"], lv[[2]][, "visual"])))
  }
})

test_that("predict() works when an observed outcome has no residual", {
  # x4 = b visual exactly, so visual is known given x4
  fit <- fit_quick(
    "visual =~ x1 + x2 + x3\n x4 ~ start(0.5)*visual\n x4 ~~ 0*x4"
  )
  lv <- suppressMessages(predict(fit, type = "lv", nsamp = NSAMP))
  yhat <- suppressMessages(predict(fit, type = "yhat", nsamp = NSAMP))
  ypred <- suppressMessages(predict(fit, type = "ypred", nsamp = NSAMP))
  for (i in seq_len(NSAMP)) {
    expect_equal(cor(lv[[i]][, "visual"], dat$x4), 1)
    expect_equal(unname(yhat[[i]][, "x4"]), dat$x4, tolerance = 1e-6)
    expect_equal(unname(ypred[[i]][, "x4"]), dat$x4, tolerance = 1e-6)
  }
})

test_that("predict(type = 'ymis') imputes conditional.x fits", {
  skip_on_cran()
  dat_mis <- dat
  set.seed(1)
  dat_mis$x2[sample(nrow(dat_mis), 30)] <- NA
  fit <- suppressWarnings(asem(
    "visual =~ x1 + x2 + x3; visual ~ ageyr + grade",
    dat_mis,
    conditional.x = TRUE,
    missing = "ml",
    silent = TRUE,
    nsamp = NSAMP,
    test = "none"
  ))
  set.seed(1)
  imp <- suppressMessages(predict(
    fit,
    type = "ymis",
    nsamp = 5,
    ymis_only = TRUE
  ))
  v <- unlist(imp)
  expect_true(all(grepl("^x2\\[", names(v))))
  # Imputations sit on the scale of x2, not that of the covariates
  expect_lt(abs(mean(v) - mean(dat_mis$x2, na.rm = TRUE)), 1)
})

# ---- Composites ----------------------------------------------------------

# predict() with the posterior draws pinned at the rows of x_draws
predict_with <- function(fit, x_draws, type = "lv") {
  local_mocked_bindings(
    sample_params_posterior = function(int, nsamp, ...) {
      list(x_samp = x_draws[seq_len(nsamp), , drop = FALSE])
    }
  )
  suppressMessages(predict(fit, type = type, nsamp = nrow(x_draws)))
}

test_that("Composite scores are the weighted sums of their indicators", {
  skip_on_cran()
  # Regression test: predict() ignored the composite weights, so it predicted
  # a composite from its outcomes, with noise. Each draw of C must be w'x for
  # the weights w of that draw (centred without a mean structure), and the
  # fitted and predicted indicators must keep w'x.
  comp_mod <- "C <~ x1 + x2 + x3\n x4 ~ C\n x5 ~ C\n x4 ~~ x5"
  X <- as.matrix(dat[, c("x1", "x2", "x3")])
  for (ms in c(TRUE, FALSE)) {
    fit <- fit_quick(comp_mod, meanstructure = ms)
    draws <- rbind(coef(fit), coef(fit), coef(fit))
    draws[2, "C<~x2"] <- 0.5
    draws[3, "C<~x3"] <- -0.4
    lv <- predict_with(fit, draws, "lv")
    yhat <- predict_with(fit, draws, "yhat")
    ypred <- predict_with(fit, draws, "ypred")
    for (s in 1:3) {
      w <- c(1, draws[s, c("C<~x2", "C<~x3")])
      Xw <- as.numeric(X %*% w)
      score <- if (ms) Xw else Xw - mean(Xw)
      expect_equal(lv[[s]][, "C"], score, tolerance = 1e-8)
      expect_equal(as.numeric(yhat[[s]][, 1:3] %*% w), Xw, tolerance = 1e-8)
      expect_equal(as.numeric(ypred[[s]][, 1:3] %*% w), Xw, tolerance = 1e-8)
    }
  }
})

test_that("Scores of a factor linked to a composite match lavaan", {
  skip_on_cran()
  comp_mod <- "C <~ x1 + x2 + x3\n F =~ x4 + x5 + x6\n F ~ C"
  fit <- fit_quick(comp_mod, meanstructure = TRUE)
  fit_lav <- lavaan::sem(
    comp_mod,
    dat,
    meanstructure = TRUE,
    composites.cov = "free"
  )
  expect_equal(names(coef(fit)), names(coef(fit_lav)))
  x_lav <- lavaan::lav_model_get_parameters(fit_lav@Model)
  fs <- predict_at(fit, x_lav)
  yhat <- predict_at(fit, x_lav, "yhat")
  fs_lav <- lavaan::lavPredict(fit_lav)
  yhat_lav <- lavaan::lavPredict(fit_lav, type = "ov")
  expect_equal(fs[, "C"], fs_lav[, "C"], tolerance = 1e-8)
  expect_lt(rel_err(fs[, "F"], fs_lav[, "F"]), 0.25)
  for (v in c("x4", "x5", "x6")) {
    expect_lt(rel_err(yhat[, v], yhat_lav[, v]), 0.25)
  }
})

test_that("print() of predictions shows all rows, or says one more row", {
  fit40 <- cheap_fit(hs40_mod, meanstructure = TRUE)
  p <- suppressMessages(predict(fit40, nsamp = 2))
  expect_output(print(p, n = 1000))
  expect_output(print(p, n = 39), "[^0-9]1 more row([^s]|$)")
  sp <- summary(p)
  expect_output(print(sp, n = 1000))
  expect_output(print(sp, n = 39), "[^0-9]1 more row([^s]|$)")
  expect_no_error(suppressMessages(predict(fit40, type = "ovmis", nsamp = 2)))
})

test_that("predictions use the covariate effects under conditional.x", {
  skip_on_cran()
  for (m_x in c(
    "f1 =~ x1 + x2 + x3\n f2 =~ x4 + x5 + x6\n f2 ~ f1 + x7\n x9 ~ f1 + x7",
    "f1 =~ x1 + x2 + x3\n f1 ~ x7\n x9 ~ x7"
  )) {
    fit_x <- cheap_fit(
      m_x,
      meanstructure = TRUE,
      conditional.x = TRUE,
      fun = asem
    )
    for (ty in c("lv", "yhat", "ypred")) {
      expect_no_error(suppressMessages(predict(fit_x, type = ty, nsamp = 2)))
    }
  }
})

test_that("a composite with a covariance and means predicts", {
  skip_on_cran()
  fit_c <- cheap_fit(
    "c <~ 1*x1 + x2 + x3\n f =~ x4 + x5 + x6\n f ~~ c",
    meanstructure = TRUE,
    fun = asem
  )
  expect_no_error(suppressMessages(predict(fit_c, type = "lv", nsamp = 2)))
})

test_that("two-level predictions take new data", {
  skip_on_cran()
  d_ml <- lavaan::Demo.twolevel[lavaan::Demo.twolevel$cluster %in% 1:30, ]
  m_ml <- "level: 1\n fw =~ y1 + y2 + y3\n level: 2\n fb =~ y1 + y2 + y3"
  args <- list(
    cluster = "cluster",
    silent = TRUE,
    test = "none",
    marginal_method = "gaussian",
    vb_correction = FALSE,
    nsamp = 3
  )
  fit_2l <- do.call(asem, c(list(m_ml, d_ml), args))
  expect_error(
    suppressMessages(predict(
      fit_2l,
      newdata = d_ml[, c("cluster", "y1", "y2")]
    )),
    "must have the variable"
  )
  # The codes of the text were taken for its values
  d_text <- transform(d_ml, y1 = as.character(y1))
  expect_error(
    suppressMessages(predict(fit_2l, newdata = d_text, nsamp = 1)),
    "y1 is text"
  )
  d_ml$g <- ifelse(d_ml$cluster %% 2 == 0, "a", "b")
  m_mg <- paste0("group: a\n", m_ml, "\ngroup: b\n", m_ml)
  fit_mg <- do.call(asem, c(list(m_mg, d_ml, group = "g"), args))
  expect_no_error(suppressMessages(predict(fit_mg, newdata = d_ml, nsamp = 1)))
  # lavaan warns about the cluster sizes of the group that has no rows
  d_b <- d_ml[d_ml$g == "b", ]
  p_b <- suppressWarnings(
    suppressMessages(predict(fit_mg, newdata = d_b, nsamp = 1))
  )
  expect_equal(p_b[[1]]$group, d_b$g)
  p_b <- suppressWarnings(
    suppressMessages(predict(fit_mg, newdata = d_b, level = 2, nsamp = 1))
  )
  expect_equal(p_b[[1]]$group, rep("b", 15))
  d_b$g[1] <- "c"
  expect_error(
    suppressMessages(predict(fit_mg, newdata = d_b, nsamp = 1)),
    "groups that the fit does not know"
  )
  d_na <- d_ml
  d_na$y1[1:5] <- NA
  fit_na <- do.call(asem, c(list(m_ml, d_na, missing = "ml"), args))
  expect_no_error(suppressMessages(predict(fit_na, newdata = d_na, nsamp = 1)))
  # The data of the fit given as newdata are imputed with the same draws
  impute <- function(...) {
    set.seed(1)
    suppressMessages(predict(fit_na, type = "ymis", nsamp = 1, ...))[[1]]
  }
  expect_equal(impute(newdata = d_na), impute())
  few <- d_na[d_na$cluster %in% 1:3, ]
  imp <- impute(newdata = few)
  expect_equal(imp[-(1:5), "y1"], few$y1[-(1:5)])
  expect_false(anyNA(imp))
})
