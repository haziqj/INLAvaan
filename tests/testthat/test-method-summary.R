mod <- "
  visual  =~ x1 + a*x2 + b*x3
  textual =~ x4 + x5 + x6
  a == b
"
dat <- lavaan::HolzingerSwineford1939
fit <- acfa(mod, dat, silent = TRUE, nsamp = 3, test = "none")

test_that("summary(standardized = TRUE) works with equality constraints", {
  expect_no_error(
    out <- capture.output(summary(fit, standardized = TRUE, nsamp = 5))
  )
  expect_true(any(grepl("Std.lv", out)))
  expect_true(any(grepl("Std.all", out)))
})

test_that("summary() without random slopes gains no annotation", {
  out <- capture.output(summary(fit))

  expect_false(any(grepl("random slope", out, fixed = TRUE)))
  # The user's own labels are left alone
  expect_true(any(grepl("(a)", out, fixed = TRUE)))
  expect_true(any(grepl("(b)", out, fixed = TRUE)))
})

test_that("summary(estimates = FALSE) prints the header only", {
  expect_no_error(out <- capture.output(summary(fit, estimates = FALSE)))
  expect_true(any(grepl("Number of model parameters", out)))
  expect_false(any(grepl("Parameter Estimates", out)))
})

test_that("summary(rsquare = TRUE) prints the R-square section", {
  expect_no_warning(out <- capture.output(summary(fit, rsquare = TRUE)))
  expect_true(any(grepl("R-Square", out)))
})

test_that("summary(level = ) prints the interval of parameterestimates()", {
  out <- capture.output(summary(fit, level = 0.9))
  expect_false(any(grepl("2.5%", out, fixed = TRUE)))
  expect_true(any(grepl("      5%      95%", out, fixed = TRUE)))
  pe <- parameterestimates(fit, level = 0.9)
  x5 <- unlist(pe[
    pe$lhs == "textual" & pe$op == "=~" & pe$rhs == "x5",
    c("est", "se", "ci.lower", "ci.upper")
  ])
  pattern <- paste0("^ +x5 +", paste(sprintf("%.3f", x5), collapse = " +"), " ")
  expect_true(any(grepl(pattern, out)))
  expect_error(summary(fit, level = 2), class = "inlavaan_pe_level")
})

test_that("summary() keeps the interval apart from the median at a tiny level", {
  out <- capture.output(summary(
    fit,
    level = 1e-9,
    postmedian = TRUE,
    nmad = FALSE,
    priors = FALSE
  ))
  expect_true(any(grepl("ci.lower      50% ci.upper", out, fixed = TRUE)))
  # The name, Estimate, SD, the two bounds and the median
  x5 <- grep("^ +x5 ", out, value = TRUE)
  expect_length(strsplit(trimws(x5[1]), " +")[[1]], 6L)
})

test_that("summary(nd = ) sets the decimals of the estimates too", {
  out <- capture.output(summary(fit, nd = 2))
  x1 <- grep("^ +x1 ", out, value = TRUE)
  expect_match(x1, " 1\\.00 *$")
  out <- capture.output(summary(fit, nd = 4))
  x1 <- grep("^ +x1 ", out, value = TRUE)
  expect_match(x1, " 1\\.0000 *$")
})

test_that("summary accepts the British spelling standardised = TRUE", {
  expect_no_error(
    out <- capture.output(summary(fit, standardised = TRUE, nsamp = 5))
  )
  expect_true(any(grepl("Std.lv", out)))
  expect_true(any(grepl("Std.all", out)))
})

test_that("summary(ci = FALSE) omits the credible interval columns", {
  out <- capture.output(summary(fit, ci = FALSE))
  expect_false(any(grepl("2.5%", out, fixed = TRUE)))
  out_ci <- capture.output(summary(fit))
  expect_true(any(grepl("2.5%", out_ci, fixed = TRUE)))
  expect_true(any(grepl("97.5%", out_ci, fixed = TRUE)))
})

test_that("summary(rsquare = TRUE, standardized = TRUE) rows stay aligned", {
  expect_no_error(
    out <- capture.output(
      summary(fit, rsquare = TRUE, standardized = TRUE, nsamp = 5)
    )
  )
  expect_true(any(grepl("R-Square", out)))
  expect_true(any(grepl("Std.all", out)))
})

test_that("summary() names the VB route of the fit", {
  skip_on_cran()
  vb_line <- function(fit) {
    out <- capture.output(summary(fit))
    line <- grep("VB correction", out, value = TRUE, fixed = TRUE)
    trimws(sub("VB correction", "", line, fixed = TRUE))
  }
  fit_vb <- function(vb_correction) {
    acfa(
      "visual =~ x1 + x2 + x3",
      dat,
      silent = TRUE,
      nsamp = 3,
      test = "none",
      vb_correction = vb_correction,
      marginal_method = "gaussian"
    )
  }
  # Before, "onestep" and "full" both gave TRUE
  fit_one <- fit_vb("onestep")
  expect_identical(vb_line(fit_one), "ONESTEP")
  expect_identical(vb_line(fit_vb("full")), "FULL")
  expect_identical(vb_line(fit_vb("none")), "NONE")
  # A fit that recorded no route, or the quadrature of a fit made before the
  # engine. Before, "GAUSS_HERMITE" ran past the column.
  fit_one@external$inlavaan_internal$vb$method <- NULL
  expect_identical(vb_line(fit_one), "YES")
  for (quadrature in c("sobol", "gauss_hermite")) {
    fit_one@external$inlavaan_internal$vb$method <- quadrature
    out <- capture.output(summary(fit_one))
    line <- grep("VB correction", out, value = TRUE, fixed = TRUE)
    expect_identical(vb_line(fit_one), "YES")
    expect_identical(
      nchar(line),
      nchar(grep("Marginalisation method", out, value = TRUE, fixed = TRUE))
    )
  }
})

test_that("summary() says when the one step was followed by a solve", {
  skip_on_cran()
  # On its first 60 rows this model fails the check of the one step, and the
  # fit solves the VB equation instead (see test-diagnostics.R).
  fit_solve <- acfa(
    "visual =~ x1 + x2 + x3",
    dat[1:60, ],
    silent = TRUE,
    nsamp = 3,
    test = "none"
  )
  expect_equal(diagnostics(fit_solve)[["vb_solve"]], 1)
  out <- capture.output(summary(fit_solve))
  line <- grep("VB correction", out, value = TRUE, fixed = TRUE)
  expect_identical(
    trimws(sub("VB correction", "", line, fixed = TRUE)),
    "ONESTEP+SOLVE"
  )
  # The label is wider than its column, and the right edge stays
  expect_identical(
    nchar(line),
    nchar(grep("Marginalisation method", out, value = TRUE, fixed = TRUE))
  )
  # A full fit of the same data runs no check of the one step
  fit_full <- acfa(
    "visual =~ x1 + x2 + x3",
    dat[1:60, ],
    silent = TRUE,
    nsamp = 3,
    test = "none",
    vb_correction = "full"
  )
  out_full <- capture.output(summary(fit_full))
  expect_true(any(grepl("VB correction +FULL$", out_full)))
})

test_that("a standardised summary of a multigroup fit", {
  skip_on_cran()
  fit_mg <- cheap_fit(hs40_mod, group = "school")
  expect_output(print(summary(fit_mg, standardised = TRUE)), "Std.lv")
})

test_that("multibyte variable names and labels are padded", {
  skip_if_not(isTRUE(l10n_info()[["UTF-8"]]))
  hs_u <- hs40
  names(hs_u)[names(hs_u) == "x2"] <- "xé2"
  fit_lab <- cheap_fit("visual =~ x1 + xé2 + λ3*x3", hs_u)
  fit_nolab <- cheap_fit("visual =~ x1 + xé2 + x3", hs_u)
  expect_output(print(summary(fit_lab)), "λ3")
  expect_output(print(summary(fit_nolab)), "xé2")
})

test_that("summary() names the marginal scan, and only for skew-normals", {
  skip_on_cran()
  header_of <- function(fit) {
    out <- capture.output(summary(fit))
    i <- grep("Parameter Estimates:", out, fixed = TRUE)
    out[i + seq_len(4)]
  }
  mod <- "ind60 =~ x1 + x2 + x3"
  dat <- lavaan::PoliticalDemocracy
  fit <- asem(mod, dat, test = "none", nsamp = 3, silent = TRUE)
  expect_match(header_of(fit), "Marginal scan +LINEAR$", all = FALSE)
  fit <- asem(
    mod,
    dat,
    marginal_scan = "exact",
    test = "none",
    nsamp = 3,
    silent = TRUE
  )
  expect_match(header_of(fit), "Marginal scan +EXACT$", all = FALSE)
  fit <- asem(
    mod,
    dat,
    marginal_method = "gaussian",
    test = "none",
    nsamp = 3,
    silent = TRUE
  )
  expect_no_match(header_of(fit), "Marginal scan")
})
