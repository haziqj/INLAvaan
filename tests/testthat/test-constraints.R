dat <- lavaan::HolzingerSwineford1939
base <- "visual =~ x1 + x2 + x3\n speed =~ x7 + x8 + x9\n"
fit_with <- function(mod, ...) {
  set.seed(1)
  acfa(paste0(base, mod), dat, silent = TRUE, nsamp = 3, test = "none", ...)
}

test_that("a == b gives the same fit as a shared label", {
  skip_lavaan_internals()
  fit_eq <- fit_with("textual =~ x4 + a*x5 + b*x6\n a == b")
  fit_lab <- fit_with("textual =~ x4 + a*x5 + a*x6")
  expect_equal(coef(fit_eq)[["a"]], coef(fit_eq)[["b"]])
  expect_equal(coef(fit_eq)[["a"]], coef(fit_lab)[["a"]])
  expect_equal(fit_eq@Model@nx.free, fit_lab@Model@nx.free)
  expect_no_error(capture.output(summary(fit_eq)))
})

test_that("Constraints keep shared labels and group.equal in force", {
  skip_on_cran()
  mod <- "textual =~ x4 + x5 + x6\n x1 ~~ c(v1, v1b)*x1\n x2 ~~ c(v2, v2b)*x2"
  fit <- fit_with(
    paste0(mod, "\n v1 == v2"),
    group = "school",
    group.equal = "loadings"
  )
  # 60 free parameters, less 6 equal loadings and v1 == v2
  expect_equal(fit@Model@nx.free, 53)
  expect_equal(coef(fit)[["v1"]], coef(fit)[["v2"]])
  pt <- lavaan::parTable(fit)
  x2 <- pt$est[pt$lhs == "visual" & pt$op == "=~" & pt$rhs == "x2"]
  expect_equal(x2[1], x2[2])

  # A variance bound that the parameterisation already guarantees
  fit_bound <- fit_with(
    "textual =~ x4 + x5 + x6\n x1 ~~ v*x1\n v > 0",
    group = "school",
    group.equal = "loadings"
  )
  expect_equal(fit_bound@Model@nx.free, 53)
})

test_that("a == <value> fixes the parameter", {
  skip_on_cran()
  fit <- fit_with("textual =~ x4 + a*x5 + x6\n a == 0.5")
  pt <- lavaan::parTable(fit)
  i <- which(pt$label == "a")
  expect_equal(pt$free[i], 0)
  expect_equal(pt$est[i], 0.5)

  # Equal to the fixed marker loading
  fit <- fit_with("textual =~ a*x4 + b*x5 + x6\n b == a")
  pt <- lavaan::parTable(fit)
  i <- which(pt$label == "b")
  expect_equal(pt$free[i], 0)
  expect_equal(pt$est[i], 1)
})

test_that("A covariance fixed by a constraint gives the fit of its modifier", {
  # The fit could not start, because lavaan chose the starting variances while
  # the covariance was still free (#45).
  fit <- fit_with("visual ~~ a*speed\n a == 0.3")
  pt <- lavaan::parTable(fit)
  i <- which(pt$label == "a")
  expect_equal(pt$free[i], 0)
  expect_equal(pt$est[i], 0.3)
  expect_equal(fit@Model@nx.free, 12)

  skip_on_cran()
  expect_same_fit <- function(constraint, modifier, ...) {
    fit_con <- fit_with(constraint, ...)
    fit_mod <- fit_with(modifier, ...)
    expect_equal(fit_con@Model@nx.free, fit_mod@Model@nx.free)
    expect_equal(
      unname(unclass(coef(fit_con))),
      unname(unclass(coef(fit_mod))),
      tolerance = 1e-6
    )
    expect_equal(
      get_inlavaan_internal(fit_con)$mloglik,
      get_inlavaan_internal(fit_mod)$mloglik,
      tolerance = 1e-6
    )
  }
  expect_same_fit("visual ~~ a*speed\n a == 0.3", "visual ~~ 0.3*speed")
  expect_same_fit("visual ~~ a*speed\n a == 0.9", "visual ~~ 0.9*speed")
  expect_same_fit("visual ~~ a*speed\n a == -0.3", "visual ~~ -0.3*speed")
  # Residual covariances, one fixed through the other
  expect_same_fit(
    "x1 ~~ a*x7\n x2 ~~ b*x8\n a == b\n b == 0.8",
    "x1 ~~ 0.8*x7\n x2 ~~ 0.8*x8"
  )
  expect_same_fit(
    "visual ~~ a*speed\n a == 0.3",
    "visual ~~ 0.3*speed",
    std.lv = TRUE
  )
  expect_same_fit(
    "visual ~~ c(a, b)*speed\n a == b\n b == 0.3",
    "visual ~~ c(0.3, 0.3)*speed",
    group = "school"
  )
})

test_that("A covariance fixed beyond its starting variances finds the mode", {
  skip_on_cran()
  # The log-likelihood exists at starting variances of 0.05 here, but the search
  # ended in a wrong mode, 11 below in the marginal log-likelihood (#45).
  bifactor <- "g =~ x1 + x2 + x3 + x4 + x5 + x6\n s =~ x1 + x2 + x3\n"
  fit_bifactor <- function(mod) {
    set.seed(1)
    acfa(paste0(bifactor, mod), dat, silent = TRUE, nsamp = 3, test = "none")
  }
  fit_con <- fit_bifactor("g ~~ a*s\n a == 0.2")
  fit_mod <- fit_bifactor("g ~~ 0.2*s")
  expect_equal(
    get_inlavaan_internal(fit_con)$mloglik,
    get_inlavaan_internal(fit_mod)$mloglik,
    tolerance = 1e-6
  )
  expect_equal(
    unname(unclass(coef(fit_con))),
    unname(unclass(coef(fit_mod))),
    tolerance = 1e-4
  )
})

test_that("Starting values change only for a covariance they cannot hold", {
  skip_on_cran()
  start_var <- function(...) {
    pt <- lavaan::parTable(fit_with(...))
    pt$start[
      pt$op == "~~" & pt$lhs == pt$rhs & pt$lhs %in% c("visual", "speed")
    ]
  }
  held <- "visual ~~ a*speed\n a == 0.04"
  expect_equal(start_var(held), c(0.05, 0.05))
  expect_equal(
    start_var("visual ~~ a*speed\n a == 0.3", std.lv = TRUE),
    c(1, 1)
  )
  expect_gt(prod(start_var("visual ~~ a*speed\n a == 0.06")), 0.06^2)

  # A vector in `start` replaces the starting values, so they stay as they are
  # and lavaan has nothing to warn about
  too_large <- "visual ~~ a*speed\n a == 0.3"
  mode <- get_inlavaan_internal(fit_with(too_large))$theta_star
  expect_no_warning(suppressMessages(
    fit <- acfa(
      paste0(base, too_large),
      dat,
      start = unname(mode),
      verbose = FALSE,
      nsamp = 3,
      test = "none"
    )
  ))
  pt <- lavaan::parTable(fit)
  expect_equal(pt$start[pt$lhs == "visual" & pt$rhs == "visual"], 0.05)
})

test_that("Unsupported constraints give an error", {
  expect_error(
    fit_with("textual =~ x4 + a*x5 + b*x6\n a == 2*b"),
    "single parameter or a number"
  )
  expect_error(
    fit_with("textual =~ x4 + a*x5 + x6\n a > 1.5"),
    "inequality"
  )
  expect_error(
    fit_with("textual =~ x4 + a*x5 + b*x6\n a > b"),
    "inequality"
  )
  expect_error(
    fit_with("textual =~ x4 + a*x5 + b*x6\n d := a - b\n d == 0"),
    "defined parameters"
  )
  expect_error(
    fit_with("textual =~ x4 + a*x5 + x6\n x6 ~~ b*x6\n a == b"),
    "cannot hold these parameters equal"
  )
  expect_error(
    fit_with("textual =~ x4 + a*x5 + x6\n x6 ~~ a*x6"),
    "cannot hold these parameters equal"
  )
  expect_error(fit_with("", effect.coding = "loadings"), "effect.coding")
})

test_that("Two-level fits with a constraint keep working lavaan methods", {
  skip_on_cran()
  set.seed(1)
  fit <- asem(
    "level: 1\n fw =~ y1 + a*y2 + y3\n level: 2\n fb =~ y1 + b*y2 + y3\n a == b",
    lavaan::Demo.twolevel,
    cluster = "cluster",
    silent = TRUE,
    nsamp = 3,
    test = "none"
  )
  expect_true(is.numeric(lavaan::lavInspect(fit, "est")$within$lambda))
  expect_true(is.numeric(unlist(lavaan::lavInspect(fit, "rsquare"))))
  expect_no_error(capture.output(summary(fit, rsquare = TRUE)))
})

test_that("A := may use a parameter fixed by a constraint", {
  skip_on_cran()
  fit <- fit_with("textual =~ x4 + c*x5 + x6\n c == 0.5\n e := c * 2")
  summ <- get_inlavaan_internal(fit)$summary
  expect_equal(summ["e", "Mean"], 1)
  expect_equal(summ["e", "SD"], 0)
})

test_that("Fixing a parameter at two values names both constraints", {
  expect_error(
    fit_with("textual =~ x4 + a*x5 + b*x6\n a == b\n a == 0.5\n b == 0.7"),
    "`a == 0.5` and `b == 0.7`",
    fixed = TRUE
  )
})

test_that("A prior on any parameter held equal is used", {
  skip_on_cran()
  fit <- suppressWarnings(fit_with(
    'textual =~ x4 + a*x5 + prior("normal(3,0.01)")*b*x6\n a == b'
  ))
  expect_equal(coef(fit)[["b"]], 3, tolerance = 0.01)
  expect_error(
    fit_with(paste(
      'textual =~ x4 + prior("normal(1,1)")*a*x5 +',
      'prior("normal(3,1)")*b*x6\n a == b'
    )),
    "different priors"
  )
})

test_that("plot() accepts every name of parameters held equal", {
  skip_on_cran()
  fit <- fit_with("textual =~ x4 + a*x5 + b*x6\n a == b")
  pdf(NULL)
  on.exit(dev.off())
  expect_no_error(plot(fit, params = c("a", "b")))
})

test_that("Constraint errors name the level of each row", {
  expect_error(
    asem(
      "level: within\n f =~ y1 + v*y2 + y3\n level: between\n g =~ y1 + y2 + y3
       y1 ~~ v*y1",
      lavaan::Demo.twolevel,
      cluster = "cluster",
      silent = TRUE,
      test = "none"
    ),
    "(level within) = y1~~y1 (level between)",
    fixed = TRUE
  )
})

test_that("Residual covariances held equal across groups keep their labels", {
  mod <- "
    visual  =~ x1 + x2 + x3
    textual =~ x4 + x5 + x6
    speed   =~ x7 + x8 + x9

    x1 ~~ c(a, b)*x4
    x2 ~~ c(a, b)*x5
  "
  fit <- acfa(
    mod,
    data = lavaan::HolzingerSwineford1939,
    group = "school",
    dp = priors_for(lambda = "normal(1,.5)"),
    marginal_method = "gaussian",
    test = "none",
    nsamp = 2,
    silent = TRUE
  )
  expect_s4_class(fit, "INLAvaan")
  expect_no_error(capture.output(summary(fit)))
  pe <- lavaan::parameterEstimates(fit)
  for (lab in c("a", "b")) {
    est <- pe$est[pe$label == lab]
    expect_length(est, 2L)
    expect_equal(est[1], est[2])
  }
})

test_that("std.lv with loadings held equal frees the second group variance", {
  mod <- "
    visual  =~ c(l1, l1)*x1 + c(l2, l2)*x2 + c(l3, l3)*x3
    textual =~ c(l4, l4)*x4 + c(l5, l5)*x5 + c(l6, l6)*x6
    visual  ~~ c(1, NA)*visual
    textual ~~ c(1, NA)*textual
  "
  fit <- acfa(
    mod,
    data = lavaan::HolzingerSwineford1939,
    group = "school",
    std.lv = TRUE,
    meanstructure = TRUE,
    marginal_method = "gaussian",
    test = "none",
    nsamp = 2,
    silent = TRUE
  )
  expect_s4_class(fit, "INLAvaan")
  expect_no_error(capture.output(summary(fit)))
  pe <- lavaan::parameterEstimates(fit)
  fvar <- pe[
    pe$op == "~~" & pe$lhs == pe$rhs & pe$lhs %in% c("visual", "textual"),
  ]
  expect_equal(fvar$est[fvar$group == 1], c(1, 1))
  expect_true(all(fvar$est[fvar$group == 2] != 1))
  expect_equal(pe$est[pe$label == "l1"][1], pe$est[pe$label == "l1"][2])
})

test_that("a constraint between two fixed values that differ is refused", {
  expect_error(
    cheap_fit("visual =~ c1*x1 + x2 + x3\n c1 == 2"),
    "both sides are fixed, at different values"
  )
})

test_that("a variance bound at zero is accepted", {
  expect_s4_class(
    cheap_fit("visual =~ x1 + x2 + x3\n x1 ~~ v1*x1\n 0 < v1"),
    "INLAvaan"
  )
})
