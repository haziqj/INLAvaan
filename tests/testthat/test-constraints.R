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
  expect_length(coef(fit), 12L)

  skip_lavaan_internals()
  expect_equal(fit@Model@nx.free, 12)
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
  skip_on_cran()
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

test_that("A variance bound at zero is accepted with an equality constraint", {
  fit <- cheap_fit(paste(
    "visual =~ x1 + x2 + x3",
    "x1 ~~ lower(0)*v1*x1",
    "x2 ~~ v2*x2",
    "v1 == v2",
    sep = "\n"
  ))
  expect_s4_class(fit, "INLAvaan")
  skip_on_cran()
  expect_equal(coef(fit)[["v1"]], coef(fit)[["v2"]])
})

test_that("A bound given with lower() or upper() is refused", {
  skip_on_cran()
  mod <- "visual =~ x1 + x2 + x3\n textual =~ x4 + x5 + x6\n"
  refused <- function(extra, ..., name) {
    expect_error(
      cheap_fit(paste0(mod, extra), ...),
      paste0(name, ".*inequality constraints are not supported")
    )
  }
  refused("visual ~~ upper(0.1)*textual", name = "visual~~textual < 0.1")
  refused("visual ~~ lower(0.1)*textual", name = "visual~~textual > 0.1")
  refused("speed =~ x7 + a*upper(0.2)*x8 + x9", name = "speed=~x8 < 0.2")
  refused("x1 ~~ lower(0.9)*x1", name = "x1~~x1 > 0.9")
  refused("x1 ~~ upper(0.9)*x1", name = "x1~~x1 < 0.9")
  refused(
    "visual ~~ upper(0.9)*textual",
    std.lv = TRUE,
    name = "visual~~textual < 0.9"
  )
  refused(
    "textual ~ upper(0.1)*visual",
    fun = asem,
    name = "textual~visual < 0.1"
  )
  refused(
    "visual ~~ upper(0.1)*textual",
    fun = inlavaan,
    model.type = "cfa",
    name = "visual~~textual < 0.1"
  )
  # Automatic bounds do not hide the bound of the user
  refused(
    "visual ~~ upper(0.1)*textual",
    bounds = "wide",
    name = "cannot honour this constraint.*visual~~textual < 0.1"
  )
})

test_that("A marker does not hide a factor variance bound for binary items", {
  expect_error(
    cheap_fit(
      "f =~ 1*y1 + y2 + y3\n f ~~ lower(0.2)*f",
      lsat6,
      ordered = TRUE,
      std.lv = FALSE
    ),
    "f~~f > 0\\.2.*inequality constraints are not supported"
  )
})

test_that("Bounds are refused in growth, grouped, two-level and binary models", {
  skip_on_cran()
  not_supported <- "inequality constraints are not supported"
  expect_error(
    cheap_fit(
      "i =~ 1*t1 + 1*t2 + 1*t3\n s =~ 0*t1 + 1*t2 + 2*t3\n s ~ upper(0.1)*1",
      lavaan::Demo.growth,
      fun = agrowth
    ),
    not_supported
  )
  expect_error(
    cheap_fit(
      "visual =~ x1 + upper(c(Inf, 0.2))*x2 + x3",
      dat,
      group = "school"
    ),
    "group 2.*< 0.2"
  )
  # Parameters held equal have one bound, named once
  expect_error(
    cheap_fit(
      "visual =~ x1 + upper(c(0.2, 0.2))*x2 + x3",
      dat,
      group = "school",
      group.equal = "loadings"
    ),
    "this constraint"
  )
  expect_error(
    cheap_fit(
      "level: 1\n fw =~ y1 + y2 + y3\n level: 2\n fb =~ y1 + lower(2)*y2 + y3",
      lavaan::Demo.twolevel,
      fun = asem,
      cluster = "cluster"
    ),
    "level 2.*> 2"
  )
  for (std_lv in c(TRUE, FALSE)) {
    expect_error(
      cheap_fit(
        "f =~ y1 + upper(0.2)*y2 + y3 + y4 + y5",
        lsat6,
        ordered = TRUE,
        std.lv = std_lv
      ),
      not_supported
    )
  }
  # The loading of a binary item is a correlation on the delta scale only
  binary_upper_1 <- function(...) {
    cheap_fit(
      "f =~ y1 + upper(1)*y2 + y3 + y4 + y5",
      lsat6,
      ordered = TRUE,
      ...
    )
  }
  expect_no_error(binary_upper_1())
  expect_error(binary_upper_1(parameterization = "theta"), not_supported)
})

test_that("The advice on a refused bound works for the items of the model", {
  equality <- "Supported: `?a == b"
  msg <- conditionMessage(expect_error(
    cheap_fit(paste(hs40_mod, "visual ~~ upper(0.1)*textual"))
  ))
  expect_match(msg, equality)
  expect_no_match(msg, "binary items")

  skip_on_cran()
  mod <- "f1 =~ y1 + y2 + y3\n f2 =~ y4 + y5\n f1 ~~ "
  binary_fit <- function(extra) {
    cheap_fit(paste0(mod, extra), lsat6, ordered = TRUE, std.lv = TRUE)
  }
  msg <- conditionMessage(expect_error(binary_fit("upper(0.2)*f2")))
  # cli may break the lines of the message anywhere
  msg <- gsub("[[:space:]]+", " ", msg)
  expect_match(msg, "f1~~f2 < 0.2.*leave out the bound.*0.3\\*f2")
  expect_no_match(msg, equality)
  # The advice works, and an equality constraint does not
  expect_no_error(binary_fit("0.3*f2"))
  expect_no_error(binary_fit("f2"))
  expect_error(binary_fit("a*f2\n a == 0.3"), "equality constraints")
})

test_that("A bound that a fixed value breaks is refused", {
  skip_on_cran()
  refused <- function(mod, ..., name) {
    expect_error(
      cheap_fit(mod, ...),
      paste0(name, ".*inequality constraints are not supported.*fixed at")
    )
  }
  refused(
    paste(hs40_mod, "visual ~~ upper(0.2)*visual"),
    std.lv = TRUE,
    name = "visual~~visual < 0.2"
  )
  refused("visual =~ upper(0.2)*x1 + x2 + x3", name = "visual=~x1 < 0.2")
  refused(
    "visual =~ x1 + 0.5*x2 + lower(0.9)*x2 + x3",
    name = "visual=~x2 > 0.9"
  )
  # The bounds are read back from text, which OutDec must not change
  local({
    old <- options(OutDec = ",")
    on.exit(options(old))
    refused(
      "visual =~ x1 + 0.5*x2 + lower(0.6)*x2 + x3",
      name = "visual=~x2 > 0"
    )
    expect_no_warning(cheap_fit("visual =~ x1 + 0.7*x2 + lower(0.6)*x2 + x3"))
  })
  # The bounds of fixed and free parameters come in one error
  expect_error(
    cheap_fit("visual =~ upper(0.2)*x1 + upper(0.1)*x2 + x3"),
    "these constraints.*x2 < 0.1.*x1 < 0.2"
  )

  refused(
    "visual =~ upper(c(Inf, 0.2))*x1 + x2 + x3",
    dat,
    group = "school",
    name = "visual=~x1 \\(group 2\\) < 0.2"
  )
  refused(
    "level: 1\n fw =~ y1 + y2 + y3\n level: 2\n fb =~ upper(0.2)*y1 + y2 + y3",
    lavaan::Demo.twolevel,
    fun = asem,
    cluster = "cluster",
    name = "fb=~y1 \\(level 2\\) < 0.2"
  )
  # The fixed value keeps these bounds
  expect_no_error(cheap_fit(
    paste(hs40_mod, "visual ~~ lower(0)*visual + upper(1)*visual"),
    std.lv = TRUE
  ))
  expect_no_error(cheap_fit("visual =~ lower(0)*x1 + x2 + x3"))
})

test_that("Bounds that always hold are accepted", {
  skip_on_cran()
  expect_no_error(cheap_fit(paste(hs40_mod, "x1 ~~ lower(0)*x1")))
  expect_no_error(cheap_fit(paste(hs40_mod, "x1 ~~ lower(-1)*x1")))
  expect_no_error(cheap_fit("visual =~ x1 + upper(Inf)*x2 + x3"))
  expect_no_error(cheap_fit(
    paste(hs40_mod, "visual ~~ lower(-1)*textual + upper(1)*textual"),
    std.lv = TRUE
  ))
  # The same bound as a constraint
  expect_no_error(cheap_fit(
    paste(hs40_mod, "visual ~~ a*textual\n a < 1"),
    std.lv = TRUE
  ))
  # A covariance has no limit of 1
  expect_error(
    cheap_fit(paste(hs40_mod, "visual ~~ upper(1)*textual")),
    "inequality constraints are not supported"
  )
})

test_that("The automatic bounds of lavaan are accepted", {
  skip_on_cran()
  for (b in c("standard", "wide", "wide.zerovar", "pos.var", "pos.ov.var")) {
    expect_no_error(cheap_fit(hs40_mod, bounds = b))
  }
  expect_no_error(cheap_fit(
    hs40_mod,
    optim.bounds = list(lower = "ov.var", upper = c("ov.var", "covariances"))
  ))
  expect_no_error(cheap_fit(
    hs40_mod,
    dat,
    group = "school",
    group.equal = "loadings",
    bounds = "wide"
  ))
})

test_that("Bounds in a parameter table are those of the user or of lavaan", {
  skip_on_cran()
  fit_lav <- suppressWarnings(
    lavaan::cfa(hs40_mod, hs40, bounds = "wide", do.fit = FALSE)
  )
  pt <- lavaan::parTable(fit_lav)
  expect_no_error(cheap_fit(pt))
  expect_no_error(cheap_fit(fit_lav))

  pt$upper[2] <- 0.2
  expect_error(
    cheap_fit(pt),
    "this constraint.*visual=~x2 < 0.2.*columns lower and upper"
  )
  pt$lower <- -Inf
  pt$upper <- Inf
  expect_no_error(cheap_fit(pt))

  # lavaan gives a two-level model no automatic bounds
  pt <- lavaan::parTable(lavaan::sem(
    "level: 1\n fw =~ y1 + y2 + y3\n level: 2\n fb =~ y1 + upper(0.1)*y2 + y3",
    lavaan::Demo.twolevel,
    cluster = "cluster",
    do.fit = FALSE
  ))
  expect_error(
    cheap_fit(pt, lavaan::Demo.twolevel, fun = asem, cluster = "cluster"),
    "level 2.*< 0.1"
  )
})

test_that("Automatic bounds from the options of another lavaan call are accepted", {
  skip_on_cran()
  # Not silent, so that a warning shows
  fit_table <- function(model, data = dat, ...) {
    suppressMessages(acfa(
      model,
      data,
      verbose = FALSE,
      nsamp = 3,
      test = "none",
      marginal_method = "gaussian",
      vb_correction = "none",
      ...
    ))
  }
  lav <- function(..., extra = "") {
    suppressWarnings(lavaan::cfa(
      paste(hs40_mod, extra),
      dat,
      do.fit = FALSE,
      ...
    ))
  }
  ignored <- "inlavaan_table_bounds_ignored"

  for (b in c("standard", "wide")) {
    fit <- lav(std.lv = TRUE, bounds = b)
    expect_no_warning(fit_table(fit), class = ignored)
    expect_no_warning(fit_table(lavaan::parTable(fit)), class = ignored)
  }
  fit <- lav(
    std.lv = TRUE,
    bounds = "wide",
    group = "school",
    group.equal = "loadings"
  )
  expect_no_error(fit_table(
    lavaan::parTable(fit),
    group = "school",
    group.equal = "loadings"
  ))

  # A fit says how it got its bounds. A table does not, hence the warning.
  for (args in list(
    list(estimator = "GLS"),
    list(estimator = "ULS"),
    list(likelihood = "wishart"),
    list(mimic = "EQS"),
    list(std.ov = TRUE)
  )) {
    fit <- do.call(lav, c(args, bounds = "wide"))
    expect_no_warning(fit_table(fit), class = ignored)
    expect_warning(fit_table(lavaan::parTable(fit)), class = ignored)
  }
  fit <- lav(bounds = "wide")
  expect_no_warning(fit_table(fit, dat[1:200, ]), class = ignored)
  expect_warning(
    fit_table(lavaan::parTable(fit), dat[1:200, ]),
    class = ignored
  )

  # A bound of the user among them is still refused. From a table, the error
  # names both bounds of that parameter.
  fit <- lav(
    estimator = "GLS",
    bounds = "wide",
    extra = "visual ~~ upper(0.1)*textual"
  )
  by_user <- "visual~~textual < 0.1.*Remove both columns"
  expect_error(fit_table(fit), paste0("this constraint.*", by_user))
  expect_error(
    fit_table(lavaan::parTable(fit)),
    paste0("these constraints.*visual~~textual > -1.7.*", by_user)
  )
})

test_that("A parameter freed in a table may keep its old value as bounds", {
  skip_on_cran()
  pt <- lavaan::parTable(lavaan::cfa(
    "visual =~ x1 + x2 + x3",
    hs40,
    bounds = "wide",
    do.fit = FALSE
  ))
  is_var <- pt$lhs == "visual" & pt$rhs == "visual"
  pt$free[is_var] <- 0L
  pt$ustart[is_var] <- 1
  pt$free[1] <- 1L
  pt$ustart[1] <- NA
  pt$free[pt$free > 0L] <- seq_len(sum(pt$free > 0L))
  expect_equal(c(pt$lower[1], pt$upper[1]), c(1, 1))
  expect_no_error(cheap_fit(pt))
})
