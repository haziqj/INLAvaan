dat <- lavaan::HolzingerSwineford1939
mod <- "
  C <~ x1 + x2 + x3
  x4 ~ C
  x5 ~ C
  x4 ~~ x5
"
NSAMP <- 3

# The tests look at the posterior mode, so they skip the VB and the marginal
# corrections to stay fast.
fit_quiet <- function(model, data = dat, ...) {
  asem(
    model,
    data,
    silent = TRUE,
    test = "none",
    nsamp = NSAMP,
    vb_correction = FALSE,
    marginal_method = "gaussian",
    ...
  )
}

# Posterior mode on the lavaan side, in coef() order
mode_x <- function(fit) {
  int <- get_inlavaan_internal(fit)
  theta <- int$theta_star_novbc
  if (isTRUE(fit@Model@ceq.simple.only)) {
    theta <- as.numeric(fit@Model@ceq.simple.K %*% theta)
  }
  setNames(as.numeric(pars_to_x(theta, int$partable)), names(coef(fit)))
}

fit <- fit_quiet(mod)

test_that("Weights get class wmat and the default prior", {
  pt <- get_inlavaan_internal(fit)$partable
  w <- pt$op == "<~"
  expect_true(all(pt$mat[w] == "wmat"))
  expect_equal(pt$prior[w & pt$free > 0], rep("normal(0,10)", 2))
  expect_true(is.na(pt$prior[w & pt$free == 0]))
  expect_no_error(out <- capture.output(summary(fit)))
  expect_true(any(grepl("Composites:", out)))
})

test_that("A prior() on a weight is used", {
  skip_on_cran()
  fit_p <- fit_quiet(sub("x2", "prior(\"normal(0,0.05)\")*x2", mod))
  pt <- get_inlavaan_internal(fit_p)$partable
  expect_equal(pt$prior[pt$op == "<~" & pt$rhs == "x2"], "normal(0,0.05)")
  expect_lt(abs(coef(fit_p)[["C<~x2"]]), abs(coef(fit)[["C<~x2"]]))
})

test_that("The posterior mode is close to the ML estimates", {
  skip_lavaan_internals()
  fit_ml <- lavaan::sem(mod, dat, composites.cov = "free")
  expect_equal(mode_x(fit), coef(fit_ml), tolerance = 0.01)

  # One outcome: a reparametrised regression of x4 on x1, x2 and x3
  fit_1 <- fit_quiet("C <~ x1 + x2 + x3\n x4 ~ C", meanstructure = TRUE)
  gam <- coef(lavaan::sem("x4 ~ x1 + x2 + x3", dat, meanstructure = TRUE))
  x1 <- mode_x(fit_1)
  expect_equal(x1[["x4~C"]], gam[["x4~x1"]], tolerance = 0.01)
  expect_equal(
    x1[c("C<~x2", "C<~x3")],
    gam[c("x4~x2", "x4~x3")] / gam[["x4~x1"]],
    tolerance = 0.01,
    ignore_attr = TRUE
  )
})

test_that("Composite variances and intercepts have posterior summaries", {
  skip_on_cran()
  fit_m <- fit_quiet(mod, meanstructure = TRUE)
  pt <- lavaan::parTable(fit_m)
  w <- c(1, coef(fit_m)[c("C<~x2", "C<~x3")])
  ind <- c("x1", "x2", "x3")
  tmat <- lavaan::lavInspect(fit_m, "est")$theta[ind, ind]
  vrow <- pt$lhs == "C" & pt$op == "~~"
  expect_equal(pt$est[vrow], drop(t(w) %*% tmat %*% w), tolerance = 1e-6)
  mrow <- pt$lhs == "C" & pt$op == "~1"
  nu <- coef(fit_m)[paste0(ind, "~1")]
  expect_equal(pt$est[mrow], sum(w * nu), tolerance = 1e-6)

  # The parameter table keeps the values at the posterior-mean weights above,
  # while the summary reports the posterior of these functions of the weights
  summ <- get_inlavaan_internal(fit_m)$summary
  expect_gt(summ["C~~C", "SD"], 0)
  expect_equal(pt$se[vrow], summ["C~~C", "SD"])
  out <- capture.output(summary(fit_m))
  expect_true(any(grepl(sprintf("%.3f", summ["C~~C", "Mean"]), out)))
  # A sum score's variance is uncertain only through its indicators'
  # covariances, so it has none when those are fixed
  sum_mod <- "C <~ 1*x1 + 1*x2 + 1*x3\n x4 ~ C"
  summ_free <- get_inlavaan_internal(fit_quiet(sum_mod))$summary
  summ_fixed <- get_inlavaan_internal(
    fit_quiet(sum_mod, composites.cov = "fixed")
  )$summary
  expect_gt(summ_free["C~~C", "SD"], 0)
  expect_equal(summ_fixed["C~~C", "SD"], 0)

  std <- standardisedsolution(fit_m, nsamp = 5)
  expect_equal(std$est.std[std$lhs == "C" & std$op == "~~"], 1)
  r2 <- lavaan::lavInspect(
    fit_quiet("C1 <~ x1 + x2 + x3\n C2 <~ x4 + x5 + x6\n C2 ~ C1\n x7 ~ C2"),
    "rsquare"
  )
  expect_true(all(r2 >= 0 & r2 <= 1))
})

test_that("Mean structures, higher-order factors and groups fit", {
  skip_on_cran()
  fit_m <- fit_quiet(mod, meanstructure = TRUE)
  fit_ml <- lavaan::sem(mod, dat, meanstructure = TRUE, composites.cov = "free")
  expect_equal(mode_x(fit_m), coef(fit_ml), tolerance = 0.01)

  # With centred indicators the composite mean starts at zero, which used to
  # switch on the saturated-means fast path. The intercept block of the Hessian
  # is not the analytic one for composites, so the fast path must stay off.
  dat_c <- dat
  dat_c[paste0("x", 1:5)] <- scale(dat_c[paste0("x", 1:5)], scale = FALSE)
  fit_c <- fit_quiet(mod, dat_c, meanstructure = TRUE)
  int_c <- get_inlavaan_internal(fit_c)
  expect_null(saturated_mean_idx(
    int_c$partable,
    int_c$lavmodel,
    int_c$lavsamplestats,
    int_c$lavdata,
    FALSE
  ))
  slopes <- c("C<~x2", "C<~x3", "x4~C", "x5~C")
  expect_equal(mode_x(fit_c)[slopes], mode_x(fit_m)[slopes], tolerance = 1e-3)

  ho <- "
    C1 <~ x1 + x2 + x3
    C2 <~ x4 + x5 + x6
    C3 <~ x7 + x8 + x9
    H =~ C1 + C2 + C3
  "
  expect_no_error(
    fit_ho <- suppressWarnings(fit_quiet(ho, meanstructure = TRUE))
  )
  expect_s4_class(fit_ho, "INLAvaan")
  expect_no_error(
    fit_g <- suppressWarnings(fit_quiet(
      mod,
      group = "school",
      group.equal = "composite.weights"
    ))
  )
  pt <- get_inlavaan_internal(fit_g)$partable
  expect_equal(length(unique(pt$free[pt$op == "<~" & pt$free > 0])), 2)
})

test_that("Covariances with a composite are scaled by its current variance", {
  skip_on_cran()
  two <- "
    C1 <~ x1 + x2 + x3
    C2 <~ x4 + x5 + x6
    x7 ~ C1 + C2
    x8 ~ C1 + C2
    x9 ~ C2
  "
  fit_2 <- suppressWarnings(fit_quiet(two, meanstructure = TRUE))
  fit_ml <- lavaan::sem(
    two,
    dat,
    meanstructure = TRUE,
    composites.cov = "free"
  )
  expect_equal(mode_x(fit_2), coef(fit_ml), tolerance = 0.02)

  # Under std.lv a composite keeps its marker scale, so C1 ~~ C2 stays a
  # covariance.
  fit_s <- fit_quiet(two, std.lv = TRUE)
  pt <- get_inlavaan_internal(fit_s)$partable
  expect_equal(pt$mat[pt$lhs == "C1" & pt$rhs == "C2"], "psi_cov")

  # The gradient includes the dependence of Var(C) on the weights: it agrees
  # with central differences of the log-posterior at the mode
  expect_lt(diagnostics(fit_2)[["grad_gap_max"]], 0.1)
})

test_that("Weights start from a rank-one moment estimate", {
  skip_lavaan_internals()
  ho <- "
    C1 <~ x1 + x2 + x3
    C2 <~ x4 + x5 + x6
    C3 <~ x7 + x8 + x9
    H =~ C1 + C2 + C3
  "
  fit0 <- lavaan::sem(ho, dat, do.fit = FALSE)
  pt <- inlavaanify_partable(
    fit0@ParTable,
    priors_for(),
    fit0@Data,
    fit0@Options
  )
  start <- composite_start_weights(pt, fit0@SampleStats, fit0@Data)
  c3 <- pt$op == "<~" & pt$lhs == "C3" & pt$free > 0
  # lavaan starts at 1, but the best C3 weights are negative
  expect_true(all(pt$parstart[c3] == 1))
  expect_true(all(start[c3] < 0))
  expect_equal(start[pt$free == 0], pt$parstart[pt$free == 0])

  # inlavaan() uses these starts, but keeps a start() of the user's
  pt_fit <- get_inlavaan_internal(fit)$partable
  w <- pt_fit$op == "<~" & pt_fit$free > 0
  expect_false(any(pt_fit$parstart[w] == 1))
  fit_s <- fit_quiet(sub("x2", "start(0.5)*x2", mod))
  pt_s <- get_inlavaan_internal(fit_s)$partable
  expect_equal(pt_s$parstart[pt_s$op == "<~" & pt_s$rhs == "x2"], 0.5)
})

test_that("A dp without a wmat entry uses the default weight prior", {
  skip_on_cran()
  dp <- priors_for()
  dp <- dp[names(dp) != "wmat"]
  fit_d <- fit_quiet(mod, dp = dp)
  pt <- get_inlavaan_internal(fit_d)$partable
  expect_equal(pt$prior[pt$op == "<~" & pt$free > 0], rep("normal(0,10)", 2))
})

test_that("Indicator covariances are free unless composites.cov fixes them", {
  pt <- get_inlavaan_internal(fit)$partable
  ind <- c("x1", "x2", "x3")
  t_rows <- pt$op == "~~" & pt$lhs %in% ind & pt$rhs %in% ind
  expect_true(all(pt$free[t_rows] > 0))
  pt_fix <- get_inlavaan_internal(fit_quiet(
    mod,
    composites.cov = "fixed"
  ))$partable
  expect_true(all(pt_fix$free[t_rows] == 0))
})

test_that("Two-level composites fit at either level", {
  skip_on_cran()
  mod_2l <- "
    level: 1
      Cw <~ y1 + y2 + y3
      y4 ~ Cw
    level: 2
      Cb <~ y1 + y2 + y3
      y4 ~ Cb
  "
  dat_2l <- lavaan::Demo.twolevel
  # The between-level weights are weakly identified by 200 clusters, which the
  # fit diagnostics flag
  fit_2l <- suppressWarnings(fit_quiet(mod_2l, dat_2l, cluster = "cluster"))
  fit_ml <- lavaan::sem(mod_2l, dat_2l, cluster = "cluster")
  within <- !grepl("\\.l2$", names(coef(fit_ml)))
  expect_equal(
    mode_x(fit_2l)[within],
    coef(fit_ml)[within],
    tolerance = 0.05
  )

  # The within-level composite has a zero mean whatever the weights, while the
  # between-level one has a posterior
  summ <- get_inlavaan_internal(fit_2l)$summary
  expect_false("Cw~1" %in% rownames(summ))
  expect_gt(summ["Cb~1.l2", "SD"], 0)
  expect_gt(summ["Cw~~Cw", "SD"], 0)

  scores <- suppressMessages(predict(fit_2l, level = 1, nsamp = 20))
  scores <- Reduce(`+`, scores) / length(scores)
  scores_ml <- suppressWarnings(lavaan::lavPredict(fit_ml, level = 1))
  expect_gt(cor(scores[, "Cw"], scores_ml), 0.99)
  expect_no_error(sampling(fit_2l, type = "latent", nsamp = 2))

  expect_error(
    fit_quiet(mod_2l, dat_2l, cluster = "cluster", composites.cov = "fixed"),
    "two-level"
  )
  expect_error(
    fit_quiet(
      paste(mod_2l, "y4 ~~ equal('Cb~~Cb.l2')*y4"),
      dat_2l,
      cluster = "cluster"
    ),
    "labels cannot be shared"
  )
})

test_that("Each composite needs a unit marker and its own indicators", {
  skip_on_cran()
  expect_error(
    fit_quiet("C <~ 2*x1 + x2 + x3\n x4 ~ C\n x5 ~ C"),
    "one weight fixed at 1"
  )
  expect_error(
    inlavaan(
      "C <~ x1 + x2 + x3\n x4 ~ C\n x5 ~ C\n x4 ~~ x4\n x5 ~~ x5",
      dat,
      model.type = "lavaan",
      silent = TRUE,
      test = "none",
      nsamp = NSAMP
    ),
    "one weight fixed at 1"
  )
  expect_no_error(fit_quiet("C <~ 1*x1 + 1*x2 + 1*x3\n x4 ~ C\n x5 ~ C"))
  expect_error(
    fit_quiet("C <~ x1 + x2 + 0*x3\n x4 ~ C\n x5 ~ C"),
    "cannot be fixed at 0"
  )
  expect_error(
    fit_quiet("C1 <~ x1 + x2 + x3\n C2 <~ x3 + x4 + x5\n x7 ~ C1 + C2"),
    "one composite only"
  )
  expect_error(
    fit_quiet(
      "C1 <~ x1 + x2 + x3\n C2 <~ x4 + x5 + x6\n x7 ~ C1 + C2\n x3 ~~ x4"
    ),
    "outside that composite"
  )
  expect_error(
    fit_quiet("C <~ x1 + x2 + x3\n F =~ x4 + x5 + x6\n F ~ C\n x3 ~~ x6"),
    "outside that composite"
  )
})

test_that("Freed composite variances and intercepts stop the fit", {
  skip_on_cran()
  expect_error(
    fit_quiet("C <~ x1 + x2 + x3\n x4 ~ C\n x5 ~ C\n C ~~ NA*C"),
    "cannot be free"
  )
  expect_error(
    fit_quiet("C <~ x1 + x2 + x3\n x4 ~ C\n C ~ NA*1", meanstructure = TRUE),
    "cannot be free"
  )
  expect_no_error(
    fit_quiet(
      "C <~ x1 + x2 + x3\n x4 ~ C\n C ~~ C\n C ~ 1",
      meanstructure = TRUE
    )
  )
})

test_that("Labels on derived composite rows cannot be shared or constrained", {
  skip_on_cran()
  expect_error(
    fit_quiet("C <~ x1 + x2 + x3\n C ~~ vc*C\n x4 ~ b4*C\n x5 ~ C\n vc == b4"),
    "labels cannot be shared"
  )
  expect_error(
    fit_quiet("C <~ x1 + x2 + x3\n C ~~ v*C\n x4 ~ C\n x5 ~ C\n x4 ~~ v*x4"),
    "labels cannot be shared"
  )
  # lavaan also ties rows through its default labels
  expect_error(
    fit_quiet("C <~ x1 + x2 + x3\n x4 ~ C\n x5 ~ C\n x4 ~~ equal('C~~C')*x4"),
    "labels cannot be shared"
  )
  expect_no_error(
    fit_quiet("C <~ x1 + w2*x2 + w3*x3\n x4 ~ C\n x5 ~ C\n w2 == w3")
  )
})

test_that("Latent means absorbed by composites stop the fit", {
  skip_on_cran()
  ho <- "
    C1 <~ x1 + x2 + x3
    C2 <~ x4 + x5 + x6
    C3 <~ x7 + x8 + x9
    H =~ C1 + C2 + C3
  "
  expect_error(
    fit_quiet(paste(ho, "H ~ 1"), meanstructure = TRUE),
    "composites absorb"
  )

  # Growth on composites: four waves of two indicators each
  set.seed(1)
  n <- 200
  i <- rnorm(n, 3)
  s <- rnorm(n, 0.5, 0.4)
  gdat <- as.data.frame(do.call(
    cbind,
    lapply(0:3, function(t) {
      comp <- i + t * s + rnorm(n, sd = 0.5)
      u <- rnorm(n)
      cbind(comp - u, u)
    })
  ))
  names(gdat) <- paste0("x", rep(1:4, each = 2), 1:2)
  gr <- "
    C1 <~ x11 + x12
    C2 <~ x21 + x22
    C3 <~ x31 + x32
    C4 <~ x41 + x42
    i =~ 1*C1 + 1*C2 + 1*C3 + 1*C4
    s =~ 0*C1 + 1*C2 + 2*C3 + 3*C4
  "
  expect_error(
    suppressWarnings(
      agrowth(gr, gdat, silent = TRUE, test = "none", nsamp = NSAMP)
    ),
    "agrowth"
  )
  expect_no_error(fit_quiet(gr, gdat, meanstructure = TRUE))

  # Two waves measured directly identify both growth means. With only the
  # first, the slope reaches it through a loading fixed at zero, so its mean
  # is still absorbed.
  gdat$y1 <- gdat$x11 + gdat$x12 + rnorm(n, sd = 0.3)
  gdat$y4 <- gdat$x41 + gdat$x42 + rnorm(n, sd = 0.3)
  mixed <- "
    C2 <~ x21 + x22
    C3 <~ x31 + x32
    i =~ 1*y1 + 1*C2 + 1*C3 + 1*y4
    s =~ 0*y1 + 1*C2 + 2*C3 + 3*y4
    y1 ~ 0*1
    y4 ~ 0*1
    i ~ 1
    s ~ 1
  "
  expect_no_error(fit_quiet(mixed, gdat, meanstructure = TRUE))
  one_wave <- "
    C2 <~ x21 + x22
    C3 <~ x31 + x32
    C4 <~ x41 + x42
    i =~ 1*y1 + 1*C2 + 1*C3 + 1*C4
    s =~ 0*y1 + 1*C2 + 2*C3 + 3*C4
    y1 ~ 0*1
    i ~ 1
    s ~ 1
  "
  expect_error(
    fit_quiet(one_wave, gdat, meanstructure = TRUE),
    "composites absorb"
  )
})

test_that("plot() draws derived rows and explains fixed ones", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  expect_no_error(plot(fit, params = "C~~C", use_ggplot = FALSE))
  expect_error(plot(fit, params = "C<~x1"), "fixed")
})

test_that("a multigroup composite with no marker weight names its group", {
  hs40_g <- hs40
  hs40_g$g <- rep(c("a", "b"), 20)
  expect_error(
    cheap_fit("c <~ NA*x1 + x2 + x3\n c ~ x4", hs40_g, group = "g", fun = asem),
    "in group 1"
  )
})

test_that("a latent mean that composites absorb hints at group.equal", {
  hs40_g <- hs40
  hs40_g$g <- rep(c("a", "b"), 20)
  expect_error(
    cheap_fit(
      "c1 <~ 1*x1 + x2 + x3\n c2 <~ 1*x4 + x5 + x6\n f =~ c1 + c2",
      hs40_g,
      group = "g",
      group.equal = "intercepts",
      meanstructure = TRUE,
      fun = asem
    ),
    "group.equal"
  )
})

test_that("model = NULL stops", {
  expect_error(cheap_fit(NULL))
})
