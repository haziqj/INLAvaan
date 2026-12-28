dat <- lavaan::HolzingerSwineford1939
mod <- "
    visual  =~ x1 + x2 + x3
    textual =~ x4 + x5 + x6
    speed   =~ x7 + x8 + x9
  "
NSAMP <- 3

test_that("Setting dp argument", {
  skip_on_cran()
  DP <- priors_for(theta = "gamma(1,1)", psi = "gamma(1,1)")
  fit <- asem(
    mod,
    dat,
    dp = DP,
    silent = TRUE,
    nsamp = NSAMP
  )
  pt <- lavaan::partable(fit)
  where_theta_var <- grep("theta_var", pt$mat)
  expect_true(all(pt$prior[where_theta_var] == "gamma(1,1)"))
  where_psi_var <- grep("psi_var", pt$mat)
  expect_true(all(pt$prior[where_psi_var] == "gamma(1,1)"))
})

test_that("Straight from textual model", {
  skip_on_cran()
  mod <- "
    visual  =~ x1 + prior('normal(1,2)')*x2 + x3
    textual =~ x4 + x5 + prior('normal(3,1.5)')*x6
    speed   =~ x7 + x8 + x9

    x1 ~~ prior('gamma(3,3)')*x1
  "

  expect_no_error({
    fit <- asem(
      mod,
      dat,
      silent = TRUE,
      nsamp = NSAMP
    )
  })
  expect_no_error(out <- capture.output(summary(fit)))

  pt <- lavaan::partable(fit)
  expect_true(pt$prior[grep("visual=~x2", pt$names)] == "normal(1,2)")
  expect_true(pt$prior[grep("textual=~x6", pt$names)] == "normal(3,1.5)")
  expect_true(pt$prior[grep("x1~~x1", pt$names)] == "gamma(3,3)")

  fit_inlv <- get_inlavaan_internal(fit)
  pt <- fit_inlv$partable
  idx <- which(
    pt$names %in% c("visual=~x2", "textual=~x6", "x1~~x1", "textual~~textual")
  )
  short_pt <- lapply(pt, function(x) x[idx])
  short_pt$free <- 1:4

  res <- prior_logdens_vectorized(
    c(2, 4, 1, 1),
    prepare_priors_for_optim(short_pt),
    debug = TRUE
  )

  # Check log densities
  expect_equal(
    as.numeric(res$lp),
    c(
      dnorm(2, 1, 2, log = TRUE),
      dnorm(4, 3, 1.5, log = TRUE),
      dgamma(exp(1), 3, 3, log = TRUE),
      dgamma(exp(1 / 2), 1, 0.5, log = TRUE)
    )
  )

  # Check jacobians
  expect_equal(
    as.numeric(res$ljcb),
    c(
      0, # log(abs(1))
      0, # log(abs(1))
      log(abs(exp(1))), # t = log x  ---> log(abs(d/dt e^t))
      log(abs(0.5 * exp(1 / 2))) # t = log(sqrt(x)) ---> log(abs(0.5 exp^{t/2}))
    )
  )
})

test_that("Inline priors work with a label and on an intercept", {
  mod <- "
    visual =~ x1 + prior('normal(1,2)')*x2 + x3
    textual =~ x4 + x5 + lab*prior(\"normal(3,1.5)\")*x6
    x1 ~~ prior('gamma(3,3)')*x1
    x2 ~ prior('normal(0,.5)')*1
  "
  fit <- asem(
    mod,
    dat,
    silent = TRUE,
    nsamp = NSAMP,
    test = "none",
    marginal_method = "gaussian",
    vb_correction = FALSE
  )
  pt <- lavaan::partable(fit)
  prior_of <- function(lhs, op, rhs) {
    pt$prior[pt$lhs == lhs & pt$op == op & pt$rhs == rhs]
  }
  expect_equal(prior_of("visual", "=~", "x2"), "normal(1,2)")
  expect_equal(prior_of("textual", "=~", "x6"), "normal(3,1.5)")
  expect_equal(prior_of("x1", "~~", "x1"), "gamma(3,3)")
  expect_equal(prior_of("x2", "~1", ""), "normal(0,.5)")
  expect_equal(pt$label[pt$lhs == "textual" & pt$rhs == "x6"], "lab")
})

test_that("Inline priors on latent variances reach the fit of a SEM", {
  mod <- "
    ind60 =~ x1 + x2 + x3
    dem60 =~ y1 + y2 + y3
    dem65 =~ y5 + y6 + y7 + y8
    dem60 ~ ind60
    dem65 ~ ind60 + dem60
    y1 ~~ y5
    y2 ~~ y4 + y6
    y3 ~~ y7
    y4 ~~ y8
    y6 ~~ y8
    dem60 =~ 1.5*y4
    ind60 ~~ prior('gamma(1, 1)')*ind60
    dem60 ~~ prior('gamma(2, 1)')*dem60
    dem65 ~~ prior('gamma(1,.5)')*dem65
  "
  fit <- asem(
    mod,
    lavaan::PoliticalDemocracy,
    silent = TRUE,
    nsamp = NSAMP,
    test = "none",
    marginal_method = "gaussian",
    vb_correction = FALSE
  )
  pt <- lavaan::partable(fit)
  var_prior <- function(lv) {
    pt$prior[pt$lhs == lv & pt$op == "~~" & pt$rhs == lv]
  }
  # The parameter table keeps a prior without its spaces
  expect_equal(var_prior("ind60"), "gamma(1,1)")
  expect_equal(var_prior("dem60"), "gamma(2,1)")
  expect_equal(var_prior("dem65"), "gamma(1,.5)")
  expect_true(all(is.finite(coef(fit))))
})

## ---- TESTS FOR NEW VECTORISED LOG PRIOR AND GRADIENT ------------------------

get_test_objects <- function(model, data, group = NULL, group.equal = "") {
  # 1. Fit standard lavaan to get data structures
  lav_fit <- lavaan::cfa(
    model,
    data = data,
    group = group,
    group.equal = group.equal,
    se = "none", # Speed up
    do.fit = FALSE # We only need the setup
  )

  # 2. Run inlavaanify (assuming it is exported or available in namespace)
  pt <- inlavaanify_partable(
    pt = lavaan::parTable(lav_fit),
    lavdata = lav_fit@Data,
    lavoptions = lav_fit@Options
  )

  # 3. Create the Cache
  cache <- prepare_priors_for_optim(pt)

  # 4. Generate Random Theta (Validation Vector)
  # Size is the maximum integer in the 'free' column
  n_theta <- max(pt$free, na.rm = TRUE)
  set.seed(42) # Reproducibility
  theta <- rnorm(n_theta)

  list(pt = pt, cache = cache, theta = theta)
}

test_that("Vectorized vs Old: Standard Single-Group CFA", {
  skip_lavaan_internals()
  # Setup
  dat <- lavaan::HolzingerSwineford1939
  mod <- "
    visual  =~ x1 + x2 + x3
    textual =~ x4 + x5 + x6
  "
  obj <- get_test_objects(mod, dat)

  # --- LOG DENSITY TEST ---
  new_dens <- prior_logdens_vectorized(obj$theta, obj$cache)
  expect_true(is.finite(new_dens), info = "Log-density should be finite")

  # --- GRADIENT TEST (against numerical finite differences) ---
  new_grad <- prior_grad_vectorized(obj$theta, obj$cache)
  h <- 1e-5
  num_grad <- sapply(seq_along(obj$theta), function(i) {
    tp <- obj$theta
    tp[i] <- tp[i] + h
    tm <- obj$theta
    tm[i] <- tm[i] - h
    (prior_logdens_vectorized(tp, obj$cache) -
      prior_logdens_vectorized(tm, obj$cache)) /
      (2 * h)
  })
  # Accumulate cache-indexed grad back to full theta-length vector
  full_grad <- numeric(length(obj$theta))
  full_grad[obj$cache$free_id] <- new_grad

  expect_equal(
    full_grad,
    num_grad,
    tolerance = 1e-4,
    info = "Gradient should match finite differences in single-group models"
  )
})

test_that("Vectorized vs Old: Multi-Group with Equality Constraints", {
  skip_lavaan_internals()
  # This is the critical test for the indexing bug
  dat <- lavaan::HolzingerSwineford1939
  mod <- "
    visual  =~ x1 + x2
    textual =~ x4 + x5
  "

  # Create object with equality constraints
  obj <- get_test_objects(
    mod,
    dat,
    group = "school",
    group.equal = "loadings"
  )

  # --- LOG DENSITY TEST ---
  new_dens <- prior_logdens_vectorized(obj$theta, obj$cache)
  expect_true(is.finite(new_dens), info = "Log-density should be finite")

  # --- GRADIENT TEST (against numerical finite differences) ---
  new_grad <- prior_grad_vectorized(obj$theta, obj$cache)
  h <- 1e-5
  num_grad <- sapply(seq_along(obj$theta), function(i) {
    tp <- obj$theta
    tp[i] <- tp[i] + h
    tm <- obj$theta
    tm[i] <- tm[i] - h
    (prior_logdens_vectorized(tp, obj$cache) -
      prior_logdens_vectorized(tm, obj$cache)) /
      (2 * h)
  })
  # Accumulate cache-indexed grad back to full theta-length vector
  full_grad <- numeric(length(obj$theta))
  full_grad[obj$cache$free_id] <- new_grad

  expect_equal(
    full_grad,
    num_grad,
    tolerance = 1e-4,
    info = "Gradient should match finite differences even with equality constraints"
  )
})

test_that("Vectorized version handles different Prior Types correctly", {
  # Mock a pt with Normal, Gamma, and Beta to ensure coverage
  # We construct a fake cache manually to test the math isolated from the parser

  # 3 params: 1=Normal, 2=Gamma[sd], 3=Beta
  theta <- c(0.5, 0.5, 0.0) # Arbitrary values

  cache <- list(
    free_id = c(1L, 2L, 3L),
    # Identity, Exp, Tanh
    trans_type = c(0L, 1L, 2L),
    # Normal, Gamma, Beta
    prior_type = c(1L, 2L, 3L),
    p1 = c(0, 1, 1), # mu, shape, alpha
    p2 = c(1, 0.5, 1), # sd, rate, beta
    # The prior on the variance is on its square root
    power = c(1, 0.5, 1),
    prior_names = c("norm", "gam", "beta")
  )

  # Calculate New
  res_grad <- prior_grad_vectorized(theta, cache)

  # We expect a result vector of length 3
  expect_equal(length(res_grad), 3)
  expect_true(all(is.finite(res_grad)))
})

test_that("Beta prior gradient with tanh transform matches numerical", {
  # Regression test: non-trivial Beta(5,5) on correlation with tanh transform
  # Previously the gradient was off by a factor of 2
  cache <- list(
    free_id = 1L,
    trans_type = 2L, # tanh (correlation)
    prior_type = 3L, # beta
    p1 = 5, # beta(5,5)
    p2 = 5,
    prior_names = "rho"
  )

  h <- 1e-7
  for (th in c(-0.8, -0.3, 0.0, 0.3, 0.8)) {
    ag <- as.numeric(prior_grad_vectorized(th, cache))
    ng <- (prior_logdens_vectorized(th + h, cache) -
      prior_logdens_vectorized(th - h, cache)) /
      (2 * h)
    expect_equal(
      ag,
      ng,
      tolerance = 1e-5,
      info = paste0("Beta(5,5) tanh gradient at theta=", th)
    )
  }

  # Also test asymmetric Beta(2,8)
  cache$p1 <- 2
  cache$p2 <- 8
  for (th in c(-0.5, 0.0, 0.5)) {
    ag <- as.numeric(prior_grad_vectorized(th, cache))
    ng <- (prior_logdens_vectorized(th + h, cache) -
      prior_logdens_vectorized(th - h, cache)) /
      (2 * h)
    expect_equal(
      ag,
      ng,
      tolerance = 1e-5,
      info = paste0("Beta(2,8) tanh gradient at theta=", th)
    )
  }
})

test_that("dbeta_box with log = TRUE returns log-density", {
  x <- seq(0, 100, length.out = 20)
  ld <- dbeta_box(x, shape1 = 2, shape2 = 5, a = 0, b = 100, log = TRUE)
  nld <- dbeta_box(x, shape1 = 2, shape2 = 5, a = 0, b = 100, log = FALSE)
  expect_equal(ld, log(nld))
  expect_true(all(is.finite(ld[x > 0 & x < 100])))
})

test_that("dbeta_box stops when b <= a", {
  expect_error(
    dbeta_box(0.5, shape1 = 1, shape2 = 1, a = 1, b = 0),
    "Require finite scalars with b > a"
  )
  expect_error(
    dbeta_box(0.5, shape1 = 1, shape2 = 1, a = 0, b = 0),
    "Require finite scalars with b > a"
  )
})

test_that("A prior string that does not parse stops with an error naming it", {
  mod_bad <- "
    visual  =~ x1 + x2 + x3
    visual ~~ prior('gama(1,1)')*visual
    x1 ~~ prior('normal(0)')*x1
  "
  expect_error(
    acfa(mod_bad, dat, silent = TRUE, nsamp = NSAMP),
    class = "inlavaan_prior_parse"
  )
  err <- tryCatch(
    acfa(mod_bad, dat, silent = TRUE, nsamp = NSAMP),
    error = function(e) conditionMessage(e)
  )
  expect_match(err, "visual~~visual", fixed = TRUE)
  expect_match(err, "gama(1,1)", fixed = TRUE)
  expect_match(err, "normal(0)", fixed = TRUE)
})

test_that("Valid prior strings pass the check", {
  expect_no_error(check_prior_strings(
    c(
      "normal(0,10)",
      "normal(-1, +2.5)",
      "gamma(1,.5)[sd]",
      "gamma(1e-3, 2) [prec]",
      "beta(1,1)"
    ),
    paste0("p", 1:5)
  ))
})

test_that("A beta prior on a variance stops with an error naming it", {
  for (prior in c("beta(2,2)", "beta(2,2)[sd]")) {
    mod_bad <- paste0(mod, "\n visual ~~ prior('", prior, "')*visual")
    expect_error(
      acfa(mod_bad, dat, silent = TRUE, nsamp = NSAMP),
      class = "inlavaan_prior_scale"
    )
  }
  # The fit stops before the optimisation, with or without the priors
  err <- tryCatch(
    acfa(
      mod_bad,
      dat,
      silent = TRUE,
      nsamp = NSAMP,
      control = inlavaan_control(add_priors = FALSE)
    ),
    error = function(e) e
  )
  expect_s3_class(err, "inlavaan_prior_scale")
  expect_match(
    conditionMessage(err),
    "visual~~visual: beta(2,2)[sd]",
    fixed = TRUE
  )
  expect_error(
    acfa(mod, dat, dp = priors_for(theta = "beta(1,1)"), silent = TRUE),
    class = "inlavaan_prior_scale"
  )
})

test_that("A scale qualifier on a parameter that is no variance stops", {
  skip_lavaan_internals()
  mod_bad <- "
    visual  =~ x1 + prior('normal(0,1)[sd]')*x2 + x3
    textual =~ x4 + x5 + x6
  "
  err <- tryCatch(
    acfa(mod_bad, dat, silent = TRUE, nsamp = NSAMP),
    error = function(e) e
  )
  expect_s3_class(err, "inlavaan_prior_scale")
  expect_match(
    conditionMessage(err),
    "visual=~x2: normal(0,1)[sd]",
    fixed = TRUE
  )

  # Every class of row that is not a variance, with each qualifier
  mod_rows <- "
    visual  =~ x1 + x2 + x3
    textual =~ x4 + x5 + x6
    textual ~ visual
    x1 ~ 1
    x4 ~~ x5
  "
  pt <- get_test_objects(mod_rows, dat)$pt
  rows <- c("visual=~x3", "textual~visual", "x1~1", "x4~~x5")
  expect_setequal(
    pt$mat[match(rows, pt$names)],
    c("lambda", "beta", "nu", "theta_cov")
  )
  for (row in rows) {
    for (qualifier in c("[var]", "[sd]", "[prec]")) {
      pt_bad <- pt
      i <- which(pt$names == row)
      pt_bad$prior[i] <- paste0(pt$prior[i], qualifier)
      expect_error(
        prepare_priors_for_optim(pt_bad),
        class = "inlavaan_prior_scale"
      )
    }
  }

  # The classes that this model does not have, in a table made by hand
  mats <- c("alpha", "tau", "wmat", "psi_cov", "psi_cor", "theta_cor")
  pt_hand <- list(
    prior = rep("normal(0,1)", length(mats)),
    free = seq_along(mats),
    mat = mats,
    names = mats
  )
  expect_no_error(prepare_priors_for_optim(pt_hand))
  for (i in seq_along(mats)) {
    pt_bad <- pt_hand
    pt_bad$prior[i] <- "normal(0,1)[sd]"
    expect_error(
      prepare_priors_for_optim(pt_bad),
      class = "inlavaan_prior_scale"
    )
  }
})

test_that("[var] puts the prior on the variance, as no qualifier does", {
  skip_on_cran()
  fit_with <- function(prior) {
    mod_p <- paste0(mod, "\n visual ~~ prior('", prior, "')*visual")
    set.seed(1)
    asem(mod_p, dat, silent = TRUE, nsamp = NSAMP, test = "none")
  }
  suppressMessages(fit_plain <- fit_with("gamma(2,1)"))
  fit_var <- fit_with("gamma(2,1)[var]")
  fit_sd <- fit_with("gamma(2,1)[sd]")
  fit_prec <- fit_with("gamma(2,1)[prec]")
  expect_equal(coef(fit_var), coef(fit_plain))
  expect_false(isTRUE(all.equal(coef(fit_var), coef(fit_sd))))
  expect_false(isTRUE(all.equal(coef(fit_var), coef(fit_prec))))

  # The prior density on the variance is the gamma density itself
  pt <- get_inlavaan_internal(fit_var)$partable
  i <- which(pt$names == "visual~~visual")
  short_pt <- lapply(pt, function(x) x[i])
  short_pt$free <- 1L
  cache <- prepare_priors_for_optim(short_pt)
  v <- 0.7
  lp <- prior_logdens_vectorized(log(v), cache)
  # On theta = log(v), the log Jacobian is log(v)
  expect_equal(
    lp,
    dgamma(v, shape = 2, rate = 1, log = TRUE) + log(v),
    tolerance = 1e-8
  )

  # Prior draws read [var] too
  s <- sampling(fit_var, type = "lavaan", nsamp = 5, prior = TRUE)
  expect_false(anyNA(as.matrix(s)))

  # A draw of the precision is turned into a variance. A gamma(2,1) precision
  # has median 1.678, so the variance has median 1 / 1.678.
  set.seed(36)
  s <- sampling(fit_prec, type = "lavaan", nsamp = 2000, prior = TRUE)
  expect_equal(
    median(s[, "visual~~visual"]),
    1 / qgamma(0.5, 2, 1),
    tolerance = 0.1
  )

  # A fit saved by an older version can hold a prior that is now refused
  int <- get_inlavaan_internal(fit_var)
  bad_priors <- c(
    "visual~~visual" = "beta(2,2)",
    "visual=~x2" = "normal(0,1)[sd]"
  )
  for (row in names(bad_priors)) {
    int_bad <- int
    int_bad$partable$prior[int$partable$names == row] <- bad_priors[[row]]
    expect_error(
      sample_params_prior(int_bad, 5),
      class = "inlavaan_prior_scale"
    )
  }
})

# The cache of priors on variances, one free parameter for each prior
variance_prior_cache <- function(priors) {
  n <- length(priors)
  prepare_priors_for_optim(list(
    prior = priors,
    free = seq_len(n),
    mat = rep("psi_var", n),
    names = paste0("v", seq_len(n))
  ))
}
VAR_PRIORS <- as.vector(outer(
  c("normal(0,1)", "normal(0.5,1.2)", "gamma(2,1.5)"),
  c("", "[var]", "[sd]", "[prec]"),
  paste0
))

test_that("Each family takes each scale on a variance: gradient", {
  cache <- variance_prior_cache(VAR_PRIORS)
  logdens_each <- function(theta) {
    res <- prior_logdens_vectorized(theta, cache, debug = TRUE)
    as.numeric(res$lp + res$ljcb)
  }
  h <- 1e-5
  set.seed(36)
  for (theta in list(rep(-1.5, 12), rep(0.3, 12), rnorm(12))) {
    num_grad <- (logdens_each(theta + h) - logdens_each(theta - h)) / (2 * h)
    expect_equal(
      as.numeric(prior_grad_vectorized(theta, cache)),
      num_grad,
      tolerance = 1e-6
    )
  }
})

test_that("A gamma prior on a variance has a finite gradient in the tails", {
  # Where u underflows to zero, the gradient c * (a - b * u) is c * a
  cache <- variance_prior_cache(
    c("gamma(1,1)", "gamma(1,.5)[sd]", "gamma(1,1)[prec]", "gamma(2,1)")
  )
  expect_identical(
    as.numeric(prior_grad_vectorized(c(-800, -1500, 800, -800), cache)),
    c(1, 0.5, -1, 2)
  )
})

test_that("Each family takes each scale on a variance: proper density", {
  # The integral over theta is 1 only if the Jacobian of the scale and the
  # truncation constant of the normal are both right.
  for (prior in VAR_PRIORS) {
    cache <- variance_prior_cache(prior)
    dens <- function(theta) {
      vapply(
        theta,
        function(th) exp(prior_logdens_vectorized(th, cache)),
        numeric(1)
      )
    }
    mass <- integrate(dens, -Inf, 0, rel.tol = 1e-10)$value +
      integrate(dens, 0, Inf, rel.tol = 1e-10)$value
    expect_equal(mass, 1, tolerance = 1e-6, info = prior)
  }
})

test_that("normal(0,1)[sd] on a variance is a half-normal on the sd", {
  cache <- variance_prior_cache(c("normal(0,1)[sd]", "normal(0,1)[var]"))
  v <- 0.7
  res <- prior_logdens_vectorized(rep(log(v), 2), cache, debug = TRUE)
  # The density of the standard deviation is twice the normal density, and the
  # Jacobian of log(v) -> sqrt(v) is sqrt(v) / 2.
  expect_equal(
    as.numeric(res$lp + res$ljcb),
    c(
      log(2) + dnorm(sqrt(v), log = TRUE) + log(sqrt(v) / 2),
      log(2) + dnorm(v, log = TRUE) + log(v)
    ),
    tolerance = 1e-12
  )

  # The fit reads the qualifier
  fit_with <- function(prior) {
    set.seed(1)
    acfa(
      "visual =~ x1 + x2 + x3",
      dat,
      dp = priors_for(theta = prior),
      silent = TRUE,
      nsamp = NSAMP,
      test = "none"
    )
  }
  fit_sd <- fit_with("normal(0,1)[sd]")
  fit_var <- fit_with("normal(0,1)[var]")
  expect_false(isTRUE(all.equal(coef(fit_sd), coef(fit_var))))

  # Prior draws of the residual variances are positive, and each is on the scale
  # of its prior. The median of a half-normal is qnorm(0.75).
  resid <- paste0("x", 1:3, "~~x", 1:3)
  set.seed(36)
  v_sd <- sampling(fit_sd, type = "lavaan", nsamp = 2000, prior = TRUE)[, resid]
  v_var <- sampling(fit_var, type = "lavaan", nsamp = 2000, prior = TRUE)[,
    resid
  ]
  expect_true(all(is.finite(v_sd) & v_sd > 0))
  expect_true(all(is.finite(v_var) & v_var > 0))
  expect_equal(median(sqrt(v_sd)), qnorm(0.75), tolerance = 0.05)
  expect_equal(median(v_var), qnorm(0.75), tolerance = 0.05)
})

test_that("rnorm_positive() draws from the normal truncated at zero", {
  # A draw inverts the upper tail, so its upper tail probability within the
  # truncated normal is the uniform draw itself.
  set.seed(36)
  u <- rnorm_positive(200, 0.5, 1.2)
  set.seed(36)
  p <- runif(200)
  expect_true(all(u > 0))
  expect_equal(
    pnorm(u, 0.5, 1.2, lower.tail = FALSE) / pnorm(0.5 / 1.2),
    p,
    tolerance = 1e-10
  )

  # Almost no mass above zero, or almost all of it
  for (mean in c(-300, -40, 40)) {
    u <- rnorm_positive(200, mean, 1)
    expect_true(all(is.finite(u) & u > 0))
  }

  # Where the sum cancels, the floor keeps the square of a draw positive
  set.seed(36)
  u <- rnorm_positive(2000, -1e8, 1)
  expect_true(all(u^2 > 0 & is.finite(1 / u)))
})

test_that("An unqualified gamma prior on a variance is flagged once", {
  skip_on_cran()
  old <- inlavaan_once$gamma_variance_scale
  on.exit(inlavaan_once$gamma_variance_scale <- old, add = TRUE)
  inlavaan_once$gamma_variance_scale <- NULL

  fit_with <- function(prior) {
    mod_p <- paste0(mod, "\n visual ~~ prior('", prior, "')*visual")
    muffle_messages_except(
      asem(mod_p, dat, nsamp = NSAMP, test = "none"),
      class = "inlavaan_gamma_variance_scale"
    )
  }
  expect_no_message(
    fit_with("gamma(2,1)[var]"),
    class = "inlavaan_gamma_variance_scale"
  )
  expect_no_message(
    fit_with("gamma(2,1)[sd]"),
    class = "inlavaan_gamma_variance_scale"
  )
  expect_message(
    fit_with("gamma(2,1)"),
    class = "inlavaan_gamma_variance_scale"
  )
  expect_no_message(
    fit_with("gamma(2,1)"),
    class = "inlavaan_gamma_variance_scale"
  )
})

test_that("A prior cache gives the same numbers with and without its index", {
  skip_lavaan_internals()
  mod <- "
    visual  =~ x1 + x2 + x3
    textual =~ x4 + x5 + x6
  "
  obj <- get_test_objects(mod, lavaan::HolzingerSwineford1939)
  # Every family and qualifier: normal loadings, gamma on the sd, on the
  # variance and on the precision, and a beta on the correlation
  pt <- obj$pt
  pt$prior[pt$lhs == "x1" & pt$op == "~~"] <- "gamma(2,1)"
  pt$prior[pt$lhs == "x2" & pt$op == "~~"] <- "gamma(1,1)[prec]"
  pt$prior[pt$lhs == "visual" & pt$rhs == "textual"] <- "beta(2,2)"
  cache <- prepare_priors_for_optim(pt)
  expect_identical(
    lengths(cache$index[c("var", "tanh", "norm", "gam", "beta")]),
    c(
      var = 8L,
      tanh = 1L,
      norm = 4L,
      gam = 8L,
      beta = 1L
    )
  )
  # Six priors on the standard deviation, one on the variance and one on the
  # precision.
  expect_identical(sort(cache$index$var_power), c(-1, rep(0.5, 6), 1))

  bare <- cache
  bare$index <- NULL
  expect_identical(
    prior_logdens_vectorized(obj$theta, cache),
    prior_logdens_vectorized(obj$theta, bare)
  )
  expect_identical(
    prior_grad_vectorized(obj$theta, cache),
    prior_grad_vectorized(obj$theta, bare)
  )
})

test_that("dp must be a named vector", {
  expect_error(cheap_fit(hs40_mod, dp = c(1, 2)), "named vector")
})

test_that("a fixed intercept fits without the saturated-mean shortcut", {
  fit_int <- cheap_fit(
    "visual =~ x1 + x2 + x3\n x1 ~ 0*1",
    meanstructure = TRUE
  )
  pe <- parameterestimates(fit_int)
  expect_equal(pe$est[pe$lhs == "x1" & pe$op == "~1"], 0)
})
