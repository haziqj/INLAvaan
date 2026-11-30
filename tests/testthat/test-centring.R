# A free intercept that a mean far from zero reaches through the coefficients
# is held at the implied mean of its variable inside the approximation (see
# R/centring.R). The tests below check which intercepts move, that the map
# inverts exactly, and that its chain rule matches differences.

centring_setup <- function(model, data, ...) {
  fit0 <- suppressWarnings(lavaan::sem(
    model,
    data,
    do.fit = FALSE,
    ceq.simple = TRUE,
    parser = "old",
    ...
  ))
  pt <- inlavaanify_partable(
    fit0@ParTable,
    priors_for(),
    fit0@Data,
    fit0@Options
  )
  spec <- centring_spec(pt, fit0@Model, fit0@Data)
  pt_raw <- pt
  attr(pt, "centring") <- spec
  list(pt = pt, pt_raw = pt_raw, fit0 = fit0, spec = spec)
}

centring_moved <- function(s) {
  s$pt$names[centring_summary_rows(s$pt)]
}

# A packed theta near the start, with coefficients away from zero
centring_theta <- function(s, seed = 1) {
  set.seed(seed)
  pt <- s$pt
  packed <- pt$free > 0L & !duplicated(pt$free)
  th <- pt$parstart[packed]
  is_coef <- pt$mat[packed] %in% c("lambda", "beta")
  th[is_coef] <- stats::runif(sum(is_coef), 0.3, 1.2)
  th + stats::rnorm(length(th), 0, 0.3)
}

centring_K <- function(s, m) {
  if (isTRUE(s$fit0@Model@ceq.simple.only)) {
    s$fit0@Model@ceq.simple.K
  } else {
    diag(m)
  }
}

hs <- na.omit(lavaan::HolzingerSwineford1939)
mimic <- "visual =~ x1 + x2 + x3; visual ~ ageyr + grade"

set.seed(20261130)
n_c <- 200
x_c <- stats::rnorm(n_c, 20, 2)
m_c <- 5 + 1.5 * x_c + stats::rnorm(n_c, 0, 2)
f_c <- 0.2 * m_c + stats::rnorm(n_c, 0, 0.8)
ind_c <- function(f, l, i) i + l * f + stats::rnorm(length(f), 0, 0.7)
dat_mf <- data.frame(
  x = x_c,
  m = m_c,
  y1 = ind_c(f_c, 1, 1),
  y2 = ind_c(f_c, 0.8, 2),
  y3 = ind_c(f_c, 1.2, 0)
)
mod_mf <- "f =~ y1 + y2 + y3\n f ~ m\n m ~ x"
f1_c <- stats::rnorm(n_c, 10, 1)
f2_c <- 0.6 * f1_c + stats::rnorm(n_c, 0, 0.7)
dat_chain <- data.frame(
  y1 = ind_c(f1_c, 1, 0),
  y2 = ind_c(f1_c, 0.8, 2),
  y3 = ind_c(f1_c, 1.2, 0),
  y4 = ind_c(f2_c, 1, 1),
  y5 = ind_c(f2_c, 0.7, 0.5),
  y6 = ind_c(f2_c, 1.1, 2)
)
mod_chain <- "
  f1 =~ y1 + y2 + y3
  f2 =~ y4 + y5 + y6
  y1 ~ 0*1
  f1 ~ 1
  f2 ~ f1
"
gi_c <- stats::rnorm(n_c, 50, 2)
gs_c <- stats::rnorm(n_c, 2, 0.5)
fd_c <- 0.3 * gi_c + stats::rnorm(n_c, 0, 0.8)
dat_growth <- data.frame(
  t1 = gi_c + stats::rnorm(n_c),
  t2 = gi_c + gs_c + stats::rnorm(n_c),
  t3 = gi_c + 2 * gs_c + stats::rnorm(n_c),
  t4 = gi_c + 3 * gs_c + stats::rnorm(n_c),
  z1 = ind_c(fd_c, 1, 1),
  z2 = ind_c(fd_c, 0.8, 2),
  z3 = ind_c(fd_c, 1.2, 0)
)
mod_growth <- "
  i =~ 1*t1 + 1*t2 + 1*t3 + 1*t4
  s =~ 0*t1 + 1*t2 + 2*t3 + 3*t4
  f =~ z1 + z2 + z3
  f ~ i
  t1 + t2 + t3 + t4 ~ 0*1
  i ~ 1
  s ~ 1
  i ~~ s
"
dat_mg_mf <- rbind(
  transform(dat_mf, g = "a"),
  transform(dat_mf, g = "b", x = x + 3, m = m + 4.5)
)

test_that("The rule moves the intercepts that a far mean reaches", {
  for (args in list(
    list(meanstructure = TRUE),
    list(meanstructure = TRUE, fixed.x = FALSE),
    list(meanstructure = TRUE, conditional.x = TRUE)
  )) {
    s <- do.call(centring_setup, c(list(mimic, hs), args))
    expect_identical(centring_moved(s), c("x1~1", "x2~1", "x3~1"))
  }
  s <- centring_setup(mod_mf, dat_mf, meanstructure = TRUE)
  expect_setequal(centring_moved(s), c("y1~1", "y2~1", "y3~1", "m~1"))
  s <- centring_setup(mod_chain, dat_chain, meanstructure = TRUE)
  expect_setequal(centring_moved(s), paste0("y", 2:6, "~1"))
  s <- centring_setup(mod_growth, dat_growth, meanstructure = TRUE)
  expect_setequal(centring_moved(s), paste0("z", 1:3, "~1"))
  # A variable on a feedback loop takes the shift but does not pass it on
  s <- centring_setup(
    "x1 ~ x2 + ageyr; x2 ~ x1 + grade; x3 ~ x2",
    hs,
    meanstructure = TRUE
  )
  expect_setequal(centring_moved(s), c("x1~1", "x2~1"))
})

test_that("The rule leaves models without the fault in raw coordinates", {
  cfa <- "visual =~ x1 + x2 + x3; textual =~ x4 + x5 + x6"
  expect_null(centring_setup(cfa, hs, meanstructure = TRUE)$spec)
  expect_null(
    centring_setup(
      cfa,
      hs,
      group = "school",
      group.equal = c("loadings", "intercepts")
    )$spec
  )
  expect_null(
    centring_setup(
      "level: 1\n fw =~ y1 + y2 + y3\n level: 2\n fb =~ y1 + y2 + y3",
      lavaan::Demo.twolevel,
      cluster = "cluster"
    )$spec
  )
  expect_null(
    centring_setup(
      "visual <~ x1 + x2 + x3; textual =~ x4 + x5 + x6; textual ~ visual",
      hs,
      meanstructure = TRUE
    )$spec
  )
  # Without a mean structure nothing moves
  expect_null(centring_setup(mimic, hs)$spec)
  # A class whose owner a source of the same class reaches would depend on
  # itself. With the rows in the other order the owner is m, and it is valid.
  dat_sl <- data.frame(x = x_c, m = m_c, y = 3 + 0.4 * m_c + stats::rnorm(n_c))
  s <- centring_setup(
    "y ~ a*1\n m ~ a*1\n m ~ x\n y ~ m",
    dat_sl,
    meanstructure = TRUE
  )
  expect_null(s$spec)
  s <- centring_setup(
    "m ~ a*1\n y ~ a*1\n m ~ x\n y ~ m",
    dat_sl,
    meanstructure = TRUE
  )
  expect_identical(centring_moved(s), "a")
})

test_that("centre_theta() inverts the shift in pars_to_x()", {
  cases <- list(
    list(mimic, hs, list(meanstructure = TRUE)),
    list(mod_mf, dat_mf, list(meanstructure = TRUE)),
    list(
      mod_mf,
      dat_mg_mf,
      list(group = "g", group.equal = c("loadings", "intercepts"))
    )
  )
  for (cs in cases) {
    s <- do.call(centring_setup, c(cs[1:2], cs[[3]]))
    expect_false(is.null(s$spec))
    thp <- centring_theta(s)
    K <- centring_K(s, length(thp))
    th <- as.numeric(K %*% thp)
    th_c <- centre_theta(th, s$pt)
    expect_false(isTRUE(all.equal(th_c, th)))
    expect_equal(
      as.numeric(pars_to_x(th_c, s$pt)),
      as.numeric(pars_to_x(th, s$pt_raw)),
      tolerance = 1e-12
    )
    expect_equal(
      centre_packed(thp, s$pt, if (ncol(K) < nrow(K)) K),
      th_c[!duplicated(s$pt$free[s$pt$free > 0L])]
    )
  }
})

test_that("A centred coordinate is the implied mean of its variable", {
  for (cs in list(list(mod_mf, dat_mf), list(mod_chain, dat_chain))) {
    s <- centring_setup(cs[[1]], cs[[2]], meanstructure = TRUE)
    th <- centring_theta(s)
    th_c <- centre_theta(th, s$pt)
    x <- as.numeric(pars_to_x(th, s$pt_raw))
    implied <- lavaan::lav_model_implied(
      lavaan::lav_model_set_parameters(s$fit0@Model, x)
    )
    mu <- stats::setNames(
      as.numeric(implied$mean[[1L]]),
      s$fit0@Model@dimNames[[1L]][[1L]]
    )
    rows <- centring_summary_rows(s$pt)
    thidx <- match(rows, which(s$pt$free > 0L))
    expect_equal(
      th_c[thidx],
      unname(mu[s$pt$lhs[rows]]),
      tolerance = 1e-12
    )
  }
})

test_that("The chain rule of the shift matches differences", {
  airq <- "Ozone ~ Solar.R + Temp + Wind; Temp ~ Wind"
  cases <- list(
    list(mimic, hs, list(meanstructure = TRUE, fixed.x = FALSE)),
    list(
      airq,
      airquality,
      list(meanstructure = TRUE, fixed.x = FALSE, missing = "ml")
    ),
    list(
      mod_mf,
      dat_mg_mf,
      list(group = "g", group.equal = c("loadings", "intercepts"))
    )
  )
  for (cs in cases) {
    s <- do.call(centring_setup, c(cs[1:2], cs[[3]]))
    pt <- s$pt
    map <- pars_to_x_map(pt)
    thp <- centring_theta(s)
    K <- centring_K(s, length(thp))
    set.seed(2)
    w <- stats::rnorm(length(map$free_rows))
    unpack <- pt$free[map$free_rows]
    L <- function(tp) {
      sum(w * as.numeric(pars_to_x(as.numeric(K %*% tp), pt, map))[unpack])
    }
    th <- as.numeric(K %*% thp)
    x <- pars_to_x(th, pt, map)
    grad <- as.numeric(pars_chain_rule(w, th, x, pt, map) %*% K)
    num <- vapply(
      seq_along(thp),
      function(i) {
        e <- replace(numeric(length(thp)), i, 1e-6)
        (L(thp + e) - L(thp - e)) / 2e-6
      },
      numeric(1)
    )
    expect_equal(grad, num, tolerance = 1e-6)

    # The chain rule of the casewise scores of loo()
    cache <- loo_grad_cache(thp, s$fit0@Model, pt)
    if (ncol(K) == nrow(K)) {
      cache$K <- NULL
    }
    expect_equal(
      as.numeric(loo_chain_rule(matrix(w, 1L), cache)),
      num,
      tolerance = 1e-6
    )
  }
  # The covariance rows take the rounds of the chain rule in the first two
  for (cs in cases[1:2]) {
    s <- do.call(centring_setup, c(cs[1:2], cs[[3]]))
    expect_false(is.null(pars_to_x_map(s$pt)$jcb_rounds))
  }
})
