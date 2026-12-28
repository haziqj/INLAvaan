# The extended CPC map of the correlation blocks (see R/cor-map.R). The tests
# check the map of one block (PD for every coordinate, the inverse, the log
# Jacobian and the reverse-mode gradient), which blocks a parameter table
# gives, the chain rule of pars_to_x(), and the fits under both maps.

## ----- Helpers ------------------------------------------------------------------

# A block of d variables with the free pairs in the rows of `pairs` (i > j)
cor_block <- function(d, pairs) {
  ord <- order(pairs[, 2], pairs[, 1])
  cor_block_setup(d, pairs[ord, 1], pairs[ord, 2])
}

cor_patterns <- function() {
  dense <- t(utils::combn(5, 2))[, 2:1]
  list(
    dense5 = cor_block(5, dense),
    # A 4-cycle, which is not chordal, as in the political democracy model
    ring4 = cor_block(4, rbind(c(2, 1), c(3, 2), c(4, 3), c(4, 1))),
    # A 6-cycle with one chord, also not chordal
    ring6 = cor_block(
      6,
      rbind(c(2, 1), c(3, 2), c(4, 3), c(5, 4), c(6, 5), c(6, 1), c(5, 2))
    ),
    star = cor_block(4, rbind(c(2, 1), c(3, 1), c(4, 1)))
  )
}

block_matrix <- function(rho, b) {
  R <- diag(b$d)
  R[cbind(b$fi, b$fj)] <- rho[b$vis]
  R[cbind(b$fj, b$fi)] <- rho[b$vis]
  R
}

num_grad <- function(f, x, h = 1e-6) {
  vapply(
    seq_along(x),
    function(i) {
      e <- numeric(length(x))
      e[i] <- h
      (f(x + e) - f(x - e)) / (2 * h)
    },
    numeric(1)
  )
}

# Reads slots of a lavaan object, so its tests skip on CRAN
cor_setup <- function(model, data, ...) {
  fit0 <- suppressWarnings(lavaan::sem(
    model,
    data,
    do.fit = FALSE,
    ceq.simple = TRUE,
    parser = "old",
    ...
  ))
  inlavaanify_partable(fit0@ParTable, priors_for(), fit0@Data, fit0@Options)
}

hs_model <- "
  visual  =~ x1 + x2 + x3
  textual =~ x4 + x5 + x6
  speed   =~ x7 + x8 + x9
"

## ----- One block --------------------------------------------------------------

test_that("the map of a block is PD with exact zeros for every coordinate", {
  set.seed(1)
  for (b in cor_patterns()) {
    for (scale in c(0.5, 3, 40)) {
      st <- cor_block_fwd(stats::rnorm(b$m, 0, scale), b)
      R <- block_matrix(st$rho, b)
      expect_true(all(is.finite(st$rho)))
      expect_true(is.finite(st$ldj))
      # Coordinates of scale 3 reach tanh(9), where the smallest eigenvalue
      # is zero to rounding in any order of the block. The rounding is about
      # 1e-15, and the bound leaves room for another LAPACK.
      if (scale < 3) {
        expect_gt(min(eigen(R, symmetric = TRUE)$values), 0)
      } else if (scale < 40) {
        expect_gt(min(eigen(R, symmetric = TRUE)$values), -1e-8)
      }
      # The pairs that are not free are exact zeros of the implied matrix, up
      # to the rounding of tcrossprod() (about 1e-17 here).
      S <- tcrossprod(st$U)
      Rimp <- S / sqrt(outer(diag(S), diag(S)))
      zero <- lower.tri(R)
      zero[b$lin_free] <- FALSE
      expect_lt(max(abs(Rimp[zero]), 0), 1e-8)
    }
  }
})

test_that("the inverse of the map gives back the coordinates", {
  set.seed(2)
  for (b in cor_patterns()) {
    z <- stats::rnorm(b$m)
    expect_equal(cor_block_inv(cor_block_fwd(z, b)$rho, b), z, tolerance = 1e-8)
  }
  # A matrix that is not PD has no coordinates
  b <- cor_patterns()$dense5
  expect_null(cor_block_inv(rep(-0.9, b$m), b))
})

test_that("the Jacobian and the gradient are finite for each block", {
  for (b in cor_patterns()) {
    st <- cor_block_fwd(seq_len(b$m) / b$m, b)
    J <- cor_block_jacobian(st, b)
    g <- cor_block_pull(st, b, st$rho, w = 1)
    expect_equal(dim(J), c(b$m, b$m))
    expect_length(g, b$m)
    expect_true(all(is.finite(J)))
    expect_true(all(is.finite(g)))
  }
})

test_that("the log Jacobian and the gradient match differences", {
  skip_on_cran()
  set.seed(3)
  for (b in cor_patterns()) {
    z <- stats::rnorm(b$m)
    st <- cor_block_fwd(z, b)
    J <- vapply(
      seq_len(b$m),
      function(k) {
        e <- numeric(b$m)
        e[k] <- 1e-6
        (cor_block_fwd(z + e, b)$rho - cor_block_fwd(z - e, b)$rho) / 2e-6
      },
      numeric(b$m)
    )
    expect_equal(st$ldj, determinant(J)$modulus[[1]], tolerance = 1e-6)
    expect_equal(cor_block_jacobian(st, b), J, tolerance = 1e-6)
    # f(rho) + ldj, for a smooth f
    g_of <- function(rho) sin(seq_along(rho) * rho)
    f <- function(zz) {
      s <- cor_block_fwd(zz, b)
      sum(-cos(seq_along(s$rho) * s$rho) / seq_along(s$rho)) + s$ldj
    }
    expect_equal(
      cor_block_pull(st, b, g_of(st$rho), w = 1),
      num_grad(f, z),
      tolerance = 1e-6
    )
  }
})

test_that("a chordal pattern needs no solved entry and a cycle does", {
  p <- cor_patterns()
  expect_true(p$dense5$chordal)
  expect_true(p$star$chordal)
  expect_false(p$ring4$chordal)
  expect_false(p$ring6$chordal)
})

## ----- Blocks of a parameter table --------------------------------------------

test_that("the blocks of a model are found, and some keep tanh", {
  skip_lavaan_internals()
  pt <- cor_setup(hs_model, lavaan::HolzingerSwineford1939)
  spec <- cor_map_spec(pt)
  expect_length(spec$blocks, 1L)
  expect_equal(spec$blocks[[1]]$d, 3L)
  expect_setequal(
    pt$names[spec$rows],
    c("visual~~textual", "visual~~speed", "textual~~speed")
  )

  # One pair is a block of its own and keeps tanh
  pt <- cor_setup(
    "visual =~ x1 + x2 + x3\n textual =~ x4 + x5 + x6",
    lavaan::HolzingerSwineford1939
  )
  expect_null(cor_map_spec(pt))

  # A covariance held equal to another keeps its block on tanh
  pt <- cor_setup(
    paste(hs_model, "visual ~~ r*textual\n visual ~~ r*speed"),
    lavaan::HolzingerSwineford1939
  )
  expect_null(cor_map_spec(pt))

  # The 4-cycle of residual covariances of the political democracy model is
  # one block, and not chordal
  pt <- cor_setup(
    "ind60 =~ x1 + x2 + x3
     dem60 =~ y1 + y2 + y3 + y4
     dem65 =~ y5 + y6 + y7 + y8
     dem60 ~ ind60
     dem65 ~ ind60 + dem60
     y1 ~~ y5
     y2 ~~ y4 + y6
     y3 ~~ y7
     y4 ~~ y8
     y6 ~~ y8",
    lavaan::PoliticalDemocracy
  )
  spec <- cor_map_spec(pt)
  expect_length(spec$blocks, 1L)
  expect_false(spec$blocks[[1]]$chordal)
  expect_setequal(spec$blocks[[1]]$vars, c("y2", "y4", "y6", "y8"))
})

test_that("pars_to_x() maps the blocks and its chain rule matches differences", {
  skip_lavaan_internals()
  pt <- cor_setup(
    paste(hs_model, "x1 ~~ x4 + x7\n x4 ~~ x7\n x2 ~~ x5"),
    lavaan::HolzingerSwineford1939,
    std.lv = TRUE
  )
  spec <- cor_map_spec(pt)
  expect_length(spec$blocks, 2L)
  attr(pt, "cor_map") <- spec
  map <- pars_to_x_map(pt)
  set.seed(4)
  free <- pt$free > 0L
  theta <- pt$parstart[free] + stats::rnorm(sum(free), 0, 0.4)
  x <- pars_to_x(theta, pt, map)
  # The correlation rows hold the map of their block
  pars <- pt$parstart
  pars[free] <- theta
  expect_equal(
    as.numeric(attr(x, "xcor")[pt$free[spec$rows]]),
    cor_map_fwd(pars, spec)$rho
  )
  gll <- stats::rnorm(length(x))
  f <- function(th) sum(gll * pars_to_x(th, pt, map))
  expect_equal(
    pars_chain_rule(gll, theta, x, pt, map),
    num_grad(f, theta),
    tolerance = 1e-6
  )
})

## ----- Fits ---------------------------------------------------------------------

test_that("a block holds the latent and the observed variables of Psi", {
  skip_lavaan_internals()
  dat <- lavaan::HolzingerSwineford1939
  blocks <- function(model, ...) {
    lapply(cor_map_spec(cor_setup(model, dat, ...))$blocks, function(b) {
      list(vars = sort(b$vars), m = b$m)
    })
  }
  meas <- "visual =~ x1 + x2 + x3\n speed =~ x7 + x8 + x9\n"
  # One latent and two observed outcomes, whose residuals lavaan correlates
  b <- blocks(paste0(meas, "speed + x4 + x5 ~ visual"), auto.cov.y = TRUE)
  expect_identical(b, list(list(vars = c("speed", "x4", "x5"), m = 3L)))
  # A residual block of Theta next to it stays apart
  b <- blocks(
    paste0(meas, "speed + x4 + x5 ~ visual\n x1 ~~ x7\n x7 ~~ x2"),
    auto.cov.y = TRUE
  )
  expect_setequal(
    lapply(b, `[[`, "vars"),
    list(c("speed", "x4", "x5"), c("x1", "x2", "x7"))
  )
})

test_that("a fixed covariance of a variable of a block keeps the tanh map", {
  skip_lavaan_internals()
  dat <- lavaan::HolzingerSwineford1939
  spec <- function(model, ...) cor_map_spec(cor_setup(model, dat, ...))
  # With a variable outside the block
  expect_null(spec(
    "x1 ~~ x2 + x3 + 0.2*x4\n x2 ~~ x3 + 0*x4\n x3 ~~ 0*x4"
  ))
  # Between two blocks
  expect_null(spec("x1 ~~ x4 + x7\n x2 ~~ x5 + x8\n x1 ~~ 0.2*x2"))
  # Between two observed variables of a block of Psi
  expect_null(spec(
    "visual =~ x1 + x2 + x3\n visual ~~ x5 + x6\n x5 ~~ 0.9*x6"
  ))
  # Above 1 between two variables of variance 1, where the start value is NaN
  expect_null(suppressWarnings(
    spec(paste(hs_model, "visual ~~ 1.2*textual"), std.lv = TRUE)
  ))
  # A covariance fixed at zero, and one of other variables, do not matter
  expect_length(
    spec(paste(hs_model, "visual ~~ 0*textual\n x1 ~~ 0.1*x4"))$blocks,
    1L
  )
})

test_that("a mixed block gives the fit of its twin with latent variables", {
  skip_on_cran()
  fit_mixed <- function(model) {
    set.seed(3)
    asem(
      paste0("visual =~ x1 + x2 + x3\n speed =~ x7 + x8 + x9\n", model),
      lavaan::HolzingerSwineford1939,
      silent = TRUE,
      test = "none",
      control = list(cor_map = "xcpc")
    )
  }
  fits <- list(
    fit_mixed("speed + x4 + x5 ~ visual"),
    fit_mixed(
      "l4 =~ 1*x4\n x4 ~~ 0*x4\n l5 =~ 1*x5\n x5 ~~ 0*x5
       speed + l4 + l5 ~ visual"
    )
  )
  ints <- lapply(fits, get_inlavaan_internal)
  expect_equal(ints[[1]]$cor_log_mass$log_mass, log(pi^2 / 16))
  expect_equal(ints[[1]]$mloglik, ints[[2]]$mloglik, tolerance = 1e-5)
  # Every prior draw of the block is PD
  set.seed(4)
  x <- sampling(fits[[1]], nsamp = 200, prior = TRUE)
  ends <- list(c("speed", "x4"), c("speed", "x5"), c("x4", "x5"))
  low <- apply(x, 1, function(r) {
    S <- diag(r[c("speed~~speed", "x4~~x4", "x5~~x5")])
    dimnames(S) <- rep(list(c("speed", "x4", "x5")), 2)
    for (e in ends) {
      S[e[1], e[2]] <- S[e[2], e[1]] <- r[paste(e, collapse = "~~")]
    }
    min(eigen(stats::cov2cor(S), TRUE, TRUE)$values)
  })
  expect_true(all(low > 0))
})

test_that("a fit uses the block map only when requested", {
  data <- lavaan::HolzingerSwineford1939
  default <- cheap_fit(hs_model, data, std.lv = TRUE)
  fit <- cheap_fit(
    hs_model,
    data,
    std.lv = TRUE,
    control = list(cor_map = "xcpc")
  )
  expect_s4_class(fit, "INLAvaan")
  expect_true(all(is.finite(coef(fit))))
  expect_null(attr(get_inlavaan_internal(default)$partable, "cor_map"))
  spec <- attr(get_inlavaan_internal(fit)$partable, "cor_map")
  expect_length(spec$blocks, 1L)
  expect_length(spec$rows, 3L)
})

test_that("cor_map is checked and both maps fit", {
  expect_error(inlavaan_control(cor_map = "cholesky"), "cor_map")
  expect_identical(inlavaan_control(cor_map = "TANH")$cor_map, "tanh")
  skip_on_cran()
  fits <- lapply(c("xcpc", "tanh"), function(cm) {
    set.seed(5)
    acfa(
      hs_model,
      lavaan::HolzingerSwineford1939,
      std.lv = TRUE,
      verbose = FALSE,
      silent = TRUE,
      control = list(cor_map = cm)
    )
  })
  pe <- lapply(fits, parameterestimates)
  rows <- pe[[1]]$op == "~~" & pe[[1]]$lhs != pe[[1]]$rhs
  # Far from the PD boundary both maps give the same posterior
  expect_lt(
    max(abs(pe[[1]]$est[rows] - pe[[2]]$est[rows]) / pe[[2]]$se[rows]),
    0.25
  )
  expect_setequal(
    attr(get_inlavaan_internal(fits[[1]])$partable, "cor_map")$rows,
    which(get_inlavaan_internal(fits[[1]])$partable$mat == "psi_cor")
  )
  expect_null(attr(get_inlavaan_internal(fits[[2]])$partable, "cor_map"))
})

test_that("the Gibbs prior draws of a block are PD and match rejection", {
  skip_on_cran()
  set.seed(6)
  b <- cor_patterns()$ring4
  priors <- parse_prior_strings(rep("beta(2,2)", b$m))
  g <- cor_block_gibbs(2000, b, priors)
  expect_true(all(apply(g, 1, function(r) !is.null(cor_block_inv(r, b)))))
  ref <- matrix(NA_real_, 0, b$m)
  while (nrow(ref) < 2000) {
    r <- 2 * stats::rbeta(b$m, 2, 2) - 1
    if (!is.null(cor_block_inv(r, b))) ref <- rbind(ref, r)
  }
  ks <- vapply(
    seq_len(b$m),
    function(k) suppressWarnings(stats::ks.test(g[, k], ref[, k])$statistic),
    numeric(1)
  )
  expect_lt(max(ks), 0.06)
})

test_that("prior draws work for a dense block of six correlations", {
  skip_on_cran()
  set.seed(7)
  b <- cor_block(6, t(utils::combn(6, 2))[, 2:1])
  pt <- list(prior = rep("beta(1,1)", b$m))
  b$rows <- seq_len(b$m)
  b$vars <- paste0("f", 1:6)
  attr(pt, "cor_map") <- list(blocks = list(b), rows = b$rows)
  x_natural <- matrix(2 * stats::runif(200 * b$m) - 1, 200, b$m)
  draw <- function(j, n) 2 * stats::runif(n) - 1
  theta <- cor_map_prior_theta(x_natural, x_natural, pt, b$rows, draw)
  expect_false(anyNA(theta))
  R_ok <- apply(theta, 1, function(z) {
    min(eigen(block_matrix(cor_block_fwd(z, b)$rho, b), TRUE, TRUE)$values) > 0
  })
  expect_true(all(R_ok))
})

test_that("a block follows the order of the syntax where its pattern allows", {
  skip_lavaan_internals()
  dat <- lavaan::HolzingerSwineford1939
  stick <- function(model) {
    b <- cor_map_spec(cor_setup(model, dat))$blocks[[1]]
    b$vars[b$perm]
  }
  expect_identical(
    stick(hs_model),
    c("visual", "textual", "speed")
  )
  expect_identical(
    stick(
      "speed =~ x7 + x8 + x9\n visual =~ x1 + x2 + x3
           textual =~ x4 + x5 + x6"
    ),
    c("speed", "visual", "textual")
  )
  # A chordal pattern that is not dense takes an order with no fill-in
  b <- cor_map_spec(
    cor_setup(paste(hs_model, "x1 ~~ x4 + x7\n x4 ~~ x9", sep = "\n"), dat)
  )$blocks[[2]]
  expect_true(b$chordal)
})

test_that("a block that is not dense takes the least fill-in, then the most exact pairs", {
  skip_on_cran()
  path <- function(d) cbind(2:d, 1:(d - 1))
  # The path 1-2-3-4: no fill-in in either order, one exact pair in the order
  # of the syntax, two when 1 and 4 both start a row
  b <- cor_block(4, path(4))
  expect_equal(sum(b$exact), 2L)
  expect_length(b$solved, 0L)
  expect_equal(sum(cor_block_setup(4, 2:4, 1:3, order = 1:4)$exact), 1L)
  # A dense block keeps the order of the syntax
  expect_identical(cor_patterns()$dense5$perm, 1:5)
  # A chordal block whose orders with no fill-in have two exact pairs, and
  # which has three in an order with two solved entries, keeps no fill-in
  pairs <- rbind(c(5, 1), c(6, 2), c(4, 3), c(5, 3), c(6, 3), c(5, 4), c(6, 4))
  b <- cor_block(6, pairs)
  expect_length(b$solved, 0L)
  expect_equal(sum(b$exact), 2L)
  # The count of cor_order_score() is that of the setup, and the order chosen
  # has the fewest solved entries, and among those the most exact pairs
  # (every order, up to five variables)
  set.seed(13)
  for (k in 1:15) {
    d <- sample(4:5, 1)
    repeat {
      free <- matrix(stats::runif(d * d) < 0.5, d, d)
      free[upper.tri(free, TRUE)] <- FALSE
      w <- which(free, arr.ind = TRUE)
      comp <- graph_components(d, w[, 1], w[, 2])
      if (nrow(w) >= 2L && nrow(w) < d * (d - 1) / 2 && all(comp == 1L)) {
        break
      }
    }
    b <- cor_block(d, w)
    free <- free | t(free)
    w <- w[order(w[, 2], w[, 1]), , drop = FALSE]
    scores <- vapply(
      permutations(seq_len(d)),
      function(p) {
        bp <- cor_block_setup(d, w[, 1], w[, 2], order = p)
        sc <- c(sum(bp$exact), length(bp$solved))
        expect_identical(cor_order_score(free, p), sc)
        sc
      },
      integer(2)
    )
    fewest <- min(scores[2, ])
    expect_equal(length(b$solved), fewest)
    expect_equal(sum(b$exact), max(scores[1, scores[2, ] == fewest]))
  }
  # Above six variables no search: the order of a maximum cardinality search,
  # which has no fill-in on a chordal pattern
  b <- cor_block(10, path(10))
  free <- matrix(FALSE, 10, 10)
  free[path(10)] <- TRUE
  free <- free | t(free)
  expect_identical(b$perm, rev(mcs_order(free)))
  expect_length(b$solved, 0L)
})

test_that("cor_order chooses the rule for the order of a block", {
  expect_error(inlavaan_control(cor_order = "name"), "cor_order")
  setup <- function(d, pairs, rule) {
    ord <- order(pairs[, 2], pairs[, 1])
    cor_block_setup(d, pairs[ord, 1], pairs[ord, 2], rule = rule)
  }
  # A star with its hub written first: fill-in under "syntax". The fill-in is
  # choose(a, 2) for a leaves after the hub, so "fill" puts the hub in one of
  # the last two places
  star <- cbind(2:5, 1L)
  b <- setup(5, star, "syntax")
  expect_identical(b$perm, 1:5)
  expect_gt(length(b$solved), 0L)
  b <- setup(5, star, "fill")
  expect_length(b$solved, 0L)
  expect_gte(which(b$perm == 1L), 4L)
  # The path 1-2-3-4: two exact pairs under "fill" and "exact", one under
  # "syntax"
  path <- cbind(2:4, 1:3)
  for (rule in c("fill", "exact")) {
    expect_equal(sum(setup(4, path, rule)$exact), 2L)
  }
  expect_equal(sum(setup(4, path, "syntax")$exact), 1L)
  # A chordal block where the two criteria disagree
  pairs <- rbind(c(5, 1), c(6, 2), c(4, 3), c(5, 3), c(6, 3), c(5, 4), c(6, 4))
  b <- setup(6, pairs, "fill")
  expect_identical(c(sum(b$exact), length(b$solved)), c(2L, 0L))
  b <- setup(6, pairs, "exact")
  expect_identical(c(sum(b$exact), length(b$solved)), c(3L, 2L))
  # A dense block takes the syntax order under every rule
  dense <- t(utils::combn(4, 2))[, 2:1]
  for (rule in c("fill", "exact", "syntax")) {
    expect_identical(setup(4, dense, rule)$perm, 1:4)
  }
})

test_that("the rules of cor_order give the same fit up to the approximation", {
  skip_on_cran()
  model <- paste(hs_model, "x1 ~~ x4 + x7\n x4 ~~ x9", sep = "\n")
  fits <- lapply(c("fill", "exact", "syntax"), function(rule) {
    set.seed(9)
    acfa(
      model,
      lavaan::HolzingerSwineford1939,
      std.lv = TRUE,
      silent = TRUE,
      control = list(cor_map = "xcpc", cor_order = rule)
    )
  })
  orders <- lapply(fits, function(f) {
    spec <- attr(get_inlavaan_internal(f)$partable, "cor_map")
    b <- Filter(function(b) "x1" %in% b$vars, spec$blocks)[[1]]
    list(vars = b$vars[b$perm], solved = length(b$solved))
  })
  # The residual block x7 - x1 - x4 - x9 has fill-in in the syntax order only
  expect_identical(orders[[1]]$solved, 0L)
  expect_gt(orders[[3]]$solved, 0L)
  expect_identical(orders[[3]]$vars, c("x1", "x4", "x7", "x9"))
  # The posterior means agree to a small part of a posterior SD
  est <- sapply(fits, function(f) get_inlavaan_internal(f)$summary$Mean)
  sds <- get_inlavaan_internal(fits[[1]])$summary$SD
  expect_lt(max(abs(est - est[, 1]) / sds), 0.1)
})

test_that("the exact pairs are those whose Jacobian row has one entry", {
  # A dense block has d - 1 exact pairs
  expect_equal(sum(cor_patterns()$dense5$exact), 4L)
  skip_on_cran()
  set.seed(8)
  for (b in cor_patterns()) {
    J <- cor_block_jacobian(cor_block_fwd(stats::rnorm(b$m), b), b)
    expect_identical(b$exact, rowSums(abs(J) > 1e-12) == 1)
  }
})

test_that("cor_marginals takes the exact pairs from their own scans", {
  expect_error(inlavaan_control(cor_marginals = "mcmc"), "cor_marginals")
  skip_on_cran()
  fits <- lapply(c("hybrid", "draws"), function(cm) {
    set.seed(9)
    acfa(
      hs_model,
      lavaan::HolzingerSwineford1939,
      std.lv = TRUE,
      silent = TRUE,
      control = list(cor_map = "xcpc", cor_marginals = cm)
    )
  })
  int <- get_inlavaan_internal(fits[[1]])
  pt <- int$partable
  exact <- pt$names[attr(pt, "cor_map")$exact_rows]
  expect_setequal(exact, c("visual~~textual", "visual~~speed"))
  # An exact row is tanh of the skew-normal of its own coordinate
  j <- match(exact[1], names(int$coefficients))
  sn <- int$approx_data[j, ]
  q <- tanh(qsnorm(c(0.025, 0.975), sn[["xi"]], sn[["omega"]], sn[["alpha"]]))
  expect_equal(
    unname(unlist(int$summary[exact[1], c("2.5%", "97.5%")])),
    q,
    tolerance = 1e-8
  )
  # The other row comes from the draws under both settings
  expect_false("textual~~speed" %in% exact)
})

test_that("a correlation that rounds to 1 does not stop the gradient", {
  # The gradient of a cycle passes a NaN on, as that of a dense block does
  for (b in cor_patterns()[c("dense5", "ring4")]) {
    st <- cor_block_fwd(rep(0.1, b$m), b)
    expect_true(anyNA(cor_block_pull(st, b, rep(NaN, b$m))))
  }
  # The beta(1,1) prior is flat up to the edge
  cache <- list(
    free_id = 1:3,
    trans_type = integer(3),
    prior_type = rep(3L, 3),
    p1 = c(1, 1, 2),
    p2 = c(1, 1, 2)
  )
  expect_equal(prior_grad_vectorized(c(1, -1, 0), cache), c(0, 0, 0))
  skip_on_cran()
  # Five observations of a 4-cycle, where the VB step meets such correlations
  set.seed(2021)
  dat <- suppressWarnings(lavaan::simulateData(
    "y1 ~~ 1*y1 + .49*y2 + .49*y4
     y2 ~~ 1*y2 + .49*y3
     y3 ~~ 1*y3 + .49*y4
     y4 ~~ 1*y4",
    sample.nobs = 5,
    standardized = TRUE
  ))
  msg <- tryCatch(
    {
      suppressWarnings(asem(
        "y1 ~~ y2 + y4\n y2 ~~ y3\n y3 ~~ y4",
        dat,
        test = "none",
        silent = TRUE,
        control = list(cor_map = "xcpc")
      ))
      ""
    },
    error = conditionMessage
  )
  expect_no_match(msg, "may be a bug")
})

test_that("the summaries of a correlation from the draws stay inside (-1, 1)", {
  set.seed(14)
  y <- tanh(stats::rnorm(200, 2, 0.6))
  sn <- summarise_cor_draws_sn(y)
  kd <- summarise_cor_draws(y)
  for (s in list(sn, kd)) {
    expect_true(all(abs(s$pdf_data$x) <= 1))
    expect_true(all(abs(s$summary[c("Mean", "2.5%", "97.5%", "Mode")]) < 1))
  }
  # Draws that round to 1
  expect_true(all(is.finite(summarise_cor_draws_sn(c(y, 1, 1))$summary)))

  # Too few draws stop the fit before it starts
  dat <- lavaan::HolzingerSwineford1939
  expect_error(
    acfa(
      hs_model,
      dat,
      std.lv = TRUE,
      nsamp = 1,
      silent = TRUE,
      control = list(cor_map = "xcpc")
    ),
    class = "inlavaan_nsamp"
  )

  skip_on_cran()
  # Five observations with sample correlations of 0.95, at a seed where a
  # skew-normal fitted to the correlations themselves passes 1
  S <- matrix(0.95, 3, 3, dimnames = rep(list(paste0("x", 1:3)), 2))
  diag(S) <- 1
  for (marginals in c("hybrid", "draws")) {
    set.seed(7)
    fit <- asem(
      "x1 ~~ 1*x1 + x2 + x3\n x2 ~~ 1*x2 + x3\n x3 ~~ 1*x3",
      sample.cov = S,
      sample.nobs = 5,
      cov_as_cor = TRUE,
      test = "none",
      silent = TRUE,
      control = list(cor_map = "xcpc", cor_marginals = marginals)
    )
    pe <- parameterestimates(fit, level = 0.999)
    expect_true(all(abs(pe$ci.upper[pe$lhs != pe$rhs]) < 1))
    # The quantiles of the stored marginals are those of the summary
    int <- get_inlavaan_internal(fit)
    expect_true(all(abs(int$pdf_data[["x2~~x3"]]$x) <= 1))
    expect_equal(
      unname(summary_quantiles(int, c(0.025, 0.975))),
      unname(as.matrix(int$summary[, c("2.5%", "97.5%")])),
      tolerance = 1e-8
    )
  }
})

test_that("a reordered scan that fails its checks falls back on the draws", {
  skip_on_cran()
  bad_scan <- function(...) {
    data.frame(
      xi = 0,
      omega = 1,
      alpha = 0,
      logC = 0,
      nmad = 0.01,
      gamma1 = 0,
      tails = 0,
      ridge_bend = 0,
      unscanned_mass = 1,
      centre = 0,
      scale = 1
    )
  }
  local_mocked_bindings(cor_block_scan = bad_scan)
  set.seed(12)
  fit <- acfa(
    hs_model,
    lavaan::HolzingerSwineford1939,
    std.lv = TRUE,
    silent = TRUE,
    test = "none",
    control = list(cor_map = "xcpc", cor_marginals = "scan")
  )
  int <- get_inlavaan_internal(fit)
  expect_equal(nrow(int$cor_scans), 0L)
  expect_named(attr(int$cor_scans, "fallback"), "textual~~speed")
  expect_gt(int$summary["textual~~speed", "Mean"], 0.15)
})

## ----- Prior mass of the blocks ------------------------------------------------

test_that("the prior mass of a block on its PD set is exact or estimated", {
  same_priors <- function(prior, b) parse_prior_strings(rep(prior, b$m))
  b3 <- cor_block(3, rbind(c(2, 1), c(3, 1), c(3, 2)))
  path3 <- cor_block(3, rbind(c(2, 1), c(3, 2)))
  ring4 <- cor_patterns()$ring4
  # Dense with uniform priors: the LKJ(1) volume times 2^-m
  ex <- cor_block_log_mass(b3, same_priors("beta(1,1)", b3))
  expect_identical(ex$method, "exact")
  expect_equal(ex$log_mass, log(pi^2 / 16))
  # Other patterns with uniform priors: a disc in a square, a 3-ball in a cube
  # and a 4-cycle
  expect_equal(
    cor_block_log_mass(path3, same_priors("beta(1,1)", path3))$log_mass,
    log(pi / 4)
  )
  star <- cor_patterns()$star
  expect_equal(
    cor_block_log_mass(star, same_priors("beta(1,1)", star))$log_mass,
    log(4 * pi / 3 / 8)
  )
  ring <- cor_block_log_mass(ring4, same_priors("beta(1,1)", ring4))
  expect_identical(ring$method, "exact")
  expect_equal(ring$log_mass, log(pi^2 / 24))

  # Numerical error estimates decide which integration method is used
  skip_on_cran()
  # Other priors: a lattice, which draws no random numbers
  set.seed(4)
  a <- stats::runif(1)
  set.seed(4)
  la <- cor_block_log_mass(b3, same_priors("normal(0,1)", b3))
  expect_identical(stats::runif(1), a)
  expect_identical(la$method, "lattice")
  expect_lt(abs(la$log_mass + 1.5136), 0.01)
  # A narrow prior inside the PD set has mass 1
  la <- cor_block_log_mass(b3, same_priors("normal(0,0.01)", b3))
  expect_lt(abs(la$log_mass), 1e-6)
  # Without the lattice: importance sampling for a dense block with wide priors,
  # and sequential draws for narrow priors, which importance sampling misses
  set.seed(4)
  is <- cor_block_log_mass(b3, same_priors("normal(0,1)", b3), max_lattice = 0)
  expect_identical(is$method, "importance")
  set.seed(5)
  sq <- cor_block_log_mass(
    b3,
    same_priors("normal(0,0.01)", b3),
    max_lattice = 0
  )
  expect_identical(sq$method, "sequential")
  expect_lt(abs(sq$log_mass), 1e-6)
  # An estimate with a large standard error gives NA
  set.seed(5)
  na <- cor_block_log_mass(
    ring4,
    same_priors("beta(2,2)", ring4),
    max_mcse = 1e-12,
    max_lattice = 0
  )
  expect_true(is.na(na$log_mass))

  # Priors that are far from the PD set, against numerical integration
  pr <- same_priors("normal(0.9,0.05)", path3)
  num <- stats::integrate(
    function(x) {
      h <- sqrt(1 - x^2)
      stats::dnorm(x, 0.9, 0.05) *
        (stats::pnorm(h, 0.9, 0.05) - stats::pnorm(-h, 0.9, 0.05))
    },
    0.3,
    0.99999,
    rel.tol = 1e-10
  )$value
  la <- cor_block_log_mass(path3, pr)
  expect_identical(la$method, "lattice")
  expect_lt(abs(la$log_mass - log(num)), 0.01)
  # The sequential draws give the exact value of a dense block
  dense5 <- cor_patterns()$dense5
  set.seed(7)
  lz <- replicate(
    20,
    cor_block_sequential(2000, dense5, same_priors("beta(1,1)", dense5))
  )
  expect_lt(
    abs(log_mean_exp(lz)$log_mass - (lkj_log_volume(5) - 10 * log(2))),
    0.02
  )
  # A block of two sets of four, each variable paired with all of the other
  # set. It has nine solved entries, and some draws leave the PD set. Plain
  # Monte Carlo gives -0.41.
  b44 <- cor_block(8, as.matrix(expand.grid(5:8, 1:4)))
  set.seed(9)
  for (max_lattice in c(30, 0)) {
    est <- cor_block_log_mass(
      b44,
      same_priors("beta(5,5)", b44),
      max_lattice = max_lattice
    )
    expect_lt(abs(est$log_mass + 0.414), 0.02)
  }
  # Plain Monte Carlo from the priors, for a narrow and a skewed prior
  for (prior in c("normal(0.5,0.2)", "beta(8,2)", "gamma(2,4)")) {
    for (b in list(b3, ring4, dense5)) {
      pr <- same_priors(prior, b)
      set.seed(8)
      ests <- list(
        cor_block_log_mass(b, pr),
        cor_block_log_mass(b, pr, max_lattice = 0)
      )
      draws <- matrix(
        switch(
          pr$family[1],
          normal = stats::rnorm(2e4 * b$m, pr$p1[1], pr$p2[1]),
          beta = 2 * stats::rbeta(2e4 * b$m, pr$p1[1], pr$p2[1]) - 1,
          gamma = stats::rgamma(2e4 * b$m, pr$p1[1], pr$p2[1])
        ),
        ncol = b$m
      )
      pd <- apply(draws, 1, function(r) !is.null(cor_block_inv(r, b)))
      for (est in ests) {
        se <- sqrt((1 - mean(pd)) / sum(pd)) + est$mcse
        expect_lt(abs(est$log_mass - log(mean(pd))), 4.5 * se)
      }
    }
  }
})

test_that("the volume of a block by elimination agrees with simulation", {
  # A dense block has the volume of Lewandowski, Kurowicka and Joe (2009)
  for (d in 2:7) {
    expect_equal(
      cor_log_volume(matrix(TRUE, d, d) & !diag(TRUE, d)),
      lkj_log_volume(d)
    )
  }
  graph <- function(d, pairs) {
    adj <- matrix(FALSE, d, d)
    adj[pairs] <- TRUE
    adj | t(adj)
  }
  cycle <- function(d) cbind(c(2:d, d), c(1:(d - 1), 1))
  # The order of the variables does not matter
  adj <- graph(6, rbind(cycle(4), c(5, 4), c(6, 5)))
  expect_equal(cor_log_volume(adj[6:1, 6:1]), cor_log_volume(adj))
  # No closed form for a 5-cycle
  expect_true(is.na(cor_log_volume(graph(5, cycle(5)))))
  skip_on_cran()
  # Patterns with and without a cycle, against the lattice
  for (pairs in list(
    rbind(c(2, 1), c(3, 2), c(4, 3), c(5, 4)),
    rbind(c(2, 1), c(3, 1), c(3, 2), c(4, 3), c(5, 3), c(5, 4)),
    rbind(cycle(4), c(5, 4)),
    rbind(cycle(4), c(5, 1), c(5, 2)),
    cbind(c(3, 4, 5, 3, 4, 5), c(1, 1, 1, 2, 2, 2))
  )) {
    b <- cor_block(5, pairs)
    la <- cor_block_lattice(b, parse_prior_strings(rep("beta(1,1)", b$m)))
    exact <- cor_log_volume(graph(5, pairs)) - b$m * log(2)
    expect_lt(abs(la$log_mass - exact), 0.01)
  }
})

test_that("a truncated prior draw holds in the far tail", {
  u <- c(0.1, 0.5, 0.9)
  # normal(2, 0.1) on (-1, 1): nearly exponential below 1, at rate 100
  tr <- cor_prior_truncated("normal", 2, 0.1, rep(-1, 3), rep(1, 3), u)
  expect_equal(
    tr$log_mass[1],
    stats::pnorm(1, 2, 0.1, log.p = TRUE),
    tolerance = 1e-8
  )
  expect_true(all(tr$x > 0.9 & tr$x < 1) && all(diff(tr$x) > 0))
  # The mirror image, in the upper tail
  up <- cor_prior_truncated("normal", -2, 0.1, rep(-1, 3), rep(1, 3), 1 - u)
  expect_equal(abs(up$x), tr$x, tolerance = 1e-6)
  # Where the quantile function gives up, on either side of the prior
  local_mocked_bindings(
    cor_prior_tail_quantile = function(family, p1, p2, log_p, upper) {
      warning("not accurate")
      0 * log_p
    }
  )
  for (m in c(-0.5, 0.5)) {
    expect_no_warning(
      bi <- cor_prior_truncated("normal", m, 0.3, rep(-0.2, 3), rep(0.4, 3), u)
    )
    share <- (stats::pnorm(bi$x, m, 0.3) - stats::pnorm(-0.2, m, 0.3)) /
      exp(bi$log_mass)
    expect_equal(share, u, tolerance = 1e-6)
  }
  # An interval that is too short for a difference of tail probabilities
  sh <- cor_prior_truncated("beta", 2, 2, 0.3, 0.3 + 1e-13, 0.5)
  expect_true(sh$x >= 0.3 && sh$x <= 0.3 + 1e-13)
  # A gamma prior has no mass below zero
  g <- cor_prior_truncated(
    "gamma",
    2,
    4,
    c(-0.5, -0.5),
    c(-0.1, 0.5),
    c(0.5, 0.5)
  )
  expect_identical(g$log_mass[1], -Inf)
  expect_equal(
    g$log_mass[2],
    stats::pgamma(0.5, 2, 4, log.p = TRUE),
    tolerance = 1e-8
  )
})

test_that("the Gibbs draws follow priors whose mass is far in a tail", {
  skip_on_cran()
  # The whole PD set lies in the tail of normal(2, 0.1)
  b3 <- cor_block(3, rbind(c(2, 1), c(3, 1), c(3, 2)))
  set.seed(51)
  g <- cor_block_gibbs(300, b3, parse_prior_strings(rep("normal(2,0.1)", 3)))
  expect_true(all(g > 0.8))
  expect_equal(mean(g), 0.990, tolerance = 0.002)
  # A strong prior on a block of eight, which the start R = I is far from
  pairs <- t(utils::combn(8, 2))[, 2:1]
  b8 <- cor_block(8, pairs)
  set.seed(1)
  g <- cor_block_gibbs(20, b8, parse_prior_strings(rep("normal(0.9,0.05)", 28)))
  expect_equal(mean(g), 0.889, tolerance = 0.02)
  # On a block of 12 the chain does not become singular on its way
  b12 <- cor_block(12, t(utils::combn(12, 2))[, 2:1])
  set.seed(2)
  g <- cor_block_gibbs(
    5,
    b12,
    parse_prior_strings(rep("normal(0.95,0.02)", 66))
  )
  expect_equal(mean(g), 0.946, tolerance = 0.02)
})

test_that("mloglik under xcpc normalises the prior of each block", {
  skip_on_cran()
  dat <- lavaan::HolzingerSwineford1939
  fit_map <- function(map, ...) {
    set.seed(9)
    acfa(hs_model, dat, silent = TRUE, control = list(cor_map = map, ...))
  }
  ft <- fit_map("tanh")
  fx <- fit_map("xcpc")
  lm <- get_inlavaan_internal(fx)$cor_log_mass
  expect_equal(sum(lm$log_mass), log(pi^2 / 16))
  # Far from the boundary the two maps give the same unnormalised evidence, so
  # the difference is the constant, up to the approximation
  diff <- get_inlavaan_internal(fx)$mloglik - get_inlavaan_internal(ft)$mloglik
  expect_lt(abs(diff + log(pi^2 / 16)), 0.1)
  expect_null(get_inlavaan_internal(ft)$cor_log_mass)
  # The computation keeps the random number stream
  set.seed(10)
  a <- stats::runif(1)
  set.seed(10)
  invisible(cor_map_log_mass(get_inlavaan_internal(fx)$partable))
  expect_identical(stats::runif(1), a)
  # and its kind, and does not depend on it
  pt <- get_inlavaan_internal(fx)$partable
  pt$prior[attr(pt, "cor_map")$rows] <- "beta(2,2)"
  local_mocked_bindings(cor_block_lattice = function(...) NULL)
  one <- cor_map_log_mass(pt)
  old <- RNGkind("L'Ecuyer-CMRG")
  set.seed(10)
  a <- stats::runif(1)
  set.seed(10)
  two <- cor_map_log_mass(pt)
  b <- stats::runif(1)
  kind <- RNGkind()[1]
  RNGkind(old[1])
  expect_identical(one, two)
  expect_identical(b, a)
  expect_identical(kind, "L'Ecuyer-CMRG")
  # Without priors there is nothing to normalise
  expect_null(
    get_inlavaan_internal(fit_map("xcpc", add_priors = FALSE))$cor_log_mass
  )
  expect_warning(compare(ft, fx), class = "inlavaan_compare_cor_map")
  expect_no_warning(compare(fx, fx))
})

test_that("a pair has the mass of its prior on (-1, 1) under xcpc", {
  skip_on_cran()
  dat <- lavaan::HolzingerSwineford1939
  two <- "visual =~ x1 + x2 + x3\n textual =~ x4 + x5 + x6"
  fit_two <- function(map, prior, model = two, ...) {
    set.seed(9)
    get_inlavaan_internal(acfa(
      model,
      dat,
      std.lv = TRUE,
      dp = priors_for(rho = prior),
      test = "none",
      silent = TRUE,
      control = list(cor_map = map),
      ...
    ))
  }
  # A normal prior loses the mass outside (-1, 1)
  ft <- fit_two("tanh", "normal(0,1)")
  fx <- fit_two("xcpc", "normal(0,1)")
  log_p <- log(diff(stats::pnorm(c(-1, 1))))
  expect_null(ft$cor_log_mass)
  expect_equal(fx$cor_log_mass$log_mass, log_p)
  expect_equal(fx$mloglik, ft$mloglik - log_p)
  expect_equal(fx$summary$Mean, ft$summary$Mean)
  # A beta prior has none there, so both maps agree
  expect_null(fit_two("xcpc", "beta(2,2)")$cor_log_mass)
  # A pair held equal over the groups as a correlation counts once
  tied <- paste(two, "visual ~~ c(a, a)*textual", sep = "\n")
  fg <- fit_two("xcpc", "normal(0,1)", tied, group = "school")
  expect_equal(fg$cor_log_mass$log_mass, log_p)
  # With a beta prior it has no constant either
  fg <- fit_two("xcpc", "beta(1,1)", tied, group = "school")
  expect_null(fg$cor_log_mass)
  expect_equal(
    fg$mloglik,
    fit_two("tanh", "beta(1,1)", tied, group = "school")$mloglik
  )
})

test_that("the prior draws of a correlation with a normal prior are in (-1, 1)", {
  skip_on_cran()
  for (map in c("tanh", "xcpc")) {
    set.seed(9)
    fit <- acfa(
      "visual =~ x1 + x2 + x3\n textual =~ x4 + x5 + x6",
      lavaan::HolzingerSwineford1939,
      std.lv = TRUE,
      dp = priors_for(rho = "normal(0,1)"),
      test = "none",
      silent = TRUE,
      control = list(cor_map = map)
    )
    set.seed(1)
    expect_no_warning(x <- sampling(fit, nsamp = 2000, prior = TRUE))
    r <- x[, "visual~~textual"]
    expect_true(all(abs(r) < 1))
    # The SD of a standard normal cut to (-1, 1)
    expect_equal(stats::sd(r), 0.5396, tolerance = 0.05)
    expect_length(suppressMessages(simulate(fit, nsim = 2, prior = TRUE)), 2L)
  }
})

test_that("cor_order and cor_marginals without the xcpc map give a warning", {
  skip_on_cran()
  expect_warning(
    suppressMessages(acfa(
      "visual =~ x1 + x2 + x3\n textual =~ x4 + x5 + x6",
      lavaan::HolzingerSwineford1939,
      std.lv = TRUE,
      test = "none",
      verbose = FALSE,
      control = list(cor_marginals = "draws")
    )),
    class = "inlavaan_cor_map_unused"
  )
})

test_that("compare() warns when a block is left unnormalised", {
  skip_on_cran()
  dat <- lavaan::HolzingerSwineford1939
  fit_map <- function(model, map = "xcpc", ...) {
    set.seed(9)
    acfa(
      model,
      dat,
      std.lv = TRUE,
      test = "none",
      silent = TRUE,
      control = list(cor_map = map),
      ...
    )
  }
  free <- fit_map(hs_model)
  tied <- fit_map(paste(hs_model, "visual ~~ a*textual + a*speed"))
  lm <- get_inlavaan_internal(tied)$cor_log_mass
  expect_identical(lm$method, "none")
  expect_true(is.na(lm$log_mass))
  # The block that keeps the tanh map has the mloglik of that map
  tied_tanh <- fit_map(paste(hs_model, "visual ~~ a*textual + a*speed"), "tanh")
  expect_equal(
    get_inlavaan_internal(tied)$mloglik,
    get_inlavaan_internal(tied_tanh)$mloglik
  )
  expect_warning(
    compare(free, tied),
    "equality constraint",
    class = "inlavaan_compare_cor_map"
  )
  expect_warning(
    compare(free, tied_tanh),
    "same `cor_map`",
    class = "inlavaan_compare_cor_map"
  )
  # No block is normalised, or every block is
  expect_no_warning(compare(tied, tied_tanh))
  two <- fit_map(
    "visual =~ x1 + x2 + x3\n textual =~ x4 + x5 + x6 + x7 + x8 + x9"
  )
  expect_no_warning(compare(free, two))
  expect_no_warning(compare(two, tied_tanh))
  # The same block in another order of the syntax, next to a normalised one
  res <- "\n x1 ~~ x4 + x7"
  tied_a <- fit_map(paste(hs_model, "visual ~~ a*textual + a*speed", res))
  tied_b <- fit_map(paste(hs_model, "visual ~~ a*speed + a*textual", res))
  expect_no_warning(compare(tied_a, tied_b))
  # Another equality, or the tanh map, on the same variables
  tied_c <- fit_map(paste(
    hs_model,
    "visual ~~ a*textual\n textual ~~ a*speed",
    res
  ))
  expect_warning(compare(tied_a, tied_c), class = "inlavaan_compare_cor_map")
  free_tanh <- fit_map(paste(hs_model, res), "tanh")
  expect_warning(compare(tied_a, free_tanh), class = "inlavaan_compare_cor_map")
})

test_that("a block whose mass cannot be estimated leaves out its own only", {
  skip_on_cran()
  fit_res <- function(model = "") {
    set.seed(9)
    suppressMessages(acfa(
      paste(hs_model, "x1 ~~ x4 + x7", model, sep = "\n"),
      lavaan::HolzingerSwineford1939,
      std.lv = TRUE,
      test = "none",
      verbose = FALSE,
      control = list(cor_map = "xcpc")
    ))
  }
  ok <- get_inlavaan_internal(fit_res())
  # A block that keeps the tanh map has a warning of its own, and no other
  expect_no_warning(
    expect_warning(
      fit_res("visual ~~ a*textual + a*speed"),
      "visual, textual, speed",
      class = "inlavaan_cor_map_kept_tanh"
    )
  )
  local_mocked_bindings(
    cor_log_volume = function(adj) if (sum(adj) == 4) NA else log(pi^2 / 2),
    cor_block_lattice = function(...) NULL,
    cor_block_sequential = function(...) -Inf
  )
  expect_warning(fit <- fit_res(), class = "inlavaan_cor_mass_na")
  int <- get_inlavaan_internal(fit)
  failed <- is.na(int$cor_log_mass$log_mass)
  expect_equal(sum(failed), 1L)
  expect_equal(int$cor_log_mass$log_mass[!failed], log(pi^2 / 16))
  expect_equal(int$mloglik, ok$mloglik + ok$cor_log_mass$log_mass[failed])
})

## ----- Reordered scans -------------------------------------------------------

test_that("a forced order makes the pair of its first two variables exact", {
  for (b in cor_patterns()) {
    pr <- cor_block_pairs(b)
    # The pairs of the block are those it was set up with
    bb <- cor_block_setup(b$d, pr$i, pr$j)
    expect_identical(bb$vis, b$vis)
    expect_identical(bb$perm, b$perm)
    for (k in seq_len(b$m)) {
      ord <- c(pr$j[k], pr$i[k], setdiff(seq_len(b$d), c(pr$i[k], pr$j[k])))
      bk <- cor_block_setup(b$d, pr$i, pr$j, order = ord)
      expect_identical(bk$perm, as.integer(ord))
      expect_true(bk$exact[k])
    }
  }
  expect_error(cor_block_setup(3, c(2, 3), c(1, 1), order = c(1, 1, 2)))
})

test_that("the orders of a block cover every pair, d - 2 for a dense block", {
  for (b in cor_patterns()) {
    targets <- which(!b$exact)
    orders <- cor_block_orders(b, targets)
    covered <- unlist(lapply(orders, `[[`, "pairs"))
    expect_setequal(covered, targets)
    expect_false(anyDuplicated(covered) > 0L)
    for (o in orders) {
      expect_true(all(o$b$exact[o$pairs]))
    }
  }
  dense5 <- cor_patterns()$dense5
  expect_length(cor_block_orders(dense5, which(!dense5$exact)), 3L)
})

test_that("the change of order keeps the posterior of the correlations", {
  # A log-posterior on one block and one other coordinate: a normal density
  # on each correlation, times the Jacobian of the map, and a normal on the
  # other coordinate
  b <- cor_patterns()$ring4
  b$idx_pk <- 2:5
  lp <- function(th) {
    st <- cor_block_fwd(th[2:5], b)
    sum(stats::dnorm(st$rho, 0.2, 0.3, log = TRUE)) +
      st$ldj +
      stats::dnorm(th[1], log = TRUE)
  }
  gr <- function(th) {
    st <- cor_block_fwd(th[2:5], b)
    c(-th[1], cor_block_pull(st, b, -(st$rho - 0.2) / 0.09, w = 1))
  }
  set.seed(4)
  th <- c(0.3, stats::rnorm(4, sd = 0.3))
  cases <- list(list(lp = lp, gr = gr, th = th))
  pr <- cor_block_pairs(b)
  for (ord in list(c(2, 3, 1, 4), c(4, 1, 2, 3))) {
    bk <- cor_block_setup(b$d, pr$i, pr$j, order = ord)
    fns <- cor_block_change(b, bk, lp, gr)
    thp <- th
    thp[2:5] <- cor_block_inv(cor_block_fwd(th[2:5], b)$rho, bk)
    # The same density of the correlations, with the Jacobian of bk
    stp <- cor_block_fwd(thp[2:5], bk)
    expect_equal(
      fns$lp(thp),
      sum(stats::dnorm(stp$rho, 0.2, 0.3, log = TRUE)) +
        stp$ldj +
        stats::dnorm(th[1], log = TRUE)
    )
    expect_true(all(is.finite(fns$gr(thp))))
    cases[[length(cases) + 1L]] <- c(fns, list(th = thp))
  }
  # A failed point of lp, as the engine reads it, fails in theta' too
  fns <- cor_block_change(
    b,
    bk,
    function(th) -1e40,
    function(th) rep(NA_real_, length(th))
  )
  expect_identical(fns$lp(thp), -Inf)
  expect_true(all(is.na(fns$gr(thp))))

  skip_on_cran()
  for (case in cases) {
    expect_equal(case$gr(case$th), num_grad(case$lp, case$th), tolerance = 1e-6)
  }
})

test_that("cor_marginals = \"scan\" gives every correlation a scan of its own", {
  skip_on_cran()
  dat <- lavaan::HolzingerSwineford1939
  fits <- lapply(c("scan", "hybrid", "draws"), function(cm) {
    set.seed(9)
    acfa(
      hs_model,
      dat,
      std.lv = TRUE,
      silent = TRUE,
      nsamp = 4000,
      control = list(cor_map = "xcpc", cor_marginals = cm)
    )
  })
  int <- get_inlavaan_internal(fits[[1]])
  cors <- c("visual~~textual", "visual~~speed", "textual~~speed")
  # No correlation comes from the draws
  expect_identical(rownames(int$cor_scans), "textual~~speed")
  expect_false(any(cors %in% colnames(int$summary_draws)))
  expect_false(any(
    cors %in% rownames(int$approx_data)[-seq_along(int$theta_star)]
  ))
  # The scan is of a coordinate whose tanh is the correlation
  sc <- int$cor_scans["textual~~speed", ]
  q <- tanh(qsnorm(c(0.025, 0.975), sc$xi, sc$omega, sc$alpha))
  expect_equal(
    unname(unlist(int$summary["textual~~speed", c("2.5%", "97.5%")])),
    q,
    tolerance = 1e-8
  )
  # Its summary agrees with those from the draws, which carry Monte Carlo
  # error, within a fraction of a posterior SD
  cols <- c("Mean", "SD", "2.5%", "50%", "97.5%")
  for (f in fits[-1]) {
    other <- get_inlavaan_internal(f)$summary["textual~~speed", cols]
    s <- int$summary["textual~~speed", cols]
    expect_lt(max(abs(unlist(s) - unlist(other))) / s$SD, 0.2)
  }
  # The exact rows are those of "hybrid"
  expect_equal(
    int$summary[cors[1:2], cols],
    get_inlavaan_internal(fits[[2]])$summary[cors[1:2], cols]
  )
  # Intervals at another level come from the same marginal
  pe <- parameterestimates(fits[[1]], level = 0.9)
  at <- which(pe$lhs == "textual" & pe$op == "~~" & pe$rhs == "speed")
  expect_equal(
    c(pe$ci.lower[at], pe$ci.upper[at]),
    tanh(qsnorm(c(0.05, 0.95), sc$xi, sc$omega, sc$alpha)),
    tolerance = 1e-3
  )
  # summary() and plot() read the scan
  expect_no_error(utils::capture.output(summary(fits[[1]])))
  expect_s3_class(plot(fits[[1]]), "ggplot")
})

test_that("cor_marginals = \"scan\" works with cov_as_cor, Gaussian marginals and groups", {
  skip_on_cran()
  dat <- lavaan::HolzingerSwineford1939
  fit_scan <- function(...) {
    set.seed(10)
    acfa(
      hs_model,
      dat,
      std.lv = TRUE,
      silent = TRUE,
      control = list(cor_map = "xcpc", cor_marginals = "scan"),
      ...
    )
  }
  # cov_as_cor
  int <- get_inlavaan_internal(fit_scan(cov_as_cor = TRUE))
  expect_identical(rownames(int$cor_scans), "textual~~speed")
  expect_false("textual~~speed" %in% colnames(int$summary_draws))
  # Gaussian marginals: "scan" acts as "hybrid"
  int <- get_inlavaan_internal(fit_scan(marginal_method = "gaussian"))
  expect_null(int$cor_scans)
  expect_true("textual~~speed" %in% colnames(int$summary_draws))
  # Two groups: a block in each
  int <- get_inlavaan_internal(fit_scan(group = "school"))
  expect_setequal(
    rownames(int$cor_scans),
    c("textual~~speed", "textual~~speed.g2")
  )
  expect_false(any(grepl("~~", colnames(int$summary_draws))))
})

test_that("cor_marginals = \"scan\" works for a residual block that is a cycle", {
  skip_on_cran()
  model <- "
    ind60 =~ x1 + x2 + x3
    dem60 =~ y1 + y2 + y3 + y4
    dem65 =~ y5 + y6 + y7 + y8
    dem60 ~ ind60
    dem65 ~ ind60 + dem60
    y2 ~~ y4 + y6
    y4 ~~ y8
    y6 ~~ y8
  "
  set.seed(11)
  fit <- asem(
    model,
    lavaan::PoliticalDemocracy,
    silent = TRUE,
    cov_as_cor = TRUE,
    control = list(cor_map = "xcpc", cor_marginals = "scan")
  )
  int <- get_inlavaan_internal(fit)
  b <- attr(int$partable, "cor_map")$blocks[[1]]
  expect_false(b$chordal)
  cors <- int$partable$names[b$rows]
  expect_setequal(rownames(int$cor_scans), cors[!b$exact])
  expect_false(any(cors %in% colnames(int$summary_draws)))
  pe <- parameterestimates(fit, level = 0.9)
  pe <- pe[paste0(pe$lhs, pe$op, pe$rhs) %in% cors, ]
  expect_true(all(pe$ci.lower < pe$est & pe$est < pe$ci.upper))
  expect_true(all(abs(c(pe$ci.lower, pe$ci.upper)) < 1))
})

test_that("a correlation that cannot be scanned is summarised from the draws", {
  skip_on_cran()
  local_mocked_bindings(
    cor_block_scan = function(...) stop("No scan here.")
  )
  set.seed(12)
  fit <- acfa(
    hs_model,
    lavaan::HolzingerSwineford1939,
    std.lv = TRUE,
    silent = TRUE,
    vb_correction = "none",
    sn_fit_sample = FALSE,
    control = list(cor_map = "xcpc", cor_marginals = "scan")
  )
  int <- get_inlavaan_internal(fit)
  expect_equal(nrow(int$cor_scans), 0L)
  expect_identical(
    attr(int$cor_scans, "fallback"),
    c("textual~~speed" = "No scan here.")
  )
  expect_true("textual~~speed" %in% colnames(int$summary_draws))
  expect_no_error(parameterestimates(fit, level = 0.9))
  # An error in the choice of the orders does the same for the whole block
  local_mocked_bindings(
    cor_block_orders = function(...) stop("No orders here.")
  )
  set.seed(12)
  fit <- acfa(
    hs_model,
    lavaan::HolzingerSwineford1939,
    std.lv = TRUE,
    silent = TRUE,
    vb_correction = "none",
    sn_fit_sample = FALSE,
    control = list(cor_map = "xcpc", cor_marginals = "scan")
  )
  int <- get_inlavaan_internal(fit)
  expect_identical(
    attr(int$cor_scans, "fallback"),
    c("textual~~speed" = "No orders here.")
  )
  expect_true("textual~~speed" %in% colnames(int$summary_draws))
})
