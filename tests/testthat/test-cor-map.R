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
      if (scale < 40) {
        expect_gt(min(eigen(R, symmetric = TRUE)$values), 0)
      }
      # The pairs that are not free are exact zeros of the implied matrix
      S <- tcrossprod(st$U)
      Rimp <- S / sqrt(outer(diag(S), diag(S)))
      zero <- lower.tri(R) & R == 0
      expect_lt(max(abs(Rimp[zero]), 0), 1e-12)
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

test_that("the log Jacobian and the gradient match differences", {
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
    stick("speed =~ x7 + x8 + x9\n visual =~ x1 + x2 + x3
           textual =~ x4 + x5 + x6"),
    c("speed", "visual", "textual")
  )
  # A chordal pattern that is not dense takes an order with no fill-in
  b <- cor_map_spec(
    cor_setup(paste(hs_model, "x1 ~~ x4 + x7\n x4 ~~ x9", sep = "\n"), dat)
  )$blocks[[2]]
  expect_true(b$chordal)
})

test_that("the exact pairs are those whose Jacobian row has one entry", {
  set.seed(8)
  for (b in cor_patterns()) {
    J <- cor_block_jacobian(cor_block_fwd(stats::rnorm(b$m), b), b)
    expect_identical(b$exact, rowSums(abs(J) > 1e-12) == 1)
  }
  # A dense block has d - 1 exact pairs
  expect_equal(sum(cor_patterns()$dense5$exact), 4L)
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
      control = list(cor_marginals = cm)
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
