# Approximate equality constraints: `wiggle` and `wiggle.sd` (R/wiggle.R)

## ----- The tether in the prior cache -------------------------------------------

test_that("the tether adds normal priors centred on the anchors", {
  # Three own priors, and three followers: two on anchor 1 and one on anchor 2
  cache <- list(
    free_id = 1:3,
    trans_type = c(0L, 0L, 0L),
    prior_type = c(1L, 1L, 1L),
    p1 = c(0, 0.5, -1),
    p2 = c(10, 2, 3),
    prior_names = c("normal(0,10)", "normal(0.5,2)", "normal(-1,3)"),
    tether = list(
      follow = 4:6,
      anchor = c(1L, 1L, 2L),
      sd = c(0.1, 0.1, 0.5),
      names = c("f4", "f5", "f6")
    )
  )
  theta <- c(0.3, -0.2, 1.1, 0.42, 0.18, -0.6)

  by_hand <- sum(dnorm(theta[1:3], c(0, 0.5, -1), c(10, 2, 3), log = TRUE)) +
    sum(dnorm(theta[4:6], theta[c(1, 1, 2)], c(0.1, 0.1, 0.5), log = TRUE))
  expect_equal(prior_logdens_vectorized(theta, cache), by_hand)

  parts <- prior_logdens_vectorized(theta, cache, debug = TRUE)
  expect_named(parts$tether, c("f4", "f5", "f6"))

  grad <- prior_grad_vectorized(theta, cache)
  expect_length(grad, 6L)
  h <- 1e-5
  num_grad <- vapply(
    seq_along(theta),
    function(i) {
      tp <- tm <- theta
      tp[i] <- tp[i] + h
      tm[i] <- tm[i] - h
      (prior_logdens_vectorized(tp, cache) -
        prior_logdens_vectorized(tm, cache)) /
        (2 * h)
    },
    numeric(1)
  )
  expect_equal(grad, num_grad, tolerance = 1e-6)
})

## ----- Selection of the sets ---------------------------------------------------

# The parameter table that lavaan builds for inlavaan(), without a fit
wiggle_table <- function(model, data, fun = lavaan::cfa, ...) {
  fit <- fun(
    model,
    data = data,
    ceq.simple = TRUE,
    do.fit = FALSE,
    parser = "old",
    ...
  )
  fit@ParTable
}

hs_two <- "
  visual  =~ x1 + x2 + x3
  textual =~ x4 + x5 + x6
"

test_that("wiggle_sets() selects loadings and intercepts by group.equal", {
  pt <- wiggle_table(
    hs_two,
    lavaan::HolzingerSwineford1939,
    group = "school",
    group.equal = c("loadings", "intercepts")
  )
  sets <- wiggle_sets(pt, c("intercepts", "loadings"), c(0.05, 0.2))
  # Six intercept sets and four loading sets, each of the two groups
  expect_length(sets, 10L)
  entries <- vapply(sets, `[[`, "", "entry")
  expect_identical(entries, rep(c("intercepts", "loadings"), c(6L, 4L)))
  expect_identical(
    vapply(sets, `[[`, 0, "sd"),
    rep(c(0.05, 0.2), c(6L, 4L))
  )
  for (s in sets) {
    expect_length(s$rows, 2L)
    expect_identical(pt$group[s$rows], c(1L, 2L))
    expect_identical(pt$free[s$rows[1]], pt$free[s$rows[2]])
  }
  anchors <- vapply(sets[1:6], function(s) s$rows[1], 0L)
  expect_identical(pt$lhs[anchors], paste0("x", 1:6))
  expect_true(all(pt$op[anchors] == "~1"))
  # A latent mean is not an intercept
  expect_error(wiggle_sets(pt, "means", 0.1), class = "inlavaan_wiggle_empty")
})

test_that("wiggle_sets() selects latent means and regressions", {
  growth_data <- lavaan::Demo.growth
  growth_data$g <- rep(1:2, length.out = nrow(growth_data))
  pt <- wiggle_table(
    "i =~ 1*t1 + 1*t2 + 1*t3 + 1*t4
     s =~ 0*t1 + 1*t2 + 2*t3 + 3*t4",
    growth_data,
    fun = lavaan::growth,
    group = "g",
    group.equal = "means"
  )
  sets <- wiggle_sets(pt, "means", 0.1)
  expect_length(sets, 2L)
  expect_identical(
    vapply(sets, function(s) pt$lhs[s$rows[1]], ""),
    c("i", "s")
  )
  # A growth model fixes the intercepts of the observed variables
  expect_error(
    wiggle_sets(pt, "intercepts", 0.1),
    class = "inlavaan_wiggle_empty"
  )

  pt <- wiggle_table(
    paste(hs_two, "textual ~ visual"),
    lavaan::HolzingerSwineford1939,
    fun = lavaan::sem,
    group = "school",
    group.equal = "regressions"
  )
  sets <- wiggle_sets(pt, "regressions", 0.1)
  expect_length(sets, 1L)
  expect_identical(pt$op[sets[[1]]$rows], c("~", "~"))
})

test_that("a label in wiggle wins over a type of the same name", {
  # As a type, "intercepts" would select nothing here
  pt <- wiggle_table(
    "visual =~ x1 + intercepts*x2 + intercepts*x3
     textual =~ x4 + x5 + x6",
    lavaan::HolzingerSwineford1939,
    meanstructure = TRUE
  )
  sets <- wiggle_sets(pt, "intercepts", 0.1)
  expect_length(sets, 1L)
  expect_identical(pt$rhs[sets[[1]]$rows], c("x2", "x3"))
  expect_identical(sets[[1]]$entry, "intercepts")
})

test_that("wiggle_unpack() gives each follower a free index of its own", {
  pt <- wiggle_table(
    hs_two,
    lavaan::HolzingerSwineford1939,
    group = "school",
    group.equal = c("loadings", "intercepts")
  )
  sets <- wiggle_sets(pt, "intercepts", 0.1)
  pt_new <- wiggle_unpack(pt, sets)
  followers <- vapply(sets, function(s) s$rows[2], 0L)
  expect_true(all(pt_new$label[followers] == ""))
  # Free indices are 1, 2, ... in order of first appearance
  fr <- pt_new$free[pt_new$free > 0L]
  expect_identical(unique(fr), seq_len(max(fr)))
  expect_identical(max(pt_new$free), max(pt$free) + 6L)
  expect_false(any(duplicated(pt_new$free[followers])))
  expect_false(any(pt_new$free[followers] %in% pt_new$free[-followers]))
  # The loadings still share their free indices
  loadings <- which(pt_new$op == "=~" & pt_new$free > 0L)
  expect_identical(anyDuplicated(pt_new$free[loadings]) > 0L, TRUE)
})
