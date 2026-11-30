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
