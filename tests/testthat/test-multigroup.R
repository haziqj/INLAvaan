dat <- lavaan::HolzingerSwineford1939
mod <- "
    visual  =~ x1 + x2 # + x3
    textual =~ x4 + x5 # + x6
    # speed   =~ x7 + x8 + x9
  "
NSAMP <- 3
STDLV <- TRUE

test_that("Multigroup fitting and testing", {
  skip_on_cran()
  # Configural invariance
  expect_no_error({
    fit1 <- acfa(
      mod,
      dat,
      silent = TRUE,
      test = "none",
      nsamp = NSAMP,
      std.lv = STDLV,
      group = "school"
    )
  })
  expect_no_error(out <- capture.output(summary(fit1)))

  # Weak invariance
  expect_no_error({
    fit2 <- acfa(
      mod,
      dat,
      silent = TRUE,
      test = "none",
      nsamp = NSAMP,
      std.lv = STDLV,
      group = "school",
      group.equal = "loadings"
    )
  })
  expect_no_error(out <- capture.output(summary(fit2)))

  # Weak invariance
  expect_no_error({
    fit3 <- acfa(
      mod,
      dat,
      silent = TRUE,
      test = "none",
      nsamp = NSAMP,
      std.lv = STDLV,
      group = "school",
      group.equal = c("intercepts", "loadings")
    )
  })
  expect_no_error(out <- capture.output(summary(fit3)))

  # Comparison
  expect_no_error({
    cp <- compare(fit1, fit2, fit3)
    out <- capture.output(print(cp))
  })

  expect_equal(
    lavaan::lavInspect(fit1, "optim")$dx,
    rep(0, length(lavaan::lavInspect(fit1, "optim")$dx)),
    tolerance = 1e-3
  )
  expect_equal(
    lavaan::lavInspect(fit2, "optim")$dx,
    rep(0, length(lavaan::lavInspect(fit2, "optim")$dx)),
    tolerance = 1e-3
  )
  expect_equal(
    lavaan::lavInspect(fit3, "optim")$dx,
    rep(0, length(lavaan::lavInspect(fit3, "optim")$dx)),
    tolerance = 1e-3
  )
})

test_that("Gradients are correct (Finite Difference Check)", {
  # The engine compares the analytic gradient at the mode with central
  # differences of the log-posterior, and grad_gap is the gap in posterior
  # SDs.
  # Analytic-vs-finite-difference agreement is sensitive to BLAS/compiler
  # differences across CRAN check flavours -- too fragile to assert there.
  skip_on_cran()
  fit <- acfa(mod, dat, test = "none", silent = TRUE, nsamp = 3)
  gap <- get_inlavaan_internal(fit)$engine$diagnostics$marginals$grad_gap
  expect_true(all(is.finite(gap)))
  expect_lt(max(gap), 0.1)
})

test_that("A model written with group: blocks fits as with group = alone", {
  skip_on_cran()
  # lavaan keeps the labels of `group:` blocks as text in its table ("P",
  # "GW"). Before, the fit stopped in inlavaanify_partable().
  dat_blk <- dat
  dat_blk$grp <- ifelse(dat$school == "Pasteur", "P", "GW")
  mod_blk <- paste0("group: P\n", mod, "group: GW\n", mod)
  fit_args <- list(
    silent = TRUE,
    test = "none",
    nsamp = NSAMP,
    std.lv = STDLV
  )
  set.seed(1)
  fit_blk <- do.call(acfa, c(list(mod_blk, dat_blk, group = "grp"), fit_args))
  set.seed(1)
  fit_grp <- do.call(acfa, c(list(mod, dat, group = "school"), fit_args))
  expect_identical(
    lavaan::parTable(fit_blk)$group,
    lavaan::parTable(fit_grp)$group
  )
  # Two fits through the optimiser, which a BLAS need not round alike
  tol <- 1e-4
  expect_equal(coef(fit_blk), coef(fit_grp), tolerance = tol)
  expect_equal(
    get_inlavaan_internal(fit_blk)$mloglik,
    get_inlavaan_internal(fit_grp)$mloglik,
    tolerance = tol
  )
  out <- capture.output(summary(fit_blk))
  expect_true(any(grepl("Group 2 [GW]", out, fixed = TRUE)))
  pe_blk <- parameterestimates(fit_blk)
  pe_grp <- parameterestimates(fit_grp)
  expect_identical(pe_blk$group, pe_grp$group)
  expect_equal(pe_blk$est, pe_grp$est, tolerance = tol)
  # Row by row, so that looic does not dilute p_loo
  loo_blk <- loo(fit_blk)$estimates
  loo_grp <- loo(fit_grp)$estimates
  for (row in rownames(loo_grp)) {
    expect_equal(loo_blk[row, ], loo_grp[row, ], tolerance = tol, info = row)
  }
  # The draws match, and only the group labels differ
  set.seed(2)
  pr_blk <- suppressMessages(predict(fit_blk, nsamp = 2))
  set.seed(2)
  pr_grp <- suppressMessages(predict(fit_grp, nsamp = 2))
  expect_identical(unique(pr_blk[[1]]$group), c("P", "GW"))
  expect_equal(pr_blk[[1]][-1L], pr_grp[[1]][-1L], tolerance = tol)
  cp <- compare(fit_blk, fit_grp)
  expect_equal(cp$Marg.Loglik[1L], cp$Marg.Loglik[2L], tolerance = tol)

  # In CI the two fits must agree to the default tolerance
  expect_equal(coef(fit_blk), coef(fit_grp))
  expect_equal(
    get_inlavaan_internal(fit_blk)$mloglik,
    get_inlavaan_internal(fit_grp)$mloglik
  )
  expect_equal(pe_blk$est, pe_grp$est)
  expect_equal(loo_blk, loo_grp)
  expect_equal(pr_blk[[1]][-1L], pr_grp[[1]][-1L])
  expect_equal(cp$Marg.Loglik[1L], cp$Marg.Loglik[2L])
})
