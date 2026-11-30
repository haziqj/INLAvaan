hs <- lavaan::HolzingerSwineford1939
mod <- "visual =~ x1 + a*x2 + a*x3\n textual =~ x4 + x5 + x6\n d := a^2"
# Skew-normal marginals, with skew-normals fitted to the draws of the
# covariance and of the := parameter
set.seed(1)
fit_sn <- acfa(mod, hs, nsamp = 50, test = "none", silent = TRUE)
# Normal marginals, with the covariances and the := parameter summarised from
# their draws
set.seed(2)
fit_gauss <- acfa(
  paste(mod, "\n x1 ~~ x4"),
  hs,
  nsamp = 50,
  test = "none",
  marginal_method = "gaussian",
  vb_correction = "none",
  silent = TRUE
)

test_that("a fit keeps the draws of the summaries with no fitted skew-normal", {
  int_sn <- get_inlavaan_internal(fit_sn)
  expect_identical(dim(int_sn$summary_draws), c(50L, 0L))

  int <- get_inlavaan_internal(fit_gauss)
  draws <- int$summary_draws
  expect_setequal(colnames(draws), c("visual~~textual", "x1~~x4", "d"))
  expect_identical(nrow(draws), 50L)
  # The stored quantiles are those of the kept draws
  for (nm in colnames(draws)) {
    expect_identical(
      stats::quantile(draws[, nm], c(0.025, 0.975), names = FALSE),
      unname(unlist(int$summary[nm, c("2.5%", "97.5%")]))
    )
  }
})
