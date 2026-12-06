dat <- lavaan::HolzingerSwineford1939
mod <- "
  visual  =~ x1 + x2 + x3
  textual =~ x4 + x5 + x6
"
fit <- acfa(
  mod,
  dat,
  meanstructure = TRUE,
  marginal_method = "gaussian",
  vb_correction = "none",
  test = "none",
  silent = TRUE,
  nsamp = 3
)

test_that("fitted() returns model-implied moments for INLAvaan objects", {
  fv <- fitted(fit)
  expect_type(fv, "list")
  expect_true("cov" %in% names(fv))
  ov <- lavaan::lavNames(fit, "ov")
  expect_equal(dim(fv$cov), c(length(ov), length(ov)))
  # BLAS products can round the two triangles differently, so symmetry is
  # checked to a tolerance and not with isSymmetric().
  fcov <- unclass(fv$cov)
  expect_equal(fcov, t(fcov), tolerance = 1e-10)
})

test_that("fitted() includes the mean vector with a mean structure", {
  fv <- fitted(fit)
  expect_true("mean" %in% names(fv))
  expect_length(fv$mean, length(lavaan::lavNames(fit, "ov")))
})

test_that("fitted(type = 'ov') returns casewise predicted values", {
  cw <- fitted(fit, type = "ov")
  expect_true(is.matrix(cw))
  expect_equal(nrow(cw), nrow(dat))
  expect_equal(ncol(cw), length(lavaan::lavNames(fit, "ov")))
})

test_that("fitted.values() matches fitted()", {
  expect_equal(fitted.values(fit), fitted(fit))
})
