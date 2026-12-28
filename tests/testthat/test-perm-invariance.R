test_that("Results do not depend on the order of the latent variables", {
  skip_on_cran()
  dat <- lavaan::HolzingerSwineford1939
  mod1 <- "
    visual  =~ x1 + x2 + x3
    textual =~ x4 + x5 + x6
    speed   =~ x7 + x8 + x9
  "
  mod2 <- "
    speed   =~ x7 + x8 + x9
    visual  =~ x1 + x2 + x3
    textual =~ x4 + x5 + x6
  "
  # lavaan names a covariance by the order of its two latent variables
  rename <- c(
    "speed~~visual" = "visual~~speed",
    "speed~~textual" = "textual~~speed"
  )

  for (scan in c("linear", "plain")) {
    fits <- lapply(list(mod1, mod2), function(mod) {
      acfa(
        mod,
        dat,
        std.lv = TRUE,
        marginal_scan = scan,
        test = "none",
        nsamp = 3,
        silent = TRUE,
        # The xcpc map follows the order of the syntax by design (see
        # cor_map in inlavaan_control()), so the invariance is that of tanh
        control = list(cor_map = "tanh")
      )
    })
    # The factor correlations are summarised from the draws (three here), so
    # the parameters are compared at the VB mean, where every value is
    # deterministic, and coef() on the rows that do not come from the draws
    tidy <- function(x, fit) {
      names(x) <- names(coef(fit))
      hit <- names(x) %in% names(rename)
      names(x)[hit] <- rename[names(x)[hit]]
      x[order(names(x))]
    }
    at_mean <- lapply(fits, function(fit) {
      tidy(get_inlavaan_internal(fit)$theta_star_trans, fit)
    })
    expect_equal(at_mean[[1]], at_mean[[2]], tolerance = 1e-6, label = scan)
    coefs <- lapply(fits, function(fit) tidy(unclass(coef(fit)), fit))
    keep <- !grepl("~~", names(coefs[[1]])) |
      vapply(strsplit(names(coefs[[1]]), "~~"), function(v) v[1] == v[2], NA)
    expect_equal(
      coefs[[1]][keep],
      coefs[[2]][keep],
      tolerance = 1e-4,
      label = scan
    )
    mloglik <- vapply(
      fits,
      function(fit) get_inlavaan_internal(fit)$mloglik,
      numeric(1)
    )
    expect_equal(mloglik[1], mloglik[2], tolerance = 1e-6, label = scan)
  }
})
