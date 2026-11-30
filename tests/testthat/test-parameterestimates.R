hs <- lavaan::HolzingerSwineford1939
mod <- "visual =~ x1 + a*x2 + a*x3\n textual =~ x4 + x5 + x6\n d := a^2"
# Skew-normal marginals, with skew-normals fitted to the draws of the
# covariance and of the := parameter.
set.seed(1)
fit_sn <- acfa(mod, hs, nsamp = 50, test = "none", silent = TRUE)
# Normal marginals, with the covariances and the := parameter summarised from
# their draws.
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

# The rows of a table that have a row in the summary, and that row
pe_rows <- function(fit, level = 0.95) {
  tab <- pe_table(fit, level = level)
  has <- !is.na(tab$summary_row)
  list(tab = tab[has, ], srow = tab$summary_row[has])
}

# One row of a table by lhs, op and rhs
pe_row <- function(pe, lhs, op, rhs) {
  unlist(pe[pe$lhs == lhs & pe$op == op & pe$rhs == rhs, ][
    c("est", "se", "ci.lower", "ci.upper")
  ])
}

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

test_that("parameterestimates() has lavaan's columns and no z or p-value", {
  pe <- parameterestimates(fit_sn)
  expect_named(
    pe,
    c("lhs", "op", "rhs", "label", "est", "se", "ci.lower", "ci.upper")
  )
  expect_false(any(c("z", "pvalue") %in% names(pe)))
  expect_identical(class(pe), c("lavaan.data.frame", "data.frame"))
  for (col in c("est", "se", "ci.lower", "ci.upper")) {
    expect_type(pe[[col]], "double")
  }
  # The rows and the identifying columns are lavaan's
  id <- c("lhs", "op", "rhs", "label")
  expect_identical(pe[id], lavaan::parameterEstimates(fit_sn)[id])
})

test_that("parameterestimates() gives the numbers of the summary", {
  pe <- parameterestimates(fit_sn)
  summ <- get_inlavaan_internal(fit_sn, "summary")
  stored <- function(nm) {
    unlist(summ[nm, c("Mean", "SD", "2.5%", "97.5%")], use.names = FALSE)
  }
  a_rows <- which(pe$label == "a")
  expect_length(a_rows, 2L)
  for (r in a_rows) {
    expect_identical(
      unlist(pe[r, c("est", "se", "ci.lower", "ci.upper")], use.names = FALSE),
      stored("a")
    )
  }
  expect_identical(
    unname(pe_row(pe, "textual", "=~", "x5")),
    stored("textual=~x5")
  )
  expect_identical(
    unname(pe_row(pe, "visual", "~~", "textual")),
    stored("visual~~textual")
  )
  expect_identical(unname(pe_row(pe, "d", ":=", "a^2")), stored("d"))
  # A fixed loading
  expect_identical(unname(pe_row(pe, "visual", "=~", "x1")), c(1, 0, 1, 1))

  # summary() prints the same numbers
  out <- capture.output(summary(fit_sn))
  x5 <- sprintf("%.3f", pe_row(pe, "textual", "=~", "x5"))
  expect_true(any(grepl(
    paste0("^ +x5 +", paste(x5, collapse = " +"), " "),
    out
  )))
})

test_that("the quantiles computed again are the stored ones", {
  for (fit in list(fit_sn, fit_gauss)) {
    int <- get_inlavaan_internal(fit)
    expect_equal(
      unname(summary_quantiles(int, c(0.025, 0.25, 0.75, 0.975))),
      unname(as.matrix(int$summary[, c("2.5%", "25%", "75%", "97.5%")])),
      tolerance = 1e-12
    )
    # Level 0.5 takes the computed path, and gives the quartiles
    half <- pe_rows(fit, level = 0.5)
    expect_equal(
      half$tab$ci.lower,
      int$summary[half$srow, "25%"],
      tolerance = 1e-12
    )
    expect_equal(
      half$tab$ci.upper,
      int$summary[half$srow, "75%"],
      tolerance = 1e-12
    )
  }
})

test_that("the interval at another level comes from the marginal or the draws", {
  int <- get_inlavaan_internal(fit_sn)
  m <- length(int$theta_star)
  pe <- parameterestimates(fit_sn, level = 0.9)

  # A free parameter: ginv of the quantiles of its skew-normal marginal
  i <- match("textual=~x5", rownames(int$summary))
  sn <- int$approx_data[i, ]
  ptfree <- which(int$partable$free > 0L & !duplicated(int$partable$free))
  ginv <- int$partable$ginv[[ptfree[i]]]
  expect_equal(
    unname(pe_row(pe, "textual", "=~", "x5")[c("ci.lower", "ci.upper")]),
    ginv(qsnorm(c(0.05, 0.95), sn[["xi"]], sn[["omega"]], sn[["alpha"]]))
  )

  # A := parameter: the skew-normal fitted to its draws
  ad <- int$approx_data[-seq_len(m), , drop = FALSE]
  sn_d <- ad["d", ]
  expect_equal(
    unname(pe_row(pe, "d", ":=", "a^2")[c("ci.lower", "ci.upper")]),
    qsnorm(c(0.05, 0.95), sn_d[["xi"]], sn_d[["omega"]], sn_d[["alpha"]])
  )

  # Its kept draws, when no skew-normal is fitted to them
  y <- get_inlavaan_internal(fit_gauss, "summary_draws")[, "d"]
  expect_equal(
    unname(pe_row(
      parameterestimates(fit_gauss, level = 0.9),
      "d",
      ":=",
      "a^2"
    )[c("ci.lower", "ci.upper")]),
    stats::quantile(y[is.finite(y)], c(0.05, 0.95), names = FALSE)
  )
})

test_that("the intervals nest across levels and draw no random numbers", {
  for (fit in list(fit_sn, fit_gauss)) {
    pe95 <- parameterestimates(fit)
    pe90 <- parameterestimates(fit, level = 0.9)
    spread <- pe95$se > 0
    expect_true(all(pe90$ci.lower >= pe95$ci.lower))
    expect_true(all(pe90$ci.upper <= pe95$ci.upper))
    expect_true(all(pe90$ci.lower[spread] > pe95$ci.lower[spread]))
    expect_true(all(pe90$ci.upper[spread] < pe95$ci.upper[spread]))
    # The computed path next to 0.95 meets the stored one
    near <- parameterestimates(fit, level = 0.95 - 1e-8)
    expect_equal(near$ci.lower, pe95$ci.lower, tolerance = 1e-6)
    expect_equal(near$ci.upper, pe95$ci.upper, tolerance = 1e-6)
    expect_identical(parameterestimates(fit, level = 0.95), pe95)
  }

  set.seed(3)
  seed <- .Random.seed
  pe1 <- parameterestimates(fit_gauss, level = 0.9)
  expect_identical(.Random.seed, seed)
  expect_identical(parameterestimates(fit_gauss, level = 0.9), pe1)
})

test_that("a bad level is an error", {
  for (bad in list(0, 1, -0.1, 1.5, NA, c(0.9, 0.95), "0.9")) {
    expect_error(
      parameterestimates(fit_sn, level = bad),
      class = "inlavaan_pe_level"
    )
  }
  expect_error(
    parameterestimates(fit_sn, se = FALSE, level = 2),
    class = "inlavaan_pe_level"
  )
})

test_that("the arguments of lavaan choose the columns and the rows", {
  pe <- parameterestimates(fit_sn, se = FALSE)
  expect_false(any(c("se", "ci.lower", "ci.upper") %in% names(pe)))
  pe <- parameterestimates(fit_sn, ci = FALSE)
  expect_true("se" %in% names(pe))
  expect_false(any(c("ci.lower", "ci.upper") %in% names(pe)))

  free <- parameterestimates(fit_sn, remove.nonfree = TRUE)
  expect_identical(parameterestimates(fit_sn, remove_nonfree = TRUE), free)
  expect_true(all(free$se > 0))
  expect_false(any(parameterestimates(fit_sn, remove.def = TRUE)$op == ":="))
  expect_named(
    parameterestimates(fit_sn, plabel = TRUE),
    c(
      "lhs",
      "op",
      "rhs",
      "label",
      "est",
      "se",
      "ci.lower",
      "ci.upper",
      "plabel"
    )
  )
})

test_that("arguments that ask for other output are an error", {
  cls <- "inlavaan_pe_args"
  expect_error(parameterestimates(fit_sn, standardized = TRUE), class = cls)
  expect_error(parameterestimates(fit_sn, standardised = TRUE), class = cls)
  expect_error(parameterestimates(fit_sn, rsquare = TRUE), class = cls)
  expect_error(parameterestimates(fit_sn, fmi = TRUE), class = cls)
  expect_error(parameterestimates(fit_sn, output = "text"), class = cls)
  expect_error(parameterestimates(fit_sn, foo = 1), class = cls)
  expect_error(parameterestimates(fit_sn, 0.9), class = cls)
  expect_error(parameterestimates(fit_sn, se = NA), class = cls)
  expect_error(
    parameterestimates(fit_sn, remove.eq = TRUE, remove_eq = TRUE),
    class = cls
  )
  expect_error(
    parameterestimates(get_inlavaan_internal(fit_sn)),
    class = cls
  )

  # Arguments that ask for nothing are accepted quietly
  expect_no_warning(
    pe <- parameterestimates(
      fit_sn,
      zstat = FALSE,
      pvalue = FALSE,
      standardized = FALSE,
      rsquare = FALSE,
      header = FALSE,
      output = "data.frame",
      se = TRUE,
      ci = TRUE
    )
  )
  expect_identical(pe, parameterestimates(fit_sn))
})

test_that("the table works as a plain data frame", {
  pe <- parameterestimates(fit_sn)
  expect_identical(class(as.data.frame(pe)), "data.frame")
  expect_type(pe[pe$op == "=~", "est"], "double")
  expect_output(print(pe))
  expect_identical(parameterEstimates, parameterestimates)
})

test_that("a lavaan fit gets what lavaan gives it", {
  lav <- lavaan::cfa("visual =~ x1 + x2 + x3", hs)
  expect_identical(parameterestimates(lav), lavaan::parameterEstimates(lav))
  expect_identical(parameterEstimates(lav), lavaan::parameterEstimates(lav))
  expect_identical(
    parameterestimates(lav, standardized = TRUE, level = 0.9),
    lavaan::parameterEstimates(lav, standardized = TRUE, level = 0.9)
  )
  expect_identical(
    parameterestimates(lav, TRUE, FALSE),
    lavaan::parameterEstimates(lav, TRUE, FALSE)
  )
  expect_identical(
    parameterestimates(lav, remove.def = TRUE),
    lavaan::parameterEstimates(lav, remove.def = TRUE)
  )
})

test_that("a fit made before the kept draws gives what it can", {
  old_sn <- fit_sn
  old_sn@external$inlavaan_internal$summary_draws <- NULL
  expect_identical(
    parameterestimates(old_sn, level = 0.9),
    parameterestimates(fit_sn, level = 0.9)
  )

  old_gauss <- fit_gauss
  old_gauss@external$inlavaan_internal$summary_draws <- NULL
  expect_identical(
    parameterestimates(old_gauss),
    parameterestimates(fit_gauss)
  )
  err <- expect_error(
    parameterestimates(old_gauss, level = 0.9),
    class = "inlavaan_old_fit"
  )
  msg <- cli::ansi_strip(conditionMessage(err))
  expect_match(msg, "x1~~x4", fixed = TRUE)
  expect_match(msg, "\"d\"", fixed = TRUE)
  # Without the intervals, no draws are needed
  expect_no_error(parameterestimates(old_gauss, level = 0.9, ci = FALSE))
})

test_that("parameterestimates() has the group columns of a multigroup fit", {
  mod_mg <- "visual =~ x1 + x2 + x3\n textual =~ x4 + x5 + x6"
  fit_mg <- acfa(
    mod_mg,
    hs,
    group = "school",
    group.equal = "loadings",
    nsamp = 3,
    test = "none",
    marginal_method = "gaussian",
    vb_correction = "none",
    silent = TRUE
  )
  pe <- parameterestimates(fit_mg)
  lav <- lavaan::parameterEstimates(lavaan::cfa(
    mod_mg,
    hs,
    group = "school",
    group.equal = "loadings"
  ))
  id <- c("lhs", "op", "rhs", "block", "group", "label")
  expect_true(all(c("block", "group") %in% names(pe)))
  expect_identical(pe[id], lav[id])
  # The two groups share each loading held equal
  load <- pe[pe$op == "=~" & pe$se > 0, ]
  for (lab in unique(load$label)) {
    rows <- load[load$label == lab, c("est", "se", "ci.lower", "ci.upper")]
    expect_identical(nrow(rows), 2L)
    expect_identical(unlist(rows[1, ]), unlist(rows[2, ]))
  }
})

test_that("parameterestimates() works for other kinds of model", {
  # Each fit takes about a second
  skip_on_cran()

  # Two levels
  mod_tl <- "
    level: 1
      fw =~ y1 + y2 + y3
    level: 2
      fb =~ y1 + y2 + y3
  "
  fit_tl <- asem(
    mod_tl,
    lavaan::Demo.twolevel,
    cluster = "cluster",
    nsamp = 3,
    test = "none",
    marginal_method = "gaussian",
    vb_correction = "none",
    silent = TRUE
  )
  pe <- parameterestimates(fit_tl)
  # lavaan's own table of the fit ends with est
  frame <- lavaan::parameterEstimates(fit_tl)
  expect_identical(names(pe), c(names(frame), "se", "ci.lower", "ci.upper"))
  expect_true(all(c("block", "level") %in% names(pe)))
  lav <- lavaan::parameterEstimates(lavaan::sem(
    mod_tl,
    lavaan::Demo.twolevel,
    cluster = "cluster"
  ))
  id <- c("lhs", "op", "rhs", "block", "level")
  expect_identical(pe[id], lav[id])

  # Missing data
  hs_miss <- hs
  set.seed(4)
  hs_miss$x1[sample(nrow(hs), 30)] <- NA
  fit_miss <- acfa(
    "visual =~ x1 + x2 + x3",
    hs_miss,
    missing = "ml",
    nsamp = 3,
    test = "none",
    marginal_method = "gaussian",
    silent = TRUE
  )
  pe <- parameterestimates(fit_miss)
  expect_false(anyNA(pe$ci.lower[pe$se > 0]))

  # Ordinal data
  hs_ord <- hs
  for (v in c("x1", "x2", "x3")) {
    hs_ord[[v]] <- ordered(cut(hs[[v]], 3, labels = FALSE))
  }
  set.seed(5)
  fit_ord <- suppressWarnings(acfa(
    "visual =~ x1 + x2 + x3",
    hs_ord,
    nsamp = 20,
    test = "none",
    marginal_method = "gaussian",
    silent = TRUE
  ))
  int <- get_inlavaan_internal(fit_ord)
  pe <- parameterestimates(fit_ord, level = 0.5)
  scaling <- pe[pe$op == "~*~", ]
  expect_true(all(scaling$se > 0))
  delta_names <- paste0(scaling$lhs, "~*~", scaling$rhs)
  expect_setequal(colnames(int$summary_draws), delta_names)
  expect_equal(
    scaling$ci.lower,
    int$summary[delta_names, "25%"],
    tolerance = 1e-12
  )
  expect_equal(
    scaling$ci.upper,
    int$summary[delta_names, "75%"],
    tolerance = 1e-12
  )
  intercepts <- pe[pe$op == "~1" & pe$lhs %in% c("x1", "x2", "x3"), ]
  expect_true(nrow(intercepts) > 0L)
  expect_true(all(intercepts$se == 0))

  # Random slopes
  fit_rs <- muffle_fit_diagnostics(shared_rs_fit())
  pe <- parameterestimates(fit_rs)
  expect_false(any(pe$op == "=~" & pe$lhs == "s1" & pe$rhs == "s1"))
  expect_identical(
    unname(pe_row(pe, "fw", "~", "x1")),
    c(0, 0, 0, 0)
  )

  # Composites: the variance holds its posterior mean
  fit_comp <- asem(
    "C <~ x1 + x2 + x3\n x4 ~ C\n x5 ~ C",
    hs,
    nsamp = 3,
    test = "none",
    marginal_method = "gaussian",
    vb_correction = "none",
    silent = TRUE
  )
  pe <- parameterestimates(fit_comp)
  summ <- get_inlavaan_internal(fit_comp, "summary")
  expect_identical(
    pe$est[pe$lhs == "C" & pe$op == "~~" & pe$rhs == "C"],
    summ["C~~C", "Mean"]
  )
})
