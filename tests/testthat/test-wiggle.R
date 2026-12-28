# Approximate equality constraints: `wiggle` and `wiggle.sd` (R/wiggle.R)

## ----- The tether in the prior cache -----------------------------------------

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

## ----- Selection of the sets -------------------------------------------------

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
  as.list(lavaan::parTable(fit))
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

test_that("wiggle_unpack() reads NA in the prior column as no prior", {
  # The table of an INLAvaan fit, given as the model, has NA as the prior of
  # each fixed row and of each row after the first of an equality class.
  fit <- acfa(
    hs_two,
    lavaan::HolzingerSwineford1939,
    group = "school",
    group.equal = c("loadings", "intercepts"),
    nsamp = 3,
    test = "none",
    marginal_method = "gaussian",
    silent = TRUE
  )
  pt <- wiggle_table(
    lavaan::parTable(fit),
    lavaan::HolzingerSwineford1939,
    group = "school"
  )
  sets <- wiggle_sets(pt, "intercepts", 0.1)
  anchors <- vapply(sets, function(s) s$rows[1], 0L)
  followers <- vapply(sets, function(s) s$rows[2], 0L)
  expect_true(all(is.na(pt$prior[followers])))
  # Before, NA counted as a second prior, and the sets had "different priors"
  pt_new <- wiggle_unpack(pt, sets)
  expect_identical(pt_new$prior[anchors], pt$prior[anchors])
  expect_identical(pt_new$prior[followers], rep("", 6))
})

## ----- Fits ------------------------------------------------------------------

hs <- lavaan::HolzingerSwineford1939

# A fast two-group fit of hs_two. Further arguments go to acfa(). A test that
# needs the warnings of the fit gives silent = FALSE.
fit_wiggle <- function(
  ...,
  model = hs_two,
  data = hs,
  nsamp = 3,
  test = "none",
  marginal_method = "gaussian",
  silent = TRUE
) {
  suppressMessages(acfa(
    model,
    data,
    group = "school",
    silent = silent,
    nsamp = nsamp,
    test = test,
    marginal_method = marginal_method,
    ...
  ))
}

# The rows of a parameter table, by lhs, op, rhs and group
pt_rows <- function(pt, op, lhs = NULL, group = NULL) {
  keep <- pt$op == op
  if (!is.null(lhs)) {
    keep <- keep & pt$lhs %in% lhs
  }
  if (!is.null(group)) {
    keep <- keep & pt$group == group
  }
  which(keep)
}

test_that("a wiggle fit gives each follower a free parameter and a tether", {
  skip_on_cran()
  expect_no_warning(
    fit <- fit_wiggle(
      group.equal = c("loadings", "intercepts"),
      wiggle = "intercepts",
      wiggle.sd = 0.05,
      silent = FALSE
    )
  )
  int <- get_inlavaan_internal(fit)
  pt <- int$partable
  ov <- paste0("x", 1:6)
  nu1 <- pt_rows(pt, "~1", ov, group = 1)
  nu2 <- pt_rows(pt, "~1", ov, group = 2)
  expect_identical(pt$lhs[nu2], ov)
  # Each intercept of group 2 has a free index of its own, and the loadings
  # of group 2 share theirs with group 1.
  expect_false(any(pt$free[nu2] %in% pt$free[-nu2]))
  lam1 <- pt_rows(pt, "=~", group = 1)
  lam2 <- pt_rows(pt, "=~", group = 2)
  expect_identical(pt$free[lam2], pt$free[lam1])
  # The followers lose the shared label and are named by their row
  expect_identical(pt$label[nu2], rep("", 6))
  expect_identical(pt$names[nu2], paste0(ov, "~1.g2"))
  expect_identical(pt$wiggle_anchor[nu2], nu1)
  expect_identical(pt$wiggle_sd[nu2], rep(0.05, 6))
  expect_identical(
    pt$prior[nu2],
    paste0("normal(", pt$names[nu1], ",0.05)")
  )
  # The anchor is named by its own label, not by the follower's name
  anchor <- pt$names[nu1][1]
  expect_true(is.character(anchor) && nzchar(anchor))
  expect_false(anchor %in% pt$names[nu2])
  free_names <- pt$names[pt$free > 0L & !duplicated(pt$free)]
  expect_false(anyDuplicated(free_names) > 0L)
  expect_identical(names(int$coefficients)[pt$free[nu2]], paste0(ov, "~1.g2"))
  expect_true(all(paste0(ov, "~1.g2") %in% colnames(vcov(fit))))

  # Six more parameters than the fit with the exact equalities
  pt_hard <- wiggle_table(
    hs_two,
    hs,
    group = "school",
    group.equal = c("loadings", "intercepts")
  )
  expect_identical(max(pt_hard$free), 30L)
  expect_length(int$coefficients, 36L)
  out <- capture.output(summary(fit))
  prior1 <- paste0("normal(", anchor, ",0.05)")
  expect_true(any(grepl(prior1, out, fixed = TRUE)))
  expect_true(any(grepl("Number of approximate equalities +6$", out)))
  # The label format and the row number pin lavaan's layout of the table,
  # which a later lavaan can change.
  expect_match(anchor, "^\\.p[0-9]+\\.$")
  expect_identical(pt$prior[nu2][1], "normal(.p16.,0.05)")
  # The stored prior is the same text whatever OutDec is
  old <- options(OutDec = ",")
  on.exit(options(old), add = TRUE)
  comma <- fit_wiggle(
    group.equal = c("loadings", "intercepts"),
    wiggle = "intercepts",
    wiggle.sd = 0.05
  )
  expect_identical(get_inlavaan_internal(comma)$partable$prior, pt$prior)
})

test_that("the table of a fit, given back as the model, takes wiggle", {
  skip_on_cran()
  fit_hard <- fit_wiggle(group.equal = c("loadings", "intercepts"))
  # Before, the NA priors of the table stopped the fit
  fit_pt <- fit_wiggle(
    model = lavaan::parTable(fit_hard),
    wiggle = "intercepts"
  )
  fit <- fit_wiggle(
    group.equal = c("loadings", "intercepts"),
    wiggle = "intercepts"
  )
  int <- get_inlavaan_internal(fit)
  int_pt <- get_inlavaan_internal(fit_pt)
  expect_identical(names(int_pt$coefficients), names(int$coefficients))
  expect_identical(int_pt$partable$prior, int$partable$prior)
  expect_identical(int_pt$partable$wiggle_anchor, int$partable$wiggle_anchor)
  expect_lt(max(abs(int_pt$theta_star_novbc - int$theta_star_novbc)), 1e-3)
})

test_that("the prior of a wiggle fit has its tethers and their gradient", {
  skip_on_cran()
  int <- fit_wiggle(
    group.equal = c("loadings", "intercepts"),
    wiggle = c("intercepts", "loadings"),
    wiggle.sd = c(0.05, 0.2),
    control = list(debug = TRUE)
  )
  pt <- int$partable
  cache <- prepare_priors_for_optim(pt)
  nu1 <- pt_rows(pt, "~1", paste0("x", 1:6), group = 1)
  nu2 <- pt_rows(pt, "~1", paste0("x", 1:6), group = 2)
  lam1 <- pt_rows(pt, "=~", group = 1)[
    pt$free[pt_rows(pt, "=~", group = 1)] > 0
  ]
  lam2 <- pt_rows(pt, "=~", group = 2)[
    pt$free[pt_rows(pt, "=~", group = 2)] > 0
  ]
  tt <- cache$tether
  expect_identical(tt$follow, pt$free[c(lam2, nu2)])
  expect_identical(tt$anchor, pt$free[c(lam1, nu1)])
  expect_identical(tt$sd, rep(c(0.2, 0.05), c(4L, 6L)))
  expect_false(any(tt$follow %in% cache$free_id))

  set.seed(12)
  theta <- int$theta_star + rnorm(length(int$theta_star), 0, 0.1)
  parts <- prior_logdens_vectorized(theta, cache, debug = TRUE)
  tethers <- dnorm(theta[tt$follow], theta[tt$anchor], tt$sd, log = TRUE)
  expect_equal(
    prior_logdens_vectorized(theta, cache),
    sum(parts$lp + parts$ljcb) + sum(tethers)
  )

  grad <- prior_grad_vectorized(theta, cache)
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
  expect_equal(grad, num_grad, tolerance = 1e-5)
})

## ----- Refusals --------------------------------------------------------------

test_that("wiggle refuses variances, thresholds and composites", {
  expect_error(
    fit_wiggle(group.equal = "residuals", wiggle = "residuals"),
    class = "inlavaan_wiggle_unsupported"
  )
  expect_error(
    fit_wiggle(group.equal = "lv.variances", wiggle = "lv.variances"),
    class = "inlavaan_wiggle_unsupported"
  )
  expect_error(
    fit_wiggle(model = paste(hs_two, "x1 ~~ c(v, v)*x1"), wiggle = "v"),
    class = "inlavaan_wiggle_unsupported"
  )

  expect_error(
    fit_wiggle(group.equal = "loadings", wiggle = "thresholds"),
    class = "inlavaan_wiggle_unsupported"
  )
  # A fit refuses thresholds before it reaches the wiggle sets, so the table
  # comes from lavaan.
  hs_ord <- hs
  for (v in paste0("x", 1:6)) {
    hs_ord[[v]] <- cut(hs[[v]], 3, labels = FALSE)
  }
  pt <- wiggle_table(
    paste(hs_two, "x1 | c(t, t)*t1"),
    hs_ord,
    group = "school",
    ordered = paste0("x", 1:6)
  )
  expect_error(
    wiggle_sets(pt, "t", 0.1),
    "cannot relax equal thresholds"
  )
  expect_error(
    suppressMessages(acfa(
      "comp <~ x1 + x2 + x3
       visual =~ x4 + x5 + x6",
      hs,
      group = "school",
      group.equal = "loadings",
      wiggle = "loadings",
      nsamp = 3,
      test = "none"
    )),
    class = "inlavaan_wiggle_unsupported"
  )
})

test_that("wiggle refuses a label on parameters of two types", {
  pt <- wiggle_table(
    "visual =~ x1 + a*x2 + x3
     x3 ~ a*1",
    hs,
    meanstructure = TRUE
  )
  err <- expect_error(
    wiggle_sets(pt, "a", 0.1),
    class = "inlavaan_wiggle_unsupported"
  )
  expect_match(conditionMessage(err), "loadings and intercepts", fixed = TRUE)
})

test_that("a type with only fixed parameters says so", {
  pt <- wiggle_table(
    hs_two,
    hs,
    group = "school",
    group.equal = c("loadings", "intercepts", "means")
  )
  err <- expect_error(
    wiggle_sets(pt, "means", 0.1),
    class = "inlavaan_wiggle_empty"
  )
  expect_match(conditionMessage(err), "selects only fixed parameters")
  # Free latent means that are not held equal get the hint to hold them equal
  pt <- wiggle_table(hs_two, hs, group = "school", group.equal = "intercepts")
  err <- expect_error(
    wiggle_sets(pt, "means", 0.1),
    class = "inlavaan_wiggle_empty"
  )
  expect_match(conditionMessage(err), "Hold them equal first")
})

test_that("wiggle refuses entries that select no equality", {
  expect_error(
    fit_wiggle(wiggle = "intercepts"),
    class = "inlavaan_wiggle_empty"
  )
  expect_error(
    fit_wiggle(
      model = "visual =~ x1 + c(a, b)*x2 + x3",
      wiggle = "a"
    ),
    class = "inlavaan_wiggle_empty"
  )
  # A label held equal to another by `a == b`. Before, the error said that
  # there was no equality to relax.
  err <- expect_error(
    suppressMessages(acfa(
      "visual =~ x1 + a*x2 + b*x3\n a == b",
      hs,
      wiggle = "a",
      nsamp = 3,
      test = "none"
    )),
    class = "inlavaan_wiggle_constraint"
  )
  expect_match(conditionMessage(err), "a\\s+constraint\\s+holds\\s+it")
  expect_match(conditionMessage(err), "visual=~x3", fixed = TRUE)
  expect_no_match(conditionMessage(err), "no equality to relax")
})

test_that("wiggle refuses overlaps, part of a class and mixed priors", {
  expect_error(
    fit_wiggle(
      model = paste(hs_two, "x2 ~ c(i, i)*1"),
      wiggle = c("intercepts", "i")
    ),
    class = "inlavaan_wiggle_overlap"
  )
  expect_error(
    fit_wiggle(
      model = "visual =~ x1 + c(a, a)*x2 + c(b, b)*x3\n a == b",
      wiggle = "a"
    ),
    class = "inlavaan_wiggle_constraint"
  )
  expect_error(
    suppressMessages(acfa(
      'visual =~ x1 + prior("normal(0,2)")*a*x2 +
         prior("normal(0,3)")*a*x3',
      hs,
      wiggle = "a",
      nsamp = 3,
      test = "none"
    )),
    class = "inlavaan_wiggle_prior"
  )
})

test_that("wiggle and wiggle.sd are checked", {
  ge <- "intercepts"
  expect_error(
    fit_wiggle(
      group.equal = ge,
      wiggle = ge,
      control = list(add_priors = FALSE)
    ),
    class = "inlavaan_wiggle_arg"
  )
  for (bad in list(0, -1, NA, NA_real_, Inf, "a", numeric(0))) {
    expect_error(
      fit_wiggle(group.equal = ge, wiggle = ge, wiggle.sd = bad),
      class = "inlavaan_wiggle_arg"
    )
  }
  expect_error(
    fit_wiggle(group.equal = ge, wiggle = ge, wiggle.sd = c(0.1, 0.2)),
    class = "inlavaan_wiggle_arg"
  )
  # wiggle.sd is checked without wiggle too
  expect_error(fit_wiggle(wiggle.sd = 0), class = "inlavaan_wiggle_arg")
  # update(fit, wiggle = NULL) keeps two standard deviations of the fit
  err <- expect_error(
    check_wiggle_sd(c(0.05, 0.2), 0L),
    class = "inlavaan_wiggle_arg"
  )
  expect_match(
    conditionMessage(err),
    "update(fit, wiggle = NULL, wiggle.sd = 0.1)",
    fixed = TRUE
  )
  expect_error(
    fit_wiggle(group.equal = ge, wiggle = ge, wiggle.sd = 0.1, wiggle_sd = 0.2),
    class = "inlavaan_wiggle_arg"
  )
  for (bad in list(1, NA, "", c("intercepts", NA))) {
    expect_error(
      fit_wiggle(group.equal = ge, wiggle = bad),
      class = "inlavaan_wiggle_arg"
    )
  }
})

test_that("a wrong entry of wiggle names a close type and the shared labels", {
  expect_error(
    fit_wiggle(group.equal = "loadings", wiggle = "nolabel"),
    class = "inlavaan_wiggle_unknown"
  )
  pt <- wiggle_table(hs_two, hs, group = "school", group.equal = "loadings")
  for (entry in c("loading", "Loadings", "laodings")) {
    err <- expect_error(
      wiggle_sets(pt, entry, 0.1),
      class = "inlavaan_wiggle_unknown"
    )
    expect_match(
      conditionMessage(err),
      "Did you mean \"loadings\"?",
      fixed = TRUE
    )
    # lavaan's automatic labels are left out of the hints
    expect_no_match(conditionMessage(err), ".p2.", fixed = TRUE)
  }
  err <- expect_error(
    wiggle_sets(pt, "nolabel", 0.1),
    class = "inlavaan_wiggle_unknown"
  )
  expect_no_match(conditionMessage(err), "Did you mean", fixed = TRUE)

  pt <- wiggle_table("visual =~ x1 + a*x2 + a*x3", hs)
  err <- expect_error(
    wiggle_sets(pt, "b", 0.1),
    class = "inlavaan_wiggle_unknown"
  )
  expect_match(conditionMessage(err), "shares the labels \"a\"", fixed = TRUE)
})

## ----- Saturated-means fast path ---------------------------------------------

test_that("tethered intercepts turn the saturated-means fast path off", {
  skip_lavaan_internals()
  fast_path <- function(fit) {
    int <- get_inlavaan_internal(fit)
    saturated_mean_idx(
      int$partable,
      int$lavmodel,
      int$lavsamplestats,
      int$lavdata,
      int$lavmodel@ceq.simple.only
    )
  }
  fit_one <- function(model, ...) {
    suppressMessages(acfa(
      model,
      hs,
      meanstructure = TRUE,
      nsamp = 3,
      test = "none",
      marginal_method = "gaussian",
      ...
    ))
  }
  fit <- fit_one("visual =~ x1 + x2 + x3\n x1 ~ a*1\n x2 ~ a*1", wiggle = "a")
  expect_null(fast_path(fit))
  expect_false(is.null(fast_path(fit_one("visual =~ x1 + x2 + x3"))))
  # A tether on loadings only keeps the fast path
  expect_no_warning(
    fit <- fit_one("visual =~ x1 + a*x2 + a*x3", wiggle = "a")
  )
  expect_false(is.null(fast_path(fit)))
})

## ----- Prior draws -----------------------------------------------------------

test_that("prior draws give each follower a normal centred on its anchor", {
  skip_on_cran()
  fit <- fit_wiggle(
    group.equal = c("loadings", "intercepts"),
    wiggle = "intercepts",
    wiggle.sd = 0.05
  )
  pt <- get_inlavaan_internal(fit)$partable
  anchor <- pt$names[pt$op == "~1" & pt$lhs == "x1" & pt$group == 1L]
  set.seed(31)
  draws <- sampling(fit, prior = TRUE, nsamp = 2000, silent = TRUE)
  expect_true(all(is.finite(draws)))
  diff <- draws[, "x1~1.g2"] - draws[, anchor]
  expect_equal(sd(diff), 0.05, tolerance = 0.1)
  expect_lt(abs(mean(diff)), 0.01)
})

## ----- Spelling and update() -------------------------------------------------

test_that("wiggle_sd is wiggle.sd, and update() keeps one spelling", {
  skip_on_cran()
  fit_us <- fit_wiggle(
    group.equal = c("loadings", "intercepts"),
    wiggle = "intercepts",
    wiggle_sd = 0.2
  )
  pt <- get_inlavaan_internal(fit_us)$partable
  expect_identical(unique(pt$wiggle_sd[wiggle_follower_rows(pt)]), 0.2)

  cl <- update(fit_us, wiggle.sd = 0.5, evaluate = FALSE)
  expect_identical(cl$wiggle.sd, 0.5)
  expect_false("wiggle_sd" %in% names(cl))

  fit_dot <- fit_wiggle(
    group.equal = c("loadings", "intercepts"),
    wiggle = "intercepts",
    wiggle.sd = 0.2
  )
  cl <- update(fit_dot, wiggle_sd = 0.5, evaluate = FALSE)
  expect_identical(cl$wiggle_sd, 0.5)
  expect_false("wiggle.sd" %in% names(cl))

  # NULL under either spelling drops the recorded one. Before, a NULL
  # wiggle.sd stayed in the call and stopped inlavaan().
  spellings <- c("wiggle.sd", "wiggle_sd")
  for (fit in list(fit_us, fit_dot)) {
    cl <- update(fit, wiggle.sd = NULL, evaluate = FALSE)
    expect_false(any(spellings %in% names(cl)))
    cl <- update(fit, wiggle_sd = NULL, evaluate = FALSE)
    expect_false(any(spellings %in% names(cl)))
  }
})

test_that("update(wiggle.sd = NULL) refits a wiggle_sd fit with the default", {
  skip_on_cran()
  # update() evaluates the recorded call here, so the fit names hs_two and hs
  fit_us <- suppressMessages(acfa(
    hs_two,
    hs,
    group = "school",
    group.equal = c("loadings", "intercepts"),
    wiggle = "intercepts",
    wiggle_sd = 0.2,
    nsamp = 3,
    test = "none",
    marginal_method = "gaussian"
  ))
  fit <- suppressMessages(update(fit_us, wiggle.sd = NULL))
  pt <- get_inlavaan_internal(fit)$partable
  expect_identical(unique(pt$wiggle_sd[wiggle_follower_rows(pt)]), 0.1)
})

test_that("wiggle.sd is read in every spelling that lavaan reads", {
  resolve <- function(lavargs, sd_given = FALSE) {
    resolve_wiggle_args("intercepts", 0.1, sd_given, lavargs, TRUE)
  }
  for (nm in c("wiggle_sd", "wiggle.SD", "Wiggle_sd")) {
    lavargs <- stats::setNames(list(0.2, "school"), c(nm, "group"))
    res <- resolve(lavargs)
    expect_identical(res$wig$sd, 0.2)
    expect_named(res$lavargs, "group")
  }
  expect_error(
    resolve(list(wiggle.SD = 0.2), TRUE),
    class = "inlavaan_wiggle_arg"
  )
  expect_error(
    resolve(list(wiggle_sd = 0.2, wiggle.SD = 0.3)),
    class = "inlavaan_wiggle_arg"
  )
  # A spelling given as NULL is dropped and counts as not given
  res <- resolve(list(wiggle_sd = NULL), TRUE)
  expect_identical(res$wig$sd, 0.1)
  expect_length(res$lavargs, 0L)
  # wiggle.sd = NULL gives the default, and so it is not given twice
  for (wiggle in list("intercepts", NULL)) {
    res <- resolve_wiggle_args(wiggle, NULL, TRUE, list(), TRUE)
    expect_identical(res$wig$sd, if (!is.null(wiggle)) 0.1)
  }
  res <- resolve_wiggle_args(
    "intercepts",
    NULL,
    TRUE,
    list(wiggle_sd = 0.2),
    TRUE
  )
  expect_identical(res$wig$sd, 0.2)
})

test_that("wiggle.sd = NULL gives the default, also after update()", {
  skip_on_cran()
  # update() evaluates the recorded call here, so the fits name hs_two and hs
  fit_def <- suppressMessages(acfa(
    hs_two,
    hs,
    group = "school",
    group.equal = c("loadings", "intercepts"),
    wiggle = "intercepts",
    nsamp = 3,
    test = "none",
    marginal_method = "gaussian"
  ))
  fit_plain <- suppressMessages(acfa(
    hs_two,
    hs,
    nsamp = 3,
    test = "none",
    marginal_method = "gaussian"
  ))
  # The recorded calls have no wiggle.sd, so update() gives it as NULL. Before,
  # each refit stopped with "wiggle.sd ... is of class <NULL>".
  fit <- suppressMessages(update(fit_def, wiggle.sd = NULL))
  pt <- get_inlavaan_internal(fit)$partable
  expect_identical(unique(pt$wiggle_sd[wiggle_follower_rows(pt)]), 0.1)
  fit <- suppressMessages(update(fit_def, wiggle = NULL, wiggle.sd = NULL))
  int <- get_inlavaan_internal(fit)
  expect_null(int$partable$wiggle_sd)
  expect_length(int$coefficients, 30L)
  fit <- suppressMessages(update(fit_plain, wiggle.sd = NULL))
  expect_null(get_inlavaan_internal(fit)$partable$wiggle_sd)
  expect_identical(names(coef(fit)), names(coef(fit_plain)))
})

test_that("update(wiggle = NULL) gives the fit with the exact equalities", {
  skip_on_cran()
  # update() evaluates the recorded call here, so the fit names hs_two and hs
  fit <- suppressMessages(acfa(
    hs_two,
    hs,
    group = "school",
    group.equal = c("loadings", "intercepts"),
    wiggle = "intercepts",
    wiggle.sd = 0.05,
    nsamp = 3,
    test = "none",
    marginal_method = "gaussian"
  ))
  hard <- suppressMessages(update(fit, wiggle = NULL))
  int <- get_inlavaan_internal(hard)
  expect_null(int$partable$wiggle_anchor)
  expect_null(int$partable$wiggle_sd)
  expect_length(int$coefficients, 30L)
})

## ----- Limits ----------------------------------------------------------------

# Mode, posterior SDs and marginal log-likelihood of `fit` against `ref`, on
# the free parameters of `ref`, matched by lhs, op, rhs and group.
compare_limit <- function(fit, ref) {
  key <- function(int) {
    pt <- int$partable
    i <- which(pt$free > 0L & !duplicated(pt$free))
    paste(pt$lhs[i], pt$op[i], pt$rhs[i], pt$group[i])
  }
  a <- get_inlavaan_internal(fit)
  b <- get_inlavaan_internal(ref)
  ia <- match(key(b), key(a))
  sd_b <- sqrt(diag(b$Omega))
  list(
    matched = !anyNA(ia),
    mode = max(abs(a$theta_star_novbc[ia] - b$theta_star_novbc) / sd_b),
    sd = max(abs(sqrt(diag(a$Omega))[ia] / sd_b - 1)),
    mloglik = abs(a$mloglik - b$mloglik)
  )
}

test_that("wiggle.sd near zero gives the exact equality, and a large one none", {
  skip_on_cran()
  fit_limit <- function(...) {
    fit_wiggle(vb_correction = "none", ...)
  }
  tight <- fit_limit(
    group.equal = "loadings",
    wiggle = "loadings",
    wiggle.sd = 1e-3
  )
  metric <- fit_limit(group.equal = "loadings")
  res <- compare_limit(tight, metric)
  expect_true(res$matched)
  expect_lt(res$mode, 0.01)
  expect_lt(res$sd, 0.01)
  expect_lt(res$mloglik, 0.01)

  # The followers of a loose fit have the prior normal(anchor, 1000), and the
  # loadings of the configural fit normal(0, 1000).
  dp <- priors_for(lambda = "normal(0,1000)")
  loose <- fit_limit(
    group.equal = "loadings",
    wiggle = "loadings",
    wiggle.sd = 1e3,
    dp = dp
  )
  configural <- fit_limit(dp = dp)
  res <- compare_limit(loose, configural)
  expect_true(res$matched)
  expect_lt(res$mode, 0.01)
  expect_lt(res$sd, 0.01)
  expect_lt(res$mloglik, 0.01)
})

## ----- After the fit ---------------------------------------------------------

test_that("the methods after the fit work on a wiggle fit", {
  skip_on_cran()
  ge <- c("loadings", "intercepts")
  expect_no_warning(
    fit <- fit_wiggle(
      group.equal = ge,
      wiggle = "intercepts",
      wiggle.sd = 0.05,
      nsamp = 50,
      test = "full",
      silent = FALSE
    )
  )
  int <- get_inlavaan_internal(fit)
  expect_true(is.finite(int$ppp))
  expect_true(is.finite(int$DIC$dic))
  hard <- fit_wiggle(group.equal = ge)
  expect_no_warning({
    loo(fit)
    waic(fit)
    suppressMessages(predict(fit, nsamp = 5))
    compare(hard, fit)
    fitmeasures(fit)
  })
  expect_identical(fitmeasures(fit)[["npar"]], 36)
})

## ----- Two levels and random slopes ------------------------------------------

test_that("a wiggle set can span the two levels of a model", {
  skip_on_cran()
  model <- "
    level: 1
      fw =~ y1 + a*y2 + b*y3
    level: 2
      fb =~ y1 + a*y2 + b*y3
  "
  expect_no_warning(
    fit <- suppressMessages(asem(
      model,
      lavaan::Demo.twolevel,
      cluster = "cluster",
      wiggle = c("a", "b"),
      nsamp = 3,
      test = "none",
      marginal_method = "gaussian"
    ))
  )
  pt <- get_inlavaan_internal(fit)$partable
  fol <- wiggle_follower_rows(pt)
  expect_identical(pt$names[fol], c("fb=~y2.l2", "fb=~y3.l2"))
  expect_identical(pt$prior[fol], c("normal(a,0.1)", "normal(b,0.1)"))
})

test_that("wiggle relaxes a label in a random-slope model", {
  skip_on_cran()
  model <- "
    level: 1
      fw =~ y1 + a*y2 + y3
      fw ~ rv('s1')*x1
    level: 2
      fb =~ y1 + a*y2 + y3
      fb ~ w1
      s1 ~ w1
  "
  expect_no_warning(
    fit <- suppressMessages(asem(
      model,
      d_rs,
      cluster = "cluster",
      wiggle = "a",
      nsamp = 3,
      test = "none",
      marginal_method = "gaussian"
    ))
  )
  pt <- get_inlavaan_internal(fit)$partable
  expect_identical(pt$prior[wiggle_follower_rows(pt)], "normal(a,0.1)")
  expect_lt(diagnostics(fit)[["grad_gap_max"]], 0.1)
})

## ----- Comparison with MCMC --------------------------------------------------

test_that("blavaan's draws of a wiggle set get the names of their rows", {
  # blavaan names its draws as lavaan names its coefficients. Here the
  # intercepts of group 2 are relaxed, and the loadings stay exactly equal.
  fit <- lavaan::cfa(
    hs_two,
    hs,
    group = "school",
    group.equal = c("loadings", "intercepts"),
    do.fit = FALSE
  )
  pt <- lavaan::parTable(fit)
  nm <- names(lavaan::coef(fit))
  draws <- matrix(0, 4, length(nm), dimnames = list(NULL, nm))
  nu2 <- pt$free[
    pt$op == "~1" & pt$group == 2L & pt$free > 0L & nzchar(pt$label)
  ]
  draws[, nu2] <- 1
  new <- blavaan_draw_names(pt, draws)
  expect_identical(new[nu2], paste0("x", 1:6, "~1.g2"))
  expect_identical(new[-nu2], colnames(draws)[-nu2])

  fit <- lavaan::sem(
    "level: 1
       fw =~ y1 + a*y2 + y3
     level: 2
       fb =~ y1 + a*y2 + y3",
    lavaan::Demo.twolevel,
    cluster = "cluster",
    do.fit = FALSE
  )
  pt <- lavaan::parTable(fit)
  nm <- names(lavaan::coef(fit))
  draws <- matrix(0, 4, length(nm), dimnames = list(NULL, nm))
  draws[, duplicated(colnames(draws))] <- 1
  new <- blavaan_draw_names(pt, draws)
  expect_identical(new[duplicated(colnames(draws))], "fb=~y2.l2")

  # Names without repeats stay as they are
  draws <- matrix(0, 2, 2, dimnames = list(NULL, c("a", "b")))
  expect_identical(blavaan_draw_names(list(free = 1:2), draws), c("a", "b"))
})

test_that("wiggle refuses composites", {
  hs40_g <- hs40
  hs40_g$g <- rep(c("a", "b"), 20)
  expect_error(
    cheap_fit(
      "visual =~ x1 + x2 + x3\n c <~ 1*x4 + x5 + x6\n visual ~ c",
      hs40_g,
      group = "g",
      group.equal = "loadings",
      wiggle = "composite",
      fun = asem
    ),
    "composites"
  )
})
