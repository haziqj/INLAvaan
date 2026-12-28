test_that("Chained modifiers keep their prior and fixed value", {
  skip_on_cran()
  dat <- lavaan::HolzingerSwineford1939
  base <- "visual =~ x1 + x2 + x3\n textual =~ x4 + "
  fit_x5 <- function(rhs) {
    set.seed(1)
    # The tight prior pulls the loading away from the data, which the fit
    # diagnostics notice
    fit <- suppressWarnings(acfa(
      paste0(base, rhs, " + x6"),
      dat,
      silent = TRUE,
      nsamp = 3,
      test = "none"
    ))
    pt <- get_inlavaan_internal(fit)$partable
    i <- which(pt$lhs == "textual" & pt$op == "=~" & pt$rhs == "x5")
    list(fit = fit, pt = pt, i = i)
  }

  res <- fit_x5('prior("normal(3,0.01)")*a*x5')
  expect_equal(res$pt$label[res$i], "a")
  expect_equal(res$pt$prior[res$i], "normal(3,0.01)")
  expect_equal(coef(res$fit)[["a"]], 3, tolerance = 0.01)

  res <- fit_x5("0.5*a*x5")
  expect_equal(res$pt$free[res$i], 0)
  expect_equal(res$pt$est[res$i], 0.5)
})

test_that("efa() blocks are refused", {
  dat <- lavaan::HolzingerSwineford1939
  mod <- '
    efa("e")*f1 + efa("e")*f2 =~ x1 + x2 + x3 + x4 + x5 + x6
  '
  expect_error(
    acfa(mod, dat, silent = TRUE),
    class = "inlavaan_efa"
  )
  mod_sem <- paste(mod, "f3 =~ x7 + x8 + x9\n f3 ~ f1 + f2")
  expect_error(
    asem(mod_sem, dat, silent = TRUE),
    class = "inlavaan_efa"
  )
})

test_that("a model of comments only, or with no operator, stops", {
  expect_error(cheap_fit("# nothing"), "empty")
  expect_error(cheap_fit("visual"), "operator")
})

test_that("the prior modifier is scoped to each parse, including errors", {
  original <- lavaan::lav_parse_options()
  mod <- "f =~ x1 + start(1)*a*prior('normal(0,2)')*x2 + x3"
  fit <- cheap_fit(mod)
  expect_equal(lavaan::partable(fit)$prior[2], "normal(0,2)")
  expect_identical(lavaan::lav_parse_options(), original)
  expect_error(cheap_fit(paste(mod, "+ missing_var")))
  expect_identical(lavaan::lav_parse_options(), original)
})

test_that("an existing prior modifier is reused or rejected without changing it", {
  skip_if("prior" %in% lavaan::lav_parse_options()$modifiers$mod)
  on.exit(lavaan::lav_parse_options("testPrior"), add = TRUE)
  register <- function(type) {
    lavaan::lav_parse_options(
      "testPrior",
      modifiers = data.frame(mod = "prior", side = "r", expect = type)
    )
  }
  mod <- "f =~ x1 + prior('normal(0,2)')*x2 + x3"
  existing <- register("char")
  expect_equal(parse_model(mod)$prior[2], "normal(0,2)")
  expect_identical(lavaan::lav_parse_options(), existing)
  incompatible <- register("num")
  plain <- "prior_score =~ x1 + x2 + x3 # prior('normal(0,1)')"
  expect_equal(unique(parse_model(plain)$lhs), "prior_score")
  expect_error(cheap_fit(mod), class = "inlavaan_prior_modifier")
  expect_identical(lavaan::lav_parse_options(), incompatible)
})

test_that("group priors cannot silently turn into labels", {
  mod <- "f =~ x1 + c(prior('normal(1,2)'), prior('normal(3,4)'))*x2 + x3"
  expect_error(parse_model(mod), class = "inlavaan_prior_modifier")
  # lavaan would fix the loadings at these start values
  mod <- "f =~ x1 + c(start(0.5), start(0.7))*x2 + x3"
  expect_error(parse_model(mod), class = "inlavaan_prior_modifier")
  mod <- "f =~ x1 + c(start(1), prior('normal(1,2)'))*x2 + x3"
  expect_error(parse_model(mod), class = "inlavaan_prior_modifier")
  mod <- "f =~ x1 + c(a,b)*prior('normal(1,2)', 'normal(3,4)')*x2 + x3"
  fit <- cheap_fit(mod, lavaan::HolzingerSwineford1939, group = "school")
  pt <- get_inlavaan_internal(fit)$partable
  expect_equal(
    pt$prior[pt$label %in% c("a", "b")],
    c("normal(1,2)", "normal(3,4)")
  )
})

test_that("the first group can leave a parameter unlabelled", {
  mod <- "f =~ x1 + c(NA,'a')*x2 + x3"
  fit <- cheap_fit(mod, lavaan::HolzingerSwineford1939, group = "school")
  expect_true(all(c("f=~x2", "a") %in% names(coef(fit))))
})

test_that("a prior on an rv() placeholder points to the level-2 mean", {
  mod <- "
    level: 1
      y1 ~ prior('normal(0,2)')*rv('phi')*x1
    level: 2
      y1 ~~ y1
      phi ~~ y1
  "
  err <- expect_error(
    cheap_fit(mod, d_rs, fun = asem, cluster = "cluster"),
    class = "inlavaan_rv_prior"
  )
  expect_match(
    conditionMessage(err),
    "phi ~ prior('normal(0,2)')*1",
    fixed = TRUE
  )
})

test_that("indexed labels keep their inline priors without panel data", {
  mod <- "visual =~ x1 + a[t]*prior('normal(0,1)')*x[t in 2:3]"
  pt <- lavaan::partable(cheap_fit(mod))
  expect_equal(pt$label[2:3], c("a2", "a3"))
  expect_equal(pt$prior[2:3], rep("normal(0,1)", 2))
})

test_that("panel lags retain priors, labels and defined parameters", {
  panel <- c(id = "cluster", time = "time")
  mod <- "
    level: 1
      y1 ~ phi*prior('normal(0, 0.05)')*y1[t-1]
    level: 2
      y1 ~ a*1
      y1 ~~ y1
    mu := a / (1 - phi)
  "
  d <- d_rs
  d$time <- ave(d$cluster, d$cluster, FUN = seq_along)
  # Two gaps. Each next occasion must also be left out of the response.
  d <- d[-c(2, 7), ]
  prev <- match(paste(d$cluster, d$time - 1), paste(d$cluster, d$time))
  d$lag <- d$y1[prev]
  fit <- cheap_fit(mod, d, fun = asem, panel = panel)
  pt <- lavaan::partable(fit)
  expect_equal(pt$prior[pt$label == "phi"], "normal(0,0.05)")
  expect_equal(pt$lag[pt$label == "phi"], 1)
  expect_equal(pt$lhs[pt$op == ":="], "mu")
  expect_equal(nobs(fit), sum(!is.na(d$lag)))
  skip_on_cran()
  manual <- cheap_fit(
    sub("y1[t-1]", "lag", mod, fixed = TRUE),
    d[!is.na(d$lag), ],
    fun = asem,
    cluster = "cluster",
    fixed.x = TRUE
  )
  expect_equal(coef(fit), coef(manual), tolerance = 1e-4)
})

test_that("panel lags accept a prior on the random slope mean", {
  mod <- "
    level: 1
      y1 ~ rv('phi')*y1[t-1]
    level: 2
      y1 ~~ y1
      phi ~ prior('normal(0,0.05)')*1
      phi ~~ y1
  "
  d <- d_rs
  d$time <- ave(d$cluster, d$cluster, FUN = seq_along)
  fit <- cheap_fit(mod, d, fun = asem, panel = c(id = "cluster", time = "time"))
  pt <- lavaan::partable(fit)
  expect_equal(pt$prior[pt$op == "~1" & pt$lhs == "phi"], "normal(0,0.05)")
  expect_equal(pt$rv[pt$op == "~"], "phi")
})

test_that("spaces in the quotes of equal() and label() do not matter", {
  mod <- "f =~ x1 + x2 + equal( 'f =~ x2' )*x3 + label(' a')*x4"
  expect_equal(
    tidy_syntax(mod),
    "f =~ x1 + x2 + equal( 'f=~x2' )*x3 + label('a')*x4"
  )
  # Quoted text elsewhere, such as a prior, keeps its spaces
  mod <- "f =~ x1 + prior('normal(0, 1)')*x2 # equal ('a b'"
  expect_equal(tidy_syntax(mod), mod)
  expect_equal(tidy_syntax("unequal('a b')*x"), "unequal('a b')*x")
  nested <- 'f =~ equal(c("f =~ x1", "f =~ x2"))*x3'
  expect_equal(tidy_syntax(nested), 'f =~ equal(c("f=~x1", "f=~x2"))*x3')

  fit <- cheap_fit("f =~ x1 + x2 + equal('f =~ x2')*x3")
  loadings <- lavaan::partable(fit)$est[2:3]
  expect_equal(loadings[1], loadings[2], tolerance = 1e-8)
})

test_that("an apostrophe in a comment does not open a quote", {
  model <- "# loadings equal (Bollen's advice)
    f =~ x1 + a*x2 + a*x3
    # second factor (Kline's example)
    g =~ x4 + equal('f =~ x2')*x5 + x6"
  tidy <- tidy_syntax(model)
  expect_equal(tidy, sub("f =~ x2'", "f=~x2'", model, fixed = TRUE))
  expect_setequal(parse_model(model)$lhs, c("f", "g"))
  # The same label with and without label()
  expect_equal(
    tidy_syntax("f =~ 'my lab'*x2 + label('my lab')*x3"),
    "f =~ 'mylab'*x2 + label('mylab')*x3"
  )
})

test_that("only the spaces of quoted labels go", {
  # The quote that closes prior() does not open a string up to the comment
  model <- "f =~ x1 + prior('normal(0, 1)')*x2 + x3  # first factor
    g =~ x4 + x5 + x6
    # the '*' operator attaches a prior
    h =~ x7 + x8 + x9"
  expect_equal(tidy_syntax(model), model)
  expect_setequal(parse_model(model)$lhs, c("f", "g", "h"))
  expect_equal(
    tidy_syntax("f =~ c('a b', 'c')*x1 + 'a b'*x2"),
    "f =~ c('ab', 'c')*x1 + 'ab'*x2"
  )
  expect_equal(
    tidy_syntax("f =~ x1 + equal(\u201cf =~ x1\u201d)*x2"),
    "f =~ x1 + equal(\"f=~x1\")*x2"
  )
  # A bracket that never closes, with many comments
  open <- paste("f =~ label('a'*x2", strrep("# note\n x\n", 30))
  expect_no_warning(tidy_syntax(open))
})

test_that("layouts of the old parser are still read", {
  plus <- "i =~ 1*t1\n  +1*t2\n+.5*t3 + 1*t4"
  expect_equal(parse_model(plus)$fixed, c("1", "1", "0.5", "1"))
  # Only the label of a block is quoted
  blocks <- "group: Grant-White\n f =~ x1\nGroup: a.b # c-d\nlevel := a-b"
  expect_equal(
    tidy_syntax(blocks),
    sub("Grant-White", "'Grant-White'", blocks, fixed = TRUE)
  )
  expect_equal(tidy_syntax("group: 7th\nlevel: 1"), "group: '7th'\nlevel: 1")
  expect_equal(tidy_syntax("s ~ rv(' b ')*x"), "s ~ rv('b')*x")
  skip_on_cran()
  model <- "
    group: Grant-White
      visual =~ x1 + x2 + x3
    group: Pasteur
      visual =~ x1 + x2
        +0.7*x3
  "
  hs <- lavaan::HolzingerSwineford1939
  fit <- cheap_fit(model, hs, group = "school")
  pt <- fit@ParTable
  expect_equal(pt$ustart[pt$rhs == "x3" & pt$op == "=~"], c(NA, 0.7))
})

test_that("a number and a label in one c() stop the fit", {
  expect_error(
    parse_model("f =~ x1 + c(1, b)*x2"),
    class = "inlavaan_mixed_values"
  )
  expect_error(
    parse_model("f ~ c( d, -0.5 ) * 1"),
    class = "inlavaan_mixed_values"
  )
  expect_no_error(parse_model(
    "f =~ x1 + c(1, NA)*x2 + c(NA, b)*x2 + c(a, b)*x3 # c(1, b)*x4
     d := max(c(0, a)*2) +
       sum(c(1, b)*2)"
  ))
})

test_that("a term with a second statement that lavaan ignores stops the fit", {
  hs <- lavaan::HolzingerSwineford1939
  expect_error(
    cheap_fit("x1 ~~ x2\n x2 ~~ 0*x1", hs, fun = asem),
    class = "inlavaan_repeated_term"
  )
})
