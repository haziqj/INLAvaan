# The parts of lavaan that INLAvaan relies on: the functions it calls, the slots
# it reads or writes, and the list fields inside them. A failure here names the
# part that a new lavaan version changed. These tests run off CRAN only, and in
# CI in the job against lavaan's development version.
skip_lavaan_internals()

# Slots that R/ reads or writes, by lavaan class. Update these lists when the
# package code uses a new slot: the last test checks the sources against them.
contract_slots <- list(
  lavaan = c(
    "Cache",
    "Data",
    "Model",
    "Options",
    "ParTable",
    "SampleStats",
    "baseline",
    "external",
    "h1",
    "implied",
    "loglik",
    "optim",
    "pta",
    "test",
    "timing",
    "vcov"
  ),
  lavModel = c(
    "GLIST",
    "categorical",
    "eq.constraints",
    "parameterization",
    "ceq.function",
    "ceq.simple.K",
    "ceq.simple.only",
    "cin.function",
    "composites",
    "conditional.x",
    "correlation",
    "def.function",
    "dimNames",
    "estimator",
    "fixed.x",
    "group.w.free",
    "m.free.idx",
    "m.user.idx",
    "meanstructure",
    "modprop",
    "nblocks",
    "ngroups",
    "nmat",
    "num.idx",
    "nvar",
    "nx.free",
    "nx.unco",
    "ov.x.dummy.lv.idx",
    "ov.x.dummy.ov.idx",
    "ov.y.dummy.lv.idx",
    "ov.y.dummy.ov.idx",
    "representation",
    "rv.lv",
    "rv.ov",
    "x.free.idx",
    "x.unco.idx",
    "x.user.idx"
  ),
  lavData = c(
    "Lp",
    "Mp",
    "X",
    "block.label",
    "case.idx",
    "cluster",
    "eXo",
    "group",
    "group.label",
    "missing",
    "ngroups",
    "nlevels",
    "nobs",
    "norig",
    "ov",
    "ov.names",
    "ov.names.l",
    "ov.names.x",
    "weights"
  ),
  lavSampleStats = c(
    "YLp",
    "cov",
    "cov.log.det",
    "cov.x",
    "icov",
    "mean",
    "mean.x",
    "missing",
    "missing.flag",
    "missing.h1",
    "ngroups",
    "nobs",
    "ntotal",
    "res.slopes",
    "res.th",
    "x.idx"
  )
)

# The keywords that R/ gives to lavInspect()
contract_keywords <- c(
  "categorical",
  "converged",
  "group.label",
  "level.label",
  "meanstructure",
  "nlevels",
  "npar",
  "ntotal",
  "options",
  "test",
  "timing",
  "version"
)

contract_functions <- c(
  "fitted",
  "fitted.values",
  "lavInspect",
  "lavNames",
  "lavOptions",
  "lavParseModelString",
  "lav_parse_options",
  "lav_matrix_vech",
  "lav_matrix_vech_reverse",
  "lav_model_get_parameters",
  "lav_model_implied",
  "lav_model_set_parameters",
  "lav_partable_complete",
  "lav_partable_independence",
  "lav_partable_ndat",
  "lavaan",
  "parTable",
  "parameterEstimates",
  "partable",
  "resid",
  "residuals",
  "sem",
  "simulateData",
  "standardizedSolution"
)

hs_mod <- "
  visual  =~ x1 + x2 + x3
  textual =~ x4 + x5 + x6
"
fit_1l <- lavaan::cfa(hs_mod, lavaan::HolzingerSwineford1939)
fit_2l <- lavaan::sem(
  "level: 1\n fw =~ y1 + y2 + y3\n level: 2\n fb =~ y1 + y2 + y3",
  lavaan::Demo.twolevel,
  cluster = "cluster"
)

test_that("lavaan exports every function that INLAvaan calls", {
  missing_fns <- setdiff(contract_functions, getNamespaceExports("lavaan"))
  expect_identical(missing_fns, character(0))
})

test_that("lavaan's classes have every slot that INLAvaan uses", {
  for (cls in names(contract_slots)) {
    missing_slots <- setdiff(contract_slots[[cls]], methods::slotNames(cls))
    expect_identical(missing_slots, character(0), label = cls)
  }
})

test_that("lavInspect() knows every keyword that INLAvaan uses", {
  for (what in contract_keywords) {
    expect_no_error(lavaan::lavInspect(fit_2l, what))
  }
})

test_that("a fitted lavaan object has the list fields that INLAvaan uses", {
  expect_true(all(
    c("x", "dx", "npar", "fx", "iterations", "converged") %in%
      names(fit_1l@optim)
  ))
  expect_true(all(
    c("loglik", "estimator", "AIC", "BIC") %in% names(fit_1l@loglik)
  ))
  expect_true("logl" %in% names(fit_1l@h1))
  expect_true("names" %in% names(fit_1l@pta))
  expect_true("total" %in% names(fit_1l@timing))
  expect_true(all(c("cov", "mean") %in% names(fit_1l@implied)))
})

test_that("the cluster layout of a two-level fit has the fields INLAvaan uses", {
  lp <- fit_2l@Data@Lp[[1]]
  expect_true(all(
    c("between.idx", "cluster.id", "cluster.idx", "nclusters", "ov.idx") %in%
      names(lp)
  ))
  expect_length(lp$nclusters, 2L)
  expect_identical(length(lp$cluster.idx[[2]]), nrow(lavaan::Demo.twolevel))
})

test_that("the parameter functions round-trip and give the implied moments", {
  x <- lavaan::lav_model_get_parameters(fit_1l@Model)
  expect_length(x, length(coef(fit_1l)))
  m <- lavaan::lav_model_set_parameters(fit_1l@Model, x)
  expect_equal(lavaan::lav_model_get_parameters(m), x)
  imp <- lavaan::lav_model_implied(m)
  expect_equal(dim(imp$cov[[1]]), c(6L, 6L))
  expect_equal(imp$cov[[1]], fit_1l@implied$cov[[1]], tolerance = 1e-8)
})

test_that("a class with out-of-date slots takes those of lavaan", {
  slots_of <- function(class, where) {
    methods::getSlots(methods::getClassDef(class, where, inherits = FALSE))
  }
  ns <- asNamespace("INLAvaan")
  now <- slots_of("lavaan", asNamespace("lavaan"))
  expect_identical(slots_of("INLAvaan", ns), now)

  env <- new.env(parent = ns)
  methods::setClass("stale_fit", slots = c(Gone = "list"), where = env)
  withr::defer(methods::removeClass("stale_fit", where = env))
  refresh_class("stale_fit", env)
  expect_identical(slots_of("stale_fit", env), now)
  expect_s4_class(methods::new("stale_fit", fit_1l), "lavaan")
})

test_that("the class is checked at load, and a failure does not stop it", {
  checked <- NULL
  local_mocked_bindings(
    resolve_lavaan_internals = function(ns) NULL,
    refresh_class = function(class, where) {
      checked <<- class
      stop("the class cannot be defined")
    }
  )
  expect_no_error(.onLoad(NULL, "INLAvaan"))
  expect_identical(checked, "INLAvaan")
})

test_that("the lists above cover every slot and keyword that R/ uses", {
  src <- test_path("..", "..", "R")
  skip_if_not(dir.exists(src), "package sources not available")
  files <- list.files(src, "\\.R$", full.names = TRUE)
  # An installed copy (as under covr) has no R files in R/
  skip_if(length(files) == 0L, "needs the R files of the source tree")
  files <- files[!grepl("^vanilla-", basename(files))]
  code <- unlist(lapply(files, function(f) sub("#.*$", "", readLines(f))))
  used <- unique(unlist(regmatches(
    code,
    gregexpr("@[A-Za-z_.][A-Za-z0-9_.]*", code)
  )))
  used <- sub("^@", "", used)
  expect_identical(setdiff(used, unlist(contract_slots)), character(0))

  # Collapsed, because a call can run over two lines
  code <- paste(code, collapse = "\n")
  asked <- unlist(regmatches(
    code,
    gregexpr("lavaan::lavInspect\\(\\s*\\w+,\\s*\"[^\"]+", code)
  ))
  expect_setequal(sub("^.*\"", "", asked), contract_keywords)
})
