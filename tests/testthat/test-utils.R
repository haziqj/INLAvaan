test_that("is_same_function compares function bodies correctly", {
  f1 <- function(x) {
    x + 1
  }
  f2 <- function(x) {
    x + 1
  }
  f3 <- function(x) {
    x + 2
  }

  # Identical bodies should return TRUE
  expect_true(is_same_function(f1, f2))

  # Different bodies should return FALSE
  expect_false(is_same_function(f1, f3))

  # Edge case: It checks body only, ignores argument names
  # (Documenting this behavior is important)
  g1 <- function(a) {
    return(1)
  }
  g2 <- function(b) {
    return(1)
  }
  expect_true(is_same_function(g1, g2))
})

test_that("as_fun_string flattens functions to single string", {
  f <- function(x) {
    x^2 + 1
  }

  res <- as_fun_string(f)

  expect_type(res, "character")
  expect_length(res, 1)
  # Check that newlines/spaces were normalized
  expect_match(res, "function \\(x\\)")
  expect_match(res, "x\\^2 \\+ 1")
})

test_that("is_bad_cov identifies problematic matrices", {
  # 1. Positive Definite (Good) -> Should return FALSE
  mat_pd <- matrix(c(2, 0.5, 0.5, 2), 2, 2)
  expect_false(is_bad_cov(mat_pd))

  # 2. Negative Definite (Bad) -> Should return TRUE
  mat_nd <- matrix(c(-2, 0.5, 0.5, -2), 2, 2)
  expect_true(is_bad_cov(mat_nd))

  # 3. NA/Inf/NaN (Bad) -> Should return TRUE
  mat_na <- mat_pd
  mat_na[1, 1] <- NA
  expect_true(is_bad_cov(mat_na))

  mat_inf <- mat_pd
  mat_inf[1, 1] <- Inf
  expect_true(is_bad_cov(mat_inf))
})

test_that("make_pd corrects non-PD matrices", {
  # Case 1: Already PD -> Should remain unchanged
  mat_pd <- matrix(c(2, 1, 1, 2), 2, 2)
  expect_equal(make_pd(mat_pd), mat_pd)

  # Case 2: Non-PD -> Should become PD
  # Create a matrix with negative eigenvalues
  mat_bad <- matrix(c(1, 2, 2, 1), 2, 2) # Eigenvalues: 3, -1

  mat_fixed <- make_pd(mat_bad)

  # Check that it is now PD (all eigenvalues > 0)
  eigs <- eigen(mat_fixed)$values
  expect_true(all(eigs + 1e-9 > 0))

  # Check that it is still symmetric, up to the rounding of the BLAS product
  expect_equal(mat_fixed, t(mat_fixed), tolerance = 1e-10)
})

test_that("is_lavaan / is_blavaan identify objects correctly", {
  mod <- "visual =~ x1 + x2 + x3"
  dat <- lavaan::HolzingerSwineford1939
  lav_fit <- lavaan::cfa(mod, dat)

  expect_true(is_lavaan(lav_fit))
  expect_false(isTRUE(is_lavaan(list())))
  expect_false(is_blavaan(lav_fit))
})

test_that("dmode handles edge cases", {
  expect_true(is.na(dmode(numeric(0))))
  expect_equal(dmode(42), 42)
  # Constant vector: returns mean
  expect_equal(dmode(rep(5, 10)), 5)
})

test_that("get_inlavaan_internal errors for non-INLAvaan", {
  expect_error(get_inlavaan_internal(list()), "Object must be of class")
})

test_that("lavaan internals resolve to functions", {
  for (name in lavaan_internal_names) {
    expect_true(
      is.function(get(paste0("lavaan___", name))),
      info = name
    )
  }
})

# Set LC_COLLATE, returning FALSE if the locale is not available
set_collate <- function(locale) {
  suppressWarnings(Sys.setlocale("LC_COLLATE", locale)) != ""
}

test_that("fit results do not depend on the collation locale", {
  old <- Sys.getlocale("LC_COLLATE")
  on.exit(Sys.setlocale("LC_COLLATE", old), add = TRUE)
  skip_if_not(set_collate("en_US.UTF-8"), "en_US.UTF-8 not available")

  dat <- lavaan::HolzingerSwineford1939[, paste0("x", 1:9)]
  names(dat) <- c("a1", "B2", "c3", "D4", "e5", "F6", "g7", "H8", "i9")
  mod <- "
    Visual =~ a1 + B2 + c3
    textual =~ D4 + e5 + F6
    Speed =~ g7 + H8 + i9
  "
  fit_once <- function() {
    set.seed(1)
    fit <- acfa(mod, dat, silent = TRUE, nsamp = 3, test = "none")
    list(mloglik = get_inlavaan_internal(fit)$mloglik, coef = coef(fit))
  }
  res_utf8 <- fit_once()
  set_collate("C")
  res_c <- fit_once()
  # Two fits through the optimiser, which a BLAS need not round alike. A
  # dependence on the collation would change the results far more. The pieces
  # are compared apart, so that the large mloglik does not dilute the
  # coefficients.
  expect_equal(res_utf8$mloglik, res_c$mloglik, tolerance = 1e-4)
  expect_equal(res_utf8$coef, res_c$coef, tolerance = 1e-4)

  # In CI the two fits must agree to the last digits
  skip_on_cran()
  expect_equal(res_utf8, res_c, tolerance = 1e-10)
})

test_that("a count of draws raises no warning when OutDec is a comma", {
  # format() warns when the big mark and the decimal mark are the same
  # character. testthat sets OutDec to a point in every test, so the test sets
  # the comma itself.
  old <- options(OutDec = ",")
  on.exit(options(old), add = TRUE)
  expect_no_warning(count <- hl_count(1000))
  expect_identical(cli::ansi_strip(count), "1,000")
  expect_identical(cli::ansi_strip(hl_count(1e6)), "1,000,000")

  # A fit prints such a count, and its warnings must be those of the fit alone
  skip_on_cran()
  seen <- character()
  withCallingHandlers(
    suppressMessages(acfa(
      "visual =~ x1 + x2 + x3",
      lavaan::HolzingerSwineford1939,
      nsamp = 3,
      test = "none"
    )),
    warning = function(w) {
      seen <<- c(seen, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_false(any(grepl("big.mark", seen, fixed = TRUE)))
})

test_that("with_decimal_point() writes a point whatever OutDec is", {
  x <- c(0.05, -Inf, NA, 1e-10, 2)
  text <- as.character(x)
  old <- options(OutDec = ",")
  on.exit(options(old), add = TRUE)
  expect_identical(with_decimal_point(as.character(x)), text)
  expect_identical(getOption("OutDec"), ",")
  expect_error(with_decimal_point(stop("boom")), "boom")
  expect_identical(getOption("OutDec"), ",")
})
