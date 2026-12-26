# INLAvaan's warnings and errors are formatted by cli and signalled with base R.
# The functions of the same names in cli need rlang, which INLAvaan does not
# import, so in a library without rlang they would stop with another error.

test_that("no function of the package reaches rlang to signal a condition", {
  ns <- asNamespace("INLAvaan")
  from_cli <- unlist(getNamespaceImports(ns)[
    names(getNamespaceImports(ns)) == "cli"
  ])
  needs_rlang <- c("cli_abort", "cli_warn", "cli_inform")
  expect_false(any(needs_rlang %in% from_cli))

  fns <- Filter(is.function, mget(ls(ns, all.names = TRUE), envir = ns))
  reaches <- vapply(
    fns,
    function(f) {
      code <- paste(deparse(f), collapse = "\n")
      grepl("rlang::|cli:::?cli_(abort|warn|inform)", code)
    },
    logical(1)
  )
  expect_identical(names(fns)[reaches], character())
})

test_that("cli_abort() keeps the message, the classes, the fields and the call", {
  bad <- "nope"
  check_it <- function(x) {
    cli_abort(
      c("{.arg x} is {.val {x}}.", "i" = "Use {.val yes}."),
      class = "my_error",
      extra = 1
    )
  }
  e <- tryCatch(check_it(bad), error = identity)
  expect_s3_class(e, c("my_error", "inlavaan_error", "error"), exact = FALSE)
  expect_false(inherits(e, "rlang_error"))
  expect_match(conditionMessage(e), "`x` is \"nope\"", fixed = TRUE)
  expect_match(conditionMessage(e), "Use \"yes\"", fixed = TRUE)
  expect_identical(conditionCall(e), quote(check_it(bad)))
  expect_identical(e$extra, 1)

  e <- tryCatch(cli_abort("No call.", call = NULL), error = identity)
  expect_null(conditionCall(e))
  e <- tryCatch(cli_abort("A fault.", .internal = TRUE), error = identity)
  expect_match(conditionMessage(e), "internal error")
})

test_that("cli_warn() keeps the message and the classes, and can be muffled", {
  n <- 2
  warn_it <- function() {
    cli_warn("{n} item{?s} left out.", class = "my_warning")
    "done"
  }
  w <- tryCatch(warn_it(), warning = identity)
  expect_s3_class(w, c("my_warning", "inlavaan_warning"), exact = FALSE)
  expect_false(inherits(w, "rlang_warning"))
  expect_null(conditionCall(w))
  expect_identical(suppressWarnings(warn_it()), "done")
  expect_warning(warn_it(), "2 items left out", class = "my_warning")
})
