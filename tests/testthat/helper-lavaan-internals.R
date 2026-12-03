# The lavaan book (Section 20.2) asks packages built on lavaan to reach it only
# through its public interface, because lavaan runs the tests of every reverse
# dependency before each release. A test that reads a slot of a lavaan object
# or calls an unexported lavaan function therefore does not run on CRAN. Such
# tests still run in CI and under devtools::test().
skip_lavaan_internals <- function() {
  testthat::skip_on_cran()
}
