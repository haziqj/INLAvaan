# Contributing

## Principles

**1. `tinyverse` – no unnecessary dependencies.** Before adding a
package dependency, ask: can this be done in base R? A new `Imports`
entry must be justified by substantial functionality that would be
unreasonable to replicate. Avoid dependencies that themselves have long
dependency chains.

**2. Works out of the box for everyone.** The package must install
cleanly on macOS, Linux, and Windows without requiring the user to
install system libraries. Optional system libraries (e.g. OpenMP,
OpenBLAS) may be detected and used for performance, but must degrade
gracefully when absent. Never assume Homebrew, apt, or any package
manager is available.

**3. `tidyverse` style.** Follow the [tidyverse style
guide](https://style.tidyverse.org). Use `air` to format R code before
submitting. `snake_case` for functions and variables, using descriptive
names.

**4. Commit early, commit often.** Each commit should represent one
logical change. PRs made up of a single monolithic commit will be asked
to be rebased. If you fixed a bug, added a feature, and updated docs,
that is three commits – not one. **5. Tests never fail on CRAN.** A test
may fail on GitHub CI, but not on CRAN, where a failure means a
resubmission. Code that runs on CRAN (before `skip_on_cran()` in a
block, top-level code of a test file, and the helpers) must hold on
every CRAN machine: Linux, Windows and macOS, R-devel to R-oldrel, other
BLAS libraries, and no Suggests installed.

- On CRAN, check structure (classes, names, dimensions, error classes,
  finiteness), and numbers only with a large margin.
- Do not compare computed doubles exactly on CRAN. Use
  `expect_equal(m, t(m), tolerance = 1e-10)` and not `isSymmetric(m)`.
  Do not use `expect_identical()` or `==` on doubles from two runs or
  two code paths. Use a tolerance of at least `1e-8` for closed-form
  algebra, and at least `1e-4` for anything that passes through the
  optimiser, numerical integration, finite differences, or sampling.
- Put precise checks (regression pins, agreement with lavaan, tight
  finite-difference gradients, exact draws, warnings that a threshold
  decides) after `skip_on_cran()`. Split the block so that its
  structural part still runs on CRAN.
- Call `skip_if_not_installed()` before any use of a Suggests package.
- Do not read lavaan’s internals on CRAN: use `skip_lavaan_internals()`.
- Tests print nothing. Fit with `silent = TRUE`. When a test needs the
  fit’s warnings, keep `silent = FALSE` and wrap the fit in
  [`suppressMessages()`](https://rdrr.io/r/base/message.html). Wrap
  [`predict()`](https://inlavaan.haziqj.ml/reference/predict.md) in
  [`suppressMessages()`](https://rdrr.io/r/base/message.html).
- Run a new test file with `NOT_CRAN=false` and with `NOT_CRAN=true`.
