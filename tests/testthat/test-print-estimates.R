test_that("summary() right-aligns a wide Prior header over its values", {
  mod <- "
    ind60 =~ x1 + x2 + x3
    ind60 ~~ prior('gamma(1,.5)[sd]')*ind60
  "
  fit <- asem(
    mod,
    lavaan::PoliticalDemocracy,
    test = "none",
    nsamp = 3,
    silent = TRUE
  )
  out <- capture.output(summary(fit))
  header <- out[grep("Variances:", out, fixed = TRUE)[1] + 1]
  value <- grep("gamma(1,.5)[sd]", out, fixed = TRUE, value = TRUE)[1]
  end_of <- function(line, text) {
    as.integer(regexpr(text, line, fixed = TRUE)) + nchar(text) - 1L
  }
  expect_equal(end_of(header, "Prior"), end_of(value, "gamma(1,.5)[sd]"))
})
