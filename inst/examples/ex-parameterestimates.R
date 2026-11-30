HS.model <- "
  visual  =~ x1 + x2 + x3
  textual =~ x4 + x5 + x6
"
utils::data("HolzingerSwineford1939", package = "lavaan")
fit <- acfa(
  HS.model,
  data = HolzingerSwineford1939,
  test = "none",
  nsamp = 100,
  vb_correction = "none",
  silent = TRUE
)

# One row per parameter, with the columns of lavaan::parameterEstimates()
pe <- parameterestimates(fit)
head(pe)

# 90% credible intervals of the free parameters
parameterestimates(fit, level = 0.90, remove.nonfree = TRUE)

# Plain numeric columns for a table of your own
pe <- as.data.frame(pe)
pe[pe$op == "=~", c("lhs", "rhs", "est", "ci.lower", "ci.upper")]
