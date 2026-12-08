# Item response theory: the two-parameter logistic (2PL) model for Section 6 of
# the Law School Admission Test, 1000 people and five items (see ?lsat6)
fit <- acfa(
  "ability =~ y1 + y2 + y3 + y4 + y5",
  data = lsat6,
  ordered = TRUE,
  std.lv = TRUE,
  link = "logit"
)

# Discrimination (a), difficulty (b) and intercept (d) of each item
irt_parameters(fit)

# The ability of each person
predict(fit)
