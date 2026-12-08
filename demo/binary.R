# Section 6 of the Law School Admission Test: 1000 people and five items, right
# (1) or wrong (0). From Bock and Lieberman (1970), see ?lsat6.
head(lsat6)

# One factor, the ability of a person, with a logit link (the 2PL model)
fit <- acfa(
  "ability =~ y1 + y2 + y3 + y4 + y5",
  data = lsat6,
  ordered = TRUE,
  std.lv = TRUE,
  link = "logit"
)
summary(fit)

# Discrimination (a), difficulty (b) and intercept (d) of each item
irt_parameters(fit)
