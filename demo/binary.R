# Section 6 of the Law School Admission Test (LSAT6): 1000 people and five
# items, right (1) or wrong (0). From Bock and Lieberman (1970), Fitting a
# response model for n dichotomously scored items, Psychometrika, 35, 179-197.
# The data come as the number of people with each of the 32 response patterns,
# from 00000, 00001, 00010, ... to 11111.
patterns <- expand.grid(y5 = 0:1, y4 = 0:1, y3 = 0:1, y2 = 0:1, y1 = 0:1)[5:1]
# fmt: skip
counts <- c(
   3,  6,  2, 11,  1,  1,  3,  4,  1,  8,  0,  16,  0,  3,  2,  15,
  10, 29, 14, 81,  3, 28, 15, 80, 16, 56, 21, 173, 11, 61, 28, 298
)
lsat6 <- patterns[rep(1:32, counts), ]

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
