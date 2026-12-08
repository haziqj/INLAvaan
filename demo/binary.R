# Confirmatory factor analysis of binary items, with a probit link: Section 6 of
# the Law School Admission Test, 1000 people and five items (see ?lsat6)
head(lsat6)
mod <- "ability =~ y1 + y2 + y3 + y4 + y5"
fit <- acfa(mod, data = lsat6, ordered = TRUE, std.lv = TRUE)
summary(fit)
