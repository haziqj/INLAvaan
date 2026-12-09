# Factor analysis of binary items with three correlated factors, on simulated
# data. 1000 people answer twelve items, four on each factor. Takes about a
# minute and a half.

# Simulate the data from a probit factor model. The true loadings are 0.8, 0.7,
# 0.6 and 0.5 on each factor, the thresholds -0.5, 0, 0.5 and 1, and the
# correlation of each pair of factors 0.3.
set.seed(1)
n <- 1000
lambda <- c(0.8, 0.7, 0.6, 0.5)
tau <- c(-0.5, 0, 0.5, 1)
phi <- matrix(0.3, 3, 3)
diag(phi) <- 1
eta <- matrix(rnorm(n * 3), n, 3) %*% chol(phi)
items <- lapply(1:3, function(k) {
  ystar <- outer(eta[, k], lambda) +
    matrix(rnorm(n * 4), n, 4) %*% diag(sqrt(1 - lambda^2))
  1L * (ystar > matrix(tau, n, 4, byrow = TRUE))
})
dat <- as.data.frame(do.call(cbind, items))
names(dat) <- paste0("y", 1:12)
head(dat)

# Fit the model. Three factors is the most that the grid takes.
mod <- "
  f1 =~ y1 + y2 + y3 + y4
  f2 =~ y5 + y6 + y7 + y8
  f3 =~ y9 + y10 + y11 + y12
"
fit <- acfa(mod, data = dat, ordered = TRUE)
summary(fit)

# The PPP checks the fit to the margins of the items and to all pairs. A value
# near 0 means the model misfits. The DIC compares models.
fitMeasures(fit)

# The posterior means of the factor scores of the first people
head(summary(predict(fit))$Mean)
