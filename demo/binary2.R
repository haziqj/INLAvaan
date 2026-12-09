# Factor analysis of binary items with two correlated factors, on simulated
# data. 1000 people answer eight items, four on each factor. Takes a few
# seconds.

# Simulate the data from a probit factor model. The true loadings are 0.8, 0.7,
# 0.6 and 0.5 on each factor, the thresholds -0.5, 0, 0.5 and 1, and the
# correlation of the two factors 0.3.
set.seed(1)
n <- 1000
lambda <- c(0.8, 0.7, 0.6, 0.5)
tau <- c(-0.5, 0, 0.5, 1)
phi <- matrix(0.3, 2, 2)
diag(phi) <- 1
eta <- matrix(rnorm(n * 2), n, 2) %*% chol(phi)
items <- lapply(1:2, function(k) {
  ystar <- outer(eta[, k], lambda) +
    matrix(rnorm(n * 4), n, 4) %*% diag(sqrt(1 - lambda^2))
  1L * (ystar > matrix(tau, n, 4, byrow = TRUE))
})
dat <- as.data.frame(do.call(cbind, items))
names(dat) <- paste0("y", 1:8)
head(dat)

# Fit the model. With two factors the factors are integrated out on a grid.
mod <- "
  f1 =~ y1 + y2 + y3 + y4
  f2 =~ y5 + y6 + y7 + y8
"
fit <- acfa(mod, data = dat, ordered = TRUE)
summary(fit)

# The PPP checks the fit to the margins of the items and to all pairs. A value
# near 0 means the model misfits. The DIC compares models.
fitMeasures(fit)

# The posterior means of the factor scores of the first people
head(summary(predict(fit))$Mean)
