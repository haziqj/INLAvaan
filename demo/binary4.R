# Factor analysis of binary items with four correlated factors, on simulated
# data. 500 people answer twelve items, three on each factor. Takes about four
# minutes.

# Simulate the data from a probit factor model. The true loadings are 0.8, 0.7
# and 0.6 on each factor, the thresholds -0.5, 0 and 0.5, and the correlation
# of each pair of factors 0.3.
set.seed(1)
n <- 500
lambda <- c(0.8, 0.7, 0.6)
tau <- c(-0.5, 0, 0.5)
phi <- matrix(0.3, 4, 4)
diag(phi) <- 1
eta <- matrix(rnorm(n * 4), n, 4) %*% chol(phi)
items <- lapply(1:4, function(k) {
  ystar <- outer(eta[, k], lambda) +
    matrix(rnorm(n * 3), n, 3) %*% diag(sqrt(1 - lambda^2))
  1L * (ystar > matrix(tau, n, 3, byrow = TRUE))
})
dat <- as.data.frame(do.call(cbind, items))
names(dat) <- paste0("y", 1:12)
head(dat)

# Fit the model. With more than three factors the grid is too large, so each
# person's integral over the factors uses an extended skew-normal
# approximation (inner_int = "esn"). This is experimental and slow.
mod <- "
  f1 =~ y1 + y2 + y3
  f2 =~ y4 + y5 + y6
  f3 =~ y7 + y8 + y9
  f4 =~ y10 + y11 + y12
"
fit <- acfa(mod, data = dat, ordered = TRUE)
summary(fit)

# The PPP checks the fit to the margins of the items and to all pairs. The DIC,
# loo() and the factor scores need the grid, so they are not available with
# four factors.
fitMeasures(fit)
