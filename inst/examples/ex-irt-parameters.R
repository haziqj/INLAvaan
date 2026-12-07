\donttest{
# Four binary items from a two-parameter logistic model
set.seed(1)
eta <- rnorm(500)
a <- c(1.5, 1, 0.8, 1.2)
b <- c(-0.5, 0, 0.5, 1)
items <- sapply(1:4, function(j) rbinom(500, 1, plogis(a[j] * (eta - b[j]))))
dat <- as.data.frame(items)
fit <- acfa("f =~ V1 + V2 + V3 + V4", dat, ordered = TRUE, std.lv = TRUE,
            link = "logit", silent = TRUE)
irt_parameters(fit)
}
