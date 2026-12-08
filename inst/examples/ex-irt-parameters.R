\donttest{
# The two-parameter logistic model for five items of the LSAT
fit <- acfa("ability =~ y1 + y2 + y3 + y4 + y5", lsat6, ordered = TRUE,
            std.lv = TRUE, link = "logit", silent = TRUE)
irt_parameters(fit)
}
