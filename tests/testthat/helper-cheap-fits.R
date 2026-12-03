## ----- Cheap fits for branch tests -------------------------------------------
# A fixed 40-row subset of HolzingerSwineford1939 (the rows that set.seed(1)
# and sample(301, 40) give), a two-factor model and a fit with the cheapest
# settings, for tests that reach one branch and need no particular estimates.
# No fit is made when the helper loads.
hs40 <- lavaan::HolzingerSwineford1939[
  c(
    167,
    129,
    299,
    270,
    187,
    85,
    277,
    263,
    79,
    213,
    37,
    105,
    217,
    165,
    89,
    42,
    111,
    20,
    44,
    70,
    121,
    40,
    172,
    25,
    248,
    198,
    39,
    160,
    14,
    130,
    45,
    22,
    206,
    230,
    193,
    104,
    255,
    266,
    103,
    13
  ),
]
hs40_mod <- "
  visual  =~ x1 + x2 + x3
  textual =~ x4 + x5 + x6
"
cheap_fit <- function(model, data = hs40, ..., test = "none", fun = acfa) {
  fun(
    model,
    data,
    silent = TRUE,
    nsamp = 3,
    test = test,
    marginal_method = "gaussian",
    vb_correction = "none",
    ...
  )
}
