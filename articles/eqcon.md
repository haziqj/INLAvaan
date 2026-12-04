# Equality constraints

``` r

library(INLAvaan)

mod <- "
  # intercept with coefficients fixed to 1
  i =~  1*Day0 + 1*Day1 + 1*Day2 + 1*Day3 + 1*Day4 +
        1*Day5 + 1*Day6 + 1*Day7 + 1*Day8 + 1*Day9

  # slope with coefficients fixed to 0:9 (number of days)
  s =~  0*Day0 + 1*Day1 + 2*Day2 + 3*Day3 + 4*Day4 +
        5*Day5 + 6*Day6 + 7*Day7 + 8*Day8 + 9*Day9

  i ~~ i
  i ~ 1

  s ~~ s
  s ~ 1

  i ~~ s

  # fix intercepts
  Day0 ~ 0*1
  Day1 ~ 0*1
  Day2 ~ 0*1
  Day3 ~ 0*1
  Day4 ~ 0*1
  Day5 ~ 0*1
  Day6 ~ 0*1
  Day7 ~ 0*1
  Day8 ~ 0*1
  Day9 ~ 0*1

  # apply equality constraints
  Day0 ~~ v*Day0
  Day1 ~~ v*Day1
  Day2 ~~ v*Day2
  Day3 ~~ v*Day3
  Day4 ~~ v*Day4
  Day5 ~~ v*Day5
  Day6 ~~ v*Day6
  Day7 ~~ v*Day7
  Day8 ~~ v*Day8
  Day9 ~~ v*Day9
  "
dat <- reshape(
  lme4::sleepstudy,
  timevar = "Days",
  idvar = "Subject",
  direction = "wide"
)
names(dat) <- sub("^Reaction\\.(.*)$", "Day\\1", names(dat))
fit <- agrowth(mod, dat)
#> ✔ Found the posterior mode in 47 iterations    [64ms]
#> ✔ Applied VB mean correction; max |δ| = 0.66σ  [100ms]
#> ✔ Fitted 6 skew-normal posterior marginals     [236ms]
#> ⠙ Drawing from the posterior and summarising.
#> ✔ Summarised 1000 draws from the posterior     [218ms]
#> ℹ Computed posterior fit measures: PPP, DIC.
#> Warning message:
#> The checks of the posterior approximation flagged 1 potential issue. The fit
#> finished and its estimates are available:
#> ✖ The posterior SD is probably too small for `s~1` (9.27), `i~~s` (8.43),
#>   `s~~s` (1.57): the posterior curves away from the default scan (ridge bend >
#>   1).
#> ℹ Refit with `marginal_scan = "laplace"` for more accurate posterior SDs. It
#>   is slower. `marginal_laplace_fallback = TRUE` rescans only the bent
#>   marginals.
#> ℹ For details run `diagnostics()` on the fit, for example `diagnostics(fit)`
#>   and `diagnostics(fit, type = "param")`; `?diagnostics` explains each check.
coef(fit)
#>      i~~i       i~1      s~~s       s~1      i~~s         v         v 
#> 12103.446    32.694    38.521     9.357    98.583   622.799   622.799 
#>         v         v         v         v         v         v         v 
#>   622.799   622.799   622.799   622.799   622.799   622.799   622.799 
#>         v 
#>   622.799
```
