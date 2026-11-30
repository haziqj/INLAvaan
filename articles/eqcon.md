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
#> ✔ Found the posterior mode in 47 iterations [69ms]
#> ✔ VB mean correction, max shift 0.66σ [31ms]
#> ✔ Fitted 6 skew-normal marginals [137ms]
#> ⠙ Posterior sampling and summarising.
#> ✔ Summarise 1000 posterior draws. [472ms]
#> 
#> ℹ Fit measures: PPP, DIC.
#> Warning: Fit diagnostics flagged 1 potential issue:
#> ✖ The straight scan misses a curved ridge of the posterior (ridge bend > 1) for
#>   `s~1` (9.27), `i~~s` (8.43), `s~~s` (1.57): the posterior SD of each is
#>   probably too small.
#> ℹ Refit with `marginal_scan = "laplace"`, which follows the ridge and takes
#>   longer.
#> ℹ Inspect with `diagnostics(fit)` and `diagnostics(fit, type = "param")`;
#>   `?diagnostics` explains each check.
coef(fit)
#>      i~~i       i~1      s~~s       s~1      i~~s         v         v         v 
#> 12103.446    32.694    38.521     9.357   100.884   622.799   622.799   622.799 
#>         v         v         v         v         v         v         v 
#>   622.799   622.799   622.799   622.799   622.799   622.799   622.799
```
