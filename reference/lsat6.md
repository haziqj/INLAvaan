# Law School Admission Test, Section 6

The answers of 1000 people to the five items of Section 6 of the Law
School Admission Test (LSAT), a classic example of item response theory.

## Usage

``` r
lsat6
```

## Format

A data frame with 1000 rows and five columns, `y1` to `y5`, one for each
item. An answer is 1 (right) or 0 (wrong). The rows are in the order of
the response patterns, from 00000 to 11111.

## Source

Bock, R. D., & Lieberman, M. (1970). Fitting a response model for *n*
dichotomously scored items. *Psychometrika*, *35*(2), 179–197.

## See also

[`acfa()`](https://inlavaan.haziqj.ml/reference/acfa.md),
[`irt_parameters()`](https://inlavaan.haziqj.ml/reference/irt_parameters.md)

## Examples

``` r
colMeans(lsat6)
#>    y1    y2    y3    y4    y5 
#> 0.924 0.709 0.553 0.763 0.870 
# \donttest{
fit <- acfa("ability =~ y1 + y2 + y3 + y4 + y5", lsat6, ordered = TRUE,
            std.lv = TRUE, link = "logit", silent = TRUE)
irt_parameters(fit)
#>  item  factor     a a.lower a.upper      b b.lower b.upper
#>    y1 ability 0.766   0.312   1.361 -3.558  -8.166  -2.315
#>    y2 ability 0.703   0.382   1.137 -1.408  -2.440  -0.947
#>    y3 ability 0.870   0.499   1.463 -0.281  -0.546  -0.118
#>    y4 ability 0.674   0.363   1.094 -1.902  -3.307  -1.278
#>    y5 ability 0.643   0.264   1.106 -3.177  -7.241  -2.050
#> # ℹ Posterior medians, with 95% credible intervals
#> 
# }
```
