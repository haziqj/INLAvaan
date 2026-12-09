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
#>    y1 ability 0.779   0.322   1.351 -3.535  -7.866  -2.310
#>    y2 ability 0.699   0.385   1.161 -1.409  -2.401  -0.937
#>    y3 ability 0.867   0.510   1.479 -0.279  -0.544  -0.113
#>    y4 ability 0.672   0.350   1.101 -1.906  -3.454  -1.271
#>    y5 ability 0.641   0.265   1.094 -3.212  -7.188  -2.061
#> # ℹ Posterior medians, with 95% credible intervals
#> 
# }
```
