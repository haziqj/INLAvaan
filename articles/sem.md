# Structural Equation Modelling

``` r

library(INLAvaan)

# The industrialization and Political Democracy Example from Bollen (1989), page
# 332
model <- "
  # Latent variable definitions
     ind60 =~ x1 + x2 + x3
     dem60 =~ y1 + a*y2 + b*y3 + c*y4
     dem65 =~ y5 + a*y6 + b*y7 + c*y8

  # (Latent) regressions
    dem60 ~ ind60
    dem65 ~ ind60 + dem60

  # Residual correlations
    y1 ~~ y5
    y2 ~~ y4 + y6
    y3 ~~ y7
    y4 ~~ y8
    y6 ~~ y8
"
utils::data("PoliticalDemocracy", package = "lavaan")

fit <- asem(model, PoliticalDemocracy)
#> ✔ Found the posterior mode in 82 iterations    [278ms]
#> ✔ Applied VB mean correction; max |δ| = 0.55σ  [88ms]
#> ✔ Fitted 28 skew-normal posterior marginals    [292ms]
#> ⠙ Drawing from the posterior and summarising.
#> ✔ Summarised 1000 draws from the posterior     [300ms]
#> ℹ Computed posterior fit measures: PPP, DIC.
summary(fit)
#> INLAvaan 0.4.2 ended normally after 82 iterations
#> 
#>   Estimator                                      BAYES
#>   Optimization method                           NLMINB
#>   Number of model parameters                        28
#> 
#>   Number of observations                            75
#> 
#> Model Test (User Model):
#> 
#>    Marginal log-likelihood                   -1638.388 
#>    PPP (Chi-square)                              0.564 
#> 
#> Information Criteria:
#> 
#>    Deviance (DIC)                             3170.318 
#>    Effective parameters (pD)                    27.429 
#> 
#> Parameter Estimates:
#> 
#>    Marginalisation method                     SKEWNORM
#>    Marginal scan                                LINEAR
#>    VB correction                               ONESTEP
#> 
#> Latent Variables:
#>                    Estimate       SD     2.5%    97.5%     NMAD
#>   ind60 =~                                                     
#>     x1                1.000                                    
#>     x2                2.220    0.148    1.950    2.533    0.007
#>     x3                1.840    0.156    1.548    2.160    0.004
#>   dem60 =~                                                     
#>     y1                1.000                                    
#>     y2         (a)    1.211    0.146    0.943    1.515    0.004
#>     y3         (b)    1.189    0.122    0.964    1.445    0.005
#>     y4         (c)    1.277    0.129    1.044    1.551    0.007
#>   dem65 =~                                                     
#>     y5                1.000                                    
#>     y6         (a)    1.211    0.146    0.943    1.515    0.004
#>     y7         (b)    1.189    0.122    0.964    1.445    0.005
#>     y8         (c)    1.277    0.129    1.044    1.551    0.007
#>            Prior
#>                 
#>                 
#>     normal(0,10)
#>     normal(0,10)
#>                 
#>                 
#>     normal(0,10)
#>     normal(0,10)
#>     normal(0,10)
#>                 
#>                 
#>     normal(0,10)
#>     normal(0,10)
#>     normal(0,10)
#> 
#> Regressions:
#>                    Estimate       SD     2.5%    97.5%     NMAD
#>   dem60 ~                                                      
#>     ind60             1.469    0.394    0.712    2.258    0.002
#>   dem65 ~                                                      
#>     ind60             0.587    0.243    0.116    1.071    0.000
#>     dem60             0.868    0.078    0.721    1.025    0.004
#>            Prior
#>                 
#>     normal(0,10)
#>                 
#>     normal(0,10)
#>     normal(0,10)
#> 
#> Covariances:
#>                    Estimate       SD     2.5%    97.5%     NMAD
#>  .y1 ~~                                                        
#>    .y5                0.652    0.389   -0.046    1.483    0.003
#>  .y2 ~~                                                        
#>    .y4                1.480    0.724    0.200    3.040    0.007
#>    .y6                2.229    0.737    0.886    3.779    0.012
#>  .y3 ~~                                                        
#>    .y7                0.821    0.650   -0.380    2.174    0.006
#>  .y4 ~~                                                        
#>    .y8                0.396    0.486   -0.497    1.411    0.004
#>  .y6 ~~                                                        
#>    .y8                1.377    0.598    0.315    2.660    0.005
#>            Prior
#>                 
#>        beta(1,1)
#>                 
#>        beta(1,1)
#>        beta(1,1)
#>                 
#>        beta(1,1)
#>                 
#>        beta(1,1)
#>                 
#>        beta(1,1)
#> 
#> Variances:
#>                    Estimate       SD     2.5%    97.5%     NMAD
#>    .x1                0.090    0.022    0.053    0.138    0.006
#>    .x2                0.132    0.067    0.031    0.283    0.031
#>    .x3                0.509    0.101    0.342    0.735    0.003
#>    .y1                2.046    0.505    1.190    3.161    0.010
#>    .y2                8.012    1.452    5.572   11.243    0.000
#>    .y3                5.335    1.065    3.579    7.735    0.001
#>    .y4                3.435    0.798    2.067    5.183    0.008
#>    .y5                2.523    0.541    1.623    3.732    0.005
#>    .y6                5.259    0.970    3.625    7.411    0.002
#>    .y7                3.827    0.811    2.476    5.641    0.006
#>    .y8                3.488    0.758    2.195    5.156    0.006
#>     ind60             0.461    0.090    0.311    0.664    0.003
#>    .dem60             3.995    0.919    2.472    6.055    0.002
#>    .dem65             0.275    0.197    0.027    0.750    0.044
#>            Prior
#>  gamma(1,.5)[sd]
#>  gamma(1,.5)[sd]
#>  gamma(1,.5)[sd]
#>  gamma(1,.5)[sd]
#>  gamma(1,.5)[sd]
#>  gamma(1,.5)[sd]
#>  gamma(1,.5)[sd]
#>  gamma(1,.5)[sd]
#>  gamma(1,.5)[sd]
#>  gamma(1,.5)[sd]
#>  gamma(1,.5)[sd]
#>  gamma(1,.5)[sd]
#>  gamma(1,.5)[sd]
#>  gamma(1,.5)[sd]
```
