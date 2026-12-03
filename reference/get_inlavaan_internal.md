# Extract the Internal INLAvaan Object

Returns the `inlavaan_internal` list stored inside a fitted
[INLAvaan](https://inlavaan.haziqj.ml/reference/INLAvaan-package.md)
object, optionally extracting a single named element.

## Usage

``` r
get_inlavaan_internal(object, what)
```

## Arguments

- object:

  An object of class
  [INLAvaan](https://inlavaan.haziqj.ml/reference/INLAvaan-package.md).

- what:

  Character. Name of the element to extract from the internal list. If
  missing, the entire list is returned. Common elements include
  `"coefficients"`, `"summary"`, `"Omega"`, `"vcov_x"`, `"theta_star"`,
  `"approx_data"`, `"pdf_data"`, `"partable"`, `"marginal_method"`,
  `"nsamp"`, `"mloglik"`, `"DIC"`, `"ppp"`, `"loo"`, `"waic"`, `"test"`,
  `"vb"`, `"opt"`, `"timing"`, `"visual_debug"`, `"summary_draws"`,
  `"centred"`. `"centred"` holds the names of the intercepts that the
  fit centres (see `centring` in
  [`inlavaan_control()`](https://inlavaan.haziqj.ml/reference/inlavaan_control.md)),
  and is empty when it centres none.

## Value

The full `inlavaan_internal` list, or the named element when `what` is
supplied.

## The marginals in `approx_data`

`approx_data` is a matrix with a row for each skew-normal marginal of
the fit. Its columns `xi`, `omega` and `alpha` are the location, the
scale and the shape that
[`dsnorm()`](https://inlavaan.haziqj.ml/reference/dsnorm.md),
[`psnorm()`](https://inlavaan.haziqj.ml/reference/dsnorm.md) and
[`qsnorm()`](https://inlavaan.haziqj.ml/reference/dsnorm.md) take, so
the density, the distribution function and the quantiles of every
parameter follow from it. The other columns describe how each marginal
was fitted (see
[`diagnostics()`](https://inlavaan.haziqj.ml/reference/diagnostics.md)).

- The first rows are those of the free parameters, with the names and in
  the order of
  [`coef()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md).
  Each is the marginal of the parameter on the internal scale of the
  fit, on which a variance is a log variance, for example. The function
  `ginv` of the same parameter in `partable` maps the internal value to
  the parameter. It is increasing, so a quantile of the parameter is
  `ginv` of the quantile of its row. For a covariance, `ginv` gives the
  correlation. For an intercept that the fit centres (see `centring` in
  [`inlavaan_control()`](https://inlavaan.haziqj.ml/reference/inlavaan_control.md)
  and the element `centred`), the row is the marginal of its centred
  coordinate, the implied mean of its variable, so `ginv` of its
  quantile is not a quantile of the intercept. A row with `alpha` equal
  to 0 is a normal marginal.

- The rows after them are marginals fitted to the posterior draws, on
  the scale that
  [`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md)
  reports: the covariances (with `cov_as_cor = FALSE`), the centred
  intercepts and the parameters defined with `:=`. A covariance or a
  centred intercept then has two rows of the same name, and the second
  is its own. With `sn_fit_sample = FALSE` there are no such rows.

- With `marginal_method = "gaussian"` there is no table (`NULL`). The
  marginal of a free parameter on the internal scale is then normal,
  with its mean in `theta_star` and its variance on the diagonal of
  `Omega`. For a centred intercept, this is again the marginal of its
  centred coordinate, and its own draws are in `summary_draws`.

## The draws in `summary_draws`

`summary_draws` holds the posterior draws of the rows that the fit
summarises from draws without a fitted skew-normal: the covariances, the
centred intercepts, the `:=` parameters and the composite variances and
intercepts when `marginal_method = "gaussian"` or
`sn_fit_sample = FALSE`. It is a matrix with one row per draw and one
column per parameter, named as the rows of `summary`.
[`parameterestimates()`](https://inlavaan.haziqj.ml/reference/parameterestimates.md)
takes their quantiles for the interval at any level. The centred
intercepts have a draw of their own, of 20000 draws or `nsamp` when that
is larger (see `centring` in
[`inlavaan_control()`](https://inlavaan.haziqj.ml/reference/inlavaan_control.md)).
The matrix then has as many rows as the larger draw, and a column of the
other draws is `NA` below its `nsamp` draws.

## See also

[INLAvaan](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md),
[`diagnostics()`](https://inlavaan.haziqj.ml/reference/diagnostics.md),
[`timing()`](https://inlavaan.haziqj.ml/reference/timing.md)

## Examples

``` r
# \donttest{
HS.model <- "
  visual  =~ x1 + x2 + x3
  textual =~ x4 + x5 + x6
  speed   =~ x7 + x8 + x9
"
utils::data("HolzingerSwineford1939", package = "lavaan")
fit <- acfa(HS.model, HolzingerSwineford1939, std.lv = TRUE, nsamp = 100,
            test = "none", silent = TRUE)

# Full internal object
int <- get_inlavaan_internal(fit)
names(int)
#>  [1] "coefficients"     "mloglik"          "DIC"              "summary"         
#>  [5] "ppp"              "loo"              "waic"             "loo_cache"       
#>  [9] "test"             "optim_method"     "marginal_method"  "cov_as_cor"      
#> [13] "samp_copula"      "samp_norta"       "theta_star_novbc" "theta_star"      
#> [17] "Omega"            "R_star"           "vcov_x"           "theta_star_trans"
#> [21] "approx_data"      "nsamp"            "pdf_data"         "def_undefined"   
#> [25] "summary_draws"    "centred"          "partable"         "lavmodel"        
#> [29] "lavsamplestats"   "lavdata"          "lavcache"         "opt"             
#> [33] "timing"           "visual_debug"     "vb"               "cov_pd"          
#> [37] "call"             "version"          "engine"           "n_flagged"       
#> [41] "model_checks"     "warnings"        

# Extract a specific element
get_inlavaan_internal(fit, "coefficients")
#>      visual=~x1      visual=~x2      visual=~x3     textual=~x4     textual=~x5 
#>       0.9068902       0.5018459       0.6630238       1.0006177       1.1140996 
#>     textual=~x6       speed=~x7       speed=~x8       speed=~x9          x1~~x1 
#>       0.9264960       0.6157219       0.7318575       0.6809992       0.5646811 
#>          x2~~x2          x3~~x3          x4~~x4          x5~~x5          x6~~x6 
#>       1.1503905       0.8556547       0.3786448       0.4545316       0.3636126 
#>          x7~~x7          x8~~x8          x9~~x9 visual~~textual   visual~~speed 
#>       0.8234393       0.5059085       0.5688250       0.4486451       0.4653833 
#>  textual~~speed 
#>       0.2797890 

# The 97.5% point of the first free parameter, from its skew-normal row
sn <- get_inlavaan_internal(fit, "approx_data")[1, ]
pt <- get_inlavaan_internal(fit, "partable")
ginv <- pt$ginv[[which(pt$free == 1)[1]]]
ginv(qsnorm(0.975, sn[["xi"]], sn[["omega"]], sn[["alpha"]]))
#> [1] 1.068352
# }
```
