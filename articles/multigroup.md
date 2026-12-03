# Multigroup Analysis

## The measurement invariance ladder

Multigroup SEM fits the same model structure to several groups at once,
with each group keeping its own parameters unless told otherwise. The
classic application is **measurement invariance** ([Meredith
1993](#ref-meredith1993measurement)): does an instrument measure the
same construct, on the same scale, across groups? The question is asked
as a ladder of increasingly constrained models:

- **Configural**: same factor structure in every group, all parameters
  free.
- **Metric** (weak): loadings constrained equal across groups – the
  latent variables are on a common scale, so latent *covariances* can be
  compared.
- **Scalar** (strong): loadings and intercepts equal – observed scores
  map to latent scores the same way, so latent *means* can be compared.

Each rung is fitted by adding to `group.equal`. We use the
Holzinger–Swineford data, where 301 children from two schools (Pasteur
and Grant-White) took nine cognitive tests:

``` r

HS.model <- "
  visual  =~ x1 + x2 + x3
  textual =~ x4 + x5 + x6
  speed   =~ x7 + x8 + x9
"
data("HolzingerSwineford1939", package = "lavaan")

fit_configural <- acfa(HS.model, HolzingerSwineford1939, group = "school",
                       meanstructure = TRUE, silent = TRUE)
fit_metric <- acfa(HS.model, HolzingerSwineford1939, group = "school",
                   group.equal = "loadings",
                   meanstructure = TRUE, silent = TRUE)
fit_scalar <- acfa(HS.model, HolzingerSwineford1939, group = "school",
                   group.equal = c("loadings", "intercepts"),
                   meanstructure = TRUE, silent = TRUE)
```

Cross-group equality constraints are handled exactly (not by penalty):
the constrained loadings become single free parameters shared by both
groups. They stay exact unless `wiggle` relaxes them into approximate
equalities (see [Approximate invariance](#approximate-invariance)
below). A
[`summary()`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md) of
any fit reports the parameters per group.

## Comparing the rungs

[`compare()`](https://inlavaan.haziqj.ml/reference/compare.md) reports
marginal log-likelihoods, Bayes factors, and DIC:

``` r

compare(fit_configural, fit_metric, fit_scalar)
#> Bayesian Model Comparison (INLAvaan)
#> Models ordered by marginal log-likelihood
#> 
#>           Model npar Marg.Loglik   logBF      DIC     pD
#>      fit_scalar   48   -3889.775   0.000 7508.739 47.717
#>      fit_metric   54   -3907.471 -17.696 7480.557 53.577
#>  fit_configural   60   -3926.870 -37.095 7482.164 58.035
```

These are within-flavour comparisons (all three fits model the means
with proper priors), so the Bayes factors are meaningful here. But
marginal likelihoods answer a prior-sensitive question – “which model
gave these data the highest prior predictive density?” – and for
invariance testing we usually want the predictive one: *which rung of
the ladder predicts new children best?*

`compare(..., loo = TRUE)` answers that with leave-one-out
cross-validation computed from each single fit – no refitting, no
sampling (see the [LOO
article](https://inlavaan.haziqj.ml/articles/loo.md) for the machinery).
Groups are independent, so every child is scored against their own
school’s implied moments, and the expected log predictive density (ELPD)
sums over both schools. Differences come with *paired* standard errors,
since the same children are scored under every model:

``` r

compare(fit_configural, fit_metric, fit_scalar, loo = TRUE)
#> Bayesian Model Comparison (INLAvaan)
#> Models ordered by ELPD (Taylor LOO, second-order)
#> elpd_diff/se_diff are paired differences vs the best model
#> 
#>           Model npar Marg.Loglik   logBF      DIC     pD      ELPD     SE
#>      fit_metric   54   -3907.471 -17.696 7480.557 53.577 -3743.253 44.460
#>  fit_configural   60   -3926.870 -37.095 7482.164 58.035 -3746.079 44.559
#>      fit_scalar   48   -3889.775   0.000 7508.739 47.717 -3757.523 43.830
#>   p_loo elpd_diff se_diff
#>  57.653     0.000   0.000
#>  68.548    -2.827   3.554
#>  52.299   -14.271   5.951
```

The textbook Holzinger–Swineford story appears: metric invariance is
indistinguishable from configural (the paired difference is well within
one standard error, so the equal-loadings model – simpler, with the same
predictive reach – is preferred), while scalar invariance costs over two
standard errors of ELPD: the intercepts genuinely differ between
schools. Note the instructive disagreement with the Bayes factors, which
reward prior-predictive parsimony and pick the scalar model; on
predictive grounds the ladder stops at metric.

## Step zero: is there any group difference at all?

The ladder presumes grouping matters. That too is a model comparison:
the pooled (single-group) model against the configural one. Units are
identified by their case number – the row of the dataset – not by their
position in a group, so
[`compare()`](https://inlavaan.haziqj.ml/reference/compare.md) pairs the
pooled and grouped fits child by child even though the two fits order
the data differently:

``` r

fit_pooled <- acfa(HS.model, HolzingerSwineford1939,
                   meanstructure = TRUE, silent = TRUE)
compare(fit_pooled, fit_configural, loo = TRUE)
#> Bayesian Model Comparison (INLAvaan)
#> Models ordered by ELPD (Taylor LOO, second-order)
#> elpd_diff/se_diff are paired differences vs the best model
#> 
#>           Model npar Marg.Loglik   logBF      DIC     pD      ELPD     SE
#>  fit_configural   60   -3926.870 -56.814 7482.164 58.035 -3746.079 44.559
#>      fit_pooled   30   -3870.056   0.000 7535.897 29.997 -3769.122 43.027
#>   p_loo elpd_diff se_diff
#>  68.548     0.000    0.00
#>  32.576   -23.042   11.56
```

Allowing the two schools their own parameters clearly improves
prediction, so the multigroup analysis is warranted.

## Pointwise diagnostics by group

[`loo()`](https://inlavaan.haziqj.ml/reference/loo.md) on a multigroup
fit returns the usual per-unit table with a `group` column, which makes
group-level diagnostics one `tapply` away – for instance, how each
school contributes to the scalar rung’s loss:

``` r

loo_metric <- loo(fit_metric)
loo_scalar <- loo(fit_scalar)
loo_metric
#> ── Leave-one-subject-out ───────────── 301 subjects in 2 groups, second-order ──
#> 
#>          Estimate   SE
#> elpd_loo  -3743.3 44.5
#> p_loo        57.7  4.1
#> looic      7486.5 88.9
#> 
#> ── Curvature check ─────────────────────────────────────────────────────────────
#> 
#>   first-to-second-order gap        28.9
#>   pD/2 (trace)                     26.3
#>   excess over pD/2 (trace)        +9.9%
#> 
#> ℹ The gap approaches pD/2 (trace) from above. A large excess says the
#>   second-order expansion has not settled over the sample.

head(loo_metric$per_unit[, 1:6], 3)
#>   unit   group nobs    l_star score_norm     lpd_1
#> 1    1 Pasteur    1 -17.71684   6.678746 -17.50731
#> 2    2 Pasteur    1 -13.44480   4.852960 -13.32542
#> 3    3 Pasteur    1 -10.90361   3.165144 -10.84464

# Where does scalar invariance lose predictive density?
d <- loo_scalar$per_unit$log_cpo_2 - loo_metric$per_unit$log_cpo_2
tapply(d, loo_scalar$per_unit$group, sum)
#> Grant-White     Pasteur 
#>   -6.717054   -7.553458
```

Both schools pay for the intercept constraints, confirming the misfit is
not driven by a handful of cases in one school.

[`waic()`](https://inlavaan.haziqj.ml/reference/waic.md) works the same
way for multigroup fits, with the same `group` column in its pointwise
table.

## Approximate invariance

The scalar rung holds every intercept exactly equal in the two schools,
and the comparisons above show what that costs. Approximate invariance
holds the intercepts close instead, with a prior on their differences.
INLAvaan takes the arguments of blavaan ([Merkle and Rosseel
2018](#ref-merkle2018blavaan)) for this: `wiggle` names the equality
constraints to relax, and `wiggle.sd` sets the standard deviation of the
prior.

``` r

fit_approx <- acfa(HS.model, HolzingerSwineford1939, group = "school",
                   group.equal = c("loadings", "intercepts"),
                   wiggle = "intercepts", wiggle.sd = 0.05,
                   meanstructure = TRUE, silent = TRUE)
```

The loadings stay exactly equal. Each Grant-White intercept becomes a
parameter of its own, with the prior \\N(\nu\_{\text{Pasteur}},
0.05^2)\\ centred on the Pasteur intercept of the same test, in place of
the equality and of its own prior. The Pasteur intercepts keep their
priors. The parameter table shows the new priors, named after the labels
of the Pasteur intercepts:

``` r

pt <- parTable(fit_approx)
pt[pt$op == "~1" & pt$group == 2 & pt$wiggle_anchor > 0,
   c("lhs", "group", "est", "se", "prior")]
#>    lhs group   est    se              prior
#> 61  x1     2 5.021 0.100 normal(.p25.,0.05)
#> 62  x2     2 6.173 0.085 normal(.p26.,0.05)
#> 63  x3     2 2.247 0.095 normal(.p27.,0.05)
#> 64  x4     2 2.765 0.094 normal(.p28.,0.05)
#> 65  x5     2 4.046 0.104 normal(.p29.,0.05)
#> 66  x6     2 1.928 0.087 normal(.p30.,0.05)
#> 67  x7     2 4.217 0.081 normal(.p31.,0.05)
#> 68  x8     2 5.650 0.083 normal(.p32.,0.05)
#> 69  x9     2 5.477 0.081 normal(.p33.,0.05)
```

So the fit has nine parameters more than the scalar fit. On prediction
it sits between the two rungs: it recovers part of the ELPD that the
exact intercepts lose, and the metric fit still predicts best. The
marginal likelihood prefers it to both:

``` r

compare(fit_metric, fit_approx, fit_scalar, loo = TRUE)
#> Bayesian Model Comparison (INLAvaan)
#> Models ordered by ELPD (Taylor LOO, second-order)
#> elpd_diff/se_diff are paired differences vs the best model
#> 
#>       Model npar Marg.Loglik   logBF      DIC     pD      ELPD     SE  p_loo
#>  fit_metric   54   -3907.471 -20.714 7480.557 53.577 -3743.253 44.460 57.653
#>  fit_approx   57   -3886.757   0.000 7496.749 48.894 -3751.675 43.963 53.300
#>  fit_scalar   48   -3889.775  -3.019 7508.739 47.717 -3757.523 43.830 52.299
#>  elpd_diff se_diff
#>      0.000   0.000
#>     -8.422   4.798
#>    -14.271   5.951
```

`wiggle` also takes a label that two or more free parameters share. Here
only the intercepts of `x2` are held close, and all other intercepts are
free in each school:

``` r

HS.label <- "
  visual  =~ x1 + x2 + x3
  textual =~ x4 + x5 + x6
  speed   =~ x7 + x8 + x9
  x2 ~ c(a, a)*1
"
acfa(HS.label, HolzingerSwineford1939, group = "school",
     group.equal = "loadings", wiggle = "a", meanstructure = TRUE)
```

Two things to keep in mind. First, in `fit_approx` the Grant-White
latent means are identified only through the intercepts that are held
close. A large `wiggle.sd` leaves them uncertain: with `wiggle.sd = 0.5`
their posterior SDs are about three times those of the scalar fit. A
`wiggle.sd` near zero gives the scalar fit, and the exact equality is
`group.equal` without `wiggle`. Second, `wiggle` relaxes loadings,
intercepts, latent means and regressions, and not variances, covariances
or thresholds. See the section “Approximate equality constraints” of
[`?inlavaan`](https://inlavaan.haziqj.ml/reference/inlavaan.md) for the
details.

## Means or no means

Measurement invariance needs modelled means from the scalar rung up, but
the lower rungs can also be fitted without a mean structure
(`meanstructure = FALSE`, the marginalised-means treatment). Marginal
likelihoods and Bayes factors are not comparable across the two mean
treatments, while LOO remains valid across that boundary – each child’s
leave-one-out conditional is a proper density under either treatment,
with the exchangeability transformation applied within each group. See
the [mean structures
article](https://inlavaan.haziqj.ml/articles/meanstructure.md) for the
full story.

## References

Meredith, William. 1993. “Measurement Invariance, Factor Analysis and
Factorial Invariance.” *Psychometrika* 58 (4): 525–43.
<https://doi.org/10.1007/BF02294825>.

Merkle, Edgar C., and Yves Rosseel. 2018. “blavaan: Bayesian Structural
Equation Models via Parameter Expansion.” *Journal of Statistical
Software* 85 (June): 1–30. <https://doi.org/10.18637/jss.v085.i04>.
