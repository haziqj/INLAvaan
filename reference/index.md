# Package index

## Approximate Bayesian estimation of latent variable models

Main lavaan-style functions to estimate SEM.

- [`inlavaan()`](https://inlavaan.haziqj.ml/reference/inlavaan.md) : Fit
  an Approximate Bayesian Latent Variable Model
- [`acfa()`](https://inlavaan.haziqj.ml/reference/acfa.md) : Fit an
  Approximate Bayesian Confirmatory Factor Analysis Model
- [`asem()`](https://inlavaan.haziqj.ml/reference/asem.md) : Fit an
  Approximate Bayesian Structural Equation Model
- [`agrowth()`](https://inlavaan.haziqj.ml/reference/agrowth.md) : Fit
  an Approximate Bayesian Growth Curve Model
- [`priors_for()`](https://inlavaan.haziqj.ml/reference/priors_for.md) :
  Specify priors for a SEM
- [`inlavaan_control()`](https://inlavaan.haziqj.ml/reference/inlavaan_control.md)
  : Tuning of an INLAvaan fit

## Methods

- [`coef(`*`<INLAvaan>`*`)`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md)
  [`nobs(`*`<INLAvaan>`*`)`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md)
  [`show(`*`<INLAvaan>`*`)`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md)
  [`summary(`*`<INLAvaan>`*`)`](https://inlavaan.haziqj.ml/reference/INLAvaan-class.md)
  : Class For Representing a (Fitted) Latent Variable Model
- [`parameterestimates()`](https://inlavaan.haziqj.ml/reference/parameterestimates.md)
  [`parameterEstimates()`](https://inlavaan.haziqj.ml/reference/parameterestimates.md)
  : Posterior summaries of the parameters as a data frame
- [`standardisedsolution()`](https://inlavaan.haziqj.ml/reference/standardisedsolution.md)
  [`standardisedSolution()`](https://inlavaan.haziqj.ml/reference/standardisedsolution.md)
  [`standardizedsolution()`](https://inlavaan.haziqj.ml/reference/standardisedsolution.md)
  [`standardizedSolution()`](https://inlavaan.haziqj.ml/reference/standardisedsolution.md)
  : Standardised solution of a latent variable model
- [`irt_parameters()`](https://inlavaan.haziqj.ml/reference/irt_parameters.md)
  : Item response theory parameters of binary items
- [`diagnostics()`](https://inlavaan.haziqj.ml/reference/diagnostics.md)
  : Convergence and Approximation Diagnostics for INLAvaan Models
- [`timing()`](https://inlavaan.haziqj.ml/reference/timing.md) : Timing
  Information for INLAvaan Models
- [`fitMeasures(`*`<INLAvaan>`*`)`](https://inlavaan.haziqj.ml/reference/fitmeasures.md)
  [`fitmeasures(`*`<INLAvaan>`*`)`](https://inlavaan.haziqj.ml/reference/fitmeasures.md)
  : Fit Measures for a Latent Variable Model estimated using INLA
- [`bfit_indices()`](https://inlavaan.haziqj.ml/reference/bfit_indices.md)
  [`summary(`*`<bfit_indices>`*`)`](https://inlavaan.haziqj.ml/reference/bfit_indices.md)
  [`print(`*`<bfit_indices_summary>`*`)`](https://inlavaan.haziqj.ml/reference/bfit_indices.md)
  [`print(`*`<bfit_indices>`*`)`](https://inlavaan.haziqj.ml/reference/bfit_indices.md)
  : Bayesian Fit Indices
- [`compare()`](https://inlavaan.haziqj.ml/reference/compare.md)
  [`anova(`*`<INLAvaan>`*`)`](https://inlavaan.haziqj.ml/reference/compare.md)
  : Compare Bayesian Models Fitted with INLAvaan
- [`update(`*`<INLAvaan>`*`)`](https://inlavaan.haziqj.ml/reference/update.md)
  : Update and re-fit an INLAvaan model
- [`logLik(`*`<INLAvaan>`*`)`](https://inlavaan.haziqj.ml/reference/logLik.md)
  [`AIC(`*`<INLAvaan>`*`)`](https://inlavaan.haziqj.ml/reference/logLik.md)
  [`BIC(`*`<INLAvaan>`*`)`](https://inlavaan.haziqj.ml/reference/logLik.md)
  : Log-Likelihood for INLAvaan Models
- [`deviance(`*`<INLAvaan>`*`)`](https://inlavaan.haziqj.ml/reference/deviance.md)
  : Deviance for INLAvaan Models
- [`loo()`](https://inlavaan.haziqj.ml/reference/loo.md)
  [`add_loo()`](https://inlavaan.haziqj.ml/reference/loo.md)
  [`print(`*`<inlavaan_loo>`*`)`](https://inlavaan.haziqj.ml/reference/loo.md)
  [`summary(`*`<inlavaan_loo>`*`)`](https://inlavaan.haziqj.ml/reference/loo.md)
  : Approximate Leave-One-Out Cross-Validation for INLAvaan Models
- [`waic()`](https://inlavaan.haziqj.ml/reference/waic.md)
  [`print(`*`<inlavaan_waic>`*`)`](https://inlavaan.haziqj.ml/reference/waic.md)
  [`summary(`*`<inlavaan_waic>`*`)`](https://inlavaan.haziqj.ml/reference/waic.md)
  : Widely Applicable Information Criterion for INLAvaan Models
- [`plot(`*`<INLAvaan>`*`,`*`<ANY>`*`)`](https://inlavaan.haziqj.ml/reference/plot.md)
  : Plot an INLAvaan Object
- [`vcov(`*`<INLAvaan>`*`)`](https://inlavaan.haziqj.ml/reference/vcov.md)
  : Variance-Covariance Matrix for INLAvaan Models
- [`predict(`*`<INLAvaan>`*`)`](https://inlavaan.haziqj.ml/reference/predict.md)
  : Posterior Predictions for INLAvaan Models
- [`fitted(`*`<INLAvaan>`*`)`](https://inlavaan.haziqj.ml/reference/fitted.md)
  [`fitted.values(`*`<INLAvaan>`*`)`](https://inlavaan.haziqj.ml/reference/fitted.md)
  : Model-Implied Moments for INLAvaan Models
- [`residuals(`*`<INLAvaan>`*`)`](https://inlavaan.haziqj.ml/reference/residuals.md)
  [`resid(`*`<INLAvaan>`*`)`](https://inlavaan.haziqj.ml/reference/residuals.md)
  : Model Residuals for INLAvaan Models
- [`simulate(`*`<INLAvaan>`*`)`](https://inlavaan.haziqj.ml/reference/simulate.md)
  : Simulate Datasets from the Generative Model
- [`sampling()`](https://inlavaan.haziqj.ml/reference/sampling.md) :
  Draw Samples from the Generative Model

## Data

- [`lsat6`](https://inlavaan.haziqj.ml/reference/lsat6.md) : Law School
  Admission Test, Section 6

## Utility functions

- [`dbeta_box()`](https://inlavaan.haziqj.ml/reference/dbeta_box.md) :
  Density of a Beta distribution on a bounded interval
- [`dsnorm()`](https://inlavaan.haziqj.ml/reference/dsnorm.md)
  [`psnorm()`](https://inlavaan.haziqj.ml/reference/dsnorm.md)
  [`qsnorm()`](https://inlavaan.haziqj.ml/reference/dsnorm.md) : The
  skew-normal distribution
- [`qsnorm_fast()`](https://inlavaan.haziqj.ml/reference/qsnorm_fast.md)
  : Fast approximation of the skew-normal quantile function
- [`fit_skew_normal()`](https://inlavaan.haziqj.ml/reference/fit_skew_normal.md)
  : Fit a skew normal distribution to log-density evaluations
- [`fit_skew_normal_samp()`](https://inlavaan.haziqj.ml/reference/fit_skew_normal_samp.md)
  : Fit a skew normal distribution to a sample
- [`is_same_function()`](https://inlavaan.haziqj.ml/reference/is_same_function.md)
  : Helper function to check if two functions are the same
- [`as_fun_string()`](https://inlavaan.haziqj.ml/reference/as_fun_string.md)
  : Convert function to single string
- [`get_inlavaan_internal()`](https://inlavaan.haziqj.ml/reference/get_inlavaan_internal.md)
  : Extract the Internal INLAvaan Object
