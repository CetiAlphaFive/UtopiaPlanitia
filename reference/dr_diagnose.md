# Diagnostics of a DR-learner fit

Out-of-fold fit of each nuisance model, overlap, the tails of the doubly
robust scores, the fit of the effect model, and, when several learners
were combined, the per-learner cross-validated risk and ensemble
weights. Uses only what the fit stores; nothing is refitted.

## Usage

``` r
dr_diagnose(fit, alpha = 0.05, bins = 10L)

# S3 method for class 'dr_diagnose'
print(x, ...)
```

## Arguments

- fit:

  A
  [`dr_learner()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner.md)
  fit.

- alpha:

  Intervals on the errors have level `1 - alpha`.

- bins:

  Number of equal-count bins of the propensity calibration table.

- x:

  A `"dr_diagnose"` object.

- ...:

  Unused.

## Value

An object of class `"dr_diagnose"`, a list with `outcome`, `propensity`,
`overlap`, `scores`, `effect` (or `NULL`), `learners`, `failures`,
`notes`, `alpha` (and `plot_data` for the plot method). Plot with
[`plot.dr_diagnose()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/plot.dr_diagnose.md).

## Details

All means are weighted by the fit's weights and carry the cluster-robust
standard error of
[`dr_ate()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_ate.md).
Outcome errors use the out-of-fold nuisance predictions on the rows of
the arm they predict (`mu0` on control rows, `mu1` on treated rows); for
a binary outcome they are on the probability scale (the outcome models
are probability models) and `brier = mse`. `r2` is `1 - mse / Var_w(Y)`
within the arm. The effect-model fit compares the out-of-fold CATE with
the scores: because the scores are noisy,
`r2_effect = 1 - mse(phi - tau) / mse(phi - mean(phi))` is small even
for a good effect model and can be negative; it is descriptive only.

The `learners` table has, per nuisance (`mu0`, `mu1`, `treatment`) and
learner, meep's cross-validated loss, the out-of-fold error recomputed
from the stored per-learner predictions (`mse_oof`; the Brier score for
the treatment) and the stack weight (`NA` without a stack). Fits made by
an older release lack the per-learner predictions: their error and loss
columns are `NA` (refit to store them). On the direct forest and mlr3
paths there is one learner per nuisance.

The propensity calibration slope is not meaningful when the true
propensity is constant (a randomised design with an estimated
propensity), and a forest propensity with few trees typically gives a
slope below 1.

## See also

[`dr_learner()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner.md),
[`plot.dr_diagnose()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/plot.dr_diagnose.md)

## Examples

``` r
set.seed(1)
n <- 300
X <- data.frame(x1 = rnorm(n), x2 = rnorm(n))
W <- rbinom(n, 1, 0.5)
Y <- X$x1 + W * (1 + X$x2) + rnorm(n)
fit <- dr_learner(Y, W, X, folds = 3, second_stage = "crossfit",
                  engine.args = list(frf = list(num.trees = 40)), threads = 1)
dr_diagnose(fit)
#> --------------------------------------------------------------
#> Diagnostics of the DR-learner fit
#> --------------------------------------------------------------
#> Outcome models (out-of-fold, on the arm they predict)
#>      arm   n  mse    se rmse    r2 auc
#>  control 161 1.48 0.158 1.22 0.266  NA
#>  treated 139 1.36 0.173 1.16 0.588  NA
#>   pooled 300 1.42 0.117 1.19 0.454  NA
#> 
#> Propensity
#>   AUC 0.423; Brier 0.2958; calibration intercept -0.197, slope -0.262; 0 clipped
#> 
#> Overlap: share of e below 0.05 0.007, above 0.95 0.000
#>      arm   n ess ess_share
#>  control 161 117     0.725
#>  treated 139 100     0.722
#> 
#> Scores: sd 3.505, excess kurtosis 5.55, 1 beyond 5 sd, top 1% carry 23.0% of the squared deviations
#>   ATE 1.1677 (SE 0.2027); winsorised at 1%/99% 1.2010 (SE 0.1818); difference 0.0333
#> 
#> Effect model: out-of-fold MSE vs scores 12.0017 (constant: 12.2870), R2 0.0232 (descriptive)
#> 
#> Learners
#>   nuisance         learner loss metric mse_oof weight selected
#>        mu0 roadrunner::frf   NA   <NA>   1.481      1     TRUE
#>        mu1 roadrunner::frf   NA   <NA>   1.356      1     TRUE
#>  treatment roadrunner::frf   NA   <NA>   0.296      1     TRUE
```
