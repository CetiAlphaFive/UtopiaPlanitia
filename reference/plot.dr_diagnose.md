# Plot diagnostics of a DR-learner fit

Plot diagnostics of a DR-learner fit

## Usage

``` r
# S3 method for class 'dr_diagnose'
plot(x, which = c("overlap", "calibration", "learners", "scores"), ...)
```

## Arguments

- x:

  A
  [`dr_diagnose()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_diagnose.md)
  object.

- which:

  One of `"overlap"` (histogram of the propensity used, by arm, with the
  clipping bounds), `"calibration"` (binned propensity calibration when
  the propensity was estimated, else binned out-of-fold predicted
  against observed outcome by arm), `"learners"` (out-of-fold error, or
  the cross-validated loss when errors are unavailable, per learner and
  nuisance, labelled with the stack weight) or `"scores"` (histogram of
  the standardised scores with marks at plus and minus five standard
  deviations).

- ...:

  Unused.

## Value

A `ggplot` object (one plot per call).

## See also

[`dr_diagnose()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_diagnose.md)

## Examples

``` r
set.seed(1)
n <- 300
X <- data.frame(x1 = rnorm(n), x2 = rnorm(n))
W <- rbinom(n, 1, 0.5)
Y <- X$x1 + W * (1 + X$x2) + rnorm(n)
fit <- dr_learner(Y, W, X, folds = 3, second_stage = "none",
                  engine.args = list(frf = list(num.trees = 40)), threads = 1)
plot(dr_diagnose(fit), which = "overlap")
```
