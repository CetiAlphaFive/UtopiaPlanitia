# Plot moderator curves

One panel per moderator: a line with a pointwise interval ribbon for
continuous moderators (and a lighter ribbon for the uniform band when
`band = TRUE` was used), a point with an interval per level for discrete
moderators (levels are drawn at their position and named above the
interval). A dashed line marks the average effect and a grey line zero.

## Usage

``` r
# S3 method for class 'dr_curve'
plot(x, moderators = NULL, ncol = NULL, ate = TRUE, ...)
```

## Arguments

- x:

  A
  [`dr_curve()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_curve.md)
  object.

- moderators:

  `NULL` (all curves in `x`) or a subset of its moderators.

- ncol:

  Number of panel columns (`NULL`: chosen by ggplot2).

- ate:

  Draw the average effect as a dashed line.

- ...:

  Unused.

## Value

A `ggplot` object.

## See also

[`dr_curve()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_curve.md)

## Examples

``` r
set.seed(1)
n <- 300
X <- data.frame(x1 = rnorm(n), g = factor(sample(c("a", "b"), n, TRUE)))
W <- rbinom(n, 1, 0.5)
Y <- X$x1 + W * (1 + X$x1) + rnorm(n)
fit <- dr_learner(Y, W, X, e = 0.5, folds = 3, second_stage = "none",
                  engine.args = list(frf = list(num.trees = 40)), threads = 1)
plot(dr_curve(fit, n_grid = 20))
```
