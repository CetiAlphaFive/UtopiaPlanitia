# Plot variable importance of moderators

Horizontal bars of the estimated importance sorted descending, with the
two-sided confidence interval as whiskers; terms whose adjusted p-value
is below `alpha` are drawn in orange.

## Usage

``` r
# S3 method for class 'dr_vimp'
plot(x, scale = c("relative", "absolute"), ...)
```

## Arguments

- x:

  A
  [`dr_vimp()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_vimp.md)
  object.

- scale:

  `"relative"` (importance divided by the variance of the scores) or
  `"absolute"`.

- ...:

  Unused.

## Value

A `ggplot` object.

## See also

[`dr_vimp()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_vimp.md)

## Examples

``` r
set.seed(1)
n <- 300
X <- data.frame(x1 = rnorm(n), x2 = rnorm(n))
W <- rbinom(n, 1, 0.5)
Y <- X$x1 + W * (1 + X$x2) + rnorm(n)
fit <- dr_learner(Y, W, X, e = 0.5, folds = 3, second_stage = "crossfit",
                  engine.args = list(frf = list(num.trees = 40)), threads = 1)
lin <- function(V_train, y_train, w_train, V_test) {
  d <- V_train; d$.y <- y_train
  as.numeric(predict(lm(.y ~ ., data = d, weights = w_train), V_test))
}
plot(dr_vimp(fit, learner = lin))
```
