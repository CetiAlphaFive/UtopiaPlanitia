# Methods for dr_learner objects

Methods for dr_learner objects

## Usage

``` r
# S3 method for class 'dr_learner'
print(x, ...)

# S3 method for class 'dr_learner'
summary(object, ...)

# S3 method for class 'summary.dr_learner'
print(x, ...)

# S3 method for class 'dr_learner'
predict(object, newdata = NULL, ...)

# S3 method for class 'dr_learner'
fitted(object, ...)
```

## Arguments

- x, object:

  A fitted
  [`dr_learner()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner.md)
  object.

- ...:

  Unused.

- newdata:

  For [`predict()`](https://rdrr.io/r/stats/predict.html): `NULL`
  (out-of-fold CATE of the training rows) or a data.frame/matrix with
  the effect covariates. Columns are matched by name (by position for a
  matrix without column names), extra columns are ignored, characters
  become factors, factor levels are aligned to training (unseen levels
  become `NA` with a warning) and `NA` is passed to the learner.
  Predictions on new data come from the final effect model and are not
  subject to cross-fitting honesty.

## Value

[`print()`](https://rdrr.io/r/base/print.html) returns `x` invisibly;
[`summary()`](https://rdrr.io/r/base/summary.html) an object of class
`"summary.dr_learner"`;
[`predict()`](https://rdrr.io/r/stats/predict.html) and
[`fitted()`](https://rdrr.io/r/stats/fitted.values.html) numeric
vectors.
