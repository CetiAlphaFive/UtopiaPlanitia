# Doubly robust pseudo-outcomes

Computes the Kennedy DR-learner score
`phi = mu1 - mu0 + W (Y - mu1) / e - (1 - W) (Y - mu0) / (1 - e)` in
compiled code. No clipping is applied and missing values propagate.

## Usage

``` r
dr_pseudo(Y, W, e, mu0, mu1)
```

## Arguments

- Y:

  Numeric outcome.

- W:

  Treatment indicator, 0/1 (numeric, integer or logical).

- e:

  Propensity score: a scalar or a vector of length `length(Y)`, every
  non-missing value strictly inside `(0, 1)`.

- mu0, mu1:

  Numeric vectors of (out-of-fold) outcome predictions under control and
  treatment.

## Value

Numeric vector of pseudo-outcomes, same length as `Y`.

## Examples

``` r
dr_pseudo(Y = c(1, 2, 3, 4), W = c(0, 1, 0, 1), e = 0.5,
          mu0 = c(1, 1, 1, 1), mu1 = c(2, 2, 2, 2))
#> [1]  1  1 -3  5
```
