# Assign cross-fitting folds

Deterministic fold assignment used by
[`dr_learner()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner.md).
Units (rows, or clusters when `clusters` is given) are shuffled with a
seeded xoshiro256\*\* generator in compiled code and dealt into `K`
folds whose sizes differ by at most one. Whole clusters always share a
fold. R's own random number generator is neither read nor changed.

## Usage

``` r
dr_folds(n, K = 5L, clusters = NULL, seed = 1995)
```

## Arguments

- n:

  Number of rows (positive integer).

- K:

  Number of folds, `2 <= K <=` number of units.

- clusters:

  `NULL` or a vector of length `n` giving the cluster of each row (any
  type, no missing values).

- seed:

  Single finite whole number, `|seed| <= 2^53`.

## Value

Integer vector of length `n` with fold ids `1..K`.

## Examples

``` r
dr_folds(10, K = 3)
#>  [1] 1 3 3 1 2 2 3 1 2 1
dr_folds(6, K = 2, clusters = c(1, 1, 2, 2, 3, 3))
#> [1] 1 1 1 1 2 2
```
