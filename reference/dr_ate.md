# Average effect and standard error from DR scores

Weighted mean of the scores with the (optionally cluster-robust)
standard error used by
[`dr_learner()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner.md):
with `vt_i = n w_i / sum(w)`, `r_i = phi_i - tau` and cluster sums
`s_h = sum_{i in h} vt_i r_i`, the variance is
`sum_h s_h^2 / n^2 * H / (H - 1)`; without clusters every unit is its
own cluster. Sums are accumulated in extended precision in compiled
code.

## Usage

``` r
dr_ate(scores, weights = NULL, clusters = NULL, alpha = 0.05)
```

## Arguments

- scores:

  Numeric vector of pseudo-outcomes; missing values are an error (never
  dropped).

- weights:

  `NULL` or non-negative numeric weights (not all zero).

- clusters:

  `NULL` or a vector of cluster labels, same length as `scores`. Labels
  may be of any type but may not be missing: a `NA` label is an error
  (rows are never dropped or put in a cluster of their own).

- alpha:

  Confidence level is `1 - alpha`.

## Value

A list with `estimate`, `se` (`NA` with a warning when there is a single
cluster), `ci`, `alpha`, `n`, `n_clusters` and `weighted`.

## Examples

``` r
set.seed(1)
dr_ate(rnorm(50, mean = 0.5))
#> $estimate
#> [1] 0.6004483
#> 
#> $se
#> [1] 0.1175769
#> 
#> $ci
#>     lower     upper 
#> 0.3700019 0.8308947 
#> 
#> $alpha
#> [1] 0.05
#> 
#> $n
#> [1] 50
#> 
#> $n_clusters
#> [1] 50
#> 
#> $weighted
#> [1] FALSE
#> 
```
