# Projections and tests of the doubly robust scores on the moderators

Weighted least squares of the cross-fitted doubly robust scores of a
[`dr_learner()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner.md)
fit on one moderator at a time (a screen with multiplicity adjustment),
on a named subset, or on all moderators jointly, with
heteroskedasticity-robust (HC3) or, when the fit has clusters,
cluster-robust (CR1) standard errors, and Wald/F tests of the slopes.
The coefficients are the best linear projection of the individual effect
on the moderators; a significant slope is evidence that the effect
varies with the moderator (and not only linearly).

## Usage

``` r
dr_project(
  fit,
  moderators = NULL,
  joint = FALSE,
  standardize = TRUE,
  adjust = "holm",
  alpha = 0.05
)

# S3 method for class 'dr_project'
print(x, ...)
```

## Arguments

- fit:

  A
  [`dr_learner()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner.md)
  fit.

- moderators:

  `NULL` (all columns of `fit$V`) or a character vector of column names
  of `fit$V`.

- joint:

  `FALSE`: one regression per moderator (a single name is the "single
  moderator" case); `TRUE`: one regression on all selected moderators.

- standardize:

  Z-score numeric moderators (see Details).

- adjust:

  A method of
  [`stats::p.adjust()`](https://rdrr.io/r/stats/p.adjust.html) for the
  screen.

- alpha:

  Confidence intervals have level `1 - alpha`.

- x:

  A `"dr_project"` object.

- ...:

  Unused.

## Value

An object of class `"dr_project"`, a list with `table` (one row per
coefficient: `moderator`, `term`, `estimate`, `se`, `stat`, `df`, `p`,
`lower`, `upper`, `n`), `tests` (one row per moderator or `"joint"`:
`moderator`, `df1`, `ddf`, `wald`, `F_robust`, `p`, `p_chisq`, `p_adj`,
`F_classical`, `p_F_classical`, `n`, `vcov`), `joint`, `standardize`,
`skipped` and `alpha`.

## Details

Weights and clusters are taken from the fit. The tests need no sample
splitting: no model is fitted to the scores, so they are valid for
whatever the nuisance learners were, up to the second-order
cross-fitting caveats of the scores themselves (see
[`dr_learner()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner.md)).

**Design.** Numeric moderators enter as one column, z-scored with the
weighted mean and standard deviation of the rows used when `standardize`
(the coefficient is the change in the average score per one standard
deviation); factor, character and logical moderators enter as
treatment-coded dummies (levels in order, unused levels dropped, never
standardised). Rows with a missing value in the columns of a regression
are dropped for that regression (`n` is reported). Zero-weight rows are
dropped. Constant or aliased columns are dropped with a warning and
listed in `$skipped`.

**Covariance.** Without clusters, HC3,
`(X'WX)^-1 [sum_i (w_i e_i / (1 - h_i))^2 x_i x_i'] (X'WX)^-1`, with
reference distributions `t(n - q)` and `F(df1, n - q)`. With clusters,
CR1 (Liang-Zeger), `c (X'WX)^-1 [sum_g s_g s_g'] (X'WX)^-1`,
`s_g = sum_{i in g} w_i e_i x_i`, `c = G/(G - 1) (n - 1)/(n - q)`, with
`t(G - 1)` and `F(df1, G - 1)`. Few clusters make cluster-robust tests
liberal; there is no small-cluster correction beyond CR1.

**Tests.** Per moderator (or `"joint"`) the robust Wald statistic `W` of
the block of its slope coefficients, `F_robust = W / df1` against
`F(df1, ddf)` (`p`, the headline) and `p_chisq` against the chi-square
distribution. `F_classical` and `p_F_classical` are the homoskedastic F
of the nested model comparison (intercept only against the full model)
for reference; they are NOT robust to heteroskedasticity or clustering.
In the screen (`joint = FALSE`) the per-moderator `p` values are
adjusted with
[`stats::p.adjust()`](https://rdrr.io/r/stats/p.adjust.html) (`adjust`,
Holm by default) into `p_adj`.

## See also

[`dr_learner()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner.md),
[`dr_curve()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_curve.md),
[`dr_omnibus()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_omnibus.md)

## Examples

``` r
set.seed(1)
n <- 300
X <- data.frame(x1 = rnorm(n), x2 = rnorm(n), g = factor(sample(c("a", "b"), n, TRUE)))
W <- rbinom(n, 1, 0.5)
Y <- X$x1 + W * (1 + X$x2) + rnorm(n)
fit <- dr_learner(Y, W, X, e = 0.5, folds = 3, second_stage = "none",
                  engine.args = list(frf = list(num.trees = 40)), threads = 1)
dr_project(fit)
#> --------------------------------------------------------------
#> Projection of the doubly robust scores on the moderators
#> --------------------------------------------------------------
#>   Covariance: HC3; one regression per moderator (p adjusted: holm); numeric moderators standardised
#>  moderator df1 ddf F_robust        p    p_adj   n
#>         x1   1 298   0.0356 8.51e-01 8.51e-01 300
#>         x2   1 298  77.6591 1.04e-16 3.11e-16 300
#>          g   1 298   0.9658 3.27e-01 6.53e-01 300
dr_project(fit, joint = TRUE)$tests
#>   moderator df1 ddf     wald F_robust            p      p_chisq        p_adj
#> 1     joint   3 296 78.07767 26.02589 5.711093e-15 7.930711e-17 5.711093e-15
#>   F_classical p_F_classical   n vcov
#> 1    25.99711  5.907047e-15 300  HC3
```
