# Moderator curves: the average effect as a function of one moderator

For each chosen effect covariate (moderator) of a
[`dr_learner()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner.md)
fit, the average treatment effect as a function of that covariate alone,
`m_j(v) = E[phi | V_j = v]`, where `phi` are the cross-fitted doubly
robust scores of the fit (`dr_scores(fit)`). Discrete moderators give
the by-level weighted means; continuous moderators give a
local-quadratic smooth with robust bias-corrected pointwise intervals.
The curves describe the scores; they are not model-based partial
dependence, and no fitted effect model (and no second-stage prediction)
enters the inference.

## Usage

``` r
dr_curve(
  fit,
  moderators = NULL,
  type = NULL,
  discrete_max = 6L,
  n_grid = 50L,
  trim = 0.05,
  bw = NULL,
  min_n = 10L,
  band = FALSE,
  B = 2000L,
  alpha = 0.05,
  seed = 1995
)

# S3 method for class 'dr_curve'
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

- type:

  Optional named character vector overriding the detected type, for
  example `c(age = "continuous", party = "discrete")`. A factor or
  character moderator cannot be continuous.

- discrete_max:

  Numeric moderators with at most this many distinct values are
  discrete.

- n_grid:

  Number of grid points of a continuous curve.

- trim:

  Tail fraction (weighted) excluded from the grid on each side.

- bw:

  `NULL` (cross-validated) or a positive number, or a named numeric
  vector of bandwidths by moderator, in units of the moderator. The
  cross-validated bandwidth is itself noisy: it can occasionally pick a
  much smaller bandwidth and give a wiggly curve (the intervals remain
  valid). Look at `$bandwidth` and supply `bw` to fix it.

- min_n:

  Minimum rows for a level to be non-sparse, and (with 10) for the
  smoothing window; a moderator with fewer than `2 * min_n` usable rows
  is skipped.

- band:

  Add uniform sup-t bands (see Details).

- B:

  Number of multiplier draws for the band.

- alpha:

  Intervals have level `1 - alpha`.

- seed:

  Seed of the local random stream used for the band.

- x:

  A `"dr_curve"` object.

- ...:

  Unused.

## Value

An object of class `"dr_curve"`, a list with `curves` (data.frame:
`moderator`, `type`, `level`, `x`, `estimate`, `se`, `lower`, `upper`,
`n`, `sparse`, `lower_band`, `upper_band`), `bandwidth` (data.frame:
`moderator`, `h`, `h_cv`, `h_floor`, `floored`), `n_used` (named
integer), `ate` (the fit's average effect), `alpha`, `notes` and `call`.
Plot with
[`plot.dr_curve()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/plot.dr_curve.md).

## Details

**Types.** A moderator is discrete if it is a factor, character,
logical, or numeric with at most `discrete_max` distinct non-missing
values; otherwise continuous. A numeric moderator with fewer than three
distinct values is always discrete. `type` overrides the detection by
name. Rows with a missing value of the moderator are dropped for that
moderator only (the scores are never imputed); `n_used` reports the rows
kept.

**Discrete moderators.** For each level the weighted mean of the scores
and the linearised standard error of
[`dr_ate()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_ate.md)
(cluster-robust, with the small-sample factor `H/(H - 1)` for the `H`
clusters present in the level; `NA` when a level has fewer than two
clusters). Levels with fewer than `min_n` rows are flagged `sparse`.

**Continuous moderators.** At each of `n_grid` equally spaced points
between the weighted `trim` and `1 - trim` quantiles, a local quadratic
regression with an Epanechnikov kernel (sample weights multiply the
kernel). The standard error is the leverage-adjusted (HC3-type)
cluster-robust sandwich of the local fit. A single bandwidth `h` per
moderator minimises the weighted leave-one-out cross-validation risk of
the local-linear fit over a 25-point geometric grid, subject to a floor:
every grid point's window must hold at least `max(min_n, 10)` rows and
at least four distinct values of the moderator (this is what makes
moderators with few distinct values work). Interval validity: the local
quadratic at the bandwidth of the local-linear risk is the robust
bias-corrected estimator of Calonico, Cattaneo and Titiunik (2014) with
equal estimation and bias bandwidths, whose interval is valid at that
bandwidth without undersmoothing. The conditions are that the curve is
smooth (about three derivatives), that the density of the moderator is
bounded away from zero on the grid, and that the bandwidth is in the
range of the theory; a user-supplied `bw` is the user's own statement of
this and is floored at the minimum window with a note. Cross-validation
ignores clustering (selection only).

**Bands.** `band = TRUE` adds `lower_band`/`upper_band`, a sup-t band
from a multiplier bootstrap of the same cluster influence contributions
that enter the standard errors (`B` Gaussian multipliers, one per
cluster). It is asymptotic, ignores the smoothing bias, and is never
narrower than the pointwise interval. The default claim is pointwise
only. Random numbers are drawn from a local stream; the global random
number state is restored.

## References

Calonico, S., Cattaneo, M. D. and Titiunik, R. (2014). Robust
nonparametric confidence intervals for regression-discontinuity designs.
*Econometrica*, 82(6), 2295-2326.

## See also

[`dr_learner()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner.md),
[`dr_project()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_project.md),
[`dr_vimp()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_vimp.md),
[`plot.dr_curve()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/plot.dr_curve.md)

## Examples

``` r
set.seed(1)
n <- 300
X <- data.frame(x1 = rnorm(n), x2 = rnorm(n), g = factor(sample(c("a", "b"), n, TRUE)))
W <- rbinom(n, 1, 0.5)
Y <- X$x1 + W * (1 + X$x2) + rnorm(n)
fit <- dr_learner(Y, W, X, e = 0.5, folds = 3, second_stage = "none",
                  engine.args = list(frf = list(num.trees = 40)), threads = 1)
cv <- dr_curve(fit, n_grid = 20)
cv
#> --------------------------------------------------------------
#> Moderator curves (average doubly robust score)
#> --------------------------------------------------------------
#>   Average effect: 0.8428  (level 95%)
#>   x1                 continuous n =   300  h = 2.769    estimate range [0.462, 1.029]
#>   x2                 continuous n =   300  h = 0.9717   estimate range [-2.341, 2.757]
#>   g                  discrete   n =   300  2 levels     estimate range [0.696, 0.995]
#> --------------------------------------------------------------
#>  moderator level      x estimate    se   lower upper   n
#>         x1  <NA> -1.524    0.647 0.503 -0.3393  1.63 271
#>         x1  <NA> -1.355    0.684 0.399 -0.0975  1.46 274
#>         x1  <NA> -1.186    0.726 0.322  0.0943  1.36 281
#>         x1  <NA> -1.017    0.772 0.269  0.2450  1.30 287
#>         x1  <NA> -0.849    0.821 0.233  0.3657  1.28 291
#>         x1  <NA> -0.680    0.867 0.209  0.4569  1.28 294
```
