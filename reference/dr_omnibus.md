# Omnibus test of treatment-effect heterogeneity for a DR-learner fit

One-sided tests of the null of no (positive) predictable heterogeneity,
valid by sample splitting: held-out predictions of the effect (the
priorities) are evaluated on held-out doubly robust scores, never on
data the predicting model has seen. Three statistics are reported: the
slope of the scores on the centred held-out prediction (a calibration
slope, `1` for perfectly calibrated heterogeneity), and the
rank-weighted average treatment effects `AUTOC` and `QINI` (Yadlowsky et
al.) of the ranking by the prediction.

## Usage

``` r
dr_omnibus(
  fit,
  method = c("sequential", "oof"),
  learner = NULL,
  alpha = 0.05,
  min_test_n = 30L
)

# S3 method for class 'dr_omnibus'
print(x, ...)
```

## Arguments

- fit:

  A
  [`dr_learner()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner.md)
  fit.

- method:

  `"sequential"` (default) or `"oof"`.

- learner:

  `NULL` (the fit's effect learner) or a function
  `function(V_train, y_train, w_train, V_test)` returning predictions
  (sequential only).

- alpha:

  Checked (it must be a number in (0, 1)) but not used by the tests,
  which are one-sided p-values.

- min_test_n:

  Warn when a test fold is smaller.

- x:

  A `"dr_omnibus"` object.

- ...:

  Unused.

## Value

An object of class `"dr_omnibus"`, a list with `table` (data.frame:
`test`, `method`, `estimate`, `se`, `stat`, `p`, `p_pooled`,
`n_folds_used`, `reason`), `folds` (per-fold results: `test`, `fold`,
`n`, `estimate`, `se`, `t`, `p`, `degenerate`), `method`,
`second_stage`, `alpha` and `notes`.

## Details

For a test fold `te` with held-out predictions `s_i` and scores `phi_i`:

- `slope`: weighted least squares of `phi` on `(1, s - mean_w(s))` in
  `te` with the HC3 (or, with clusters, CR1) standard error of
  [`dr_project()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_project.md);
  `t = b / se`, one-sided `p = P(T > t)` from the upper tail of the t
  distribution.

- `AUTOC`, `QINI`: with the rows sorted by `s` (descending, ties
  averaged within the tied block as in
  [`grf::rank_average_treatment_effect()`](https://rdrr.io/pkg/grf/man/rank_average_treatment_effect.html)),
  the weighted cumulative `C_i`, `S_i = sum_{j <= i} w_j phi_j` and
  `TOC_i = S_i / C_i - mean_w(phi)`, `AUTOC = sum_i w_i TOC_i / W` and
  `QINI = sum_i w_i (C_i / W) TOC_i / W` over all observations (equal to
  the point estimates of
  [`grf::rank_average_treatment_effect.fit()`](https://rdrr.io/pkg/grf/man/rank_average_treatment_effect.fit.html)
  with `R = 1`; there is no `q` grid). Both are linear in the scores
  given the ranking, which gives an analytic cluster-robust standard
  error conditional on the ranking, `t = RATE / se`, `p` the upper
  normal tail of `t`. Conditioning on the ranking is legitimate because
  `s` is independent of the test fold's scores, which is what the
  validity rules below guarantee.

**`method = "sequential"`** (default; Wager 2024): the folds are taken
in sorted id order `1..K`; for `k = 2..K` the effect learner is trained
on the main-stage scores of the folds before `k` and predicts fold `k`;
the three statistics are computed on fold `k`, and the per-fold `t`
values are combined as `T = sum_k t_k / sqrt(K - 1)`, `p` the upper
normal tail of `T`. The reported `estimate` is the fold-size-weighted
mean of the per-fold estimates (the `se` column of `$table` is `NA` in
this method: the statistic is the combined fold `t`, not an estimate
over its standard error). It costs `K - 1` effect-learner fits, needs
`K >= 3`, an effect learner (the fit's own, refitted from `fit$spec`, or
the function `learner(V_train, y_train, w_train, V_test)`), and does not
use `fit$tau`, so it is valid for `second_stage = "nested"` and
`"crossfit"` fits alike. The scores of the test fold were built from
nuisance models that never saw that fold; the training folds' scores
used nuisance models that did: a second-order dependence. With a stacked
nuisance learner the stack weights are fitted on all outcomes, a small
own-outcome leak documented in
[`dr_learner()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner.md).
A degenerate fold (prediction standard deviation below `1e-8` times that
of the scores, a zero or non-finite standard error) makes that test's
`p` `NA` with a `reason`; it is never silently dropped.

**`method = "oof"`** (no refit; uses the fit's out-of-fold `tau`): valid
for `second_stage = "nested"` (no data of fold `k` reaches `tau_k`);
allowed with a warning for `"crossfit"` (the null is then only
second-order valid); an error for `"none"`. The statistics are computed
in each of the fit's `K` folds, and the headline
`p = min(1, 2 * median_k p_k)` is valid under arbitrary dependence
between the folds (a degenerate fold contributes `p_k = 1`). The pooled
statistics on all rows (`estimate`, `se`, `stat` and `p_pooled`) are
reported but are not guaranteed valid: they ignore the dependence
between folds. `p_pooled` is not size-controlled: under no heterogeneity
it rejects more often than its nominal level (roughly 8-10% at a nominal
5%), so the headline is `p`. The `"oof"` headline (twice the median of
the fold p-values) is conservative by construction.

No random numbers are used: the result is determined by the fit and
`learner`. A warning is given when the smallest test fold has fewer than
`min_test_n` rows.

## References

Wager, S. (2024). Sequential validation of treatment heterogeneity.
arXiv:2405.05534.

Yadlowsky, S., Fleming, S., Shah, N., Brunskill, E. and Wager, S.
(2025). Evaluating treatment prioritization rules via rank-weighted
average treatment effects. *Journal of the American Statistical
Association*, 120(549), 38-51.

Chernozhukov, V., Demirer, M., Duflo, E. and Fernandez-Val, I. (2018).
Generic machine learning inference on heterogeneous treatment effects in
randomized experiments. NBER Working Paper 24678.

## See also

[`dr_learner()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner.md),
[`omni_hetero()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/omni_hetero.md)
(the grf version),
[`dr_project()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_project.md)

## Examples

``` r
set.seed(1)
n <- 600
X <- data.frame(x1 = rnorm(n), x2 = rnorm(n))
W <- rbinom(n, 1, 0.5)
Y <- X$x1 + W * (0.2 + X$x2) + rnorm(n)
fit <- dr_learner(Y, W, X, e = 0.5, folds = 4, second_stage = "crossfit",
                  engine.args = list(frf = list(num.trees = 40)), threads = 1)
lin <- function(V_train, y_train, w_train, V_test) {
  d <- V_train; d$.y <- y_train
  as.numeric(predict(lm(.y ~ ., data = d, weights = w_train), V_test))
}
dr_omnibus(fit, learner = lin)
#> --------------------------------------------------------------
#> Omnibus test of effect heterogeneity (one-sided)
#> --------------------------------------------------------------
#>   Method: sequential (second stage of the fit: crossfit)
#>   test estimate se  stat        p p_pooled n_folds_used
#>  slope    1.046 NA 10.81 1.57e-27       NA            3
#>  AUTOC    0.894 NA  6.22 2.44e-10       NA            3
#>   QINI    0.308 NA  8.01 5.94e-16       NA            3
```
