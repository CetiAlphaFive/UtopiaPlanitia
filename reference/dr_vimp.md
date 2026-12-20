# Variable importance of moderators for the treatment effect

Sample-splitting estimate of how much each effect covariate (or group of
covariates) matters for the conditional average treatment effect of a
[`dr_learner()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner.md)
fit, with standard errors and one-sided p-values. The importance of a
set `j` of columns is
`psi_j = E[(tau(V) - tau_{-j}(V_{-j}))^2] = MSE_{-j} - MSE_full`, where
`tau(V) = E[phi | V]` is the regression of the doubly robust scores on
all effect covariates, `tau_{-j}` the regression without the columns in
`j`, and MSE the expected squared error of predicting the scores `phi`
(the noise term cancels in the difference). `psi_j >= 0`, and
`psi_j = 0` if and only if the effect does not depend on the columns in
`j`. The relative form `psi_j / Var(phi)` is the R-squared-type
importance of tidyhte.

## Usage

``` r
dr_vimp(
  fit,
  moderators = NULL,
  groups = NULL,
  folds = 4L,
  learner = NULL,
  alpha = 0.05,
  adjust = "holm",
  seed = fit$meta$seed,
  verbose = FALSE
)

# S3 method for class 'dr_vimp'
print(x, ...)
```

## Arguments

- fit:

  A
  [`dr_learner()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner.md)
  fit.

- moderators:

  `NULL` (every column of `fit$V` is removed in turn) or a character
  vector of the columns to remove in turn (the full model always uses
  all of `fit$V`).

- groups:

  `NULL` or a named list of character vectors of column names; each
  element is removed together (for example all dummy columns of one
  construct). Not combined with `moderators`.

- folds:

  A single even integer `K_v >= 2` (cluster-aware folds from
  [`dr_folds()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_folds.md)
  with `seed`) or a length-`n` vector of fold ids with an even number of
  distinct values that never splits a cluster. Default 4.

- learner:

  `NULL` or a function, see Details.

- alpha:

  Two-sided intervals have level `1 - alpha`.

- adjust:

  A method of
  [`stats::p.adjust()`](https://rdrr.io/r/stats/p.adjust.html) across
  the sets.

- seed:

  Seed of the fold assignment.

- verbose:

  Report progress with
  [`message()`](https://rdrr.io/r/base/message.html).

- x:

  A `"dr_vimp"` object.

- ...:

  Unused.

## Value

An object of class `"dr_vimp"`, a list with `table` (data.frame: `term`,
`estimate`, `se`, `estimate_rel`, `se_rel`, `z`, `p`, `p_adj`, `lower`,
`upper`, `lower_one`), `mse_full`, `var_phi`, `folds` (list with `ids`
and `in_A`), `n_fits`, `learner` (label), `alpha` and `notes`. Plot with
[`plot.dr_vimp()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/plot.dr_vimp.md).

## Details

**Estimator.** The folds `ids` are split into two halves of whole folds,
`A` (the smaller half of the sorted ids) and `B` (the rest); no cluster
is split. For every fold `k` in `A` the learner is trained on the scores
of all rows with another fold id and all columns of `V`, and predicts
fold `k`; for every fold `k` in `B` and every removed set `j` it is
trained without the columns in `j` and predicts fold `k`. (If removing
the set leaves no column, the prediction is the weighted mean of the
training scores.) With squared losses `l`, `psi_j` is the weighted mean
of `l^j` over `B` minus the weighted mean of `l^F` over `A`; the
standard error adds the two linearised (cluster-robust) variances of the
means, as the two halves contain disjoint clusters. The test is
one-sided, `H0: psi_j <= 0`, with `z = psi / se`, `p` the upper normal
tail of `z`, adjusted over the sets by `adjust` (Holm). The estimate is
not truncated at zero (it can be negative). The relative columns divide
by the weighted variance of the scores, treated as fixed (a documented
approximation); the test is on the unnormalised quantity.

**Validity.** The estimate needs no assumption on the form of the
effect; it is asymptotically normal when the squared `L2` estimation
errors of the two learners (their difference, not each) are
`o(n^(-1/2))`. At `psi = 0` the two halves have independent errors, so
the test is conservative in typical cases (the larger model is the
noisier). The scores are those of the fit; they carry the second-order
cross-fitting caveats of
[`dr_learner()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner.md)
and, with a stacked nuisance learner, the own-outcome weight leak
documented there. The dependence through overlapping training sets is
ignored, as in the sample-splitting estimator of the vimp package. With
few folds each learner sees only a fraction of the data, which lowers
power. Sample splitting uses half the folds for each of the two error
estimates, so power is modest at around a thousand rows (in a validation
simulation with n = 600 and one planted moderator among six, the test
rejected about 39% of the time, while under the null it held its level
at 4 to 6%): a moderator with a real but moderate role can fail to reach
significance, and non-significance is not evidence of no role. Power is
modest by design because the two error estimates come from different
halves of the data (an unpaired contrast), and the estimated importance
of a moderator with no role can come out slightly negative.

**Learner.** `learner = NULL` refits the fit's own effect learner (as
chosen in `dr_learner(learners = )`, with its `engine.args`) on the
main-stage scores. A fit made with `second_stage = "none"` or by a
release without `fit$spec` is refused with an instruction to refit,
unless a function `learner(V_train, y_train, w_train, V_test)` is given;
it must return a numeric vector of length `nrow(V_test)` (`w_train` is
`NULL` when the fit is unweighted). A cheap learner (for example `lm`
based) makes the importance of a cheap model, not of the fit's effect
learner.

**Cost.** The number of effect-learner fits is `K_v/2` (full model) plus
`K_v/2` per removed set (sets that leave no column cost nothing): with
single columns, `(p + 1) * K_v / 2`. With `p = 15` and `K_v = 4` that is
32 fits per fit object (128 for four contrasts, one fit object each). On
the direct forest path one call is one forest. On the roadrunner
`meep()` path one call also cross-fits the effect learner inside, which
multiplies the cost: see the section "Measured cost" below. `$n_fits`
reports the number of calls actually made.

## Measured cost

Simulated data, `n = 1000`, `p = 15` moderators, known propensity, a
5-fold `dr_learner(second_stage = "crossfit")` fit and the default
`folds = 4` of `dr_vimp()`, 6 threads, CPU only. The roadrunner `meep()`
path with `learners = "bart"` and with `learners = c("frf", "bart")`:
one `dr_vimp()` made 32 effect-learner calls (as counted in `$n_fits`)
in about 38 seconds for each learner set, against about 5 seconds for
the whole
[`dr_learner()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner.md)
fit (a multiplier of about 8 on the fit), at about 1.2 seconds per call.
Each call cross-fits the effect learner inside `meep()` on the three
training folds, so by the design of `meep()` it fits each learner on
`K_v - 1` inner folds plus once on all training rows (`K_v` learner
fits; 128 BART fits and 256 forest-and-BART fits per `dr_vimp()`); the
per-fit time implied by the measurement agrees with that count. This is
one fit object, that is one contrast: four contrasts take about four
times as long (about 2.5 minutes here). A single direct-forest call is
about 0.02 seconds. The cost grows linearly with `p` and with `K_v`, and
with the effect learner's own cost; `learner = ` with a cheap function,
or `moderators = ` / `groups = ` to remove fewer sets, reduces it
proportionally. The measurement was made once on this machine and is a
guide, not a guarantee.

## References

Williamson, B. D., Gilbert, P. B., Simon, N. R. and Carone, M. (2023). A
general framework for inference on algorithm-agnostic variable
importance. *Journal of the American Statistical Association*, 118(543),
1645-1658.

## See also

[`dr_learner()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner.md),
[`dr_curve()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_curve.md),
[`dr_omnibus()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_omnibus.md),
[`plot.dr_vimp()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/plot.dr_vimp.md)

## Examples

``` r
set.seed(1)
n <- 400
X <- data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n))
W <- rbinom(n, 1, 0.5)
Y <- X$x1 + W * (1 + X$x2) + rnorm(n)
fit <- dr_learner(Y, W, X, e = 0.5, folds = 3, second_stage = "crossfit",
                  engine.args = list(frf = list(num.trees = 40)), threads = 1)
# a cheap learner through the hook (linear model of the scores)
lin <- function(V_train, y_train, w_train, V_test) {
  d <- V_train; d$.y <- y_train
  as.numeric(predict(lm(.y ~ ., data = d, weights = w_train), V_test))
}
dr_vimp(fit, learner = lin)
#> --------------------------------------------------------------
#> Variable importance of moderators for the effect
#> --------------------------------------------------------------
#>   Learner: user function; 8 effect-learner fits; MSE of the full model 5.9511; Var(phi) 6.3097
#>   One-sided tests, p adjusted by holm. Relative = estimate / Var(phi).
#>  term estimate    se estimate_rel       z     p p_adj
#>    x2   -0.036 0.822      -0.0057 -0.0437 0.517     1
#>    x1   -0.435 0.805      -0.0690 -0.5406 0.706     1
#>    x3   -0.488 0.801      -0.0773 -0.6092 0.729     1
# \donttest{
dr_vimp(fit)  # the fit's own forest effect learner
#> --------------------------------------------------------------
#> Variable importance of moderators for the effect
#> --------------------------------------------------------------
#>   Learner: effect learner of the fit (roadrunner::frf); 8 effect-learner fits; MSE of the full model 6.8251; Var(phi) 6.3097
#>   One-sided tests, p adjusted by holm. Relative = estimate / Var(phi).
#>  term estimate    se estimate_rel       z     p p_adj
#>    x3   0.0975 0.933      0.01545  0.1045 0.458     1
#>    x2  -0.0485 0.947     -0.00769 -0.0513 0.520     1
#>    x1  -0.8471 0.909     -0.13425 -0.9318 0.824     1
# }
```
