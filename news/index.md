# Changelog

## UtopiaPlanitia (development version)

### `dr_learner()` after the fit: curves, projection tests, variable importance, omnibus test, diagnostics (0.6.0)

Five plain functions that take a
[`dr_learner()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner.md)
fit and nothing else (no new hard dependency, no tidy syntax, no
SuperLearner). Inference rests on the cross-fitted doubly robust scores
in `fit$scores`, never on second-stage predictions treated as data, and
the fit’s `weights` and `clusters` are honoured everywhere.

- **[`dr_curve()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_curve.md):
  moderator curves.** The average effect as a function of one moderator
  at a time, with pointwise standard errors and intervals. Discrete
  moderators (factor, character, logical, or at most 6 distinct numeric
  values; `discrete_max`) get one weighted mean per level. Continuous
  ones get a local quadratic smooth at a cross-validated bandwidth with
  bias-corrected (robust) intervals; a bandwidth floor keeps at least 4
  distinct values in every window, so moderators with few distinct
  values (where tidyhte’s kernel smooth failed) work. The intervals are
  pointwise; `band = TRUE` adds a sup-t simultaneous band. It skips,
  with a note, a moderator with fewer than `2 * min_n` usable rows.
- **[`dr_project()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_project.md):
  projection tests.** Regresses the scores on the moderators: one
  moderator at a time (a screen, Holm-adjusted by default), named
  moderators, or all jointly (`joint = TRUE`; robust F and Wald).
  Standard errors are HC3, or cluster-robust (CR1, `t(G - 1)` reference)
  when the fit has clusters. Terms that cannot be estimated (constant
  moderator, rank deficiency) are listed in `$skipped`, not silently
  dropped.
- **[`dr_vimp()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_vimp.md):
  variable importance.** How much each moderator (or group of
  moderators) improves the effect model, estimated by sample splitting
  with the fit’s own effect learner refitted on the scores, with
  standard errors and one-sided p-values (importance is not negative).
  It needs the stored learner specification and refuses a fit that has
  none (see below), unless you pass a `learner` function. Measured cost:
  on the roadrunner `meep()` path at n = 1000, p = 15, the default
  `folds = 4` makes 32 effect-learner calls and took about 38 seconds
  for `learners = "bart"` and for `c("frf", "bart")` (about 1.2 seconds
  a call), against about 5 seconds for the whole
  [`dr_learner()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner.md)
  fit, i.e. about 8 times the fit, about 2.5 minutes for four contrasts.
  The cost is linear in the number of moderators and in `folds`;
  `moderators`, `groups` and a cheap `learner` cut it proportionally. A
  direct `frf` call is about 0.014 seconds, so with the default forest
  the call is quick.
- **[`dr_omnibus()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_omnibus.md):
  is there heterogeneity at all?** One-sided tests (a calibration slope,
  and the RATE statistics AUTOC and QINI) that are valid by sample
  splitting. The default `method = "sequential"` refits the effect model
  on prefixes of the folds and tests each held-out fold in turn
  (combined across folds as in Wager, 2024). `method = "oof"` is the
  cheaper variant that uses the fit’s out-of-fold CATEs; its headline
  p-value is the conservative `2 * median` of the per-fold p-values. The
  pooled out-of-fold p-values are reported too but are flagged as not
  guaranteed valid. It refuses `method = "oof"` on a
  `second_stage = "none"` fit, and warns that the null is only
  second-order valid on a `"crossfit"` fit.
- **[`dr_diagnose()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_diagnose.md):
  diagnostics.** Out-of-fold error of each nuisance model on the arm it
  predicts, the propensity (or the note that it was known), overlap and
  effective sample size, the tails of the scores, the effect model
  against a constant, per-learner cross-validated risk and stack weights
  when several learners are used, and the failed fits.
- **Plots and printing.** All five have
  [`print()`](https://rdrr.io/r/base/print.html) methods;
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) methods for
  curves, importance and diagnostics return a ggplot object (ggplot2
  stays in `Suggests`, with the package’s existing look).

**Three new fields on the fit, additive.** `fit$spec` (the learner
specification, which
[`dr_vimp()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_vimp.md)
and the sequential
[`dr_omnibus()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_omnibus.md)
need to refit the effect learner), `fit$nuisance$learner_oof` and
`fit$nuisance$learner_cv` (per-learner out-of-fold predictions and
cross-validated risk, on the roadrunner `meep()` path; `NULL` on the
direct `frf` and mlr3 paths). Every existing field of every existing
[`dr_learner()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner.md)
result is unchanged: in the builder’s own check, 15 configurations
(default forest with known and estimated propensity, binary outcome,
`"bart"`, `c("frf", "bart")` with and without `ensemble = "average"`,
mlr3, weights, clusters, all three `second_stage` values, covariates
with missing values and a factor) compared field by field with
[`identical()`](https://rdrr.io/r/base/identical.html) against 0.5.0
gave identical results, apart from `timing` and `meta$package_version`.
Independent validation of this is recorded separately. Fits made by
0.5.0 have no `$spec`: curves, projections, diagnostics and
`dr_omnibus(method = "oof")` work on them, and
[`dr_vimp()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_vimp.md)
and the sequential omnibus stop with an instruction to refit (or pass
`learner`).

**Not included.** No `gates()` or `plot_gates()` (the owner’s separate
branch has those), and no hooks into
[`omni_hetero()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/omni_hetero.md).

**Limits.**

- The builder checked the estimators against hand calculations and
  against
  [`grf::rank_average_treatment_effect.fit`](https://rdrr.io/pkg/grf/man/rank_average_treatment_effect.fit.html)
  (AUTOC and QINI agree to 6e-17), and the omnibus standard error
  against a simulation of random rankings (0.0227 vs 0.0220).
- **Measured size, coverage and power.** An independent Monte Carlo
  study on *simulated* data (n in the hundreds; 6 standard-normal
  moderators, a randomised treatment with known propensity 0.5, one
  forest learner, no heterogeneity in the null design, and an effect
  that grows with one moderator in the planted design) found the
  following. The numbers are rejection rates at the 5% level unless
  stated, from 300 to 1000 replicates (Monte Carlo error roughly 1 to 2
  percentage points), and describe those designs only.
  - Sequential omnibus test
    ([`dr_omnibus()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_omnibus.md),
    n = 600): rejects 4.3% under no heterogeneity and 100% on a planted
    effect.
  - [`dr_project()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_project.md):
    single-moderator projections reject 4.0 to 6.0%; the Holm
    family-wise rate over six moderators is 4.25%; the joint tests
    reject 6.75 to 7.5%.
  - [`dr_curve()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_curve.md):
    pointwise 95% intervals cover 92.3 to 94.7% for a smooth continuous
    curve and 95.0 to 96.0% for factor levels; the uniform band covered
    90% (100 replicates).
  - [`dr_vimp()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_vimp.md)
    (n = 600, four folds, planted moderator among six): under the null
    the test rejects 4.3 to 6.1%, and the reported standard errors are
    within 5% of the empirical spread of the estimates. Power for a real
    planted moderator is only about 39% (relative importance about
    0.16), because the two error estimates come from different halves of
    the data.
  - `dr_omnibus(method = "oof")`: the headline p-value rejects about
    0.3% (very conservative; power 98 to 100% on the planted effect).
    The pooled p is **not** size-controlled: about 8 to 10% at the 5%
    level in the same study.
- **Not covered by these checks.** No simulation of the continuous curve
  with weights or clusters (verified by construction and by hand
  calculation only). That
  [`dr_learner()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner.md)
  results are unchanged from 0.5.0 was checked independently on the
  direct-learner configurations; for the mlr3 and stacked-learner paths
  it rests on the builder’s own check. Analytic RATE standard errors
  were 16 to 18% above grf’s bootstrap in one comparison (conservative).
- Pooled out-of-fold omnibus p-values are not guaranteed valid (above).
- A stack’s weights are fitted on all rows’ outcomes, so the main-stage
  scores carry the small second-order leak already described for stacks;
  the tests inherit it. The nested second stage is leak-free.
- Curve intervals are pointwise unless `band = TRUE`. The normalised
  importance standard error treats `Var(phi)` as fixed (the test is on
  the unnormalised quantity).
- The number of learner fits per
  [`dr_vimp()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_vimp.md)
  call on the `meep()` path was derived from the design and the timings,
  not counted directly.
- The cross-validated bandwidth reached its upper candidate (half the
  range) for smooth or flat simulated curves; that is the
  cross-validation optimum there, not an error.
- The builder ran the `dr_` tests (1270 passed, none failed, 5 skipped
  that were already skipped) and never the package’s full suite.

**Roadrunner text, current as of roadrunner 0.0.0.9093 (note of
2026-12-20).** From roadrunner 0.0.0.9091, `bart` inside `meep()` takes
missing values natively, so under `na.action = "impute"` it is no longer
median-imputed (median or mode imputation now happens only if requested
or in the two documented fallback cases), and `c("frf", "bart")` no
longer errors under `"native"`. Learners by name need 0.0.0.9089 or
later. From 0.0.0.9093 TabPFN’s GPU memory is released after each fit.
[`dr_learner()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner.md)
reads the capability table at run time, so no code changed. The 0.5.0
entries below, which say bart is median-imputed, are as of roadrunner
0.0.0.9089.

### `dr_learner()`: bart, boosted trees, TabPFN and stacks by name

- **One-word learners.** On a roadrunner whose `meep()` exports
  `meep_learners()` (version 0.0.0.9089 or later, on the main branch of
  CetiAlphaFive/roadrunner; install it with
  `remotes::install_github("CetiAlphaFive/roadrunner")`; it was
  developed as pull request
  [\#3](https://github.com/CetiAlphaFive/UtopiaPlanitia/issues/3) and
  first tested as a build labelled 0.0.0.9086 (the build that became
  roadrunner 0.0.0.9089)), `learners = "bart"`, `"boosted_trees"`,
  `"tabpfn"`, `"frf"` or a stack such as `c("frf", "bart")` work on the
  default engine. A bare character vector is used for both stages;
  `list(nuisance = , effect = )` still chooses them separately. Valid
  names and capabilities (target families, weights, missing values and
  factors, seed, thread invariance) are read from
  [`roadrunner::meep_learners()`](https://cetialphafive.github.io/roadrunner/reference/meep_learners.html),
  not from a list in this package.

- **What `meep()` is asked to do.** One call per stage fits only the
  nuisances needed (the two arm models, plus the propensity only when
  `e` is estimated), with `tune = "none"` and `calibrate = "none"`, on
  this function’s folds, with the seed and threads forwarded; the effect
  model is one call with an eager final fit. Per-learner arguments go in
  `engine.args$bart`, `$boosted_trees`, `$enet`, `$tabpfn`, `$frf` (and
  `$<name>_effect`). The lone `"frf"` (and the default) keeps its direct
  fold loop, with identical results.

- **Missing values and factors** follow the installed roadrunner’s
  `meep_learners()` table, not a list in this package. The rule is
  strict: with `na.action = "native"` (the default) and missing values
  in the covariates, a set containing any learner that cannot take them
  is an error before fitting; it names the learners actually concerned
  and lists the native ones the table reports. Choose
  `na.action = "impute"` to opt in: those learners then impute
  (median/mode) inside each fit, the native ones use the values as they
  are, and one message says which is which. If every learner is native,
  `"impute"` has no effect and a warning names them. With roadrunner
  0.0.0.9089 (as of 0.0.0.9089; bart is native from 0.0.0.9091, see the
  0.6.0 note above) the native learners are `frf`, `boosted_trees` and
  `tabpfn`; so `bart` is median-imputed under `"impute"`, and a set
  mixing it with native learners, such as `c("frf", "bart")`, is an
  error under `"native"`. A later roadrunner whose bart takes missing
  values natively is picked up with no change in UtopiaPlanitia. This
  was verified against a local, unpublished roadrunner build: `"bart"`
  and `c("frf", "bart")` ran on data with missing values, with finite
  nuisances and no fold failures. No released roadrunner does this
  today.

- **Missing-value messages fixed.** The warnings and errors about
  missing values now name the learners actually concerned (they used to
  be written from fixed assumptions), and the error lists the native
  learners the table reports.

- **Weights.** `bart` takes weights for a continuous target only, so
  `bart` with `weights` and an estimated propensity, or with a binary
  outcome, is an error before fitting. `tabpfn` and `plda` take no
  weights.

- **TabPFN** is optional (the `tabpfn` package is only suggested). It
  needs a working Python environment, is slow on a CPU, takes no weights
  and is limited to 5000 training rows per fit on a CPU. These limits
  are checked with clear errors before anything is fitted, and a message
  gives the number of fits. Nothing is installed or downloaded by this
  package or by its checks.

- **Old roadrunner.** With the released roadrunner 0.0.0.9085 everything
  that worked before is unchanged (the forest by direct loop, the six
  built-in names, the mlr3 engine); asking for `"bart"`,
  `"boosted_trees"`, `"enet"`, `"tabpfn"` (or any other name, or `"frf"`
  mixed with other names) stops with a message saying which roadrunner
  is needed. The upgraded `meep()` is detected by feature, not by
  version.

- **Behaviour change.** With `weights` and an estimated propensity, the
  propensity model is now weighted on the forest path and the mlr3
  engine too (it already was on the meep path); the mlr3 propensity
  learner must therefore support weights in that case. Results of
  weighted calls with an estimated propensity on those two paths change;
  all other results are unchanged. In the tester’s comparison with the
  previous version, the estimated propensities moved by 0.24 (forest
  path) and 0.08 (mlr3 path) while the outcome models were identical. In
  the 17 other comparison cells (default forest, the six built-in names,
  the mlr3 engine, weights with a known propensity, clusters, missing
  values) the differences were exactly 0, on both roadrunner builds,
  with the math library in its reproducible mode (`MKL_CBWR=COMPATIBLE`,
  `MKL_NUM_THREADS=1`, `OMP_NUM_THREADS=1`). Without that mode, the mlr3
  linear-model cells differ by about 1e-15 from run to run, even on one
  build.

- **Also.** The roadrunner engine stops early when `|seed| > 2^31 - 1`.
  `meta$meep_api` records `"nuisances"`, `"legacy"` or `NA`;
  `$nuisance$ensemble_weights` holds the stack weights of the meep path
  (else `NULL`).

- **Stacks are not strictly out-of-fold.** A single learner, or several
  learners with `engine.args = list(meep = list(ensemble = "average"))`,
  give exactly out-of-fold predictions (changing the outcomes of a fold
  left that fold’s predictions unchanged, difference 0; measured for
  `frf`, `bart`, `boosted_trees` and an average of two). A stack (the
  default for several learners) fits its non-negative weights on all
  rows’ outcomes, and in a check on simulated data a fold’s stacked
  predictions moved by 0.14 to 1.3 when that fold’s outcomes were
  changed. Its size in general is not bounded. The average effect and
  the scores always come from the main first stage, so with a stack they
  carry this too. When strict cross-fitting matters, use a single
  learner or `ensemble = "average"`. For the effect model,
  `second_stage = "nested"` repeats the first stage on the training
  folds only, and this is measured leak-free with a stack: with
  `c("frf", "bart")`, perturbing the outcomes of fold 1 changed the
  fold-1 effect estimates by exactly 0 (other folds moved). The
  reviewer’s single-row check of stage 1 (n = 400, `c("frf", "bart")`, 5
  folds): adding 10 to one outcome moved that row’s own stacked
  prediction by 0.26; with `ensemble = "average"` the change was exactly
  0.

- **Failed learner fits are all reported.** Every failed learner fit now
  gets one row in `$nuisance$fold_failures` (columns `nuisance`, `fold`,
  `learner`, `reason`) and the warning gives the true count. A second
  warning appears when a learner failed on every fold of a nuisance and
  so contributes nothing to a stack. If the only learner fails, the call
  stops with roadrunner’s message. This also corrects an under-report
  present since the first version of
  [`dr_learner()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner.md):
  only the first failure was recorded. The default path
  (`learners = NULL`) no longer reads roadrunner’s capability table;
  only calls with learner names do.

- **Evidence.** Simulation (one data set per cell, n = 500, true average
  effect 1, 5 folds, `second_stage = "crossfit"`; the z-score is
  (estimate - truth) / standard error, r is the correlation of the
  estimated and true CATE):

  | learner       | propensity        |           z |           r |
  |:--------------|:------------------|------------:|------------:|
  | frf           | known / estimated | 1.01 / 0.84 | 0.78 / 0.76 |
  | bart          | known / estimated | 1.29 / 1.33 | 0.89 / 0.91 |
  | boosted_trees | known / estimated | 1.31 / 1.14 | 0.71 / 0.69 |
  | frf + bart    | known / estimated | 1.28 / 1.32 | 0.89 / 0.91 |

  A binary outcome (n = 600, estimated propensity): z = 1.79 (frf), 2.20
  (bart), 1.72 (boosted_trees). Data with missing values and a factor (n
  = 600): z = 0.24 (frf), 0.55 (boosted_trees). One replicate per cell,
  so these show the pipeline recovers the truth, not how accurate it is.
  A live TabPFN run (n = 150, 3 folds, CPU) took 23 s and passed (z =
  0.40). The full `dr_learner` test files: in the last re-validation the
  new learners file had 111 / 390 / 385 expectations on roadrunner
  0.0.0.9085 / 0.0.0.9086 (the build that became roadrunner 0.0.0.9089)
  / the local unpublished build, 0 failed on all three (the other `dr_`
  files, 892 expectations, 0 failed on each build). The learners file
  alone takes about 5 s on 0.0.0.9085 and about 100 s on the other two;
  47 tests are skipped on 0.0.0.9085 because they need the new `meep()`.

- **R CMD check** of record (`--as-cran`, roadrunner 0.0.0.9085, 217 s)
  was run on commit 5867d40 with the test files of that time: 1 ERROR, 1
  WARNING, 1 NOTE. It predates the missing-value message fix and the
  rewritten missing-value tests, and the later documentation commits;
  none is covered by it. The ERROR is in the tests and consists only of
  the 8 failures of `test-tabcf.R` that already existed (they need the
  TabPFN Python package). The WARNING is the CRAN-incoming check
  (roadrunner is not on CRAN and comes through `Remotes`; moved URLs).
  The NOTE is the compiler flags of this machine.

- **TabPFN advisory no longer claims CPU.** The message printed before a
  `dr_learner(learners = "tabpfn")` call said “(CPU, slow)” even when
  TabPFN ran on a GPU. It now reads “(slow without a GPU)”; the fit
  count and the conditions under which it is shown are unchanged.

### New: `dr_learner()`, a Kennedy DR-learner with a compiled core

- **What it is.**
  [`dr_learner()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner.md)
  estimates the average treatment effect and the conditional average
  treatment effect (CATE) with the cross-fitted doubly robust learner of
  Kennedy (2023). It does not use tidyhte or SuperLearner, and it has no
  tidy syntax: vectors and data frames in, an S3 object
  ([`print()`](https://rdrr.io/r/base/print.html),
  [`summary()`](https://rdrr.io/r/base/summary.html),
  [`predict()`](https://rdrr.io/r/stats/predict.html),
  [`fitted()`](https://rdrr.io/r/stats/fitted.values.html)) out.

  ``` r

  fit <- dr_learner(Y, W, X, V = NULL, e = NULL, weights = NULL,
                    clusters = NULL, folds = 5L, second_stage = "nested",
                    engine = "roadrunner", learners = NULL)
  ```

- **Engines and learners.** `engine = "roadrunner"` (the default) uses
  the roadrunner forest `frf()` for the outcome, propensity and effect
  models, through a direct fold loop. Other `learners` values go through
  [`roadrunner::meep()`](https://cetialphafive.github.io/roadrunner/reference/meep.html):
  built-in names (`"ares"`, `"krls"`, `"ols"`, `"logreg"`, `"plda"`,
  `"bgam"`) or a list of meep adapters. On roadrunner 0.0.0.9085 (and
  for adapter lists) the meep path also fits a pooled outcome model and
  a treatment model, so it is slower than the direct path and is not
  claimed to be fast. `engine = "mlr3"` takes any mlr3 regression or
  classification `Learner`, including a `GraphLearner`, for the outcome,
  propensity and effect models (default: 500-tree ranger forests; needs
  ranger and mlr3learners). Folds are honoured, and every fit uses a
  fresh clone of the learner.

- **Three second stages.** `second_stage = "nested"` (the default)
  repeats the whole first stage inside every outer fold, so no fold’s
  own data reach its CATE; it needs `K >= 3` and costs about `K` times
  the first stage. `"crossfit"` is tidyhte’s scheme: the effect model is
  fit on the other folds’ scores. It is cheaper, but those scores used
  nuisance models that saw the held-out fold. `"none"` skips the effect
  model; then `tau` and
  [`predict()`](https://rdrr.io/r/stats/predict.html) are unavailable.
  The average effect and its standard error are the same under all
  three. At n = 2000, p = 10, 100 trees, one thread the run time was
  0.27 s (`"none"`), 0.46 s (`"crossfit"`) and 1.26 s (`"nested"`).

- **Missing values and factors.** Missing values in `X` are passed to
  the learner untouched and are never dropped or imputed by
  [`dr_learner()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner.md).
  Factors stay factors, and character columns become factors. A learner
  that cannot take missing values or factors stops with an error that
  names the learner; roadrunner built-in learners can instead be
  median/mode imputed inside each fit with `na.action = "impute"`. `Y`
  and `W` may not be missing.

- **Known propensity, weights, clusters.** `e` may be a scalar or a
  vector (known, never clipped) or `NULL` (estimated, clipped to
  `pscore.bounds = c(0.01, 0.99)`). `weights` are sample weights. With
  `clusters`, whole clusters share a fold and enter the standard error
  as one unit. `V` selects a subset of `X` (by name or position) or a
  separate table as the effect covariates. A binary `Y` gives an effect
  on the risk-difference scale. Weights are used by the outcome models,
  the propensity model (when it is estimated), the effect models and the
  average effect, on every path (see “Behaviour change” below);
  agreement with tidyhte under weights is checked only for a known
  propensity.

- **Compiled helpers.** Fold assignment (seeded, cluster-aware),
  propensity clipping, the doubly robust pseudo-outcome and the mean
  with plain, weighted or clustered standard error are in C++ and
  exported as
  [`dr_folds()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_folds.md),
  [`dr_pseudo()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_pseudo.md)
  and
  [`dr_ate()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_ate.md);
  [`dr_scores()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_scores.md)
  extracts a fit’s scores. They do not read or change R’s random number
  state. At 1e6 rows (one run, shared machine):
  [`dr_folds()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_folds.md)
  0.007 s vs 0.082 s for
  [`sample()`](https://rdrr.io/r/base/sample.html);
  [`dr_pseudo()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_pseudo.md)
  0.010 s vs 0.016 s for the one-line R formula;
  [`dr_ate()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_ate.md)
  with 1e5 clusters 0.017 s vs 0.360 s for a
  [`tapply()`](https://rdrr.io/r/base/tapply.html) version. Learner
  fitting dominates the run time of
  [`dr_learner()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner.md);
  the compiled part is not the bottleneck.

- **First compiled code in this package.** The package now has a `src/`
  directory (Rcpp only, no Makevars), so installing from source needs a
  C++ compiler. It also has a new required dependency:
  `roadrunner (>= 0.0.0.9085)`, which is on GitHub, not CRAN
  (`Remotes: CetiAlphaFive/roadrunner`). Because of that,
  `R CMD check --as-cran` gives a WARNING in the “CRAN incoming
  feasibility” check (unknown field `Remotes`; strong dependency not on
  CRAN). The package is not CRAN-submittable while roadrunner is not on
  CRAN. Test-only additions to Suggests: callr, R6, lgr, dplyr,
  SuperLearner, pkgload, vimp (needed by tidyhte for the agreement
  tests; `R CMD check` hides packages that are not declared, so five
  tidyhte tests failed there until `vimp` was listed).

- **Agreement with tidyhte 1.0.4.** With the same folds, a known
  propensity and the same deterministic learner, the scores agree with
  tidyhte to 2.7e-15 (largest absolute difference), and the average
  effect and standard error agree (0.996884 and 0.124416 in the test).
  Run time with the same nuisance learner family, n = 2000, p = 10, one
  thread, no second stage (one run, shared machine): `"ols"` against
  tidyhte with `SL.lm`, 0.049 s vs 0.453 s (9.2x); a 100-tree forest
  against tidyhte with `SL.ranger` (100 trees), 0.25 s vs 4.22 s
  (16.9x). These are single timings, not a benchmark.

- **Not included yet.** Moderator curves, variable importance,
  diagnostics and plots for `dr_learner` fits are planned next. A
  planned follow-up will route the default roadrunner path through an
  upgraded
  [`roadrunner::meep()`](https://cetialphafive.github.io/roadrunner/reference/meep.html)
  once that change is merged in roadrunner.

### `tabcf()` and `autocf()` release GPU memory after every TabPFN fit

- **Bug fix, no change to results or API.** Each fitted TabPFN model
  keeps its own copy of the weights on the GPU (~0.8 GiB for
  TabPFN-3.5), but R only holds a small external pointer to it, so R’s
  garbage collector had no reason to run and the fitted models were not
  freed when they went out of scope. One
  [`tabcf()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/tabcf.md)
  call makes `2 * K * R` fits back to back, so these piled up and could
  exhaust GPU memory (CUDA out of memory) even on small problems, within
  a single call or over repeated calls in a simulation loop.
  `.tabcf_fit_predict()` and
  [`autocf()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/autocf.md)’s
  TabPFN candidate now drop the fitted model as soon as its predictions
  are extracted, run [`gc()`](https://rdrr.io/r/base/gc.html), and (when
  CUDA is in use) call `torch.cuda.empty_cache()` through `reticulate`,
  so later fits of a different size are not refused for allocator
  fragmentation. Calling [`gc()`](https://rdrr.io/r/base/gc.html)
  between
  [`tabcf()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/tabcf.md)
  calls was not enough, because the fits pile up inside a single call.
  `reticulate` (already required by `tabpfn`) is added to Suggests.

### `loco()` gains opt-in K-fold cross-fit split-sample inference

- **[`loco()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/loco.md)
  has never been released, so this is an additive refinement, not a
  breaking change.** Two new trailing arguments, `cross.fit = FALSE` and
  `num.folds = 5L`, are appended after `verbose` — every existing formal
  keeps its name, position, and default. `cross.fit = FALSE` (the
  default) reproduces today’s single 50/50-split `loco_custom_split()`
  output bit-for-bit; nothing about the default code path changed.
- **What cross-fitting does.** A single split only ever evaluates
  loss-residual differences on the held-out ~n/2 of the data. With
  `cross.fit = TRUE`,
  [`loco()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/loco.md)
  instead partitions the data into `num.folds` folds and, for each fold,
  fits the full model and every reduced model on the other
  `num.folds - 1` folds and evaluates on the held-out fold — so every
  observation contributes to the importance estimate exactly once
  (across all folds combined), at the cost of `num.folds * (p + 1)`
  model refits instead of `p + 1`. Supported for per-variable and group
  LOCO, for regression, probability, and classification forests (folds
  are stratified by class in probability/classification mode), on both
  the `ranger` and `grf` backends.
- **Restrictions (both raise a clear, actionable error):**
  `cross.fit = TRUE` requires `method = "z"` — `method = "wilcox"`
  errors, because Wilcoxon’s signed-rank validity assumes independent
  differences, which cross-fitted folds violate by construction (fold
  statistics share overlapping training data). `cross.fit = TRUE` also
  requires `split = TRUE` — OOB mode (`split = FALSE`) errors, since
  cross-fitting is a refinement of split-sample inference, not of OOB
  scoring. `num.folds` must satisfy `2 <= num.folds < n`, and in
  probability/classification mode must not exceed the smallest class
  count (folds are stratified by class); violations error before any
  model is fit.
- **Inference: Nadeau-Bengio corrected standard error, referenced
  against the standard normal (z), not Student-t at `num.folds - 1`
  degrees of freedom.** Because the `num.folds` per-fold statistics are
  not independent (each pair of folds shares overlapping training data),
  a naive Z-test on the pooled per-observation differences would be
  anti-conservative, so cross-fit LOCO reuses the same Nadeau-Bengio
  (NB) variance-inflation formula
  [`cf_perm()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/cf_perm.md)’s
  own `cross.fit = TRUE` path already implements (shared via a new
  internal `.nb_ttest()` helper called by both functions). **This is
  where
  [`loco()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/loco.md)
  and
  [`cf_perm()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/cf_perm.md)
  deliberately diverge:**
  [`cf_perm()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/cf_perm.md)
  keeps the `t_{K-1}` reference for its p-value and CI, but
  [`loco()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/loco.md)’s
  cross-fit path references the *same* NB-corrected standard error
  against a standard normal instead. A dedicated Monte Carlo simulation
  study found that stacking the heavy-tailed `t_{K-1}` critical value on
  top of the NB correction’s own (K-invariant, by-design) variance
  inflation pushed cross-fit LOCO’s Type-I error far under its nominal
  level (0.2%-1.0% observed one-sided rejection rate at a 10% nominal
  target, across `num.folds` in `{5, 10, 20}` and `n` in `{200, 500}`)
  and, in the process, suppressed the very power/efficiency gain
  cross-fitting is meant to deliver. Dropping only the reference
  distribution to z — holding the NB standard-error formula completely
  unchanged — remains comfortably Type-I valid everywhere re-tested
  (highest observed rate 1.0% vs. the 10% nominal level) while
  recovering a clear power advantage over the single split (see below).
  [`cf_perm()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/cf_perm.md)’s
  own `cross.fit = TRUE` path is untouched by this change and keeps its
  `t_{K-1}` reference.
- **Data efficiency: demonstrated by simulation, real but modest at
  typical `n`, and specifically a power/inference-calibration gain
  rather than a uniformly quieter point estimate.** Across a 7-cell,
  ~2,700-call Monte Carlo study (`p = 4` covariates,
  [`grf::regression_forest`](https://rdrr.io/pkg/grf/man/regression_forest.html),
  `num.trees = 200`) plus a 10-cell follow-up investigation (`num.folds`
  in `{5, 10, 20}`, `n` in `{200, 500}`), z-referenced cross-fit LOCO’s
  empirical power exceeded single-split LOCO’s in every cell tested — by
  5.3 to 15.7 percentage points — with the paired-sign-test advantage
  reaching statistical significance in every cell (p-values
  0.000003-0.025). Type-I error stayed comfortably controlled throughout
  (at or below 1.0% against the 10% nominal level in every cell). The
  raw point-estimate variance (`sd` of `Importance` across replicates)
  does *not* show a uniformly favorable reduction relative to
  single-split at `num.folds = 5` / `n <= 500` — the validated
  efficiency gain is in calibrated inferential power, not necessarily a
  dramatically quieter point estimate; documentation and examples
  describe the gain in those terms rather than as an unqualified
  variance reduction.
- **Return object and metadata unchanged in shape.** `cross.fit = TRUE`
  returns the same `loco_vimp` class and the same `$vimp` column set
  (`Variable`, `Importance`, `CI.lower`, `CI.upper`, `p.value`, plus
  `Members` in group mode) as ordinary split mode, with
  `Importance == (CI.lower + CI.upper) / 2` holding exactly as before.
  The object gains two new metadata fields, `$cross.fit` (logical) and
  `$num.folds` (integer, `NA` unless `cross.fit = TRUE`);
  [`print()`](https://rdrr.io/r/base/print.html) and
  [`summary()`](https://rdrr.io/r/base/summary.html) note cross-fitting
  and the fold count in the header only when `cross.fit = TRUE`, and are
  silent (identical to before) otherwise.
- **No new dependency.** Cross-fit inference uses only
  [`stats::pnorm`](https://rdrr.io/r/stats/Normal.html)/
  [`stats::qnorm`](https://rdrr.io/r/stats/Normal.html) (already used
  elsewhere in the package); `DESCRIPTION`’s `Imports:` is unchanged.

### `loco()` gains `print`/`summary`/`plot` S3 methods

- **[`loco()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/loco.md)
  has never been released, so this is a refinement of an in-development
  feature, not a breaking change.**
  [`loco()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/loco.md)
  now returns a classed object (an R list with a class attribute, not a
  bare `data.frame`) carrying a `$vimp` data frame (`Variable`,
  `Importance`, `CI.lower`, `CI.upper`, `p.value`, and — group mode only
  — `Members`) plus scalar metadata (`n`, `p`, `method`, `loss`,
  `split`, `alpha`, `bonf.correct`, `backend`, `group`). New
  [`print()`](https://rdrr.io/r/base/print.html),
  [`summary()`](https://rdrr.io/r/base/summary.html), and
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) methods (in
  the new `R/loco_methods.R`) give
  [`loco()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/loco.md)
  the same S3 experience
  [`cf_loco()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/cf_loco.md)
  and
  [`cf_perm()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/cf_perm.md)
  already have: `loco(mod) |> plot()` returns a `ggplot`
  variable-importance bar chart in the house style, and `|> summary()`
  prints a formatted table with significance stars.
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) draws a
  two-sided confidence-interval whisker in split-sample mode
  ([`loco()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/loco.md)’s
  CIs have finite bounds on both sides, unlike
  [`cf_perm()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/cf_perm.md)’s
  one-sided permutation CI) and degrades gracefully in OOB mode (bars +
  tip points only, no whisker, title gains “(OOB)”), since OOB mode
  performs no inference.
- **The S3 class is `loco_vimp`, not `loco`.** The obvious class name
  `"loco"` was tried first but collides with the non-CRAN
  `conformalInference` package’s own
  [`loco()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/loco.md)
  return class and its `print.loco()` S3 method (`conformalInference` is
  used only as a test-only correctness oracle in this package’s test
  suite, never a runtime dependency); loading both packages’ namespaces
  in one R session registered a conflicting `print.loco` method
  (`Registered S3 method overwritten by 'conformalInference': print.loco`),
  a real risk under this package’s `error_on = "warning"` CI
  configuration. The class (and all three method names —
  `print.loco_vimp`, `summary.loco_vimp`, `plot.loco_vimp`) was renamed
  to `loco_vimp` to avoid the clash;
  [`loco()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/loco.md)’s
  exported function name, formals, defaults, and argument order are
  completely unaffected.
- Every existing
  [`loco()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/loco.md)
  test that read the old bare-data.frame shape (`out$variable`,
  `out$importance`, etc.) was rewritten to read the new `$vimp`-based
  shape; no numeric tolerance, seed, or DGP changed — the underlying
  computation is bit-identical to before this refinement.

### `loco()`’s split-mode inference is fully in-package (no `conformalInference` dependency)

- **[`loco()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/loco.md)
  has never been released, and its split-mode inference has no
  dependency on `conformalInference`.** Earlier development snapshots of
  this still-unreleased function routed the per-variable / ranger /
  regression / `loss = "abs"` case through the non-CRAN, GitHub-only
  [`conformalInference::loco()`](https://rdrr.io/pkg/conformalInference/man/loco.html);
  that path was removed during development, and every split-mode
  configuration — including this one — now routes through the package’s
  own `loco_custom_split()` sample-splitting + Z/Wilcoxon inference
  machinery. `conformalInference` is not referenced anywhere in `R/`,
  `DESCRIPTION`, or generated docs. Because
  [`loco()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/loco.md)
  ships for the first time in this release (0.4.0), this is not a change
  to any released behavior — it is simply how the function ships.
- **`method = "z"` is bit-for-bit reproducible** against a
  `conformalInference`-based computation used during development as a
  correctness oracle (verified to floating-point machine epsilon across
  8 dataset/seed/parameter scenarios): both computations perform the
  identical `set.seed(seed); sample(seq_len(n), floor(n/2))` split and,
  because
  [`ranger::ranger()`](http://imbs-hl.github.io/ranger/reference/ranger.md)
  draws exactly one RNG value per call when not given an explicit
  `seed=`, produce bit-identical model refits and an algebraically
  identical Z-test formula.
- **`method = "wilcox"` uses `stats::wilcox.test(..., exact = FALSE)`**,
  the same approximation used by every other split-mode Wilcoxon case in
  the package. Compared against an `exact = TRUE` reference computation,
  the gap is small (observed max absolute difference on point
  estimates/CI bounds: ~0.003-0.005 at n = 150, ~0.03-0.04 at n = 32)
  and never changes a significance decision or the ranking of
  clearly-separated signal variables.
- **`verbose` is present in the formals but is an inert no-op.** It
  ships at the same position with the same default (`FALSE`) used by
  earlier development snapshots, but does not affect computation or
  output on any path.
- No other
  [`loco()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/loco.md)
  behavior is affected: formals (names, order, defaults), return-frame
  shape, and every configuration other than the one described above (any
  `groups`, any non-regression treetype, `loss = "mse"`, all `grf`
  models) are unchanged from the other development-cycle entries for
  this function described elsewhere in this section.

### `plot.cf_loco()` and `plot.cf_perm()` restyled to the house VI look

- **Visual change only — not an API change.** Both
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) methods now
  render in the same house style as
  [`plot_pdp()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/plot_pdp.md)
  (shared `.utopia_pdp_theme()`: serif type, gray panel, centered
  title), with a colored horizontal bar (`alpha = 0.75`) ending in a
  black tip point, a gray zero reference line, and the x-axis hugged to
  the data, instead of the old lollipop. Variables are sorted descending
  with the most important at the top.
- **`cf_perm` keeps its inference**, restyled into the new theme: bars
  are filled by significance (significant covariates in `darkorange`,
  others gray), the one-sided lower confidence bound is drawn as a
  horizontal whisker, and normalized objects (no confidence bounds) drop
  the whisker and take the non-significant fill.
- **New appended arguments** `plot.cf_loco(x, fill = "#1f78b4", ...)`
  and `plot.cf_perm(x, fill.sig = "#1f78b4", ...)` let callers recolor;
  defaults reproduce the new house look. Both methods still return a
  `ggplot` object, so signatures and return types remain backwards
  compatible. [`summary()`](https://rdrr.io/r/base/summary.html) /
  [`print()`](https://rdrr.io/r/base/print.html) output for both classes
  is unchanged.

### `cf_perm()` gains opt-in missing-covariate handling

- **New `allow.missing` argument (default `FALSE`, appended last).**
  With complete data it is inert and results are byte-for-byte
  unchanged. When `X` contains `NA`, `allow.missing = FALSE` now errors
  with a user-confronting message that names the two scopes and explains
  the estimand choice (previously a terse “does not support missing
  values”). Setting `allow.missing = "observed"` or `"marginal"` opts
  into **observed-support conditional permutation**: the
  conditional-permutation nuisance is fit on observed-label rows only
  (`X_{-j}` missingness is still routed via grf’s MIA, never imputed),
  perturbed values are spliced back into observed rows, and rows with
  `NA` in `X_j` are left unchanged so their per-row loss delta is
  exactly zero. `"observed"` averages over observed rows (importance
  conditional on `X_j` observed); `"marginal"` averages over all rows
  (auto-discounted by the missingness rate).
- **The discrete conditional model switches `probability_forest` -\>
  `regression_forest` only on the opt-in missingness branch** (binary
  covariates draw `Bernoulli(p_hat)` on their two observed levels; other
  supports residual-shuffle). This switch is scoped entirely to the
  missingness branch, so **complete-data results are unchanged**.
  Covariates with too few observed values degrade to importance 0 /
  p-value 1 with a warning.
- **New `miss.rate` element on the returned object** (named numeric,
  length `p`) and a per-covariate **missingness table** in
  `print`/`summary`, shown only when some covariate has missing values
  (the header names the active scope). The `vimp` data frame structure
  is unchanged.

### New function `cf_perm()` — PermuCATE variable importance

- **[`cf_perm()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/cf_perm.md)
  implements PermuCATE** (Paillard et al., 2025):
  conditional-permutation variable importance for a fitted `grf` causal
  forest, returning importance scores with one-sided p-values and
  confidence bounds. It complements
  [`cf_loco()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/cf_loco.md)
  — it permutes rather than refits, has lower variance, and reports
  inference. `loss = "R"` (default, Robinson residual) uses the forest’s
  `Y.hat`/`W.hat`; `loss = "AIPW"` uses
  [`grf::get_scores()`](https://rdrr.io/pkg/grf/man/get_scores.html).
  The default light path scores the supplied forest in place
  (approximate, conservative SEs); `cross.fit = TRUE` opts into K-fold
  refitting with Nadeau-Bengio inference (R-loss only). Ships with
  `print`/`summary`/`plot` methods.

### `plot_pdp()` gains a discrete subgroup ATE mode

- **New `subgroup` argument (default `FALSE`).** For a binary or
  low-cardinality integer covariate, `subgroup = TRUE` plots the
  doubly-robust (AIPW) subgroup average treatment effect at each
  observed value of `x_var` — points with 95% CIs (1-way), or a heatmap
  of subgroup ATEs with significance asterisks over the `x_var` x
  `y_var` cross (2-way) — instead of a smooth partial-dependence curve.
  Subgroup ATEs come from
  `grf::average_treatment_effect(cf, subset = ...)`. `subgroup = FALSE`
  is the default and reproduces existing behavior exactly.

### `cf_loco()` screening + correlation diagnostic

- **`screen = TRUE` now drops only zero-importance covariates.**
  Auto-screening keeps every variable with non-zero split-frequency
  importance (previously: above the mean, which over-selected). The
  interactive runtime prompt was removed.
- **New `verbose` argument (default `TRUE`)** prints the
  conditioning-variable correlation matrix after the refits and warns
  when any covariate pair is correlated above `|r| = 0.5`. Set
  `verbose = FALSE` to silence. The warning is suppressed when variables
  are grouped via `group.by.corr` or `variable.groups`. Note: with the
  default `verbose = TRUE`, existing calls now emit this matrix and
  (when applicable) the new warning.

### `omni_hetero()` exposes the Sequential RATE fold count

- **New `num.folds` argument** (default `5`) controls the number of
  folds K in the Sequential RATE test (Wager, 2024). Must be an integer
  `>= 3` and no greater than the sample size; `5` or more is
  recommended. The upfront sample-size warning now scales with the
  chosen fold count.
- **[`summary.causal_forest()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/summary.causal_forest.md)
  forwards `...`** to
  [`omni_hetero()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/omni_hetero.md),
  so `summary(cf, num.folds = 10)` works.

### `tabcf()` gains repeated cross-fitting and clip control

- **New `R` argument for repeated K-fold cross-fitting.** Nuisance
  predictions are averaged over `R` independent fold partitions to cut
  Monte-Carlo variance. `R = 1` (default) is identical to previous
  behavior.
- **New `clip` argument** controls binary-propensity clipping: `FALSE`
  (default; no clipping, with an overlap warning), `TRUE` (clip to
  `[1e-3, 1 - 1e-3]`), or `c(lo, hi)` for custom bounds.
- **Behavior change:** binary propensities are **no longer clipped by
  default**. Previous versions always clipped at `1e-3`; the default is
  now warn-only. Pass `clip = TRUE` to restore the old clipping.
- **`eps` is deprecated** in favor of `clip`. It maps to
  `clip = c(eps, 1 - eps)` with a deprecation warning.

### `loco()` gains grf backend support

- **[`loco()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/loco.md)
  now accepts `grf` outcome forests** in addition to `ranger`. Supported
  classes:
  [`grf::regression_forest()`](https://rdrr.io/pkg/grf/man/regression_forest.html),
  [`grf::boosted_regression_forest()`](https://rdrr.io/pkg/grf/man/boosted_regression_forest.html),
  and
  [`grf::probability_forest()`](https://rdrr.io/pkg/grf/man/probability_forest.html).
  Causal, survival, quantile, instrumental, multi-arm, and `lm_forest`
  objects are rejected with informative error messages; for
  [`causal_forest()`](https://rdrr.io/pkg/grf/man/causal_forest.html)
  the error points users to
  [`cf_loco()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/cf_loco.md).
- Backend is **auto-detected from the model class** — there is no new
  argument and no behavior change for existing ranger users.
- Hyperparameters are replayed off the fitted grf object
  (`tunable.params` plus `num.trees`, `ci.group.size`, `clusters`,
  `equalize.cluster.weights`). For
  [`grf::boosted_regression_forest()`](https://rdrr.io/pkg/grf/man/boosted_regression_forest.html),
  `boost.steps` is replayed as `length(model$forests)`;
  `boost.error.reduction` reverts to grf’s default. `sample.weights` and
  `honesty` flags are not preserved.
- `data = ...` is ignored for grf models with a one-shot warning; grf
  forests store their training data internally.
- Split-mode for grf models always uses the internal custom split loop —
  the same split-sample inference machinery used for every ranger
  split-mode case.
- New tests in `tests/testthat/test-loco-grf.R`.

### `loco()` gains classification DV support and group-LOCO

- **Classification / probability forests are now first-class.** The
  `treetype` guard has been relaxed: regression, probability estimation,
  and (hard) classification ranger forests are all supported. Survival
  forests remain rejected.
- **New `loss` argument** (`"auto"`, `"abs"`, `"mse"`, `"brier"`,
  `"zero_one"`, `"log"`). Defaults to `"auto"` which resolves to `"abs"`
  for regression, `"brier"` for probability forests, and `"zero_one"`
  for classification forests. Disallowed combinations (e.g. `"brier"` on
  a hard-classification forest) raise an informative error pointing the
  user to refit with `probability = TRUE`.
- **New `groups` argument** for group-LOCO. Pass `NULL` (default) for
  per-variable behavior; pass a character vector for a single unnamed
  group; pass a named list of character vectors for multiple groups
  dropped jointly. Validates non-overlap, known names, non-emptiness,
  and that at least one predictor remains after the drop.
- **New `members` column** appears in the output when `groups` is
  supplied; it is a list-column of character vectors naming each group’s
  members.
- **New `loss` column** is added unconditionally to the output so
  downstream consumers can tell which residual flavor produced the row.
- **Split mode dispatch:** every split-mode configuration — per-variable
  regression with `loss = "abs"`, classification, probability, custom
  loss, or any group LOCO (`groups` supplied) — is handled by the same
  in-package custom split loop (`loco_custom_split()`), implementing
  sample-splitting + one-sided Z and Wilcoxon inference, generalized to
  drop *sets* of columns and to compute user-defined per-observation
  loss residuals.

#### Backward compatibility for the classification + group features

The default-argument call signature `loco(model)` is unchanged. Existing
per-variable regression callers see the same `variable`, `importance`,
(`ci.lower`, `ci.upper`, `p.value`,) `method` columns; the only output
diff is the new `loss` column (always `"abs"` on existing regression
calls).

#### Small-sim evidence (classification + group)

- Brier-LOCO Type-I rate on classification null variables (n=250,
  trees=200, 20 reps, alpha=0.10, uncorrected): roughly 10-35%,
  comparable to and modestly better than the previously-documented
  regression over-rejection.
- Brier-LOCO power on the true signal in the same DGP: 0.95.
- Group-LOCO sanity: signal-group importance exceeds noise-group
  importance in 20/20 reps under a regression DGP with three signal and
  three noise predictors.

#### Tests added

- `test-loco.R` cases: probability-forest auto-loss (brier),
  probability-forest with `zero_one` and `log` losses,
  classification-forest auto-loss (zero_one), classification rejects
  `brier`/`log`, regression rejects `brier`/`zero_one`/`log`,
  probability rejects `abs`/`mse`, split-mode classification and
  probability paths, multi-class probability across all loss choices,
  MSE vs ABS loss differ, survival-forest rejection.
- Group-LOCO cases: OOB and split output shape, singleton groups in
  pred-name order equal per-variable LOCO, character vector becomes
  single group, validation errors (unknown names, overlap, empty group,
  drop-all, duplicated group names), group with classification forest,
  group + split + classification.

### `loco()` overhaul (correctness audit + p-values)

- **New `method = c("z", "wilcox")` argument** for `split = TRUE`. Both
  tests are computed by the package’s own split-sample inference
  machinery (`loco_custom_split()`); the Wilcoxon signed-rank variant is
  more robust to heavy-tailed residual distributions than the default
  normal-theory Z-test.
- **New `bonf.correct` argument** (default `TRUE` to match the old
  hidden behavior) exposes Bonferroni correction explicitly.
- **New `data` argument** lets callers pass the training frame directly.
  Use this when the model was fit in a scope where `model$call$data` no
  longer resolves.
- **Output gains a `method` column** (`"z"`, `"wilcox"`, or `"oob"`) so
  downstream code can tell which inference path produced the row.
- **One-sided p-value semantics documented.** The split-mode p-value
  tests `H0: importance <= 0` vs `H1: importance > 0`. Values near 1
  mean “no evidence of importance”, not “evidence of zero importance”.

### `loco()` bug fixes

- **Hyperparameters now recovered from the fitted model object.**
  Previously
  [`loco()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/loco.md)
  parsed `model$call` and tried to evaluate symbols in
  [`parent.frame()`](https://rdrr.io/r/base/sys.parent.html), which
  crashed when the model was fit inside a function or with
  hyperparameters bound to local variables (a very common pattern). Core
  hyperparameters (`num.trees`, `mtry`, `min.node.size`, `splitrule`,
  `replace`, `max.depth`) are now read directly from the model. Uncommon
  arguments still come from the call with a graceful warning fallback if
  they can’t be resolved.
- **OOB mode no longer crashes when the training frame has columns
  beyond the predictors and response.** It now refits via ranger’s `x` /
  `y` interface and ignores extra columns.
- **OOB mode now honors the `seed` argument.** Previously it was
  silently ignored, so OOB importance was non-reproducible across calls.
  The original `.Random.seed` is restored on exit.
- **Regression-only guard.** Classification, probability, and survival
  forests are now rejected with an informative error rather than
  silently returning meaningless residual differences.
- **Single-predictor models are rejected early** with a clear message
  instead of crashing inside ranger.
- **Factor predictors:** allowed in OOB mode (ranger handles them
  natively); rejected in split mode with a clear message because
  split-mode LOCO requires a numeric predictor matrix.
- **x / y interface guard.** Models fit with `ranger(x = X, y = y)` but
  no `dependent.variable.name` previously silently failed deep inside
  `train.data[[""]]`. They now error early with a workaround pointer.

### `loco()` caveats added to documentation

- `cf_loco` already noted the issue;
  [`loco()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/loco.md)
  docs now also note that a naive Wald-style Z-test on per-observation
  OOB squared-error differences is **anti-conservative** (Type-I roughly
  30% at nominal 10% in our checks) because OOB residuals are positively
  dependent across trees. Consequently we do **not** add an inference
  mode for `split = FALSE`; users wanting p-values should set
  `split = TRUE`.
- Documented finite-sample over-rejection of the split-mode Z and
  Wilcoxon tests when applied to random forests: in our checks (n = 200,
  p = 4, 20 reps, x4 noise) the empirical Type-I rate at alpha = 0.10 is
  roughly 50-75 percent, because random forests can exploit a noise
  feature for slightly better generalization in finite samples. The
  tests should be read as exploratory screens rather than confirmatory
  inference.

### Tests

- New `tests/testthat/test-loco.R` covering: data-frame shape and sort
  order, seed reproducibility, extra-column handling, factor predictor
  handling, regression-only guard, single-predictor guard,
  hyperparameter recovery, x/y interface guard, split-mode column
  contract, Wilcoxon method, Bonferroni monotonicity, CI-width
  monotonicity in `alpha`, and `match.arg` / `alpha` input validation.

## UtopiaPlanitia 0.3.1

- [`autocf()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/autocf.md)
  gains a `"bart"` candidate via
  [`dbarts::bart()`](https://rdrr.io/pkg/dbarts/man/bart.html). Default
  pool is now `c("grf", "glmnet", "xgboost", "tabpfn", "bart")`. Adapter
  runs on dbarts defaults with parallel chains
  (`nchain = nthread = dbarts::guessNumCores()`) and a deterministic
  seed; user overrides via the new `bart_args` argument.

## UtopiaPlanitia 0.3.0

- New
  [`plot_pdp()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/plot_pdp.md):
  real Friedman (2001) partial dependence plots for 1-way and 2-way CATE
  surfaces.
- New
  [`plot_scatter()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/plot_scatter.md):
  renamed from the old
  [`plot_pdp()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/plot_pdp.md),
  which plotted individual OOB CATEs vs. a covariate.
- `plot_inter()` is deprecated in favor of
  `plot_pdp(c.forest, x_var, y_var)`.
- [`plot.causal_forest()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/plot.causal_forest.md)
  gains `type = "scatter"` for the new
  [`plot_scatter()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/plot_scatter.md).

## UtopiaPlanitia 0.2.0

- Added S3 [`summary()`](https://rdrr.io/r/base/summary.html) and
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) methods for
  `causal_forest` objects.
- Added S3 [`summary()`](https://rdrr.io/r/base/summary.html),
  [`print()`](https://rdrr.io/r/base/print.html), and
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) methods for
  `cf_loco` output.
- Added
  [`plot.causal_forest()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/plot.causal_forest.md)
  dispatcher for
  [`plot_diag()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/plot_diag.md),
  [`plot_pdp()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/plot_pdp.md),
  [`rank_plot()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/plot_rank.md),
  and `plot_inter()`.
- Fixed deprecated `aes_string()` usage across all plot functions.
- Fixed bare namespace references in
  [`plot_diag()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/plot_diag.md),
  [`plot_rank()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/plot_rank.md),
  `plot_inter()`.
- Replaced `size` with `linewidth` in `geom_smooth()` calls.
- Pruned from 13 to 8 core exported functions; archived extras in
  `R/old/`.
- Added GitHub Actions for R-CMD-check, pkgdown, test coverage, and
  linting.
- Switched license from MIT to GPL-3.

## UtopiaPlanitia 0.1.0

- Initial release with
  [`cf_loco()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/cf_loco.md),
  [`omni_hetero()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/omni_hetero.md),
  and plot functions.
