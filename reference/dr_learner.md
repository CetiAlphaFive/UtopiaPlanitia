# Kennedy DR-learner for heterogeneous treatment effects

Cross-fitted doubly robust learner (Kennedy, 2023) with a plain base-R
interface: vectors and data frames in, an S3 object out. Stage 1
cross-fits the outcome models per treatment arm (and the propensity
score unless it is known), stage 2 forms the doubly robust
pseudo-outcomes (scores) and regresses them on the effect covariates.
The average treatment effect and its standard error come from the
scores, optionally with sample weights and clustered standard errors.

## Usage

``` r
dr_learner(
  Y,
  W,
  X,
  V = NULL,
  e = NULL,
  weights = NULL,
  clusters = NULL,
  folds = 5L,
  second_stage = c("nested", "crossfit", "none"),
  engine = c("roadrunner", "mlr3"),
  learners = NULL,
  pscore.bounds = c(0.01, 0.99),
  na.action = c("native", "impute"),
  alpha = 0.05,
  seed = 1995,
  threads = NULL,
  engine.args = list(),
  verbose = FALSE
)
```

## Arguments

- Y:

  Numeric (or logical) outcome, no missing values. If every value is 0
  or 1 (and both occur) the outcome is treated as binary and the effect
  is on the risk-difference scale.

- W:

  Treatment: logical, 0/1 numeric, or a two-level factor or character
  vector (first level = control). No missing values.

- X:

  Covariates for the nuisance models: a data.frame or a matrix. Missing
  values are allowed and never dropped; factors stay factors; character
  columns become factors.

- V:

  Effect covariates for the second stage: `NULL` (all of `X`), a
  character vector of names or an integer vector of positions of columns
  of `X`, or a data.frame/matrix with `n` rows.

- e:

  Known propensity score: a scalar or a length-`n` vector strictly
  inside `(0, 1)`, or `NULL` to estimate it.

- weights:

  `NULL` or non-negative sample weights. They are used by every model:
  the outcome models (both arms), the propensity model when `e` is
  estimated, the effect model, and the average effect and its standard
  error, on every path (forest loop, meep, mlr3). An mlr3 propensity
  learner must therefore declare support for observation weights when
  weights are given and `e` is estimated; on the meep path, learners
  that cannot take weights for a fit that would be weighted (for example
  `"tabpfn"` and `"plda"` always, `"bart"` for a binary outcome or an
  estimated propensity) are rejected before fitting. Agreement with
  tidyhte under weights has been checked only with a known propensity.

- clusters:

  `NULL` or a vector (length `n`) of cluster labels; whole clusters
  share a fold and enter the standard error as one unit.

- folds:

  A number of folds `K` (default 5) or a length-`n` vector of fold ids
  used as given.

- second_stage:

  `"nested"` (default), `"crossfit"` or `"none"`; see Details.

- engine:

  `"roadrunner"` (default) or `"mlr3"`.

- learners:

  Engine specific; see the engine sections. Roadrunner engine: `NULL`
  (forest), a character vector of learner names used for both stages
  (`"bart"`, `"boosted_trees"`, `"tabpfn"`, `c("frf", "bart")` ...), or
  `list(nuisance = , effect = )`. mlr3 engine: a list of learners.

- pscore.bounds:

  Length-2 numeric `c(lower, upper)` clipping the *estimated* propensity
  (known `e` is never altered); `NULL` for none.

- na.action:

  `"native"` (default) passes missing values to the learner untouched
  (an error names roadrunner learners that cannot take them); `"impute"`
  is only meaningful for roadrunner learners that cannot take missing
  values. Nothing is ever silently dropped or imputed.

- alpha:

  Confidence intervals have level `1 - alpha`.

- seed:

  Single whole number, `|seed| <= 2^53` (at most `2^31 - 1` for the
  roadrunner engine, whose learners take 32-bit integers).

- threads:

  `NULL` (learner default) or a positive integer passed to the learners.

- engine.args:

  roadrunner engine: a list with optional elements `frf`, `bart`,
  `boosted_trees`, `enet`, `tabpfn` (extra arguments for that learner in
  every fit), `frf_effect`, `bart_effect`, `boosted_trees_effect`,
  `tabpfn_effect` (override them for the effect stage) and `meep` (extra
  arguments for the `meep()` calls, for example `ensemble`, `tune`,
  `calibrate`, `encoding`; note that `tune`, `calibrate` and
  `ensemble = "best"` select or fit on all rows' out-of-fold predictions
  and outcomes, so they give up strict out-of-fold nuisances in the same
  way a stack does). Arguments managed by this function cannot be set.
  Names other than `frf`, `frf_effect` and `meep` need the upgraded
  `meep()`. Must be empty for the mlr3 engine.

- verbose:

  Report progress with
  [`message()`](https://rdrr.io/r/base/message.html).

## Value

An object of class `"dr_learner"`, a list with elements `call`, `meta`,
`n`, `K`, `folds`, `clusters`, `weights`, `Y`, `W`, `V`, `x.names`,
`nuisance` (out-of-fold `mu0`, `mu1`, `e` used in the score, `e.raw`,
`e.known`, `n_clipped`, `fold_failures`, `ensemble_weights` (stack
weights on the meep path, else `NULL`), `learner_oof` (on the meep path
a list of the per-learner out-of-fold prediction matrices `mu0`, `mu1`
and `treatment`, else `NULL`) and `learner_cv` (meep's per-learner
cross-validated loss table, else `NULL`)), `scores`, `ate`, `ate_sample`
(when weights were given), `tau` (out-of-fold CATE), `effect_model`,
`timing`, `warnings` and `spec` (the settings needed to rebuild the
effect learner, used by
[`dr_vimp()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_vimp.md)
and
[`dr_omnibus()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_omnibus.md)).
Use
[`dr_scores()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_scores.md)
to get the scores.

## What is compiled

Fold assignment (seeded, cluster-aware), propensity clipping, the
pseudo-outcome, score aggregation with plain/weighted/clustered variance
and fold diagnostics run in compiled C++ (single-threaded, exact,
deterministic). The learners themselves live in their own packages and
dominate run time; the compiled core is O(n) and is not a bottleneck.

## Cross-fitting and the second stage

For a unit in fold k the outcome models are trained on the other folds
(one model per arm, both evaluated for every unit) and so is the
propensity model. `second_stage` controls the effect model:

- `"nested"` (default, requires `K >= 3`): for every outer fold k the
  whole stage 1 is repeated on the other `K - 1` folds, the
  pseudo-outcomes built from it are regressed on `V`, and the
  out-of-fold CATE of fold k is that model's prediction. Nothing from
  fold k reaches its own prediction, directly or through the nuisance
  models. It costs about `K` times the stage-1 time.

- `"crossfit"`: tidyhte's scheme. The pseudo-outcomes of the main stage
  1 are regressed on `V` on the other folds. Faster, but those
  pseudo-outcomes used nuisance models trained on data that include the
  held-out fold (a second-order dependence). With a stacked effect
  learner on the meep path, the stacking weights are also tuned on
  scores that include each row's own; `"nested"` is not affected.

- `"none"`: no effect model; `tau`, `effect_model` and
  [`predict()`](https://rdrr.io/r/stats/predict.html) are unavailable.
  The average effect and the scores always come from the main stage 1
  and are identical for the three schemes. Unless `"none"`, a final
  effect model is fit once on all rows for `predict(newdata = )`;
  predictions for new data are not subject to cross-fitting honesty.

## Engine "roadrunner" (default)

`learners = NULL` (and `learners = "frf"`) is
`list(nuisance = "frf", effect = "frf")`, run through a direct fold loop
over
[`roadrunner::frf()`](https://cetialphafive.github.io/roadrunner/reference/frf.html);
the call is
`frf(x, y, num.trees = 500, num.threads = threads, seed = seed, sample.weights, probability = <binary outcome or propensity>)`
plus any arguments in `engine.args$frf` (and `engine.args$frf_effect`
for the effect stage). Binary outcomes are fit as probability forests
(risk-difference scale); the propensity is a probability forest. `frf`
handles missing values and factors natively. This path works with every
roadrunner version the package supports (0.0.0.9085 or later).

Other learners go through
[`roadrunner::meep()`](https://cetialphafive.github.io/roadrunner/reference/meep.html),
roadrunner's cross-fitting engine. `learners` may be a bare character
vector, which is used for both stages (`learners = "bart"`), or
`list(nuisance = , effect = )` where each element is a character vector,
a fully named list of meep adapters, or `NULL` (= `"frf"`). Several
names form a stack (non-negative least squares weights over the
learners' cross-fitted predictions, `ensemble = "stack"`; use
`engine.args$meep = list(ensemble = "average")` for an equal-weight
average). The weights of a stack are returned in
`$nuisance$ensemble_weights`.

|  |  |
|----|----|
| `learners` | needs |
| `NULL`, `"frf"` | any supported roadrunner (direct loop) |
| `"ares"`, `"krls"`, `"ols"`, `"logreg"`, `"plda"`, `"bgam"` | any supported roadrunner |
| `"bart"` | roadrunner with the upgraded `meep()` (0.0.0.9089+; missing values native from 0.0.0.9091) |
| `"boosted_trees"` | upgraded `meep()` |
| `"enet"` | upgraded `meep()`; binary targets only |
| `"tabpfn"` | upgraded `meep()`, the tabpfn package and Python |
| `c("frf", "bart")`, any combination with `"frf"` | upgraded `meep()` |

The upgraded `meep()` is on the main branch of roadrunner (version
0.0.0.9089 or later; from 0.0.0.9093 TabPFN's GPU memory is released
after each fit); install it with
`remotes::install_github("CetiAlphaFive/roadrunner")`. With the released
roadrunner 0.0.0.9085 everything from before works (the forest by direct
loop, the six built-in names, the mlr3 engine) and the new names stop
with an informative error.

Valid names and what each can do are read from the capability table
[`roadrunner::meep_learners()`](https://cetialphafive.github.io/roadrunner/reference/meep_learners.html)
(one row per learner: which target families it fits, whether it takes
observation weights, whether it takes missing values and factors
untouched, whether its seed and thread count are honoured), not from a
list in this package. A roadrunner without the upgraded `meep()`
(detected by feature, not by version number) only offers `"frf"` alone
and the six built-in names; asking for anything else stops with a
message saying which roadrunner is needed. `"enet"` fits binary targets
only, so use it with a continuous `Y` only together with another learner
or as `list(nuisance = c("enet", "frf"), ...)`; coverage of the targets
(continuous outcome, binary propensity, continuous effect) is checked
before anything is fitted. The built-in sets `"ols"` and
`"logreg"`/`"plda"` are completed as in earlier versions (a
gaussian-only set gets `"logreg"` appended for the propensity and a
binomial-only set `"ols"`; an effect set without a continuous learner
gets `"ols"`).

With the upgraded `meep()`, one call fits only the nuisances needed (the
two arm outcome models, plus the propensity only when `e` is estimated),
with `tune = "none"` and `calibrate = "none"` so the predictions are
plain cross-fitted ones, on the folds of this function, with the seed
and the number of threads forwarded. Anything else can be changed with
`engine.args$meep`. The effect model is one more call with the
pseudo-outcomes as the outcome and an eager final fit. Per-learner
arguments go in `engine.args$bart`, `$boosted_trees`, `$enet`, `$tabpfn`
and `$frf` (and `$<name>_effect` for the effect stage); `frf` in a stack
defaults to 500 trees. A single learner, or several learners combined
with `engine.args$meep = list(ensemble = "average")`, give exactly
out-of-fold predictions (changing the outcomes in a fold left that
fold's predictions unchanged, difference 0, for `frf`, `bart`,
`boosted_trees` and an average of two). A stack (several learners, the
default `ensemble = "stack"`) does NOT: its non-negative weights are
fitted on all rows' outcomes, so a fold's stacked predictions move when
that fold's outcomes change (in a check on simulated data the change was
0.14 to 1.3 in outcome units; its size in general is not bounded here).
The average effect and the scores always come from the main first stage,
so with a stack they carry this too. When strict cross-fitting matters,
use a single learner or `ensemble = "average"`. For the effect model,
`second_stage = "nested"` repeats the whole first stage on the training
folds only and so does not reuse the held-out fold (by construction, and
measured with `c("frf", "bart")`: perturbing a fold's outcomes changed
that fold's effect estimates by exactly 0). For stage 1, adding 10 to
one outcome moved that row's own stacked prediction by 0.26 (n = 400);
with `"average"` by 0.

Missing values and factors follow the capability table of the installed
roadrunner
([`roadrunner::meep_learners()`](https://cetialphafive.github.io/roadrunner/reference/meep_learners.html),
columns `na_native` and `factor_native`); nothing here fixes which
learner takes them. With `na.action = "native"`, learners whose
`na_native` entry is `TRUE` receive missing values and factor columns
untouched; if the covariates contain missing values and the set contains
any other learner, an error names exactly those learners (so a set
mixing a native and a non-native learner errors). With
`na.action = "impute"` the non-native learners impute (median/mode)
inside each fit and the native ones use the values as they are; if every
learner is native the option has no effect and a warning names them.
With roadrunner 0.0.0.9091 or later (this text is current as of
0.0.0.9093), `frf`, `boosted_trees`, `tabpfn` and `bart` are native:
`bart` inside `meep()` takes missing values as they are, and imputation
happens only on request or in the two fallback cases roadrunner
documents (so `c("frf", "bart")` does not error under `"native"`). On
roadrunner 0.0.0.9089, `bart` was not native (it was median-imputed
under `"impute"`, and `c("frf", "bart")` errored under `"native"`). The
capability table is read at run time, so this package needs no change.
Factors are expanded inside the fit for learners that do not take them
(see `encoding` in
[`roadrunner::meep()`](https://cetialphafive.github.io/roadrunner/reference/meep.html),
settable through `engine.args$meep`). At
[`predict()`](https://rdrr.io/r/stats/predict.html), rows with missing
effect covariates get `NA` from learners that cannot take them (with
roadrunner's own warning) unless the model was trained with
`na.action = "impute"`.

TabPFN is optional (the tabpfn package is only suggested) and needs a
working Python environment (see
[`?tabpfn::tab_pfn`](https://tabpfn.tidymodels.org/reference/tab_pfn.html));
nothing is installed or downloaded by this function. It is slow on a
CPU, does not take observation weights, and is limited to 5000 training
rows per fit on a CPU. These limits are checked, with clear errors,
before any model is fitted (opt-outs through `engine.args$tabpfn`); a
message gives the number of TabPFN fits. `second_stage = "crossfit"` or
`"none"` cuts them sharply.

With `second_stage = "nested"` a meep-path effect stage costs about `K`
times (`K` inner cross-fits plus one final fit) of the effect learner. A
fitted `"bart"` model is large (of the order of 15 MB); the object
survives
[`saveRDS()`](https://rdrr.io/r/base/readRDS.html)/[`readRDS()`](https://rdrr.io/r/base/readRDS.html).

Lists of meep adapters keep the earlier `meep()` call on every
roadrunner.

## Engine "mlr3"

`learners` is a list with elements `outcome`, `propensity`, `effect`,
each an mlr3 `Learner` (including `GraphLearner`) or a learner id.
Defaults (needing ranger and mlr3learners) are 500-tree ranger forests.
The outcome learner is regression (or classification with probabilities
for a binary outcome), the propensity learner is classification with
`predict_type = "prob"`, the effect learner is regression. Fresh deep
clones are used for every fit. Missing values, factors and weights are
passed to the learner untouched; capability pre-checks (`properties`,
`feature_types`) give informative errors but are best effort for graph
learners. Nothing is imputed, encoded or dropped by this function.
Trained mlr3 learners kept in `effect_model` may need marshalling before
[`saveRDS()`](https://rdrr.io/r/base/readRDS.html); that is the user's
responsibility.

## Reproducibility

Every learner fit is preceded by `set.seed(seed)` (and `seed = seed` for
frf), so each fit is reproducible from its training rows and the seed
alone, independent of call order, scheme and thread count. Folds do not
use R's RNG. Learners that are thread-dependent (for example ranger) may
still change with `threads`. On the meep path, `frf`, `bart` (with a
seed), `boosted_trees` and `enet` give the same fit for every thread
count; `tabpfn` is not promised to. The `seed` and `thread_invariant`
columns of
[`roadrunner::meep_learners()`](https://cetialphafive.github.io/roadrunner/reference/meep_learners.html)
list this. R's RNG state is restored on exit.

## References

Kennedy, E. H. (2023). Towards optimal doubly robust estimation of
heterogeneous causal effects. *Electronic Journal of Statistics*, 17(2),
3008-3049.

## Examples

``` r
set.seed(1)
n <- 400
X <- data.frame(x1 = rnorm(n), x2 = rnorm(n))
W <- rbinom(n, 1, 0.5)
Y <- X$x1 + W * (1 + X$x2) + rnorm(n)
# \donttest{
fit <- dr_learner(Y, W, X, e = 0.5, folds = 3, second_stage = "crossfit",
                  learners = list(nuisance = "frf", effect = "frf"),
                  engine.args = list(frf = list(num.trees = 50)),
                  threads = 1)
fit
#> --------------------------------------------------------------
#> Doubly Robust Learner (Kennedy DR-learner)
#> --------------------------------------------------------------
#>   Engine:                      roadrunner (direct path)
#>   Observations:                400 (K = 3 folds)
#>   Second stage:                crossfit
#>   Propensity:                  known
#>   Outcome family:              gaussian
#> --------------------------------------------------------------
#>   Average effect (ATE):          0.8684  (SE:  0.1195)  [0.6341, 1.1027]
#> --------------------------------------------------------------
head(dr_scores(fit))
#> [1] -1.1659842  0.9886900  1.6075863  1.9591915  0.7889435  3.3979116
predict(fit, newdata = X[1:5, ])
#> [1] 1.0485431 1.3781591 2.0668149 1.5798060 0.8868438
# }
# \donttest{
# bart by name needs a roadrunner whose meep() exports meep_learners()
if (requireNamespace("roadrunner", quietly = TRUE) &&
    "meep_learners" %in% getNamespaceExports("roadrunner")) {
  fit_bart <- dr_learner(Y, W, X, e = 0.5, folds = 3,
                         second_stage = "crossfit", learners = "bart",
                         threads = 1)
  fit_bart$ate
}
#> $estimate
#> [1] 0.8605601
#> 
#> $se
#> [1] 0.1157087
#> 
#> $ci
#>     lower     upper 
#> 0.6337752 1.0873450 
#> 
#> $alpha
#> [1] 0.05
#> 
#> $n
#> [1] 400
#> 
#> $n_clusters
#> [1] 400
#> 
#> $weighted
#> [1] FALSE
#> 
# }
```
