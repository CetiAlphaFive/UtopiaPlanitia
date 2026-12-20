# UtopiaPlanitia [![UtopiaPlanitia hex sticker](reference/figures/utopiaplanitia_sticker.png)](https://github.com/CetiAlphaFive/UtopiaPlanitia/blob/main/man/figures/utopiaplanitia_sticker.png)

[![R-CMD-check](https://github.com/CetiAlphaFive/UtopiaPlanitia/actions/workflows/check-standard.yaml/badge.svg)](https://github.com/CetiAlphaFive/UtopiaPlanitia/actions/workflows/check-standard.yaml)
[![Codecov](https://codecov.io/gh/CetiAlphaFive/UtopiaPlanitia/graph/badge.svg)](https://codecov.io/gh/CetiAlphaFive/UtopiaPlanitia)
[![lint](https://github.com/CetiAlphaFive/UtopiaPlanitia/actions/workflows/lint.yaml/badge.svg)](https://github.com/CetiAlphaFive/UtopiaPlanitia/actions/workflows/lint.yaml)

This package contains a wide variety of tests and statistics for
(causal) machine learning models in R. Most of the functions relate to
heterogeneous treatment effect analysis, including variable importance,
heterogeneity tests, and visualization tools for causal forests built on
the [grf](https://grf-labs.github.io/grf/) package.

## Main Functions

- **LOCO variable importance** for causal forests
  ([`cf_loco()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/cf_loco.md))
  and ranger models
  ([`loco()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/loco.md))
- **Omnibus heterogeneity (HTE) testing** combining calibration,
  high/low CATE, and RATE tests
  ([`omni_hetero()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/omni_hetero.md))
- **Diagnostic, PDP, rank, and interaction plots** for causal forests
- **S3 methods**: [`summary()`](https://rdrr.io/r/base/summary.html) and
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) for
  `causal_forest` and `cf_loco` objects

## Installation

You can install UtopiaPlanitia from GitHub with:

``` r

# install.packages("pak")
pak::pak("CetiAlphaFive/UtopiaPlanitia")
```

## Quick start

``` r

library(grf)
library(UtopiaPlanitia)

set.seed(1995)
n <- 500; p <- 5
X <- matrix(rnorm(n * p), n, p)
colnames(X) <- paste0("X", 1:p)
W <- rbinom(n, 1, 0.5)
Y <- X[, 1] * W + rnorm(n)

cf <- causal_forest(X, Y, W)

# S3 summary: ATE, variable importance, heterogeneity tests
summary(cf)

# S3 plot: diagnostics (default), or type = "rank", "pdp", "inter"
plot(cf, type = "rank")

# LOCO variable importance
vi <- cf_loco(cf)
summary(vi)
plot(vi)
```

## DR-learner

[`dr_learner()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner.md)
is a cross-fitted doubly robust learner (Kennedy, 2023) for the average
treatment effect and the CATE. It takes plain vectors and data frames,
handles missing values and factors natively, and does not need tidyhte
or SuperLearner. The default engine is a
[roadrunner](https://github.com/CetiAlphaFive/roadrunner) forest;
`engine = "mlr3"` accepts any mlr3 learner.

``` r

set.seed(1995)
n <- 1000
X <- data.frame(x1 = rnorm(n), x2 = rnorm(n))
W <- rbinom(n, 1, 0.5)
Y <- X$x1 + W * (1 + X$x2) + rnorm(n)   # average effect = 1

fit <- dr_learner(Y, W, X, e = 0.5, folds = 5)  # e = 0.5: known propensity
summary(fit)                                    # average effect and its SE
head(fit$tau)                                   # out-of-fold CATE
predict(fit, newdata = X[1:5, ])                # CATE for new rows
```

The default second stage (`"nested"`) repeats stage 1 inside each outer
fold, so it costs about `K` times the stage-1 run time;
`second_stage = "crossfit"` is cheaper.

### After the fit

Five plain functions take a
[`dr_learner()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner.md)
fit and work from its doubly robust scores (weights and clusters are
honoured):

- [`dr_curve()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_curve.md):
  the average effect as a function of each moderator, with pointwise
  intervals (by level for discrete moderators, local quadratic smooth
  for continuous ones; `band = TRUE` adds a simultaneous band).
- [`dr_project()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_project.md):
  projection tests of the scores on the moderators, one at a time
  (Holm-adjusted), named, or jointly; HC3 or cluster-robust.
- [`dr_vimp()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_vimp.md):
  variable importance of each moderator for the effect, by sample
  splitting, with standard errors and one-sided p-values. It refits the
  effect learner, so with a stack of slow learners it costs many times
  the fit.
- [`dr_omnibus()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_omnibus.md):
  one-sided omnibus tests of heterogeneity (calibration slope, AUTOC,
  QINI) that are valid by sample splitting.
- [`dr_diagnose()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_diagnose.md):
  out-of-fold nuisance error, overlap, score tails and, with several
  learners, per-learner risk and stack weights.

[`plot()`](https://rdrr.io/r/graphics/plot.default.html) works for
curves, importance and diagnostics (needs ggplot2).

``` r

set.seed(1995)
n <- 1000
X <- data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = rbinom(n, 1, 0.5))
W <- rbinom(n, 1, 0.5)
Y <- X$x1 + W * (1 + X$x2) + rnorm(n)   # the effect rises with x2 only

fit <- dr_learner(Y, W, X, e = 0.5, folds = 5, second_stage = "crossfit")

curves <- dr_curve(fit)    # average effect as a function of each moderator
proj   <- dr_project(fit)  # one-at-a-time tests of the scores, Holm-adjusted
vimp   <- dr_vimp(fit)     # variable importance, sample splitting
omni   <- dr_omnibus(fit)  # omnibus test of heterogeneity
diag   <- dr_diagnose(fit) # nuisance fit, overlap, score tails

proj
omni
plot(curves)
```

This runs in a few seconds with the default forest. Fits made by an
older UtopiaPlanitia lack the stored learner specification: curves,
projections and diagnostics still work, while
[`dr_vimp()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_vimp.md)
and the default
[`dr_omnibus()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_omnibus.md)
ask for a refit. In simulations on simulated data at n in the hundreds,
the sequential omnibus test rejected 4.3% at the 5% level under no
heterogeneity, and variable importance rejected 4.3 to 6.1% under the
null but had only about 39% power for a real planted moderator at n =
600; see the 0.6.0 notes in `NEWS.md` for the full list and what was not
checked.

### Choosing learners

The default is a roadrunner forest. With a roadrunner whose `meep()`
exports `meep_learners()` (0.0.0.9089 or later; current as of
0.0.0.9093), other learners are one word, and several words make a
stack:

| `learners =` | targets | NA / factors | weights | notes |
|:---|:---|:---|:---|:---|
| `"frf"` (default) | both | native | yes | direct loop, any roadrunner |
| `"bart"` | both | NA native (0.0.0.9091 or later), factors expanded | continuous targets only | roadrunner’s own bart |
| `"boosted_trees"` | both | native | yes |  |
| `"enet"` | binary only | expanded / imputed | binary only | pair with another learner |
| `"tabpfn"` | both | native | no | optional `tabpfn` package, Python, CPU limit 5000 rows, slow |
| `"ares"`, `"krls"`, `"ols"`, `"logreg"`, `"plda"`, `"bgam"` | see `meep_learners()` | expanded / imputed | mostly | any supported roadrunner |

(From
[`roadrunner::meep_learners()`](https://cetialphafive.github.io/roadrunner/reference/meep_learners.html);
bart’s missing-value entry is as of roadrunner 0.0.0.9091 or later, and
the function is the source of truth.)

``` r

fit_bart  <- dr_learner(Y, W, X, e = 0.5, learners = "bart")
fit_stack <- dr_learner(Y, W, X, e = 0.5, learners = c("frf", "bart"))
# fit_tab <- dr_learner(Y, W, X, e = 0.5, second_stage = "crossfit",
#                       learners = "tabpfn")   # slow; needs Python and tabpfn
```

On the released roadrunner 0.0.0.9085 only `"frf"` and the six built-in
names (and the mlr3 engine) are available, exactly as before; other
names stop with a message that says which roadrunner is needed. The
upgraded `meep()` is on roadrunner’s main branch (version 0.0.0.9089 or
later); install it with
`remotes::install_github("CetiAlphaFive/roadrunner")`.

Things to know:

- **Missing values.** Which learners take missing values natively is
  read from the installed roadrunner’s `meep_learners()` table. With
  roadrunner 0.0.0.9091 or later (the text here is current as of
  0.0.0.9093) `bart` inside `meep()` takes missing values natively, like
  `frf`, `boosted_trees` and `tabpfn`; on 0.0.0.9089 `bart` was
  median-imputed and `c("frf", "bart")` was an error under `"native"`.
  With the default `na.action = "native"`, a set that contains a learner
  that cannot take missing values stops with an error naming it.
  `na.action = "impute"` opts in: those learners are median/mode-imputed
  inside each fit and the native ones use the values as they are (median
  imputation otherwise happens only on request or in the two fallback
  cases roadrunner documents). UtopiaPlanitia reads the table at run
  time, so no code changed for this.
- **Weights.** `bart` with `weights` and an estimated propensity (or a
  binary outcome) is an error; `tabpfn` and `plda` take no weights. When
  `weights` are given and `e` is estimated, the propensity model is
  weighted on every path. This changes the numbers of the forest and
  mlr3 paths in that case only.
- **Stacks are not strictly out-of-fold.** A stack’s weights are fitted
  on all rows’ outcomes, so a fold’s stacked predictions move when that
  fold’s outcomes change. Single learners and `ensemble = "average"` are
  exactly out-of-fold. If strict cross-fitting matters, use one of
  those, or `second_stage = "nested"` for the effect model (measured
  leak-free with a stack). In one check, adding 10 to one outcome moved
  that row’s own stacked prediction by 0.26, and by exactly 0 with
  `"average"`. The average effect and the scores come from the main
  first stage.
- **Failed fits.** Every failed learner fit is one row of
  `$nuisance$fold_failures` and is counted in a warning; a learner that
  failed on every fold is flagged because a stack then drops it.
- **TabPFN** is optional, needs the `tabpfn` package and a working
  Python environment, is slow, and on a CPU is limited to 5000 rows per
  fit. From roadrunner 0.0.0.9093 its GPU memory is released after each
  fit. Nothing is downloaded when the package is installed or checked.

**Installation note.**
[`dr_learner()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner.md)
has compiled code, so installing from source needs a C++ compiler. It
also needs [roadrunner](https://github.com/CetiAlphaFive/roadrunner)
(\>= 0.0.0.9085), which is on GitHub, not CRAN;
[`pak::pak()`](https://pak.r-lib.org/reference/pak.html) installs it
automatically through the `Remotes` field.
