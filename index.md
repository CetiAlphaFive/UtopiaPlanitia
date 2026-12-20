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
`second_stage = "crossfit"` is cheaper. Moderator curves, variable
importance, diagnostics and plots for `dr_learner` fits are not included
yet.

### Choosing learners

The default is a roadrunner forest. With a roadrunner whose `meep()`
exports `meep_learners()` (0.0.0.9089 or later), other learners are one
word, and several words make a stack:

| `learners =` | targets | NA / factors | weights | notes |
|:---|:---|:---|:---|:---|
| `"frf"` (default) | both | native | yes | direct loop, any roadrunner |
| `"bart"` | both | expanded / imputed (0.0.0.9089) | continuous targets only | roadrunner’s own bart |
| `"boosted_trees"` | both | native | yes |  |
| `"enet"` | binary only | expanded / imputed | binary only | pair with another learner |
| `"tabpfn"` | both | native | no | optional `tabpfn` package, Python, CPU limit 5000 rows, slow |
| `"ares"`, `"krls"`, `"ols"`, `"logreg"`, `"plda"`, `"bgam"` | see `meep_learners()` | expanded / imputed | mostly | any supported roadrunner |

(From
[`roadrunner::meep_learners()`](https://cetialphafive.github.io/roadrunner/reference/meep_learners.html)
of roadrunner 0.0.0.9089; the function is the source of truth.)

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
  roadrunner 0.0.0.9089 these are `frf`, `boosted_trees` and `tabpfn`.
  With the default `na.action = "native"`, a set that contains a learner
  that cannot (so `"bart"` there, and `c("frf", "bart")`) stops with an
  error naming it. `na.action = "impute"` opts in: those learners are
  median/mode-imputed inside each fit (bart on 0.0.0.9089) and the
  native ones use the values as they are. A later roadrunner whose bart
  takes missing values natively is picked up with no change in
  UtopiaPlanitia (verified against a local, unpublished roadrunner
  build: `"bart"` and `c("frf", "bart")` ran on data with missing
  values, finite nuisances, no fold failures). Do not count on it until
  such a roadrunner is released.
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
  fit. Nothing is downloaded when the package is installed or checked.

**Installation note.**
[`dr_learner()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner.md)
has compiled code, so installing from source needs a C++ compiler. It
also needs [roadrunner](https://github.com/CetiAlphaFive/roadrunner)
(\>= 0.0.0.9085), which is on GitHub, not CRAN;
[`pak::pak()`](https://pak.r-lib.org/reference/pak.html) installs it
automatically through the `Remotes` field.
