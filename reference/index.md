# Package index

## Causal Forest Summary

S3 methods for summarizing and plotting causal forests.

- [`summary(`*`<causal_forest>`*`)`](https://cetialphafive.github.io/UtopiaPlanitia/reference/summary.causal_forest.md)
  : Summarize a Causal Forest
- [`print(`*`<summary.causal_forest>`*`)`](https://cetialphafive.github.io/UtopiaPlanitia/reference/print.summary.causal_forest.md)
  : Print Summary of a Causal Forest
- [`plot(`*`<causal_forest>`*`)`](https://cetialphafive.github.io/UtopiaPlanitia/reference/plot.causal_forest.md)
  : Plot a Causal Forest

## Variable Importance

Leave-one-covariate-out (LOCO) importance for causal forests and ranger
models.

- [`cf_loco()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/cf_loco.md)
  : Modified LOCO Variable Importance for Causal Forests
- [`cf_perm()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/cf_perm.md)
  : PermuCATE Variable Importance for Causal Forests
- [`loco()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/loco.md)
  : LOCO Variable Importance for Outcome Models

## Heterogeneity Tests

Omnibus battery of treatment effect heterogeneity tests.

- [`omni_hetero()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/omni_hetero.md)
  : Omnibus Tests of Heterogeneity
- [`print(`*`<omni_hetero>`*`)`](https://cetialphafive.github.io/UtopiaPlanitia/reference/print.omni_hetero.md)
  : Print Omnibus Heterogeneity Tests
- [`plot(`*`<omni_hetero>`*`)`](https://cetialphafive.github.io/UtopiaPlanitia/reference/plot.omni_hetero.md)
  : Plot an Omnibus Heterogeneity Test Object

## Nuisance Estimation

Causal forest refits with alternative nuisance estimators (TabPFN,
cv.glmnet, autoML pool).

- [`tabcf()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/tabcf.md)
  : Causal Forest with TabPFN-Estimated Nuisances
- [`glmcf()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/glmcf.md)
  : Causal Forest with cv.glmnet-Estimated Nuisances
- [`autocf()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/autocf.md)
  : Auto-Selected Nuisance Causal Forest
- [`setup_tabpfn_token()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/setup_tabpfn_token.md)
  : Set up the TABPFN_TOKEN environment variable

## Visualization

Diagnostic, partial dependence, scatter, and ranked CATE plots.

- [`plot_diag()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/plot_diag.md)
  : Model Diagnostics for Causal Forest
- [`plot_pdp()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/plot_pdp.md)
  : Partial Dependence Plot for Causal Forest
- [`plot_scatter()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/plot_scatter.md)
  : CATE Scatter Plot for Causal Forest
- [`plot_rank()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/plot_rank.md)
  [`rank_plot()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/plot_rank.md)
  : Rank Plot of Individual CATE Estimates

## S3 Methods for cf_loco

Print, summary, and plot methods for LOCO results.

- [`summary(`*`<cf_loco>`*`)`](https://cetialphafive.github.io/UtopiaPlanitia/reference/summary.cf_loco.md)
  : Summarize LOCO Variable Importance
- [`print(`*`<cf_loco>`*`)`](https://cetialphafive.github.io/UtopiaPlanitia/reference/print.cf_loco.md)
  : Print LOCO Variable Importance
- [`plot(`*`<cf_loco>`*`)`](https://cetialphafive.github.io/UtopiaPlanitia/reference/plot.cf_loco.md)
  : Plot LOCO Variable Importance

## S3 Methods for cf_perm

Print, summary, and plot methods for PermuCATE results.

- [`summary(`*`<cf_perm>`*`)`](https://cetialphafive.github.io/UtopiaPlanitia/reference/summary.cf_perm.md)
  : Summarize PermuCATE Variable Importance
- [`print(`*`<cf_perm>`*`)`](https://cetialphafive.github.io/UtopiaPlanitia/reference/print.cf_perm.md)
  : Print PermuCATE Variable Importance
- [`plot(`*`<cf_perm>`*`)`](https://cetialphafive.github.io/UtopiaPlanitia/reference/plot.cf_perm.md)
  : Plot PermuCATE Variable Importance

## S3 Methods for loco

Print, summary, and plot methods for loco() results (class loco_vimp).

- [`summary(`*`<loco_vimp>`*`)`](https://cetialphafive.github.io/UtopiaPlanitia/reference/summary.loco_vimp.md)
  : Summarize LOCO Variable Importance
- [`print(`*`<loco_vimp>`*`)`](https://cetialphafive.github.io/UtopiaPlanitia/reference/print.loco_vimp.md)
  : Print LOCO Variable Importance
- [`plot(`*`<loco_vimp>`*`)`](https://cetialphafive.github.io/UtopiaPlanitia/reference/plot.loco_vimp.md)
  : Plot LOCO Variable Importance

## DR-Learner

Cross-fitted Kennedy DR-learner for average and conditional treatment
effects, with compiled helpers.

- [`dr_learner()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner.md)
  : Kennedy DR-learner for heterogeneous treatment effects
- [`dr_scores()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_scores.md)
  : Extract the DR scores
- [`dr_folds()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_folds.md)
  : Assign cross-fitting folds
- [`dr_pseudo()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_pseudo.md)
  : Doubly robust pseudo-outcomes
- [`dr_ate()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_ate.md)
  : Average effect and standard error from DR scores
- [`print(`*`<dr_learner>`*`)`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner-methods.md)
  [`summary(`*`<dr_learner>`*`)`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner-methods.md)
  [`print(`*`<summary.dr_learner>`*`)`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner-methods.md)
  [`predict(`*`<dr_learner>`*`)`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner-methods.md)
  [`fitted(`*`<dr_learner>`*`)`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_learner-methods.md)
  : Methods for dr_learner objects

## DR-Learner after the fit

Moderator curves, projection tests, variable importance, omnibus
heterogeneity tests and diagnostics for a dr_learner() fit.

- [`dr_curve()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_curve.md)
  [`print(`*`<dr_curve>`*`)`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_curve.md)
  : Moderator curves: the average effect as a function of one moderator
- [`dr_project()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_project.md)
  [`print(`*`<dr_project>`*`)`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_project.md)
  : Projections and tests of the doubly robust scores on the moderators
- [`dr_vimp()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_vimp.md)
  [`print(`*`<dr_vimp>`*`)`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_vimp.md)
  : Variable importance of moderators for the treatment effect
- [`dr_omnibus()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_omnibus.md)
  [`print(`*`<dr_omnibus>`*`)`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_omnibus.md)
  : Omnibus test of treatment-effect heterogeneity for a DR-learner fit
- [`dr_diagnose()`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_diagnose.md)
  [`print(`*`<dr_diagnose>`*`)`](https://cetialphafive.github.io/UtopiaPlanitia/reference/dr_diagnose.md)
  : Diagnostics of a DR-learner fit
- [`plot(`*`<dr_curve>`*`)`](https://cetialphafive.github.io/UtopiaPlanitia/reference/plot.dr_curve.md)
  : Plot moderator curves
- [`plot(`*`<dr_vimp>`*`)`](https://cetialphafive.github.io/UtopiaPlanitia/reference/plot.dr_vimp.md)
  : Plot variable importance of moderators
- [`plot(`*`<dr_diagnose>`*`)`](https://cetialphafive.github.io/UtopiaPlanitia/reference/plot.dr_diagnose.md)
  : Plot diagnostics of a DR-learner fit
