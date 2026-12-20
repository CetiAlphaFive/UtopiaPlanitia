#' Kennedy DR-learner for heterogeneous treatment effects
#'
#' Cross-fitted doubly robust learner (Kennedy, 2023) with a plain base-R
#' interface: vectors and data frames in, an S3 object out. Stage 1
#' cross-fits the outcome models per treatment arm (and the propensity score
#' unless it is known), stage 2 forms the doubly robust pseudo-outcomes
#' (scores) and regresses them on the effect covariates. The average
#' treatment effect and its standard error come from the scores, optionally
#' with sample weights and clustered standard errors.
#'
#' @section What is compiled:
#' Fold assignment (seeded, cluster-aware), propensity clipping, the
#' pseudo-outcome, score aggregation with plain/weighted/clustered variance
#' and fold diagnostics run in compiled C++ (single-threaded, exact,
#' deterministic). The learners themselves live in their own packages and
#' dominate run time; the compiled core is O(n) and is not a bottleneck.
#'
#' @section Cross-fitting and the second stage:
#' For a unit in fold k the outcome models are trained on the other folds
#' (one model per arm, both evaluated for every unit) and so is the
#' propensity model. `second_stage` controls the effect model:
#' * `"nested"` (default, requires `K >= 3`): for every outer fold k the whole
#'   stage 1 is repeated on the other `K - 1` folds, the pseudo-outcomes
#'   built from it are regressed on `V`, and the out-of-fold CATE of fold k
#'   is that model's prediction. Nothing from fold k reaches its own
#'   prediction, directly or through the nuisance models. It costs about `K`
#'   times the stage-1 time.
#' * `"crossfit"`: tidyhte's scheme. The pseudo-outcomes of the main stage 1
#'   are regressed on `V` on the other folds. Faster, but those
#'   pseudo-outcomes used nuisance models trained on data that include the
#'   held-out fold (a second-order dependence). With a stacked effect
#'   learner on the meep path, the stacking weights are also tuned on scores
#'   that include each row's own; `"nested"` is not affected.
#' * `"none"`: no effect model; `tau`, `effect_model` and `predict()` are
#'   unavailable.
#' The average effect and the scores always come from the main stage 1 and
#' are identical for the three schemes. Unless `"none"`, a final effect model
#' is fit once on all rows for `predict(newdata = )`; predictions for new
#' data are not subject to cross-fitting honesty.
#'
#' @section Engine "roadrunner" (default):
#' `learners = NULL` (and `learners = "frf"`) is `list(nuisance = "frf",
#' effect = "frf")`, run through a direct fold loop over [roadrunner::frf()];
#' the call is `frf(x, y, num.trees = 500, num.threads = threads, seed = seed,
#' sample.weights, probability = <binary outcome or propensity>)` plus any
#' arguments in `engine.args$frf` (and `engine.args$frf_effect` for the effect
#' stage). Binary outcomes are fit as probability forests (risk-difference
#' scale); the propensity is a probability forest. `frf` handles missing
#' values and factors natively. This path works with every roadrunner version
#' the package supports (0.0.0.9085 or later).
#'
#' Other learners go through [roadrunner::meep()], roadrunner's cross-fitting
#' engine. `learners` may be a bare character vector, which is used for both
#' stages (`learners = "bart"`), or `list(nuisance = , effect = )` where each
#' element is a character vector, a fully named list of meep adapters, or
#' `NULL` (= `"frf"`). Several names form a stack (non-negative least squares
#' weights over the learners' cross-fitted predictions, `ensemble = "stack"`;
#' use `engine.args$meep = list(ensemble = "average")` for an equal-weight
#' average). The weights of a stack are returned in
#' `$nuisance$ensemble_weights`.
#'
#' | `learners`                | needs                                                  |
#' |:--------------------------|:-------------------------------------------------------|
#' | `NULL`, `"frf"`           | any supported roadrunner (direct loop)                 |
#' | `"ares"`, `"krls"`, `"ols"`, `"logreg"`, `"plda"`, `"bgam"` | any supported roadrunner |
#' | `"bart"`                  | roadrunner with the upgraded `meep()` (0.0.0.9089+; missing values native from 0.0.0.9091) |
#' | `"boosted_trees"`         | upgraded `meep()`                                      |
#' | `"enet"`                  | upgraded `meep()`; binary targets only                 |
#' | `"tabpfn"`                | upgraded `meep()`, the tabpfn package and Python       |
#' | `c("frf", "bart")`, any combination with `"frf"` | upgraded `meep()`        |
#'
#' The upgraded `meep()` is on the main branch of roadrunner (version
#' 0.0.0.9089 or later; from 0.0.0.9093 TabPFN's GPU memory is released after
#' each fit); install it with
#' `remotes::install_github("CetiAlphaFive/roadrunner")`. With the released roadrunner
#' 0.0.0.9085 everything from before works (the forest by direct loop, the six
#' built-in names, the mlr3 engine) and the new names stop with an informative
#' error.
#'
#' Valid names and what each can do are read from the capability table
#' `roadrunner::meep_learners()` (one row per learner: which target families
#' it fits, whether it takes observation weights, whether it takes missing
#' values and factors untouched, whether its seed and thread count are
#' honoured), not from a list in this package. A roadrunner without the
#' upgraded `meep()` (detected by feature, not by version number) only offers
#' `"frf"` alone and the six built-in names; asking for anything else stops
#' with a message saying which roadrunner is needed. `"enet"` fits binary
#' targets only, so use it with a continuous `Y` only together with another
#' learner or as `list(nuisance = c("enet", "frf"), ...)`; coverage of the
#' targets (continuous outcome, binary propensity, continuous effect) is
#' checked before anything is fitted. The built-in sets `"ols"` and
#' `"logreg"`/`"plda"` are completed as in earlier versions (a gaussian-only
#' set gets `"logreg"` appended for the propensity and a binomial-only set
#' `"ols"`; an effect set without a continuous learner gets `"ols"`).
#'
#' With the upgraded `meep()`, one call fits only the nuisances needed (the
#' two arm outcome models, plus the propensity only when `e` is estimated),
#' with `tune = "none"` and `calibrate = "none"` so the predictions are plain
#' cross-fitted ones, on the folds of this function, with the seed and the
#' number of threads forwarded. Anything else can be changed with
#' `engine.args$meep`. The effect model is one more call with the
#' pseudo-outcomes as the outcome and an eager final fit. Per-learner
#' arguments go in `engine.args$bart`, `$boosted_trees`, `$enet`, `$tabpfn`
#' and `$frf` (and `$<name>_effect` for the effect stage); `frf` in a stack
#' defaults to 500 trees. A single learner, or several learners combined with
#' `engine.args$meep = list(ensemble = "average")`, give exactly out-of-fold
#' predictions (changing the outcomes in a fold left that fold's predictions
#' unchanged, difference 0, for `frf`, `bart`, `boosted_trees` and an average
#' of two). A stack (several learners, the default `ensemble = "stack"`) does
#' NOT: its non-negative weights are fitted on all rows' outcomes, so a
#' fold's stacked predictions move when that fold's outcomes change (in a
#' check on simulated data the change was 0.14 to 1.3 in outcome units; its
#' size in general is not bounded here). The average effect and the
#' scores always come from the main first stage, so with a stack they carry
#' this too. When strict cross-fitting matters, use a single learner or
#' `ensemble = "average"`. For the effect model, `second_stage = "nested"`
#' repeats the whole first stage on the training folds only and so does not
#' reuse the held-out fold (by construction, and measured with
#' `c("frf", "bart")`: perturbing a fold's outcomes changed that fold's effect
#' estimates by exactly 0). For stage 1, adding 10 to one outcome moved that
#' row's own stacked prediction by 0.26 (n = 400); with `"average"` by 0.
#'
#' Missing values and factors follow the capability table of the installed
#' roadrunner (`roadrunner::meep_learners()`, columns `na_native` and
#' `factor_native`); nothing here fixes which learner takes them.
#' With `na.action = "native"`, learners whose `na_native` entry is `TRUE`
#' receive missing values and factor columns untouched; if the covariates
#' contain missing values and the set contains any other learner, an error
#' names exactly those learners (so a set mixing a native and a non-native
#' learner errors). With `na.action = "impute"` the non-native learners
#' impute (median/mode) inside each fit and the native ones use the values as
#' they are; if every learner is native the option has no effect and a
#' warning names them. With roadrunner 0.0.0.9091 or later (this text is current as of 0.0.0.9093),
#' `frf`, `boosted_trees`, `tabpfn` and `bart` are native: `bart` inside
#' `meep()` takes missing values as they are, and imputation happens only on
#' request or in the two fallback cases roadrunner documents (so
#' `c("frf", "bart")` does not error under `"native"`). On roadrunner 0.0.0.9089,
#' `bart` was not native (it was median-imputed under `"impute"`, and
#' `c("frf", "bart")` errored under `"native"`). The capability table is read at
#' run time, so this package needs no change. Factors are expanded inside the fit for learners
#' that do not take them (see `encoding` in [roadrunner::meep()], settable
#' through `engine.args$meep`). At `predict()`, rows with missing effect
#' covariates get `NA` from learners that cannot take them (with
#' roadrunner's own warning) unless the model was trained with
#' `na.action = "impute"`.
#'
#' TabPFN is optional (the tabpfn package is only suggested) and needs a
#' working Python environment (see `?tabpfn::tab_pfn`); nothing is installed
#' or downloaded by this function. It is slow on a CPU, does not take
#' observation weights, and is limited to 5000 training rows per fit on a CPU.
#' These limits are checked, with clear errors, before any model is fitted
#' (opt-outs through `engine.args$tabpfn`); a message gives the number of
#' TabPFN fits. `second_stage = "crossfit"` or `"none"` cuts them sharply.
#'
#' With `second_stage = "nested"` a meep-path effect stage costs about `K`
#' times (`K` inner cross-fits plus one final fit) of the effect learner.
#' A fitted `"bart"` model is large (of the order of 15 MB); the object
#' survives `saveRDS()`/`readRDS()`.
#'
#' Lists of meep adapters keep the earlier `meep()` call on every roadrunner.
#'
#' @section Engine "mlr3":
#' `learners` is a list with elements `outcome`, `propensity`, `effect`, each
#' an mlr3 `Learner` (including `GraphLearner`) or a learner id. Defaults
#' (needing \pkg{ranger} and \pkg{mlr3learners}) are 500-tree ranger
#' forests. The outcome learner is regression (or classification with
#' probabilities for a binary outcome), the propensity learner is
#' classification with `predict_type = "prob"`, the effect learner is
#' regression. Fresh deep clones are used for every fit. Missing values,
#' factors and weights are passed to the learner untouched; capability
#' pre-checks (`properties`, `feature_types`) give informative errors but
#' are best effort for graph learners. Nothing is imputed, encoded or dropped
#' by this function. Trained mlr3 learners kept in `effect_model` may need
#' marshalling before `saveRDS()`; that is the user's responsibility.
#'
#' @section Reproducibility:
#' Every learner fit is preceded by `set.seed(seed)` (and `seed = seed` for
#' frf), so each fit is reproducible from its training rows and the seed
#' alone, independent of call order, scheme and thread count. Folds do not
#' use R's RNG. Learners that are thread-dependent (for example ranger)
#' may still change with `threads`. On the meep path, `frf`, `bart`
#' (with a seed), `boosted_trees` and `enet` give the same fit for every
#' thread count; `tabpfn` is not promised to. The `seed` and
#' `thread_invariant` columns of `roadrunner::meep_learners()` list this.
#' R's RNG state is restored on exit.
#'
#' @param Y Numeric (or logical) outcome, no missing values. If every value
#'   is 0 or 1 (and both occur) the outcome is treated as binary and the
#'   effect is on the risk-difference scale.
#' @param W Treatment: logical, 0/1 numeric, or a two-level factor or
#'   character vector (first level = control). No missing values.
#' @param X Covariates for the nuisance models: a data.frame or a matrix.
#'   Missing values are allowed and never dropped; factors stay factors;
#'   character columns become factors.
#' @param V Effect covariates for the second stage: `NULL` (all of `X`), a
#'   character vector of names or an integer vector of positions of columns
#'   of `X`, or a data.frame/matrix with `n` rows.
#' @param e Known propensity score: a scalar or a length-`n` vector strictly
#'   inside `(0, 1)`, or `NULL` to estimate it.
#' @param weights `NULL` or non-negative sample weights. They are used by
#'   every model: the outcome models (both arms), the propensity model when
#'   `e` is estimated, the effect model, and the average effect and its
#'   standard error, on every path (forest loop, meep, mlr3). An mlr3
#'   propensity learner must therefore declare support for observation
#'   weights when weights are given and `e` is estimated; on the meep path,
#'   learners that cannot take weights for a fit that would be weighted (for
#'   example `"tabpfn"` and `"plda"` always, `"bart"` for a binary outcome or
#'   an estimated propensity) are rejected before fitting. Agreement with tidyhte under weights has been
#'   checked only with a known propensity.
#' @param clusters `NULL` or a vector (length `n`) of cluster labels; whole
#'   clusters share a fold and enter the standard error as one unit.
#' @param folds A number of folds `K` (default 5) or a length-`n` vector of
#'   fold ids used as given.
#' @param second_stage `"nested"` (default), `"crossfit"` or `"none"`; see
#'   Details.
#' @param engine `"roadrunner"` (default) or `"mlr3"`.
#' @param learners Engine specific; see the engine sections. Roadrunner
#'   engine: `NULL` (forest), a character vector of learner names used for
#'   both stages (`"bart"`, `"boosted_trees"`, `"tabpfn"`, `c("frf", "bart")`
#'   ...), or `list(nuisance = , effect = )`. mlr3 engine: a list of
#'   learners.
#' @param pscore.bounds Length-2 numeric `c(lower, upper)` clipping the
#'   *estimated* propensity (known `e` is never altered); `NULL` for none.
#' @param na.action `"native"` (default) passes missing values to the learner
#'   untouched (an error names roadrunner learners that cannot take them);
#'   `"impute"` is only meaningful for roadrunner learners that cannot take
#'   missing values. Nothing is ever silently dropped or imputed.
#' @param alpha Confidence intervals have level `1 - alpha`.
#' @param seed Single whole number, `|seed| <= 2^53` (at most `2^31 - 1`
#'   for the roadrunner engine, whose learners take 32-bit integers).
#' @param threads `NULL` (learner default) or a positive integer passed to
#'   the learners.
#' @param engine.args roadrunner engine: a list with optional elements
#'   `frf`, `bart`, `boosted_trees`, `enet`, `tabpfn` (extra arguments for
#'   that learner in every fit), `frf_effect`, `bart_effect`,
#'   `boosted_trees_effect`, `tabpfn_effect` (override them for the effect
#'   stage) and `meep` (extra arguments for the `meep()` calls, for example
#'   `ensemble`, `tune`, `calibrate`, `encoding`; note that `tune`,
#'   `calibrate` and `ensemble = "best"` select or fit on all rows'
#'   out-of-fold predictions and outcomes, so they give up strict
#'   out-of-fold nuisances in the same way a stack does). Arguments managed by this
#'   function cannot be set. Names other than `frf`, `frf_effect` and `meep`
#'   need the upgraded `meep()`. Must be empty for the mlr3 engine.
#' @param verbose Report progress with `message()`.
#'
#' @return An object of class `"dr_learner"`, a list with elements `call`,
#'   `meta`, `n`, `K`, `folds`, `clusters`, `weights`, `Y`, `W`, `V`,
#'   `x.names`, `nuisance` (out-of-fold `mu0`, `mu1`, `e` used in the score,
#'   `e.raw`, `e.known`, `n_clipped`, `fold_failures`, `ensemble_weights`
#'   (stack weights on the meep path, else `NULL`), `learner_oof` (on the
#'   meep path a list of the per-learner out-of-fold prediction matrices
#'   `mu0`, `mu1` and `treatment`, else `NULL`) and `learner_cv` (meep's
#'   per-learner cross-validated loss table, else `NULL`)), `scores`, `ate`,
#'   `ate_sample` (when weights were given), `tau` (out-of-fold CATE),
#'   `effect_model`, `timing`, `warnings` and `spec` (the settings needed to
#'   rebuild the effect learner, used by [dr_vimp()] and [dr_omnibus()]). Use
#'   [dr_scores()] to get the scores.
#'
#' @references
#' Kennedy, E. H. (2023). Towards optimal doubly robust estimation of
#' heterogeneous causal effects. *Electronic Journal of Statistics*, 17(2),
#' 3008-3049.
#'
#' @examples
#' set.seed(1)
#' n <- 400
#' X <- data.frame(x1 = rnorm(n), x2 = rnorm(n))
#' W <- rbinom(n, 1, 0.5)
#' Y <- X$x1 + W * (1 + X$x2) + rnorm(n)
#' \donttest{
#' fit <- dr_learner(Y, W, X, e = 0.5, folds = 3, second_stage = "crossfit",
#'                   learners = list(nuisance = "frf", effect = "frf"),
#'                   engine.args = list(frf = list(num.trees = 50)),
#'                   threads = 1)
#' fit
#' head(dr_scores(fit))
#' predict(fit, newdata = X[1:5, ])
#' }
#' \donttest{
#' # bart by name needs a roadrunner whose meep() exports meep_learners()
#' if (requireNamespace("roadrunner", quietly = TRUE) &&
#'     "meep_learners" %in% getNamespaceExports("roadrunner")) {
#'   fit_bart <- dr_learner(Y, W, X, e = 0.5, folds = 3,
#'                          second_stage = "crossfit", learners = "bart",
#'                          threads = 1)
#'   fit_bart$ate
#' }
#' }
#' @export
dr_learner <- function(Y, W, X, V = NULL, e = NULL, weights = NULL,
                       clusters = NULL, folds = 5L,
                       second_stage = c("nested", "crossfit", "none"),
                       engine = c("roadrunner", "mlr3"), learners = NULL,
                       pscore.bounds = c(0.01, 0.99),
                       na.action = c("native", "impute"),
                       alpha = 0.05, seed = 1995, threads = NULL,
                       engine.args = list(), verbose = FALSE) {
  cl <- match.call()
  t_start <- proc.time()[["elapsed"]]
  rng <- .dr_save_rng()
  on.exit(.dr_restore_rng(rng), add = TRUE)
  second_stage <- match.arg(second_stage)
  engine <- match.arg(engine)
  na.action <- match.arg(na.action)
  seed <- .dr_check_seed(seed)
  .dr_check_scalar_args(alpha, threads, verbose)

  # ---- validate and coerce -------------------------------------------------
  if (!(is.numeric(Y) || is.logical(Y)) || length(Y) < 2L) {
    stop("Y must be a numeric (or logical) vector of length >= 2.", call. = FALSE)
  }
  n <- length(Y)
  Y <- as.numeric(Y)
  if (anyNA(Y) || any(!is.finite(Y))) {
    stop("Y has missing or non-finite values (NA/NaN/Inf); outcomes may not be missing.",
         call. = FALSE)
  }
  family <- if (all(Y %in% c(0, 1)) && length(unique(Y)) == 2L) "binomial" else "gaussian"
  W <- .dr_prep_treatment(W, n)
  Xdf <- .dr_prep_covariates(X, n, "X")
  Vdf <- .dr_prep_effect_covariates(V, Xdf, n)
  e_known <- !is.null(e)
  if (e_known) e <- .dr_prep_e(e, n)
  if (!is.null(weights)) .dr_check_weights(weights, n)
  if (!is.null(weights)) weights <- as.numeric(weights)
  if (!is.null(clusters)) {
    if (length(clusters) != n || anyNA(clusters)) {
      stop("clusters must have length n and no missing values.", call. = FALSE)
    }
  }
  pscore.bounds <- .dr_check_bounds(pscore.bounds)
  codes <- .dr_cluster_codes(clusters)

  # ---- folds ---------------------------------------------------------------
  fold_in <- .dr_resolve_folds(folds, n, clusters, codes, seed)
  fold_ids <- fold_in$ids; fd <- fold_in$dense; K <- fold_in$K
  if (second_stage == "nested" && K < 3L) {
    stop("second_stage = \"nested\" requires K >= 3 folds; use second_stage = \"crossfit\" for fewer folds.",
         call. = FALSE)
  }
  chk <- dr_cpp_check_folds(fd, K, W, codes)
  if (chk$n_split_clusters > 0L) {
    stop("folds split a cluster across folds; whole clusters must share one fold.",
         call. = FALSE)
  }
  notes <- new.env(parent = emptyenv())
  notes$msgs <- character()
  ctx <- new.env(parent = emptyenv())
  ctx$notes <- notes
  .dr_check_arms(chk$counts, K, second_stage == "nested", ctx)

  # ---- engine --------------------------------------------------------------
  if (!is.list(engine.args)) stop("engine.args must be a list.", call. = FALSE)
  if (engine == "mlr3" && na.action == "impute") {
    warning("na.action = \"impute\" has no effect with the mlr3 engine; nothing was imputed.",
            call. = FALSE)
  }
  ctx$X <- Xdf; ctx$V <- Vdf; ctx$Y <- Y; ctx$W <- W; ctx$weights <- weights
  ctx$family <- family; ctx$seed <- seed; ctx$threads <- threads
  ctx$na.action <- na.action; ctx$estimating <- !e_known
  ctx$engine.args <- engine.args
  ctx$counts <- chk$counts; ctx$n <- n; ctx$second_stage <- second_stage
  eng <- if (engine == "roadrunner") {
    .dr_engine_roadrunner(ctx, learners)
  } else {
    .dr_engine_mlr3(ctx, learners,
                    need = list(propensity = !e_known, effect = second_stage != "none"))
  }
  msg <- function(...) if (isTRUE(verbose)) message(...)
  all_rows <- seq_len(n)

  # ---- stage 1 -------------------------------------------------------------
  msg(sprintf("dr_learner: stage 1 (%s, %s path), n = %d, K = %d", engine, eng$path, n, K))
  t1 <- proc.time()[["elapsed"]]
  s1 <- eng$stage1(all_rows, fd)
  .dr_check_stage1(s1, n, ctx$estimating)
  if (e_known) {
    e_used <- e; e_raw <- NULL; n_clipped <- 0L
  } else {
    e_raw <- s1$ehat
    cp <- .dr_clip_e(e_raw, pscore.bounds)
    e_used <- cp$e; n_clipped <- cp$n_clipped
    if (n_clipped > 0L) {
      .dr_note(ctx, sprintf("%d estimated propensity score(s) were clipped to [%g, %g].",
                            n_clipped, pscore.bounds[1L], pscore.bounds[2L]))
    }
  }
  if (!is.null(s1$fold_failures)) {
    ff <- s1$fold_failures
    .dr_note(ctx, sprintf("%d learner fit(s) failed on some folds (learner(s): %s; nuisance(s): %s; see $nuisance$fold_failures).",
                          nrow(ff), paste(unique(ff$learner), collapse = ", "),
                          paste(unique(ff$nuisance), collapse = ", ")))
    # a learner that failed on every fold of a nuisance contributes nothing
    ok_fold <- !is.na(suppressWarnings(as.integer(ff$fold)))
    cnt <- tapply(ff$fold[ok_fold], list(ff$learner[ok_fold], ff$nuisance[ok_fold]),
                  function(z) length(unique(z)))
    if (!is.null(cnt)) {
      full <- which(!is.na(cnt) & cnt >= K, arr.ind = TRUE)
      if (nrow(full)) {
        who <- unique(rownames(cnt)[full[, 1L]])
        nus <- unique(colnames(cnt)[full[, 2L]])
        .dr_note(ctx, sprintf("learner(s) %s failed on every fold for nuisance(s) %s and contribute nothing to the ensemble (a stack silently drops them); see $nuisance$fold_failures.",
                              paste(who, collapse = ", "), paste(nus, collapse = ", ")))
      }
    }
  }
  phi <- dr_cpp_pseudo(Y, W, e_used, s1$mu0, s1$mu1)
  if (any(!is.finite(phi))) {
    stop("non-finite pseudo-outcomes; check the nuisance predictions.", call. = FALSE)
  }
  ate <- dr_ate(phi, weights, clusters, alpha)
  ate_sample <- if (!is.null(weights)) dr_ate(phi, NULL, clusters, alpha) else NULL
  t_nuis <- proc.time()[["elapsed"]] - t1

  # ---- stage 2 -------------------------------------------------------------
  tau <- NULL; effect_model <- NULL
  t2 <- proc.time()[["elapsed"]]
  if (second_stage != "none") {
    msg("dr_learner: stage 2 (", second_stage, ")")
    final <- eng$stage2_fit(all_rows, phi, fd, "final")
    effect_model <- list(kind = eng$effect_kind, model = final,
                         template = .dr_template(Vdf))
    tau <- rep(NA_real_, n)
    if (second_stage == "crossfit") {
      oof <- eng$oof_from_final(final)
      if (!is.null(oof)) {
        tau <- .dr_check_pred(oof, n, "effect")
      } else {
        for (k in seq_len(K)) {
          te <- which(fd == k); tr <- which(fd != k)
          m <- eng$stage2_fit(tr, phi[tr], fd[tr], k)
          tau[te] <- eng$stage2_predict(m, .dr_df_rows(Vdf, te))
        }
      }
    } else {
      for (k in seq_len(K)) {
        te <- which(fd == k); tr <- which(fd != k)
        s1k <- eng$stage1(tr, fd[tr])
        .dr_check_stage1(s1k, length(tr), ctx$estimating)
        ek <- if (e_known) e[tr] else .dr_clip_e(s1k$ehat, pscore.bounds)$e
        phik <- dr_cpp_pseudo(Y[tr], W[tr], ek, s1k$mu0, s1k$mu1)
        if (any(!is.finite(phik))) {
          stop(sprintf("non-finite nested pseudo-outcomes in outer fold %d.", k),
               call. = FALSE)
        }
        m <- eng$stage2_fit(tr, phik, fd[tr], k)
        tau[te] <- eng$stage2_predict(m, .dr_df_rows(Vdf, te))
      }
    }
    tau <- .dr_check_pred(tau, n, "effect")
  }
  t_eff <- proc.time()[["elapsed"]] - t2

  # ---- assemble ------------------------------------------------------------
  warns <- notes$msgs
  for (w in warns) warning(w, call. = FALSE)
  rr_v <- tryCatch(as.character(utils::packageVersion("roadrunner")),
                   error = function(e) NA_character_)
  structure(list(
    call = cl,
    meta = list(schema = 1L,
                package_version = as.character(utils::packageVersion("UtopiaPlanitia")),
                engine = engine, path = eng$path, second_stage = second_stage,
                seed = seed, na.action = na.action, pscore.bounds = pscore.bounds,
                propensity = if (e_known) "known" else "estimated",
                outcome_family = family, learners = eng$describe,
                roadrunner_version = rr_v,
                meep_api = if (engine == "roadrunner") eng$meep_api else NA_character_,
                mlr3_version = if (engine == "mlr3")
                  as.character(utils::packageVersion("mlr3")) else NULL,
                threads = threads),
    n = n, K = K, folds = fold_ids, clusters = clusters, weights = weights,
    Y = Y, W = W, V = Vdf, x.names = names(Xdf),
    nuisance = list(mu0 = s1$mu0, mu1 = s1$mu1, e = e_used, e.raw = e_raw,
                    e.known = e_known, n_clipped = n_clipped,
                    fold_failures = s1$fold_failures,
                    ensemble_weights = s1$ensemble_weights,
                    learner_oof = if (is.null(s1$oof_matrix)) NULL else
                      list(mu0 = s1$oof_matrix$mu0, mu1 = s1$oof_matrix$mu1,
                           treatment = s1$oof_matrix$treatment),
                    learner_cv = s1$learner_cv),
    scores = phi, ate = ate, ate_sample = ate_sample, tau = tau,
    effect_model = effect_model,
    timing = c(nuisance = t_nuis, effect = t_eff,
               total = proc.time()[["elapsed"]] - t_start),
    warnings = warns,
    spec = list(engine = engine, learners = learners, engine.args = engine.args,
                na.action = na.action, threads = threads, seed = seed,
                pscore.bounds = pscore.bounds, schema = 1L)
  ), class = "dr_learner")
}

# ---- argument helpers -------------------------------------------------------

.dr_check_scalar_args <- function(alpha, threads, verbose) {
  if (!is.numeric(alpha) || length(alpha) != 1L || !is.finite(alpha) ||
      alpha <= 0 || alpha >= 1) {
    stop("alpha must be a single number in (0, 1).", call. = FALSE)
  }
  if (!is.null(threads) && (!.dr_is_whole(threads) || threads < 1)) {
    stop("threads must be NULL or a positive whole number.", call. = FALSE)
  }
  if (!is.logical(verbose) || length(verbose) != 1L || is.na(verbose)) {
    stop("verbose must be TRUE or FALSE.", call. = FALSE)
  }
  invisible(TRUE)
}

.dr_prep_treatment <- function(W, n) {
  bad <- function() stop("W must be binary (two distinct values, no missing): logical, 0/1, or a two-level factor/character.",
                         call. = FALSE)
  if (length(W) != n) {
    stop(sprintf("W has length %d but Y has length %d.", length(W), n), call. = FALSE)
  }
  if (anyNA(W)) {
    stop("W has missing values; W must be binary with no missing values.", call. = FALSE)
  }
  if (is.logical(W)) {
    out <- as.integer(W)
  } else if (is.numeric(W)) {
    if (!all(W %in% c(0, 1))) bad()
    out <- as.integer(W)
  } else if (is.factor(W)) {
    lv <- levels(droplevels(W))
    if (length(lv) != 2L) bad()
    out <- as.integer(factor(W, levels = lv)) - 1L
  } else if (is.character(W)) {
    lv <- sort(unique(W))
    if (length(lv) != 2L) bad()
    out <- as.integer(factor(W, levels = lv)) - 1L
  } else {
    bad()
  }
  if (length(unique(out)) != 2L) bad()
  out
}

.dr_prep_effect_covariates <- function(V, Xdf, n) {
  if (is.null(V)) return(Xdf)
  if (is.data.frame(V) || is.matrix(V)) return(.dr_prep_covariates(V, n, "V"))
  if (is.character(V)) {
    miss <- setdiff(V, names(Xdf))
    if (length(miss)) {
      stop(sprintf("V names not found in X: %s.", paste(miss, collapse = ", ")),
           call. = FALSE)
    }
    if (anyDuplicated(V)) stop("V names must be unique.", call. = FALSE)
    return(Xdf[, V, drop = FALSE])
  }
  if (is.numeric(V)) {
    if (anyNA(V) || any(V != floor(V)) || any(V < 1) || any(V > ncol(Xdf)) ||
        anyDuplicated(V)) {
      stop("V positions must be unique whole numbers between 1 and ncol(X).",
           call. = FALSE)
    }
    return(Xdf[, as.integer(V), drop = FALSE])
  }
  stop("V must be NULL, column names/positions of X, or a data.frame/matrix.",
       call. = FALSE)
}

.dr_prep_e <- function(e, n) {
  if (!is.numeric(e) || !(length(e) %in% c(1L, n)) || anyNA(e) ||
      any(!is.finite(e))) {
    stop("e must be a numeric scalar or length-n vector with no missing values.",
         call. = FALSE)
  }
  if (any(e <= 0 | e >= 1)) {
    stop("e must lie strictly inside (0, 1).", call. = FALSE)
  }
  if (length(e) == 1L) rep(as.numeric(e), n) else as.numeric(e)
}

.dr_check_bounds <- function(b) {
  if (is.null(b)) return(NULL)
  if (!is.numeric(b) || length(b) != 2L || anyNA(b) || b[1L] < 0 || b[2L] > 1 ||
      b[1L] >= b[2L]) {
    stop("pscore.bounds must be NULL or c(lower, upper) with 0 <= lower < upper <= 1.",
         call. = FALSE)
  }
  as.numeric(b)
}

.dr_clip_e <- function(ehat, bounds) {
  if (is.null(bounds)) {
    if (any(ehat <= 0 | ehat >= 1)) {
      stop("e must lie strictly inside (0, 1): an estimated propensity of exactly 0 or 1 needs pscore.bounds.",
           call. = FALSE)
    }
    return(list(e = ehat, n_clipped = 0L))
  }
  cp <- dr_cpp_clip(ehat, bounds[1L], bounds[2L])
  list(e = cp$e, n_clipped = cp$n_lo + cp$n_hi)
}

.dr_resolve_folds <- function(folds, n, clusters, codes, seed) {
  bad <- function(why) stop(sprintf("folds %s", why), call. = FALSE)
  if (!is.numeric(folds) || anyNA(folds) || any(!is.finite(folds)) ||
      any(folds != floor(folds))) {
    bad("must be a whole number K or an integer vector of fold ids.")
  }
  if (length(folds) == 1L) {
    if (folds < 2) bad("must be at least 2.")
    ids <- dr_folds(n, as.integer(folds), clusters, seed)
  } else {
    if (length(folds) != n) bad("must be a single K or a vector of length n.")
    if (length(unique(folds)) < 2L) bad("must contain at least two distinct ids.")
    ids <- as.integer(folds)
  }
  dense <- .dr_fold_map(ids)
  list(ids = ids, dense = as.integer(dense), K = max(dense))
}

# counts: K x 2 matrix of rows per fold and arm.
.dr_check_arms <- function(counts, K, nested, ctx) {
  tot <- colSums(counts)
  for (a in 0:1) {
    if (tot[a + 1L] < 1L) {
      stop(sprintf("arm %d has no rows; need both treatment arms.", a), call. = FALSE)
    }
  }
  check <- function(train, what) {
    for (a in 0:1) {
      if (train[a + 1L] < 2L) {
        stop(sprintf("arm %d has only %d training row(s) %s (need >= 2); use fewer folds or more data.",
                     a, train[a + 1L], what), call. = FALSE)
      }
    }
    if (any(train < 10L)) {
      .dr_note(ctx, "Some training sets have fewer than 10 rows in a treatment arm; the outcome models may be unreliable.")
    }
  }
  for (k in seq_len(K)) {
    check(tot - counts[k, ], sprintf("when fold %d is held out", k))
    if (nested) {
      for (j in setdiff(seq_len(K), k)) {
        check(tot - counts[k, ] - counts[j, ],
              sprintf("in the nested stage (outer fold %d, inner fold %d)", k, j))
      }
    }
  }
  invisible(TRUE)
}

.dr_check_stage1 <- function(s1, n, estimating) {
  chk <- function(v, nm) {
    if (!is.numeric(v) || length(v) != n || any(!is.finite(v))) {
      ff <- s1$fold_failures
      extra <- if (!is.null(ff) && nrow(ff)) {
        paste0(" Recorded fold failures: ",
               paste(unique(ff$reason), collapse = " | "))
      } else ""
      stop(sprintf("stage 1 returned %d non-finite or missing value(s) for %s.%s",
                   if (is.numeric(v)) sum(!is.finite(v)) + abs(length(v) - n) else n,
                   nm, extra), call. = FALSE)
    }
  }
  chk(s1$mu0, "mu0"); chk(s1$mu1, "mu1")
  if (estimating) chk(s1$ehat, "the propensity score")
  invisible(TRUE)
}
