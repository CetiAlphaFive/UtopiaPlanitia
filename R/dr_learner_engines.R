# Engines for dr_learner(). An engine is a list of closures:
#
#   stage1(rows, fold_ids)
#       Cross-fitted nuisances on the rows `rows` (integer indices into the
#       full data) with fold ids `fold_ids` (same length as `rows`). Returns
#       list(mu0, mu1, ehat, fold_failures); the vectors are aligned with
#       `rows`; `ehat` is NULL when the propensity is known.
#   stage2_fit(rows, phi, fold_ids, fold)
#       Fit the effect model on V[rows, ] with outcome `phi` (aligned with
#       `rows`); `fold` only labels error messages.
#   stage2_predict(model, newV)
#       Numeric CATE predictions for a data.frame of effect covariates.
#   oof_from_final(model)
#       Out-of-fold CATE from the final model when the engine already has it
#       (meep path), else NULL.
#   path, effect_kind, describe
#       Metadata for the object.
#
# The orchestrator in dr_learner.R never looks inside an engine.

.dr_min_roadrunner <- "0.0.0.9085"

# ---- shared helpers ---------------------------------------------------------

.dr_note <- function(ctx, msg) {
  if (!(msg %in% ctx$notes$msgs)) ctx$notes$msgs <- c(ctx$notes$msgs, msg)
  invisible(NULL)
}

.dr_guard <- function(expr, engine, role, id, fold, what) {
  tryCatch(expr, error = function(e) {
    stop(sprintf("%s %s learner '%s' failed on fold %s (%s): %s",
                 engine, role, id, fold, what, conditionMessage(e)),
         call. = FALSE)
  })
}

# Generic direct cross-fit loop (frf and mlr3 engines).
.dr_direct_stage1 <- function(ctx, rows, fold_ids, ops) {
  nr <- length(rows)
  mu0 <- mu1 <- rep(NA_real_, nr)
  ehat <- if (ctx$estimating) rep(NA_real_, nr) else NULL
  Wr <- ctx$W[rows]
  for (k in sort(unique(fold_ids))) {
    te <- which(fold_ids == k)
    tr <- which(fold_ids != k)
    for (arm in 0:1) {
      tr_arm <- rows[tr[Wr[tr] == arm]]
      what <- sprintf("outcome, arm %d", arm)
      m <- .dr_guard(ops$fit_outcome(tr_arm), ops$engine, "outcome",
                     ops$id_outcome, k, what)
      p <- .dr_guard(ops$predict_outcome(m, rows[te]), ops$engine, "outcome",
                     ops$id_outcome, k, what)
      if (arm == 0L) mu0[te] <- p else mu1[te] <- p
    }
    if (ctx$estimating) {
      m <- .dr_guard(ops$fit_propensity(rows[tr]), ops$engine, "propensity",
                     ops$id_propensity, k, "propensity")
      ehat[te] <- .dr_guard(ops$predict_propensity(m, rows[te]), ops$engine,
                            "propensity", ops$id_propensity, k, "propensity")
    }
  }
  list(mu0 = mu0, mu1 = mu1, ehat = ehat, fold_failures = NULL)
}

.dr_df_rows <- function(df, rows) df[rows, , drop = FALSE]

# ---- roadrunner engine ------------------------------------------------------

.dr_check_roadrunner <- function() {
  if (!requireNamespace("roadrunner", quietly = TRUE) ||
      utils::packageVersion("roadrunner") < .dr_min_roadrunner) {
    stop(sprintf("engine = \"roadrunner\" needs the roadrunner package, version >= %s (install with remotes::install_github(\"CetiAlphaFive/roadrunner\")).",
                 .dr_min_roadrunner), call. = FALSE)
  }
  invisible(TRUE)
}

.dr_rr_builtin <- c("ares", "krls", "ols", "logreg", "plda", "bgam")

.dr_frf_protected <- c("x", "y", "formula", "data", "probability",
                       "sample.weights", "case.weights", "classification")
.dr_meep_protected <- c("X", "y", "treatment", "folds", "family",
                        "treatment_family", "arm_models", "weights", "cluster",
                        "seed", "nthreads")

.dr_check_rr_engine_args <- function(engine.args) {
  if (!is.list(engine.args)) {
    stop("engine.args must be a list.", call. = FALSE)
  }
  if (length(engine.args) == 0L) return(invisible(TRUE))
  nm <- names(engine.args)
  allowed <- c("frf", "frf_effect", "meep")
  if (is.null(nm) || any(!nzchar(nm)) || any(!(nm %in% allowed))) {
    stop(sprintf("engine.args for the roadrunner engine may only contain: %s.",
                 paste(allowed, collapse = ", ")), call. = FALSE)
  }
  for (n in nm) {
    a <- engine.args[[n]]
    if (!is.list(a) || (length(a) && (is.null(names(a)) || any(!nzchar(names(a)))))) {
      stop(sprintf("engine.args$%s must be a named list.", n), call. = FALSE)
    }
    prot <- if (n == "meep") .dr_meep_protected else .dr_frf_protected
    bad <- intersect(names(a), prot)
    if (length(bad)) {
      stop(sprintf("engine.args$%s cannot set: %s (managed by dr_learner).",
                   n, paste(bad, collapse = ", ")), call. = FALSE)
    }
  }
  invisible(TRUE)
}

# Resolve the roadrunner `learners` argument to
# list(nuisance = list(kind, spec), effect = list(kind, spec)).
.dr_resolve_rr_learners <- function(learners) {
  keys <- c("nuisance", "effect")
  if (is.null(learners)) learners <- list()
  if (!is.list(learners) || (length(learners) &&
      (is.null(names(learners)) || any(!(names(learners) %in% keys))))) {
    stop(sprintf("learners for the roadrunner engine must be a list with names among: %s.",
                 paste(keys, collapse = ", ")), call. = FALSE)
  }
  one <- function(x, key) {
    if (is.null(x)) return(list(kind = "frf", spec = "frf"))
    if (is.character(x)) {
      if (anyNA(x) || length(x) < 1L) {
        stop(sprintf("learners$%s must not be empty or NA.", key), call. = FALSE)
      }
      x <- unique(x)
      if ("frf" %in% x) {
        if (length(x) > 1L) {
          stop(sprintf("learners$%s: frf runs on its own; use a named adapter list to combine it with other learners.",
                       key), call. = FALSE)
        }
        return(list(kind = "frf", spec = "frf"))
      }
      bad <- setdiff(x, .dr_rr_builtin)
      if (length(bad)) {
        stop(sprintf("learners$%s: unknown roadrunner learner(s) %s; valid values are frf, %s.",
                     key, paste(bad, collapse = ", "),
                     paste(.dr_rr_builtin, collapse = ", ")), call. = FALSE)
      }
      return(list(kind = "meep", spec = x))
    }
    if (is.list(x)) {
      if (length(x) < 1L || is.null(names(x)) || any(!nzchar(names(x)))) {
        stop(sprintf("learners$%s: an adapter list must be fully named.", key),
             call. = FALSE)
      }
      return(list(kind = "meep", spec = x))
    }
    stop(sprintf("learners$%s must be \"frf\", roadrunner learner names, or a named adapter list.",
                 key), call. = FALSE)
  }
  out <- list(nuisance = one(learners$nuisance, "nuisance"),
              effect = one(learners$effect, "effect"))
  # pairing rule for built-in sets (outcome and propensity use the same set)
  pair <- function(spec) {
    if (!is.character(spec)) return(spec)
    b_only <- c("logreg", "plda")
    if ("ols" %in% spec && !any(b_only %in% spec)) spec <- c(spec, "logreg")
    else if (any(b_only %in% spec) && !("ols" %in% spec)) spec <- c(spec, "ols")
    spec
  }
  if (out$nuisance$kind == "meep") out$nuisance$spec <- pair(out$nuisance$spec)
  if (out$effect$kind == "meep" && is.character(out$effect$spec) &&
      !any(c("ares", "krls", "ols", "bgam") %in% out$effect$spec)) {
    out$effect$spec <- c(out$effect$spec, "ols")
  }
  out
}

.dr_describe_rr <- function(r) {
  if (r$kind == "frf") return("roadrunner::frf")
  if (is.character(r$spec)) return(paste0("meep[", paste(r$spec, collapse = "+"), "]"))
  paste0("meep[", paste(names(r$spec), collapse = "+"), "]")
}

# Build the frf call without embedding the data in the stored call.
.dr_frf_fit <- function(ctx, x, y, binomial, w, extra) {
  set.seed(ctx$seed)
  sw <- w
  args <- list(x = quote(x), y = quote(y), num.trees = 500,
               num.threads = ctx$threads, seed = ctx$seed,
               probability = binomial)
  if (!is.null(sw)) args$sample.weights <- quote(sw)
  for (nm in names(extra)) args[nm] <- list(extra[[nm]])
  do.call(roadrunner::frf, args, envir = environment())
}

.dr_frf_predict <- function(model, newdf, binomial) {
  if (inherits(model, "dr_const")) return(rep(model$value, nrow(newdf)))
  if (binomial) {
    p <- roadrunner::predictions(stats::predict(model, data = newdf, type = "prob"))
    as.numeric(p[, "1"])
  } else {
    as.numeric(roadrunner::predictions(stats::predict(model, data = newdf)))
  }
}

.dr_frf_stage1_ops <- function(ctx) {
  binom <- ctx$family == "binomial"
  extra <- ctx$engine.args$frf
  list(
    engine = "roadrunner", id_outcome = "frf", id_propensity = "frf",
    fit_outcome = function(r) {
      w <- if (is.null(ctx$weights)) NULL else ctx$weights[r]
      if (binom) {
        yy <- ctx$Y[r]
        if (length(unique(yy)) < 2L) {
          .dr_note(ctx, "Some training folds contained a single class of the binary outcome; the constant class was predicted for them.")
          return(structure(list(value = yy[1L]), class = "dr_const"))
        }
        y <- factor(yy, levels = c(0, 1))
      } else {
        y <- ctx$Y[r]
      }
      .dr_frf_fit(ctx, .dr_df_rows(ctx$X, r), y, binom, w, extra)
    },
    predict_outcome = function(m, r) .dr_frf_predict(m, .dr_df_rows(ctx$X, r), binom),
    fit_propensity = function(r) {
      w <- NULL  # the propensity is the treatment mechanism: unweighted
      .dr_frf_fit(ctx, .dr_df_rows(ctx$X, r), factor(ctx$W[r], levels = c(0, 1)),
                  TRUE, w, extra)
    },
    predict_propensity = function(m, r) .dr_frf_predict(m, .dr_df_rows(ctx$X, r), TRUE)
  )
}

# ---- meep path ----

.dr_meep_na_guard <- function(ctx, df, spec, what) {
  if (!is.character(spec)) return(invisible(NULL))
  if (ctx$na.action == "native" && anyNA(df)) {
    cols <- names(df)[vapply(df, anyNA, logical(1))]
    stop(sprintf("%s contain missing values (columns: %s) and the roadrunner learner(s) %s cannot take them natively. Use learners = list(nuisance = \"frf\"), an mlr3 engine learner with native missing-value support, or na.action = \"impute\".",
                 what, paste(cols, collapse = ", "), paste(spec, collapse = ", ")),
         call. = FALSE)
  }
  invisible(NULL)
}

# Wrap user adapters so the underlying error messages are recoverable.
.dr_wrap_adapters <- function(spec, rec) {
  lapply(spec, function(a) {
    if (is.list(a) && is.function(a$fit)) {
      f <- a$fit
      a$fit <- function(...) {
        tryCatch(f(...), error = function(e) {
          rec$msgs <- unique(c(rec$msgs, conditionMessage(e)))
          stop(e)
        })
      }
    }
    a
  })
}

.dr_meep_call <- function(ctx, X, y, treatment, folds, spec, family, effect) {
  set.seed(ctx$seed)
  rec <- new.env(parent = emptyenv()); rec$msgs <- character()
  user <- ctx$engine.args$meep
  learners <- if (is.character(spec)) spec else .dr_wrap_adapters(spec, rec)
  args <- list(X = quote(X), y = quote(y), folds = quote(folds),
               learners = quote(learners), family = family,
               tune = "none", calibrate = "none", seed = ctx$seed)
  args$ensemble <- if (length(spec) > 1L) "stack" else "average"
  if (!effect) {
    args$treatment <- quote(treatment)
    args$arm_models <- "always"
    args$treatment_family <- "binomial"
  }
  if (!is.null(ctx$weights_rows)) args$weights <- quote(weights)
  if (!is.null(ctx$threads)) args$nthreads <- ctx$threads
  if (is.character(spec) && ctx$na.action == "impute") args$na.action <- "impute"
  for (nm in names(user)) args[nm] <- list(user[[nm]])
  weights <- ctx$weights_rows
  muffle <- ctx$na.action == "impute" && is.character(spec)
  if (muffle) .dr_note_msg(ctx)
  res <- tryCatch(
    withCallingHandlers(
      do.call(roadrunner::meep, args, envir = environment()),
      warning = function(w) {
        if (muffle && grepl("^Missing values in", conditionMessage(w))) {
          invokeRestart("muffleWarning")
        }
      }),
    error = function(e) {
      msg <- conditionMessage(e)
      extra <- if (length(rec$msgs)) {
        paste0(" Underlying learner error(s): ", paste(rec$msgs, collapse = " | "))
      } else if (is.character(spec)) " (see ?roadrunner::meep)" else ""
      stop(sprintf("roadrunner meep (%s) failed: %s%s",
                   paste(if (is.character(spec)) spec else names(spec), collapse = "+"),
                   msg, extra), call. = FALSE)
    })
  res
}

.dr_note_msg <- function(ctx) {
  if (!isTRUE(ctx$notes$impute_msg)) {
    ctx$notes$impute_msg <- TRUE
    message("na.action = \"impute\": missing values are median/mode imputed inside each learner fit.")
  }
}

.dr_fold_failures_df <- function(ff, nuisance_label) {
  if (is.null(ff) || NROW(ff) == 0L) return(NULL)
  ff <- as.data.frame(ff, stringsAsFactors = FALSE)
  get1 <- function(nms, default) {
    hit <- intersect(nms, names(ff))
    if (length(hit)) as.character(ff[[hit[1L]]]) else rep(default, nrow(ff))
  }
  data.frame(nuisance = get1(c("nuisance", "target"), nuisance_label),
             fold = get1(c("fold", "k"), NA_character_),
             learner = get1(c("learner", "name"), NA_character_),
             reason = get1(c("reason", "message", "error"), NA_character_),
             stringsAsFactors = FALSE)
}

.dr_meep_stage1 <- function(ctx, spec) {
  force(spec)
  function(rows, fold_ids) {
    Xr <- .dr_df_rows(ctx$X, rows)
    .dr_meep_na_guard(ctx, Xr, spec, "The covariates X")
    ctx$weights_rows <- if (is.null(ctx$weights)) NULL else ctx$weights[rows]
    on.exit(ctx$weights_rows <- NULL, add = TRUE)
    fit <- .dr_meep_call(ctx, Xr, ctx$Y[rows], ctx$W[rows],
                         as.integer(fold_ids), spec, ctx$family, effect = FALSE)
    list(mu0 = as.numeric(fit$mu0_hat_oof), mu1 = as.numeric(fit$mu1_hat_oof),
         ehat = if (ctx$estimating) as.numeric(fit$d_hat_oof) else NULL,
         fold_failures = .dr_fold_failures_df(fit$fold_failures, "meep"))
  }
}

.dr_meep_stage2_fit <- function(ctx, spec) {
  force(spec)
  function(rows, phi, fold_ids, fold = "final") {
    Vr <- .dr_df_rows(ctx$V, rows)
    .dr_meep_na_guard(ctx, Vr, spec, "The effect covariates")
    ctx$weights_rows <- if (is.null(ctx$weights)) NULL else ctx$weights[rows]
    on.exit(ctx$weights_rows <- NULL, add = TRUE)
    fit <- .dr_meep_call(ctx, Vr, phi, NULL, as.integer(fold_ids), spec,
                         "gaussian", effect = TRUE)
    # prime the lazily refit full models once, so predict() never has to
    suppressWarnings(stats::predict(fit, newdata = Vr[1L, , drop = FALSE],
                                    nuisance = "outcome"))
    fit
  }
}

# ---- roadrunner engine assembly ----

.dr_engine_roadrunner <- function(ctx, learners) {
  .dr_check_roadrunner()
  .dr_check_rr_engine_args(ctx$engine.args)
  res <- .dr_resolve_rr_learners(learners)
  nu <- res$nuisance; ef <- res$effect
  if (ctx$na.action == "impute" && nu$kind == "frf" && ef$kind == "frf") {
    warning("na.action = \"impute\" has no effect with the frf learner (it handles missing values natively); nothing was imputed.",
            call. = FALSE)
  }

  stage1 <- if (nu$kind == "frf") {
    ops <- .dr_frf_stage1_ops(ctx)
    function(rows, fold_ids) .dr_direct_stage1(ctx, rows, fold_ids, ops)
  } else {
    .dr_meep_stage1(ctx, nu$spec)
  }

  if (ef$kind == "frf") {
    extra <- ctx$engine.args$frf
    ex2 <- ctx$engine.args$frf_effect
    for (nm in names(ex2)) extra[nm] <- list(ex2[[nm]])
    stage2_fit <- function(rows, phi, fold_ids, fold = "final") {
      w <- if (is.null(ctx$weights)) NULL else ctx$weights[rows]
      .dr_guard(.dr_frf_fit(ctx, .dr_df_rows(ctx$V, rows), phi, FALSE, w, extra),
                "roadrunner", "effect", "frf", fold, "effect")
    }
    stage2_predict <- function(model, newV) .dr_frf_predict(model, newV, FALSE)
    oof_from_final <- function(model) NULL
  } else {
    stage2_fit <- .dr_meep_stage2_fit(ctx, ef$spec)
    stage2_predict <- function(model, newV) {
      as.numeric(stats::predict(model, newdata = newV, nuisance = "outcome"))
    }
    oof_from_final <- function(model) as.numeric(model$y_hat_oof)
  }
  list(stage1 = stage1, stage2_fit = stage2_fit, stage2_predict = stage2_predict,
       oof_from_final = oof_from_final,
       path = if (nu$kind == "frf") "direct" else "meep",
       effect_kind = ef$kind,
       describe = list(nuisance = .dr_describe_rr(nu), effect = .dr_describe_rr(ef)))
}

# ---- mlr3 engine ------------------------------------------------------------

.dr_mlr3_feature_map <- c(numeric = "numeric", integer = "integer",
                          logical = "logical", factor = "factor",
                          ordered = "ordered")

.dr_col_feature_type <- function(z) {
  if (is.ordered(z)) "ordered" else if (is.factor(z)) "factor"
  else if (is.logical(z)) "logical" else if (is.integer(z)) "integer" else "numeric"
}

.dr_mlr3_default_learner <- function(role, type) {
  if (!requireNamespace("mlr3learners", quietly = TRUE) ||
      !requireNamespace("ranger", quietly = TRUE)) {
    stop(sprintf("engine = \"mlr3\": learners$%s was not supplied and the default (ranger via mlr3learners) is not installed; supply learners$%s.",
                 role, role), call. = FALSE)
  }
  mlr3::lrn(paste0(type, ".ranger"), num.trees = 500)
}

.dr_mlr3_resolve <- function(x, role, type_ok, ctx, df, need_prob) {
  if (is.character(x) && length(x) == 1L) x <- mlr3::lrn(x)
  if (!inherits(x, "Learner")) {
    stop(sprintf("engine = \"mlr3\": learners$%s must be an mlr3 Learner (or GraphLearner) or a learner id string.",
                 role), call. = FALSE)
  }
  if (!(x$task_type %in% type_ok)) {
    stop(sprintf("engine = \"mlr3\": learners$%s ('%s') has task type '%s'; expected %s.",
                 role, x$id, x$task_type, paste(type_ok, collapse = " or ")),
         call. = FALSE)
  }
  lr <- x$clone(deep = TRUE)
  if (need_prob || (lr$task_type == "classif")) {
    if (lr$task_type != "classif") {
      stop(sprintf("engine = \"mlr3\": learners$%s ('%s') must be a classification learner with predict_type = \"prob\" (task type is '%s').",
                   role, x$id, lr$task_type), call. = FALSE)
    }
    if (!identical(lr$predict_type, "prob")) {
      if ("prob" %in% lr$predict_types) {
        lr$predict_type <- "prob"
      } else {
        stop(sprintf("engine = \"mlr3\": learners$%s ('%s') does not support predict_type = \"prob\".",
                     role, x$id), call. = FALSE)
      }
    }
  }
  # capability pre-checks (best effort for graph learners)
  props <- lr$properties
  na_cols <- names(df)[vapply(df, anyNA, logical(1))]
  if (length(na_cols) && !("missings" %in% props)) {
    stop(sprintf("engine = \"mlr3\": learners$%s ('%s') cannot handle missing values (columns: %s). Use a learner with native missing-value support or an mlr3pipelines imputation graph (e.g. mlr3pipelines::po(\"imputemedian\") %%>>%% learner).",
                 role, x$id, paste(na_cols, collapse = ", ")), call. = FALSE)
  }
  ft <- vapply(df, .dr_col_feature_type, character(1))
  bad <- names(df)[!(ft %in% lr$feature_types)]
  if (length(bad)) {
    stop(sprintf("engine = \"mlr3\": learners$%s ('%s') does not support the feature type of column(s): %s (types: %s). Encode them with mlr3pipelines::po(\"encode\") or po(\"imputemedian\").",
                 role, x$id, paste(bad, collapse = ", "),
                 paste(unique(ft[names(df) %in% bad]), collapse = ", ")),
         call. = FALSE)
  }
  if (!is.null(ctx$weights) && !("weights" %in% props)) {
    stop(sprintf("engine = \"mlr3\": learners$%s ('%s') does not support observation weights, but weights were supplied.",
                 role, x$id), call. = FALSE)
  }
  lr
}

.dr_mlr3_clone <- function(ctx, learner) {
  lr <- learner$clone(deep = TRUE)
  if (!is.null(ctx$threads)) mlr3::set_threads(lr, ctx$threads)
  lr
}

.dr_mlr3_weight_role <- function(task) {
  roles <- mlr3::mlr_reflections$task_col_roles[[task$task_type]]
  if ("weights_learner" %in% roles) "weights_learner" else "weight"
}

.dr_mlr3_task <- function(ctx, df, target, type, weights = NULL, id = "dr") {
  if (!is.null(weights)) df$.dr_wt <- weights
  task <- if (type == "classif") {
    mlr3::TaskClassif$new(id = id, backend = df, target = target, positive = "1")
  } else {
    mlr3::TaskRegr$new(id = id, backend = df, target = target)
  }
  if (!is.null(weights)) task$set_col_roles(".dr_wt", roles = .dr_mlr3_weight_role(task))
  task
}

.dr_check_pred <- function(p, n, what) {
  if (!is.numeric(p) || length(p) != n || any(!is.finite(p))) {
    stop(sprintf("%s: predictions must be finite numeric of length %d (got %d non-finite).",
                 what, n, sum(!is.finite(p))), call. = FALSE)
  }
  as.numeric(p)
}

.dr_engine_mlr3 <- function(ctx, learners, need) {
  if (!requireNamespace("mlr3", quietly = TRUE) ||
      utils::packageVersion("mlr3") < "1.0.0") {
    stop("engine = \"mlr3\" needs the mlr3 package (>= 1.0.0): install.packages(\"mlr3\").",
         call. = FALSE)
  }
  if (length(ctx$engine.args)) {
    stop("engine.args must be empty for the mlr3 engine (configure the learners directly).",
         call. = FALSE)
  }
  keys <- c("outcome", "propensity", "effect")
  if (is.null(learners)) learners <- list()
  if (!is.list(learners) || inherits(learners, "Learner") ||
      (length(learners) && (is.null(names(learners)) ||
                            any(!(names(learners) %in% keys))))) {
    stop(sprintf("learners for the mlr3 engine must be a list with names among: %s.",
                 paste(keys, collapse = ", ")), call. = FALSE)
  }
  binom <- ctx$family == "binomial"
  get <- function(role, type) {
    if (is.null(learners[[role]])) .dr_mlr3_default_learner(role, type) else learners[[role]]
  }
  wX <- ctx$weights
  df_x <- ctx$X
  out_l <- get("outcome", "regr")
  out_l <- .dr_mlr3_resolve(out_l, "outcome", if (binom) c("regr", "classif") else "regr",
                            ctx, df_x, FALSE)
  out_type <- out_l$task_type
  prop_l <- NULL
  if (need$propensity) {
    prop_l <- .dr_mlr3_resolve(get("propensity", "classif"), "propensity", "classif",
                               ctx, df_x, TRUE)
  }
  eff_l <- NULL
  if (need$effect) {
    eff_l <- .dr_mlr3_resolve(get("effect", "regr"), "effect", "regr", ctx, ctx$V, FALSE)
  }

  # tasks are built once (full data: identical factor levels in every fold)
  dfo <- df_x
  dfo$.dr_y <- if (out_type == "classif") factor(ctx$Y, levels = c(0, 1), labels = c("0", "1")) else ctx$Y
  task_o <- .dr_mlr3_task(ctx, dfo, ".dr_y", out_type, wX, "dr_outcome")
  task_p <- NULL
  if (need$propensity) {
    dfp <- df_x
    dfp$.dr_w <- factor(ctx$W, levels = c(0, 1), labels = c("0", "1"))
    task_p <- .dr_mlr3_task(ctx, dfp, ".dr_w", "classif", NULL, "dr_propensity")
  }

  ops <- list(
    engine = "mlr3", id_outcome = out_l$id, id_propensity = if (!is.null(prop_l)) prop_l$id else NA,
    fit_outcome = function(r) {
      lr <- .dr_mlr3_clone(ctx, out_l); set.seed(ctx$seed)
      lr$train(task_o, row_ids = r); lr
    },
    predict_outcome = function(m, r) {
      pr <- m$predict(task_o, row_ids = r)
      p <- if (out_type == "classif") pr$prob[, "1"] else pr$response
      .dr_check_pred(p, length(r), "outcome")
    },
    fit_propensity = function(r) {
      lr <- .dr_mlr3_clone(ctx, prop_l); set.seed(ctx$seed)
      lr$train(task_p, row_ids = r); lr
    },
    predict_propensity = function(m, r) {
      .dr_check_pred(m$predict(task_p, row_ids = r)$prob[, "1"], length(r), "propensity")
    }
  )
  stage1 <- function(rows, fold_ids) .dr_direct_stage1(ctx, rows, fold_ids, ops)

  stage2_fit <- function(rows, phi, fold_ids, fold = "final") {
    if (is.null(eff_l)) stop("internal: no effect learner", call. = FALSE)
    .dr_guard({
      d <- .dr_df_rows(ctx$V, rows); d$.dr_y <- phi
      tk <- .dr_mlr3_task(ctx, d, ".dr_y", "regr",
                          if (is.null(ctx$weights)) NULL else ctx$weights[rows],
                          "dr_effect")
      lr <- .dr_mlr3_clone(ctx, eff_l); set.seed(ctx$seed)
      lr$train(tk); lr
    }, "mlr3", "effect", eff_l$id, fold, "effect")
  }
  stage2_predict <- function(model, newV) {
    .dr_check_pred(model$predict_newdata(newV)$response, nrow(newV), "effect")
  }
  list(stage1 = stage1, stage2_fit = stage2_fit, stage2_predict = stage2_predict,
       oof_from_final = function(model) NULL, path = "mlr3", effect_kind = "mlr3",
       describe = list(nuisance = paste0(out_l$id,
                                         if (!is.null(prop_l)) paste0(" / ", prop_l$id) else ""),
                       effect = if (!is.null(eff_l)) eff_l$id else NA_character_))
}
