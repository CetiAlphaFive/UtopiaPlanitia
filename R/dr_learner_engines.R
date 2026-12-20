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

# Feature detection (never by version string): the upgraded meep() exports its
# capability table and has a `nuisances` argument. The objects are looked up
# at run time so nothing here refers to a name that only the newer roadrunner
# has.
.dr_rr_new_meep <- function() {
  requireNamespace("roadrunner", quietly = TRUE) &&
    "meep_learners" %in% getNamespaceExports("roadrunner") &&
    "nuisances" %in% names(formals(getExportedValue("roadrunner", "meep")))
}

.dr_rr_table <- function() {
  getExportedValue("roadrunner", "meep_learners")()
}

# The capability table, fetched at most once per dr_learner() call.
.dr_tab <- function(ctx) {
  if (is.null(ctx$rr_tab)) ctx$rr_tab <- .dr_rr_table()
  ctx$rr_tab
}

.dr_rr_builtin <- c("ares", "krls", "ols", "logreg", "plda", "bgam")
.dr_rr_by_name <- c("frf", "bart", "boosted_trees", "enet", "tabpfn")
.dr_rr_new_version <- "0.0.0.9089"
.dr_tabpfn_cpu_limit <- 5000L
.dr_seed_limit <- 2147483647

.dr_frf_protected <- c("x", "y", "formula", "data", "probability",
                       "sample.weights", "case.weights", "classification")
.dr_meep_protected <- c("X", "y", "treatment", "folds", "family",
                        "treatment_family", "arm_models", "weights", "cluster",
                        "seed", "nthreads")
.dr_meep_protected_new <- c(.dr_meep_protected, "learners", "extra.learners",
                            "nuisances", "final_fit", "na.action",
                            paste0(.dr_rr_by_name, "_args"))
.dr_learner_protected <- list(
  frf = .dr_frf_protected, frf_effect = .dr_frf_protected,
  bart = c("x", "y", "family", "weights"),
  bart_effect = c("x", "y", "family", "weights"),
  boosted_trees = c("x", "y", "loss_function", "weights"),
  boosted_trees_effect = c("x", "y", "loss_function", "weights"),
  enet = c("x", "y", "weights"),
  tabpfn = c("x", "y"), tabpfn_effect = c("x", "y"))

.dr_needs_new_msg <- function(what) {
  sprintf("%s needs a roadrunner whose meep() exports meep_learners() (version %s or later); the installed roadrunner is %s, which offers only frf (alone), %s.",
          what, .dr_rr_new_version, as.character(utils::packageVersion("roadrunner")),
          paste(.dr_rr_builtin, collapse = ", "))
}

.dr_check_rr_engine_args <- function(engine.args, rr_new) {
  if (!is.list(engine.args)) {
    stop("engine.args must be a list.", call. = FALSE)
  }
  if (length(engine.args) == 0L) return(invisible(TRUE))
  nm <- names(engine.args)
  allowed <- c("frf", "frf_effect", "meep")
  if (rr_new) allowed <- c(names(.dr_learner_protected), "meep")
  if (is.null(nm) || any(!nzchar(nm))) {
    stop(sprintf("engine.args for the roadrunner engine may only contain: %s.",
                 paste(allowed, collapse = ", ")), call. = FALSE)
  }
  new_only <- setdiff(c(names(.dr_learner_protected), "meep"), c("frf", "frf_effect", "meep"))
  if (!rr_new && any(nm %in% new_only)) {
    stop(.dr_needs_new_msg(sprintf("engine.args$%s", paste(intersect(nm, new_only), collapse = ", engine.args$"))),
         call. = FALSE)
  }
  if (any(!(nm %in% allowed))) {
    stop(sprintf("engine.args for the roadrunner engine may only contain: %s.",
                 paste(allowed, collapse = ", ")), call. = FALSE)
  }
  for (n in nm) {
    a <- engine.args[[n]]
    if (!is.list(a) || (length(a) && (is.null(names(a)) || any(!nzchar(names(a)))))) {
      stop(sprintf("engine.args$%s must be a named list.", n), call. = FALSE)
    }
    prot <- if (n == "meep") {
      if (rr_new) .dr_meep_protected_new else .dr_meep_protected
    } else .dr_learner_protected[[n]]
    bad <- intersect(names(a), prot)
    if (length(bad)) {
      stop(sprintf("engine.args$%s cannot set: %s (managed by dr_learner).",
                   n, paste(bad, collapse = ", ")), call. = FALSE)
    }
  }
  invisible(TRUE)
}

# ---- learner resolution -----------------------------------------------------

# One stage descriptor:
#   kind    "frf" (direct fold loop) or "meep"
#   api     "direct", "legacy" (run-1 meep() call) or "nuisances" (new meep())
#   spec    tokens (character) or a named adapter list
#   tokens  character vector of tokens, or NULL for adapter lists
.dr_stage <- function(kind, api, spec) {
  list(kind = kind, api = api, spec = spec,
       tokens = if (is.character(spec) && kind == "meep") spec else NULL)
}

# Validate the tokens of one stage against the capability table (new build).
.dr_resolve_tokens_new <- function(ctx, x, key) {
  tab <- .dr_tab(ctx)
  valid <- tab$learner[tab$channel == "learners"]
  bad <- setdiff(x, valid)
  if (length(bad)) {
    extra <- intersect(bad, tab$learner[tab$channel == "extra.learners"])
    msg <- sprintf("learners$%s: unknown roadrunner learner(s) %s; valid values are %s.",
                   key, paste(bad, collapse = ", "), paste(valid, collapse = ", "))
    if (length(extra)) {
      msg <- paste0(msg, sprintf(" (%s: these meep extra learners are not exposed by dr_learner(); use \"frf\" (roadrunner's forest) or engine = \"mlr3\" with ranger.)",
                                 paste(extra, collapse = ", ")))
    }
    stop(msg, call. = FALSE)
  }
  miss <- x[!tab$installed[match(x, tab$learner)]]
  if (length(miss)) {
    l1 <- miss[1L]
    pkg <- tab$package[match(l1, tab$learner)]
    how <- if (identical(l1, "tabpfn")) {
      "install.packages(\"tabpfn\") and a working Python environment, see ?tabpfn::tab_pfn"
    } else if (!is.na(pkg)) {
      sprintf("install.packages(\"%s\")", pkg)
    } else "see ?roadrunner::meep"
    stop(sprintf("learners$%s: roadrunner learner '%s' is not available (%s is not installed): %s.",
                 key, l1, if (is.na(pkg)) "a required package" else paste0("package ", pkg), how),
         call. = FALSE)
  }
  invisible(TRUE)
}

# Resolve the roadrunner `learners` argument to list(nuisance = stage, effect = stage).
.dr_resolve_rr_learners <- function(ctx, learners) {
  keys <- c("nuisance", "effect")
  rr_new <- ctx$rr_new
  shorthand <- is.character(learners) && is.null(names(learners))
  if (shorthand) {
    if (length(learners) < 1L || anyNA(learners)) {
      stop("learners must not be empty or NA.", call. = FALSE)
    }
    learners <- list(nuisance = learners, effect = learners)
  }
  if (is.null(learners)) learners <- list()
  if (!is.list(learners) || (length(learners) &&
      (is.null(names(learners)) || any(!(names(learners) %in% keys))))) {
    stop(sprintf("learners for the roadrunner engine must be a list with names among: %s (or a bare character vector of roadrunner learner names).",
                 paste(keys, collapse = ", ")), call. = FALSE)
  }
  one <- function(x, key) {
    if (is.null(x)) return(.dr_stage("frf", "direct", "frf"))
    if (is.character(x)) {
      if (anyNA(x) || length(x) < 1L) {
        stop(sprintf("learners$%s must not be empty or NA.", key), call. = FALSE)
      }
      x <- unique(x)
      if (identical(x, "frf")) return(.dr_stage("frf", "direct", "frf"))
      if (!rr_new) {
        if ("frf" %in% x) {
          stop(sprintf("learners$%s: frf runs on its own with the installed roadrunner (%s); '%s' cannot be combined with it. %s",
                       key, as.character(utils::packageVersion("roadrunner")),
                       paste(setdiff(x, "frf"), collapse = "', '"),
                       .dr_needs_new_msg("A combination that includes frf with other learner names")),
               call. = FALSE)
        }
        bad <- setdiff(x, .dr_rr_builtin)
        if (length(bad)) {
          stop(sprintf("learners$%s: roadrunner learner(s) %s are not available. %s",
                       key, paste(bad, collapse = ", "),
                       .dr_needs_new_msg("Any learner name other than frf (alone) and the six listed")),
               call. = FALSE)
        }
        return(.dr_stage("meep", "legacy", x))
      }
      .dr_resolve_tokens_new(ctx, x, key)
      return(.dr_stage("meep", "nuisances", x))
    }
    if (is.list(x)) {
      if (length(x) < 1L || is.null(names(x)) || any(!nzchar(names(x)))) {
        stop(sprintf("learners$%s: an adapter list must be fully named.", key),
             call. = FALSE)
      }
      # adapter lists keep run 1's meep() call on both roadrunner builds
      return(.dr_stage("meep", "legacy", x))
    }
    stop(sprintf("learners$%s must be \"frf\", roadrunner learner names, or a named adapter list.",
                 key), call. = FALSE)
  }
  out <- list(nuisance = one(learners$nuisance, "nuisance"),
              effect = one(learners$effect, "effect"))

  legacy_only <- function(st) !is.null(st$tokens) && all(st$tokens %in% .dr_rr_builtin)
  # pairing rule for sets of built-in names (outcome and propensity share the set)
  nu <- out$nuisance; ef <- out$effect
  if (!is.null(nu$tokens) && legacy_only(nu)) {
    sp <- nu$tokens; b_only <- c("logreg", "plda")
    if ("ols" %in% sp && !any(b_only %in% sp)) sp <- c(sp, "logreg")
    else if (any(b_only %in% sp) && !("ols" %in% sp)) sp <- c(sp, "ols")
    out$nuisance$spec <- out$nuisance$tokens <- sp
  }
  if (!is.null(ef$tokens) && legacy_only(ef) &&
      !any(c("ares", "krls", "ols", "bgam") %in% ef$tokens)) {
    out$effect$spec <- out$effect$tokens <- c(ef$tokens, "ols")
  }
  # sets with other names: no appending, check coverage from the table
  if (rr_new) {
    cover <- function(st, col, role, key, hint = "") {
      if (is.null(st$tokens) || legacy_only(st)) return(invisible(NULL))
      tab <- .dr_tab(ctx)  # fetched only when by-name tokens need it
      ok <- tab[[col]][match(st$tokens, tab$learner)]
      if (!any(ok)) {
        can <- tab$learner[tab$channel == "learners" & tab[[col]]]
        stop(sprintf("learners$%s: none of %s can fit a %s target (%s); learners that can: %s.%s",
                     key, paste(st$tokens, collapse = ", "),
                     if (col == "gaussian") "continuous" else "binary", role,
                     paste(can, collapse = ", "), hint), call. = FALSE)
      }
    }
    cover(out$nuisance, ctx$family, "outcome", "nuisance")
    if (ctx$estimating) cover(out$nuisance, "binomial", "propensity", "nuisance")
    if (ctx$second_stage != "none") {
      cover(out$effect, "gaussian", "effect", "effect",
            if (shorthand) " Pass learners = list(nuisance = ..., effect = ...) to choose the stages separately." else "")
    }
  }
  out
}

.dr_describe_rr <- function(r) {
  if (r$kind == "frf") return("roadrunner::frf")
  if (is.character(r$spec)) return(paste0("meep[", paste(r$spec, collapse = "+"), "]"))
  paste0("meep[", paste(names(r$spec), collapse = "+"), "]")
}

# ---- pre-checks (before any fitting) ----------------------------------------

# Learners of a character set that cannot take missing values.
.dr_nonnative <- function(ctx, st) {
  if (is.null(st$tokens)) return(character())
  if (!ctx$rr_new) return(st$tokens)
  tab <- .dr_tab(ctx)
  st$tokens[!tab$na_native[match(st$tokens, tab$learner)]]
}

.dr_native_names <- function(ctx) {
  if (!ctx$rr_new) return("frf")
  tab <- .dr_tab(ctx)
  tab$learner[tab$channel == "learners" & tab$na_native]
}

.dr_rr_na_precheck <- function(ctx, st, df, what) {
  nn <- .dr_nonnative(ctx, st)
  if (ctx$na.action == "native" && length(nn) && anyNA(df)) {
    cols <- names(df)[vapply(df, anyNA, logical(1))]
    stop(sprintf("%s contain missing values (columns: %s) and the roadrunner learner(s) %s cannot take them natively. Use a learner that takes them natively (the capability table reports na_native = TRUE for: %s), an mlr3 engine learner with native missing-value support, or na.action = \"impute\".",
                 what, paste(cols, collapse = ", "), paste(nn, collapse = ", "),
                 paste(.dr_native_names(ctx), collapse = ", ")), call. = FALSE)
  }
  invisible(NULL)
}

.dr_rr_weight_precheck <- function(ctx, nu, ef) {
  if (is.null(ctx$weights) || !ctx$rr_new) return(invisible(NULL))
  if (is.null(nu$tokens) && is.null(ef$tokens)) return(invisible(NULL))
  tab <- .dr_tab(ctx)
  stages <- list(nuisance = nu, effect = ef)
  if (ctx$second_stage == "none") stages$effect <- NULL
  for (key in names(stages)) {
    st <- stages[[key]]
    if (is.null(st$tokens)) next
    idx <- match(st$tokens, tab$learner)
    none <- st$tokens[!tab$weights_gaussian[idx] & !tab$weights_binomial[idx]]
    if (length(none)) {
      stop(sprintf("learners$%s: '%s' does not support observation weights; drop it or call dr_learner() without weights.",
                   key, none[1L]), call. = FALSE)
    }
  }
  fits <- list(list(key = "nuisance", st = nu, role = "outcome", fam = ctx$family))
  if (ctx$estimating) {
    fits[[length(fits) + 1L]] <- list(key = "nuisance", st = nu, role = "propensity", fam = "binomial")
  }
  if (ctx$second_stage != "none") {
    fits[[length(fits) + 1L]] <- list(key = "effect", st = ef, role = "effect", fam = "gaussian")
  }
  for (f in fits) {
    if (is.null(f$st$tokens)) next
    other <- if (f$fam == "gaussian") "binomial" else "gaussian"
    fam_txt <- function(x) if (x == "gaussian") "continuous" else "binary"
    for (l in f$st$tokens) {
      i <- match(l, tab$learner)
      if (isTRUE(tab[[f$fam]][i]) && !isTRUE(tab[[paste0("weights_", f$fam)]][i])) {
        lead <- if (isTRUE(tab[[paste0("weights_", other)]][i])) {
          sprintf("'%s' accepts weights only for %s targets", l, fam_txt(other))
        } else sprintf("'%s' does not support observation weights", l)
        remedy <- if (f$role == "propensity") {
          sprintf("supply e, drop weights, or drop '%s'", l)
        } else sprintf("drop weights or drop '%s'", l)
        stop(sprintf("learners$%s: %s; the %s (%s) would be weighted: %s.",
                     f$key, lead, f$role, fam_txt(f$fam), remedy), call. = FALSE)
      }
    }
  }
  invisible(NULL)
}

# TabPFN arguments for one stage, with the effect override applied.
.dr_tabpfn_args <- function(ctx, effect) {
  a <- ctx$engine.args$tabpfn
  if (effect) {
    b <- ctx$engine.args$tabpfn_effect
    for (k in names(b)) a[k] <- list(b[[k]])
  }
  a
}

.dr_tabpfn_limit_waived <- function(a) {
  if (is.null(a)) return(FALSE)
  ctl <- a$control
  if (isTRUE(a$ignore_pretraining_limits) ||
      (is.list(ctl) && isTRUE(ctl$ignore_pretraining_limits))) return(TRUE)
  tl <- a$training_set_limit
  if (is.numeric(tl) && length(tl) == 1L && is.finite(tl) &&
      tl <= .dr_tabpfn_cpu_limit) return(TRUE)
  dev <- if (is.list(ctl)) ctl$device else NULL
  is.character(dev) && length(dev) == 1L && !(dev %in% c("cpu", "auto"))
}

.dr_rr_tabpfn_precheck <- function(ctx, nu, ef) {
  in_nu <- "tabpfn" %in% nu$tokens
  in_ef <- ctx$second_stage != "none" && "tabpfn" %in% ef$tokens
  if (!in_nu && !in_ef) return(invisible(NULL))
  counts <- ctx$counts; n <- ctx$n; K <- nrow(counts)
  if (in_nu && !.dr_tabpfn_limit_waived(.dr_tabpfn_args(ctx, FALSE))) {
    tot <- colSums(counts)
    big <- if (ctx$estimating) max(n - rowSums(counts)) else {
      max(sweep(-counts, 2L, tot, "+"))
    }
    if (big > .dr_tabpfn_cpu_limit) .dr_tabpfn_limit_error(big)
  }
  if (in_ef && !.dr_tabpfn_limit_waived(.dr_tabpfn_args(ctx, TRUE))) {
    if (n > .dr_tabpfn_cpu_limit) .dr_tabpfn_limit_error(n)
  }
  est <- as.integer(ctx$estimating)
  N <- 0
  if (in_nu) {
    N <- N + K * (2 + est)
    if (ctx$second_stage == "nested") N <- N + K * (K - 1) * (2 + est)
  }
  if (in_ef) {
    N <- N + if (ctx$second_stage == "nested") K * K + (K + 1) else K + 1
  }
  message(sprintf("tabpfn: about %d TabPFN fits%s (slow without a GPU); consider %sfewer rows or folds.",
                  as.integer(N),
                  if (ctx$second_stage == "nested") " in the nested second stage" else "",
                  if (ctx$second_stage == "nested") "second_stage = \"crossfit\" or \"none\", " else ""))
  invisible(NULL)
}

.dr_tabpfn_limit_error <- function(N) {
  stop(sprintf("tabpfn would fit on up to %d training rows but the CPU limit is %d rows. Use fewer rows, another learner, or opt out with engine.args$tabpfn = list(training_set_limit = <= %d) or list(control = tabpfn::control_tab_pfn(ignore_pretraining_limits = TRUE)).",
               as.integer(N), .dr_tabpfn_cpu_limit, .dr_tabpfn_cpu_limit),
       call. = FALSE)
}

# ---- frf direct loop --------------------------------------------------------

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
      # the propensity model is weighted like the outcome and effect models
      w <- if (is.null(ctx$weights)) NULL else ctx$weights[r]
      .dr_frf_fit(ctx, .dr_df_rows(ctx$X, r), factor(ctx$W[r], levels = c(0, 1)),
                  TRUE, w, extra)
    },
    predict_propensity = function(m, r) .dr_frf_predict(m, .dr_df_rows(ctx$X, r), TRUE)
  )
}

# ---- meep path ----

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

.dr_meep_label <- function(st) {
  paste(if (is.character(st$spec)) st$spec else names(st$spec), collapse = "+")
}

# Run a meep() call with the shared error wrapper and warning muffling.
.dr_meep_run <- function(args, st, rec, muffle, env) {
  tryCatch(
    withCallingHandlers(
      do.call(roadrunner::meep, args, envir = env),
      warning = function(w) {
        if (muffle && grepl("^Missing values in", conditionMessage(w))) {
          invokeRestart("muffleWarning")
        }
      }),
    error = function(e) {
      msg <- conditionMessage(e)
      extra <- if (length(rec$msgs)) {
        paste0(" Underlying learner error(s): ", paste(rec$msgs, collapse = " | "))
      } else if (is.character(st$spec) && !grepl("Learner messages:", msg, fixed = TRUE)) {
        " (see ?roadrunner::meep)"
      } else ""
      stop(sprintf("roadrunner meep (%s) failed: %s%s", .dr_meep_label(st), msg, extra),
           call. = FALSE)
    })
}

# Run 1's meep() call (legacy names on roadrunner 0.0.0.9085, adapter lists on
# both builds). Every call argument exists in 0.0.0.9085's meep().
.dr_meep_call <- function(ctx, st, X, y, treatment, folds, family, effect) {
  set.seed(ctx$seed)
  spec <- st$spec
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
  .dr_meep_run(args, st, rec, muffle, environment())
}

# Per-learner argument lists (`<name>_args`) for the learners of one stage.
.dr_rr_learner_args <- function(ctx, tokens, effect) {
  ea <- ctx$engine.args
  out <- list()
  for (nm in intersect(tokens, .dr_rr_by_name)) {
    a <- ea[[nm]]
    if (effect) {
      b <- ea[[paste0(nm, "_effect")]]
      for (k in names(b)) a[k] <- list(b[[k]])
    }
    if (identical(nm, "frf") && is.null(a[["num.trees"]])) a[["num.trees"]] <- 500
    if (length(a)) out[[paste0(nm, "_args")]] <- a
  }
  out
}

# The upgraded meep() call: only the nuisances needed, plain cross-fitted
# predictions (no tuning, no calibration unless engine.args$meep asks).
.dr_meep_call_new <- function(ctx, st, X, y, treatment, folds, family, effect) {
  set.seed(ctx$seed)
  tokens <- st$tokens
  user <- ctx$engine.args$meep
  want <- if (effect) NULL else {
    if (ctx$estimating) c("treatment", "mu0", "mu1") else c("mu0", "mu1")
  }
  args <- list(X = quote(X), y = quote(y), folds = quote(folds),
               learners = tokens, family = family,
               tune = "none", calibrate = "none", seed = ctx$seed)
  args$ensemble <- if (length(tokens) > 1L) "stack" else "average"
  if (effect) {
    args$final_fit <- "eager"
  } else {
    args$treatment <- quote(treatment)
    args$nuisances <- want
    args$arm_models <- "always"
    args$treatment_family <- "binomial"
  }
  if (!is.null(ctx$weights_rows)) args$weights <- quote(weights)
  if (!is.null(ctx$threads)) args$nthreads <- ctx$threads
  if (isTRUE(st$impute)) args$na.action <- "impute"
  for (nm in names(user)) args[nm] <- list(user[[nm]])
  la <- .dr_rr_learner_args(ctx, tokens, effect)
  for (nm in names(la)) args[nm] <- list(la[[nm]])
  weights <- ctx$weights_rows
  rec <- new.env(parent = emptyenv()); rec$msgs <- character()
  fit <- .dr_meep_run(args, st, rec, isTRUE(st$impute), environment())
  if (!effect && !setequal(fit$nuisances, want)) {
    stop(sprintf("internal: meep() fitted nuisances (%s) but (%s) were requested.",
                 paste(fit$nuisances, collapse = ", "), paste(want, collapse = ", ")),
         call. = FALSE)
  }
  fit
}

# One row per recorded failure. meep() records `fold_failures` as a list of
# lists (nuisance, fold, learner, reason); a data frame is accepted too.
.dr_fold_failures_df <- function(ff, nuisance_label) {
  if (is.null(ff) || NROW(ff) == 0L) return(NULL)
  if (!is.data.frame(ff)) {
    rows <- lapply(ff, function(z) {
      pick <- function(nms, default) {
        hit <- intersect(nms, names(z))
        if (length(hit) && length(z[[hit[1L]]])) as.character(z[[hit[1L]]][1L]) else default
      }
      data.frame(nuisance = pick(c("nuisance", "target"), nuisance_label),
                 fold = pick(c("fold", "k"), NA_character_),
                 learner = pick(c("learner", "name"), NA_character_),
                 reason = pick(c("reason", "message", "error"), NA_character_),
                 stringsAsFactors = FALSE)
    })
    return(do.call(rbind, rows))
  }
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

# Per-learner out-of-fold predictions returned by meep(): a list with the
# n x L matrices of the nuisances that were fitted, or NULL.
.dr_oof_matrix <- function(om) {
  if (!is.list(om) || !length(om)) return(NULL)
  keep <- intersect(c("mu0", "mu1", "treatment"), names(om))
  if (!length(keep)) return(NULL)
  out <- lapply(om[keep], function(m) if (is.matrix(m) && is.numeric(m)) m else NULL)
  out <- out[!vapply(out, is.null, logical(1))]
  if (!length(out)) NULL else out
}

# meep()'s per-learner cross-validated loss table as a plain data.frame.
.dr_learner_cv <- function(cv) {
  if (!is.data.frame(cv) || !nrow(cv)) return(NULL)
  need <- c("nuisance", "learner", "loss", "metric")
  if (!all(need %in% names(cv))) return(NULL)
  out <- cv[, need, drop = FALSE]
  out$nuisance <- as.character(out$nuisance); out$learner <- as.character(out$learner)
  out$metric <- as.character(out$metric)
  rownames(out) <- NULL
  out
}

.dr_meep_stage1 <- function(ctx, st) {
  force(st)
  function(rows, fold_ids) {
    Xr <- .dr_df_rows(ctx$X, rows)
    ctx$weights_rows <- if (is.null(ctx$weights)) NULL else ctx$weights[rows]
    on.exit(ctx$weights_rows <- NULL, add = TRUE)
    if (st$api == "nuisances") {
      fit <- .dr_meep_call_new(ctx, st, Xr, ctx$Y[rows], ctx$W[rows],
                               as.integer(fold_ids), ctx$family, effect = FALSE)
      ew <- fit$ensemble_weights
    } else {
      fit <- .dr_meep_call(ctx, st, Xr, ctx$Y[rows], ctx$W[rows],
                           as.integer(fold_ids), ctx$family, effect = FALSE)
      ew <- NULL
    }
    list(mu0 = as.numeric(fit$mu0_hat_oof), mu1 = as.numeric(fit$mu1_hat_oof),
         ehat = if (ctx$estimating) as.numeric(fit$d_hat_oof) else NULL,
         fold_failures = .dr_fold_failures_df(fit$fold_failures, "meep"),
         ensemble_weights = if (length(ew)) ew else NULL,
         # extras kept for the post-estimation tools (dr_diagnose()); the
         # nested stage-1 calls ignore them
         oof_matrix = .dr_oof_matrix(fit$oof_matrix),
         learner_cv = .dr_learner_cv(fit$learner_cv_perf))
  }
}

.dr_meep_stage2_fit <- function(ctx, st) {
  force(st)
  function(rows, phi, fold_ids, fold = "final") {
    Vr <- .dr_df_rows(ctx$V, rows)
    ctx$weights_rows <- if (is.null(ctx$weights)) NULL else ctx$weights[rows]
    on.exit(ctx$weights_rows <- NULL, add = TRUE)
    if (st$api == "nuisances") {
      # the eager final fit means predict() never has to refit
      .dr_meep_call_new(ctx, st, Vr, phi, NULL, as.integer(fold_ids),
                        "gaussian", effect = TRUE)
    } else {
      fit <- .dr_meep_call(ctx, st, Vr, phi, NULL, as.integer(fold_ids),
                           "gaussian", effect = TRUE)
      # prime the lazily refit full models once, so predict() never has to
      suppressWarnings(stats::predict(fit, newdata = Vr[1L, , drop = FALSE],
                                      nuisance = "outcome"))
      fit
    }
  }
}

# ---- roadrunner engine assembly ----

.dr_engine_roadrunner <- function(ctx, learners) {
  .dr_check_roadrunner()
  if (abs(ctx$seed) > .dr_seed_limit) {
    stop("seed must be at most 2147483647 in absolute value for the roadrunner engine (R's set.seed() and the roadrunner learners take 32-bit integers).",
         call. = FALSE)
  }
  ctx$rr_new <- .dr_rr_new_meep()
  .dr_check_rr_engine_args(ctx$engine.args, ctx$rr_new)
  res <- .dr_resolve_rr_learners(ctx, learners)
  nu <- res$nuisance; ef <- res$effect
  has_effect <- ctx$second_stage != "none"
  stages <- list(nuisance = nu)
  if (has_effect) stages$effect <- ef

  # pre-checks: missing values, weights, TabPFN limits (before any fitting)
  if (!is.null(nu$tokens)) .dr_rr_na_precheck(ctx, nu, ctx$X, "The covariates X")
  if (has_effect && !is.null(ef$tokens)) {
    .dr_rr_na_precheck(ctx, ef, ctx$V, "The effect covariates")
  }
  .dr_rr_weight_precheck(ctx, nu, ef)
  .dr_rr_tabpfn_precheck(ctx, nu, ef)

  # missing-value imputation bookkeeping
  nonnative <- character(); native_used <- character()
  if (ctx$na.action == "impute") {
    native_used <- unlist(lapply(res, function(st) if (st$kind == "frf") "frf"))
  }
  for (key in c("nuisance", "effect")) {
    st <- res[[key]]
    if (is.null(st$tokens)) next
    nn <- .dr_nonnative(ctx, st)
    nonnative <- union(nonnative, nn)
    native_used <- union(native_used, setdiff(st$tokens, nn))
    res[[key]]$impute <- ctx$na.action == "impute" && length(nn) > 0L
  }
  nu <- res$nuisance; ef <- res$effect
  if (ctx$na.action == "impute") {
    all_native <- all(vapply(res, function(st) {
      st$kind == "frf" || (!is.null(st$tokens) && length(.dr_nonnative(ctx, st)) == 0L)
    }, logical(1)))
    if (all_native) {
      nat <- unique(native_used)
      warning(sprintf("na.action = \"impute\" has no effect with the learner%s %s (%s missing values natively); nothing was imputed.",
                      if (length(nat) > 1L) "s" else "", paste(nat, collapse = ", "),
                      if (length(nat) > 1L) "they take" else "it takes"),
              call. = FALSE)
    } else if (length(nonnative)) {
      message(sprintf("na.action = \"impute\": missing values are median/mode imputed inside each learner fit for %s%s.",
                      paste(nonnative, collapse = ", "),
                      if (length(native_used)) sprintf("; NA-native learners (%s) use them as they are",
                                                       paste(native_used, collapse = ", ")) else ""))
    }
  }

  stage1 <- if (nu$kind == "frf") {
    ops <- .dr_frf_stage1_ops(ctx)
    function(rows, fold_ids) .dr_direct_stage1(ctx, rows, fold_ids, ops)
  } else {
    .dr_meep_stage1(ctx, nu)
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
    stage2_fit <- .dr_meep_stage2_fit(ctx, ef)
    stage2_predict <- function(model, newV) {
      as.numeric(stats::predict(model, newdata = newV, nuisance = "outcome"))
    }
    oof_from_final <- function(model) as.numeric(model$y_hat_oof)
  }
  apis <- c(nu$api, if (has_effect) ef$api)
  meep_api <- if ("nuisances" %in% apis) "nuisances" else if ("legacy" %in% apis) "legacy" else NA_character_
  list(stage1 = stage1, stage2_fit = stage2_fit, stage2_predict = stage2_predict,
       oof_from_final = oof_from_final,
       path = if (nu$kind == "frf") "direct" else "meep",
       effect_kind = ef$kind, meep_api = meep_api,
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
    stop(sprintf("engine = \"mlr3\": learners$%s ('%s') does not support observation weights, but weights were supplied and the %s model is fit with them.",
                 role, x$id, role), call. = FALSE)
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
  if (!is.numeric(p) || length(p) != n) {
    stop(sprintf("%s: predictions must be a finite numeric vector of length %d; received %s of length %d.",
                 what, n, if (is.numeric(p)) "a numeric vector" else paste0("an object of class ", class(p)[1L]),
                 length(p)), call. = FALSE)
  }
  if (any(!is.finite(p))) {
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
    task_p <- .dr_mlr3_task(ctx, dfp, ".dr_w", "classif", wX, "dr_propensity")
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
