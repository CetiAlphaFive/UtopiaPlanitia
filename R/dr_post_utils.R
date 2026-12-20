# Internal helpers shared by the post-estimation tools for dr_learner() fits:
# dr_curve(), dr_project(), dr_vimp(), dr_omnibus(), dr_diagnose().
# Inference rests on the cross-fitted doubly robust scores (fit$scores); the
# helpers here validate a fit, rebuild the effect learner, and compute robust
# least squares and weighted means with the same standard-error convention as
# dr_ate().

.dr_post_check <- function(fit, need_V = TRUE) {
  if (!inherits(fit, "dr_learner")) {
    stop("fit must be a dr_learner fit (see ?dr_learner).", call. = FALSE)
  }
  if (!identical(fit$meta$schema, 1L)) {
    stop("this dr_learner fit has an unsupported schema; refit with a current UtopiaPlanitia.",
         call. = FALSE)
  }
  if (need_V && (!is.data.frame(fit$V) || ncol(fit$V) < 1L)) {
    stop("fit$V has no columns: there are no effect covariates to describe.", call. = FALSE)
  }
  invisible(TRUE)
}

.dr_check_alpha <- function(alpha) {
  if (!is.numeric(alpha) || length(alpha) != 1L || !is.finite(alpha) ||
      alpha <= 0 || alpha >= 1) {
    stop("alpha must be a single number in (0, 1).", call. = FALSE)
  }
  invisible(TRUE)
}

# Weights of the fit as a numeric vector (1 when unweighted).
.dr_w <- function(fit) if (is.null(fit$weights)) rep(1, fit$n) else fit$weights

# Pick the moderator columns of fit$V (all when NULL); unknown names are errors.
.dr_pick_moderators <- function(fit, moderators) {
  nm <- names(fit$V)
  if (is.null(moderators)) return(nm)
  if (!is.character(moderators) || length(moderators) < 1L || anyNA(moderators)) {
    stop("moderators must be NULL or a non-empty character vector of column names of fit$V.",
         call. = FALSE)
  }
  bad <- setdiff(moderators, nm)
  if (length(bad)) {
    stop(sprintf("moderators not found in fit$V: %s. Available: %s.",
                 paste(bad, collapse = ", "), paste(nm, collapse = ", ")), call. = FALSE)
  }
  unique(moderators)
}

# Weighted mean over the rows `rows` of x with the linearised standard error of
# the package (cluster-robust, H/(H-1) factor). Returns list(estimate, se, n,
# n_clusters, sum_w).
.dr_wmean <- function(fit, x, rows = NULL) {
  n <- length(x)
  grp <- rep(NA_integer_, n)
  if (is.null(rows)) grp[] <- 0L else grp[rows] <- 0L
  r <- dr_cpp_group_means(as.numeric(x), fit$weights, grp, .dr_cluster_codes(fit$clusters), FALSE)
  list(estimate = r$estimate[1L], se = r$se[1L], n = r$n[1L],
       n_clusters = r$n_clusters[1L], sum_w = r$sum_w[1L])
}

# ---- robust weighted least squares ------------------------------------------

# WLS of y on X (an intercept column must be supplied by the caller) with
# weights w. Cluster codes NULL -> HC3; otherwise CR1 (Liang-Zeger, G/(G-1) *
# (n-1)/(n-q)). Rows with zero weight are dropped. Aliased columns are
# dropped (QR pivoting) and reported in `dropped`.
.dr_wls_robust <- function(X, y, w, cluster_codes = NULL) {
  X <- as.matrix(X)
  keep_row <- w > 0
  X <- X[keep_row, , drop = FALSE]; y <- y[keep_row]; w <- w[keep_row]
  if (!is.null(cluster_codes)) cluster_codes <- cluster_codes[keep_row]
  n <- length(y)
  sw <- sqrt(w)
  Xw <- X * sw
  qrx <- qr(Xw, tol = 1e-9)
  rk <- qrx$rank
  piv <- qrx$pivot
  kept <- sort(piv[seq_len(rk)])
  dropped <- if (rk < ncol(X)) colnames(X)[setdiff(seq_len(ncol(X)), kept)] else character()
  X <- X[, kept, drop = FALSE]; Xw <- Xw[, kept, drop = FALSE]
  q <- ncol(X)
  XtWXi <- tryCatch(chol2inv(chol(crossprod(Xw))), error = function(e) NULL)
  if (is.null(XtWXi)) stop("the regression design is singular.", call. = FALSE)
  coef <- drop(XtWXi %*% crossprod(Xw, y * sw))
  names(coef) <- colnames(X)
  fitted <- drop(X %*% coef)
  e <- y - fitted
  lev <- w * rowSums((X %*% XtWXi) * X)
  if (n <= q) stop("too few rows for the regression.", call. = FALSE)
  if (is.null(cluster_codes)) {
    h <- pmin(lev, 1 - 1e-10)
    Mx <- X * (w * e / (1 - h))
    meat <- crossprod(Mx)
    vc <- XtWXi %*% meat %*% XtWXi
    ddf <- n - q; type <- "HC3"; G <- n
  } else {
    gcode <- match(cluster_codes, unique(cluster_codes))
    G <- max(gcode)
    if (G < 2L) stop("at least two clusters are needed for cluster-robust inference.", call. = FALSE)
    S <- rowsum(X * (w * e), gcode, reorder = FALSE)
    cfac <- G / (G - 1) * (n - 1) / (n - q)
    vc <- cfac * XtWXi %*% crossprod(S) %*% XtWXi
    ddf <- G - 1; type <- "CR1"
  }
  dimnames(vc) <- list(colnames(X), colnames(X))
  list(coef = coef, vcov = vc, resid = e, leverage = lev, ddf = ddf, vcov_type = type,
       n = n, q = q, dropped = dropped, keep_row = keep_row, G = G,
       rss = sum(w * e^2), kept = kept)
}

# Wald test of the slope block `idx` (indices of coefficients): robust F with
# (df1, ddf) and the chi-square reference.
.dr_block_test <- function(reg, idx) {
  b <- reg$coef[idx]; V <- reg$vcov[idx, idx, drop = FALSE]
  df1 <- length(idx)
  wald <- tryCatch(drop(crossprod(b, solve(V, b))), error = function(e) NA_real_)
  fr <- wald / df1
  list(df1 = df1, ddf = reg$ddf, wald = wald, F_robust = fr,
       p = if (is.finite(fr)) stats::pf(fr, df1, reg$ddf, lower.tail = FALSE) else NA_real_,
       p_chisq = if (is.finite(wald)) stats::pchisq(wald, df1, lower.tail = FALSE) else NA_real_)
}

# ---- learner access ----------------------------------------------------------

# Rebuild ONLY the effect-stage engine closures of a fit from fit$spec. Stage 1
# is never called. The effect learner takes the place of the nuisance learner
# in the rebuilt engine (so the stage-1 pre-checks run on the effect learner
# and on `V`, not on the nuisance models and X). The returned `ctx` can be
# given another `V` (columns subset) before a call.
.dr_effect_engine <- function(fit, V = fit$V) {
  sp <- fit$spec
  if (is.null(sp) || is.null(fit$effect_model)) {
    stop("this fit has no stored effect learner (made by an older UtopiaPlanitia, or second_stage = ",
         "\"none\"): refit with a current UtopiaPlanitia / second_stage != 'none', or pass `learner`.",
         call. = FALSE)
  }
  n <- fit$n
  fd <- .dr_fold_map(fit$folds)
  ctx <- new.env(parent = emptyenv())
  notes <- new.env(parent = emptyenv()); notes$msgs <- character()
  ctx$notes <- notes
  ctx$X <- V; ctx$V <- V; ctx$Y <- fit$Y; ctx$W <- fit$W
  ctx$weights <- fit$weights
  ctx$family <- "gaussian"; ctx$seed <- sp$seed; ctx$threads <- sp$threads
  ctx$na.action <- sp$na.action; ctx$estimating <- FALSE
  ctx$engine.args <- sp$engine.args; ctx$n <- n
  ctx$second_stage <- "crossfit"
  ctx$counts <- dr_cpp_check_folds(fd, max(fd), as.integer(fit$W),
                                   .dr_cluster_codes(fit$clusters))$counts
  lr <- sp$learners
  eng <- if (identical(sp$engine, "mlr3")) {
    lr <- if (is.null(lr)) list() else lr
    lr["outcome"] <- list(lr$effect)
    lr$propensity <- NULL
    suppressMessages(.dr_engine_mlr3(ctx, lr, need = list(propensity = FALSE, effect = TRUE)))
  } else {
    if (is.list(lr) && !is.null(names(lr))) lr["nuisance"] <- list(lr$effect)
    suppressMessages(.dr_engine_roadrunner(ctx, lr))
  }
  list(stage2_fit = eng$stage2_fit, stage2_predict = eng$stage2_predict, ctx = ctx,
       kind = eng$effect_kind)
}

# Dense inner fold ids for the training rows of a refit: the outer ids when at
# least two distinct remain, otherwise a seeded cluster-aware split.
.dr_inner_ids <- function(ids_tr, clusters_tr, seed) {
  u <- sort(unique(ids_tr))
  if (length(u) >= 2L) return(match(ids_tr, u))
  nu <- if (is.null(clusters_tr)) length(ids_tr) else length(unique(clusters_tr))
  if (nu < 2L) stop("a training set with fewer than two units cannot be split for the effect learner.",
                    call. = FALSE)
  dr_folds(length(ids_tr), min(3L, nu), clusters_tr, seed)
}

# The effect learner used by dr_vimp() and dr_omnibus(): `learner = NULL` is
# the fit's own effect learner through the engine; a function
# function(V_train, y_train, w_train, V_test) is the user hook. Returns a list
# with `fit(tr, te, y, cols, ids)` -> numeric predictions for rows `te` (rows
# are indices into fit$V; y aligned with tr; ids the outer fold ids of tr),
# `label` and a call counter `calls`.
.dr_learner_runner <- function(fit, learner = NULL) {
  V <- fit$V; w <- fit$weights
  seed <- if (is.null(fit$spec$seed)) fit$meta$seed else fit$spec$seed
  calls <- new.env(parent = emptyenv()); calls$n <- 0L
  if (is.null(learner)) {
    eng <- .dr_effect_engine(fit)
    ctx <- eng$ctx
    run <- function(tr, te, y, cols, ids) {
      Vc <- V[, cols, drop = FALSE]
      ctx$V <- Vc; ctx$X <- Vc
      inner <- .dr_inner_ids(ids, fit$clusters[tr], seed)
      m <- eng$stage2_fit(tr, y, inner, "post")
      calls$n <- calls$n + 1L
      .dr_check_pred(eng$stage2_predict(m, .dr_df_rows(Vc, te)), length(te), "effect")
    }
    label <- paste0("effect learner of the fit (", fit$meta$learners$effect, ")")
  } else if (is.function(learner)) {
    run <- function(tr, te, y, cols, ids) {
      Vc <- V[, cols, drop = FALSE]
      p <- learner(.dr_df_rows(Vc, tr), y, if (is.null(w)) NULL else w[tr], .dr_df_rows(Vc, te))
      calls$n <- calls$n + 1L
      .dr_check_pred(p, length(te), "learner")
    }
    label <- "user function"
  } else {
    stop("learner must be NULL (the fit's effect learner) or a function(V_train, y_train, w_train, V_test).",
         call. = FALSE)
  }
  list(fit = run, label = label, calls = calls)
}

# Run `expr` with R's RNG state restored afterwards.
.dr_with_rng <- function(expr) {
  rng <- .dr_save_rng()
  on.exit(.dr_restore_rng(rng), add = TRUE)
  force(expr)
}
