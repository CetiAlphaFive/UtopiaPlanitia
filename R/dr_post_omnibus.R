#' Omnibus test of treatment-effect heterogeneity for a DR-learner fit
#'
#' One-sided tests of the null of no (positive) predictable heterogeneity,
#' valid by sample splitting: held-out predictions of the effect (the
#' priorities) are evaluated on held-out doubly robust scores, never on data
#' the predicting model has seen. Three statistics are reported: the slope of
#' the scores on the centred held-out prediction (a calibration slope, `1` for
#' perfectly calibrated heterogeneity), and the rank-weighted average
#' treatment effects `AUTOC` and `QINI` (Yadlowsky et al.) of the ranking by
#' the prediction.
#'
#' @details
#' For a test fold `te` with held-out predictions `s_i` and scores `phi_i`:
#'
#' * `slope`: weighted least squares of `phi` on `(1, s - mean_w(s))` in `te`
#'   with the HC3 (or, with clusters, CR1) standard error of [dr_project()];
#'   `t = b / se`, one-sided `p = P(T > t)` from the upper tail of the t distribution.
#' * `AUTOC`, `QINI`: with the rows sorted by `s` (descending, ties averaged
#'   within the tied block as in [grf::rank_average_treatment_effect()]), the
#'   weighted cumulative `C_i`, `S_i = sum_{j <= i} w_j phi_j` and
#'   `TOC_i = S_i / C_i - mean_w(phi)`, `AUTOC = sum_i w_i TOC_i / W` and
#'   `QINI = sum_i w_i (C_i / W) TOC_i / W` over all observations (equal to the
#'   point estimates of [grf::rank_average_treatment_effect.fit()] with `R = 1`;
#'   there is no `q` grid). Both are linear in the scores given the ranking,
#'   which gives an analytic cluster-robust standard error conditional on the
#'   ranking, `t = RATE / se`, `p` the upper normal tail of `t`. Conditioning on the ranking
#'   is legitimate because `s` is independent of the test fold's scores, which
#'   is what the validity rules below guarantee.
#'
#' **`method = "sequential"`** (default; Wager 2024): the folds are taken in
#' sorted id order `1..K`; for `k = 2..K` the effect learner is trained on the
#' main-stage scores of the folds before `k` and predicts fold `k`; the three
#' statistics are computed on fold `k`, and the per-fold `t` values are
#' combined as `T = sum_k t_k / sqrt(K - 1)`, `p` the upper normal tail of `T`. The reported
#' `estimate` is the fold-size-weighted mean of the per-fold estimates (the `se`
#' column of `$table` is `NA` in this method: the statistic is the combined
#' fold `t`, not an estimate over its standard error). It costs `K - 1` effect-learner fits, needs `K >= 3`, an effect
#' learner (the fit's own, refitted from `fit$spec`, or the function
#' `learner(V_train, y_train, w_train, V_test)`), and does not use `fit$tau`,
#' so it is valid for `second_stage = "nested"` and `"crossfit"` fits alike.
#' The scores of the test fold were built from nuisance models that never saw
#' that fold; the training folds' scores used nuisance models that did: a
#' second-order dependence. With a stacked nuisance learner the stack weights
#' are fitted on all outcomes, a small own-outcome leak documented in
#' [dr_learner()]. A degenerate fold (prediction standard deviation below
#' `1e-8` times that of the scores, a zero or non-finite standard error) makes
#' that test's `p` `NA` with a `reason`; it is never silently dropped.
#'
#' **`method = "oof"`** (no refit; uses the fit's out-of-fold `tau`): valid for
#' `second_stage = "nested"` (no data of fold `k` reaches `tau_k`); allowed
#' with a warning for `"crossfit"` (the null is then only second-order valid);
#' an error for `"none"`. The statistics are computed in each of the fit's
#' `K` folds, and the headline `p = min(1, 2 * median_k p_k)` is valid under
#' arbitrary dependence between the folds (a degenerate fold contributes
#' `p_k = 1`). The pooled statistics on all rows (`estimate`, `se`, `stat` and
#' `p_pooled`) are reported but are not guaranteed valid: they ignore the
#' dependence between folds. `p_pooled` is not size-controlled: under no
#' heterogeneity it rejects more often than its nominal level (roughly 8-10%
#' at a nominal 5%), so the headline is `p`. The `"oof"` headline (twice the
#' median of the fold p-values) is conservative by construction.
#'
#' No random numbers are used: the result is determined by the fit and
#' `learner`. A warning is given when the smallest test fold has fewer than
#' `min_test_n` rows.
#'
#' @param fit A [dr_learner()] fit.
#' @param method `"sequential"` (default) or `"oof"`.
#' @param learner `NULL` (the fit's effect learner) or a function
#'   `function(V_train, y_train, w_train, V_test)` returning predictions
#'   (sequential only).
#' @param alpha Checked (it must be a number in (0, 1)) but not used by the
#'   tests, which are one-sided p-values.
#' @param min_test_n Warn when a test fold is smaller.
#'
#' @return An object of class `"dr_omnibus"`, a list with `table`
#'   (data.frame: `test`, `method`, `estimate`, `se`, `stat`, `p`, `p_pooled`,
#'   `n_folds_used`, `reason`), `folds` (per-fold results: `test`, `fold`, `n`,
#'   `estimate`, `se`, `t`, `p`, `degenerate`), `method`, `second_stage`,
#'   `alpha` and `notes`.
#'
#' @references
#' Wager, S. (2024). Sequential validation of treatment heterogeneity.
#' arXiv:2405.05534.
#'
#' Yadlowsky, S., Fleming, S., Shah, N., Brunskill, E. and Wager, S. (2025).
#' Evaluating treatment prioritization rules via rank-weighted average
#' treatment effects. *Journal of the American Statistical Association*,
#' 120(549), 38-51.
#'
#' Chernozhukov, V., Demirer, M., Duflo, E. and Fernandez-Val, I. (2018).
#' Generic machine learning inference on heterogeneous treatment effects in
#' randomized experiments. NBER Working Paper 24678.
#'
#' @seealso [dr_learner()], [omni_hetero()] (the grf version), [dr_project()]
#' @examples
#' set.seed(1)
#' n <- 600
#' X <- data.frame(x1 = rnorm(n), x2 = rnorm(n))
#' W <- rbinom(n, 1, 0.5)
#' Y <- X$x1 + W * (0.2 + X$x2) + rnorm(n)
#' fit <- dr_learner(Y, W, X, e = 0.5, folds = 4, second_stage = "crossfit",
#'                   engine.args = list(frf = list(num.trees = 40)), threads = 1)
#' lin <- function(V_train, y_train, w_train, V_test) {
#'   d <- V_train; d$.y <- y_train
#'   as.numeric(predict(lm(.y ~ ., data = d, weights = w_train), V_test))
#' }
#' dr_omnibus(fit, learner = lin)
#' @export
dr_omnibus <- function(fit, method = c("sequential", "oof"), learner = NULL,
                       alpha = 0.05, min_test_n = 30L) {
  .dr_post_check(fit)
  .dr_check_alpha(alpha)
  method <- match.arg(method)
  if (!.dr_is_whole(min_test_n) || min_test_n < 1) {
    stop("min_test_n must be a single positive whole number.", call. = FALSE)
  }
  ss <- fit$meta$second_stage
  fd <- .dr_fold_map(fit$folds); K <- max(fd)
  tests <- c("slope", "AUTOC", "QINI")
  notes <- character()
  rng <- .dr_save_rng()
  on.exit(.dr_restore_rng(rng), add = TRUE)
  phi <- fit$scores
  per <- list()   # per-fold stats: list of list(fold, n, stats)
  if (method == "sequential") {
    if (K < 3L) stop("method = \"sequential\" needs K >= 3 folds.", call. = FALSE)
    runner <- .dr_learner_runner(fit, learner)
    all_cols <- names(fit$V)
    for (k in 2:K) {
      tr <- which(fd < k); te <- which(fd == k)
      s <- runner$fit(tr, te, phi[tr], all_cols, fd[tr])
      per[[length(per) + 1L]] <- list(fold = k, n = length(te), st = .dr_omni_stats(fit, te, s))
    }
    min_n <- min(vapply(per, function(z) z$n, numeric(1)))
  } else {
    if (!is.null(learner)) {
      warning("`learner` is ignored for method = \"oof\" (the fit's own out-of-fold effect predictions are used).",
              call. = FALSE)
    }
    if (is.null(fit$tau)) {
      stop("method = \"oof\" needs the out-of-fold effect predictions of a fit with second_stage = ",
           "\"nested\" or \"crossfit\"; use method = \"sequential\" with a `learner`, or refit.",
           call. = FALSE)
    }
    if (identical(ss, "crossfit")) {
      warning("second_stage = \"crossfit\": the out-of-fold predictions saw the other folds' scores, ",
              "whose nuisances saw the test fold; the null is only second-order valid. ",
              "second_stage = \"nested\" is valid.", call. = FALSE)
    }
    for (k in seq_len(K)) {
      te <- which(fd == k)
      per[[k]] <- list(fold = k, n = length(te), st = .dr_omni_stats(fit, te, fit$tau[te]))
    }
    min_n <- min(vapply(per, function(z) z$n, numeric(1)))
  }
  if (min_n < min_test_n) {
    warning(sprintf("the smallest test fold has %d rows (min_test_n = %d); the tests may be unreliable.",
                    as.integer(min_n), as.integer(min_test_n)), call. = FALSE)
  }
  fold_rows <- list()
  for (tt in tests) {
    for (z in per) {
      s <- z$st[[tt]]
      fold_rows[[length(fold_rows) + 1L]] <- data.frame(
        test = tt, fold = z$fold, n = z$n, estimate = s$est, se = s$se, t = s$t, p = s$p,
        degenerate = s$degenerate, reason = s$reason, stringsAsFactors = FALSE)
    }
  }
  fdf <- do.call(rbind, fold_rows)
  tab <- list()
  pooled <- if (method == "oof") .dr_omni_stats(fit, seq_len(fit$n), fit$tau) else NULL
  for (tt in tests) {
    d <- fdf[fdf$test == tt, , drop = FALSE]
    nused <- sum(!d$degenerate)
    if (method == "sequential") {
      if (any(d$degenerate)) {
        p <- NA_real_; stat <- NA_real_
        reason <- paste(unique(d$reason[d$degenerate]), collapse = "; ")
      } else {
        stat <- sum(d$t) / sqrt(nrow(d)); p <- stats::pnorm(stat, lower.tail = FALSE); reason <- NA_character_
      }
      est <- if (all(is.finite(d$estimate))) sum(d$n * d$estimate) / sum(d$n) else NA_real_
      tab[[tt]] <- data.frame(test = tt, method = method, estimate = est, se = NA_real_, stat = stat,
                              p = p, p_pooled = NA_real_, n_folds_used = nused, reason = reason,
                              stringsAsFactors = FALSE)
    } else {
      pk <- ifelse(is.na(d$p), 1, d$p)
      pp <- pooled[[tt]]
      tab[[tt]] <- data.frame(test = tt, method = method, estimate = pp$est, se = pp$se, stat = pp$t,
                              p = min(1, 2 * stats::median(pk)), p_pooled = pp$p, n_folds_used = nused,
                              reason = if (any(d$degenerate)) paste(unique(d$reason[d$degenerate]), collapse = "; ")
                                       else NA_character_, stringsAsFactors = FALSE)
    }
  }
  tab <- do.call(rbind, unname(tab)); rownames(tab) <- NULL
  fdf$reason <- NULL; rownames(fdf) <- NULL
  structure(list(table = tab, folds = fdf, method = method, second_stage = ss, alpha = alpha,
                 notes = notes), class = "dr_omnibus")
}

# Slope, AUTOC and QINI statistics on the rows `te` with priorities `s`.
.dr_omni_stats <- function(fit, te, s) {
  phi <- fit$scores[te]
  w <- .dr_w(fit)[te]
  cc <- .dr_cluster_codes(fit$clusters)
  codes <- if (is.null(cc)) NULL else match(cc[te], unique(cc[te])) - 1L
  wv <- function(x) { m <- sum(w * x) / sum(w); sqrt(sum(w * (x - m)^2) / sum(w)) }
  bad <- function(why) list(est = NA_real_, se = NA_real_, t = NA_real_, p = NA_real_,
                            degenerate = TRUE, reason = why)
  sd_s <- wv(s); sd_phi <- wv(phi)
  if (!is.finite(sd_s) || sd_s < 1e-8 * max(sd_phi, .Machine$double.eps)) {
    out <- stats::setNames(rep(list(bad("constant held-out prediction")), 3L), c("slope", "AUTOC", "QINI"))
    return(out)
  }
  fin <- function(est, se, t, p, df_ok = TRUE) {
    if (!is.finite(se) || se <= 0 || !is.finite(t) || !df_ok) return(bad("zero or non-finite standard error"))
    list(est = est, se = se, t = t, p = p, degenerate = FALSE, reason = NA_character_)
  }
  sc <- s - sum(w * s) / sum(w)
  slope <- tryCatch({
    reg <- .dr_wls_robust(cbind(1, sc), phi, w, codes)
    b <- reg$coef[2L]; se <- sqrt(reg$vcov[2L, 2L]); t <- b / se
    fin(unname(b), se, unname(t), stats::pt(t, reg$ddf, lower.tail = FALSE))
  }, error = function(e) bad(conditionMessage(e)))
  rate <- function(target) {
    r <- tryCatch(dr_cpp_rate(phi, s, if (is.null(fit$weights)) NULL else w, codes, target),
                  error = function(e) NULL)
    if (is.null(r)) return(bad("RATE could not be computed"))
    t <- r$estimate / r$se
    fin(r$estimate, r$se, t, stats::pnorm(t, lower.tail = FALSE))
  }
  list(slope = slope, AUTOC = rate(0L), QINI = rate(1L))
}

#' @rdname dr_omnibus
#' @param x A `"dr_omnibus"` object.
#' @param ... Unused.
#' @export
print.dr_omnibus <- function(x, ...) {
  rule <- strrep("-", 62)
  cat(rule, "\nOmnibus test of effect heterogeneity (one-sided)\n", rule, "\n", sep = "")
  cat(sprintf("  Method: %s (second stage of the fit: %s)\n", x$method, x$second_stage))
  tb <- x$table[, c("test", "estimate", "se", "stat", "p", "p_pooled", "n_folds_used")]
  print(tb, row.names = FALSE, digits = 3)
  if (x$method == "oof") {
    cat("  Headline p = min(1, 2 * median fold p); p_pooled is not guaranteed valid.\n")
  }
  if (any(!is.na(x$table$reason))) {
    for (i in which(!is.na(x$table$reason))) {
      cat(sprintf("  %s: %s\n", x$table$test[i], x$table$reason[i]))
    }
  }
  invisible(x)
}
