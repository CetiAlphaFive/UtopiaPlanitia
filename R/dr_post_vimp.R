#' Variable importance of moderators for the treatment effect
#'
#' Sample-splitting estimate of how much each effect covariate (or group of
#' covariates) matters for the conditional average treatment effect of a
#' [dr_learner()] fit, with standard errors and one-sided p-values. The
#' importance of a set `j` of columns is
#' `psi_j = E[(tau(V) - tau_{-j}(V_{-j}))^2] = MSE_{-j} - MSE_full`,
#' where `tau(V) = E[phi | V]` is the regression of the doubly robust scores on
#' all effect covariates, `tau_{-j}` the regression without the columns in `j`,
#' and MSE the expected squared error of predicting the scores `phi` (the
#' noise term cancels in the difference). `psi_j >= 0`, and `psi_j = 0` if and
#' only if the effect does not depend on the columns in `j`. The relative form
#' `psi_j / Var(phi)` is the R-squared-type importance of tidyhte.
#'
#' @details
#' **Estimator.** The folds `ids` are split into two halves of whole folds,
#' `A` (the smaller half of the sorted ids) and `B` (the rest); no cluster is
#' split. For every fold `k` in `A` the learner is trained on the scores of
#' all rows with another fold id and all columns of `V`, and predicts fold
#' `k`; for every fold `k` in `B` and every removed set `j` it is trained
#' without the columns in `j` and predicts fold `k`. (If removing the set
#' leaves no column, the prediction is the weighted mean of the training
#' scores.) With squared losses `l`, `psi_j` is the weighted mean of `l^j` over
#' `B` minus the weighted mean of `l^F` over `A`; the standard error adds the
#' two linearised (cluster-robust) variances of the means, as the two halves
#' contain disjoint clusters. The test is one-sided, `H0: psi_j <= 0`, with
#' `z = psi / se`, `p` the upper normal tail of `z`, adjusted over the sets by `adjust`
#' (Holm). The estimate is not truncated at zero (it can be negative). The
#' relative columns divide by the weighted variance of the scores, treated as
#' fixed (a documented approximation); the test is on the unnormalised
#' quantity.
#'
#' **Validity.** The estimate needs no assumption on the form of the effect;
#' it is asymptotically normal when the squared `L2` estimation errors of the
#' two learners (their difference, not each) are `o(n^(-1/2))`. At `psi = 0`
#' the two halves have independent errors, so the test is conservative in
#' typical cases (the larger model is the noisier). The scores are those of
#' the fit; they carry the second-order cross-fitting caveats of
#' [dr_learner()] and, with a stacked nuisance learner, the own-outcome
#' weight leak documented there. The dependence through overlapping training
#' sets is ignored, as in the sample-splitting estimator of the vimp package.
#' With few folds each learner sees only a fraction of the data, which lowers
#' power. Sample splitting uses half the folds for each of the two error
#' estimates, so power is modest at around a thousand rows (in a validation
#' simulation with n = 600 and one planted moderator among six, the test
#' rejected about 39% of the time, while under the null it held its level at
#' 4 to 6%): a moderator with a
#' real but moderate role can fail to reach significance, and non-significance
#' is not evidence of no role. Power is modest by design because the two error
#' estimates come from different halves of the data (an unpaired contrast), and
#' the estimated importance of a moderator with no role can come out slightly
#' negative.
#'
#' **Learner.** `learner = NULL` refits the fit's own effect learner (as chosen
#' in `dr_learner(learners = )`, with its `engine.args`) on the main-stage
#' scores. A fit made with `second_stage = "none"` or by a release without
#' `fit$spec` is refused with an instruction to refit, unless a function
#' `learner(V_train, y_train, w_train, V_test)` is given; it must return a
#' numeric vector of length `nrow(V_test)` (`w_train` is `NULL` when the fit is
#' unweighted). A cheap learner (for example `lm` based) makes the importance
#' of a cheap model, not of the fit's effect learner.
#'
#' **Cost.** The number of effect-learner fits is `K_v/2` (full model) plus
#' `K_v/2` per removed set (sets that leave no column cost nothing): with
#' single columns, `(p + 1) * K_v / 2`. With `p = 15` and `K_v = 4` that is 32
#' fits per fit object (128 for four contrasts, one fit object each). On the
#' direct forest path one call is one forest. On the roadrunner `meep()` path
#' one call also cross-fits the effect learner inside, which multiplies the
#' cost: see the section "Measured cost" below. `$n_fits` reports the number
#' of calls actually made.
#'
#' @section Measured cost:
#' Simulated data, `n = 1000`, `p = 15` moderators, known propensity, a
#' 5-fold `dr_learner(second_stage = "crossfit")` fit and the default
#' `folds = 4` of `dr_vimp()`, 6 threads, CPU only. The roadrunner `meep()`
#' path with `learners = "bart"` and with `learners = c("frf", "bart")`: one
#' `dr_vimp()` made 32 effect-learner calls (as counted in `$n_fits`) in about
#' 38 seconds for each learner set, against about 5 seconds for the whole
#' `dr_learner()` fit (a multiplier of about 8 on the fit), at about 1.2
#' seconds per call. Each call cross-fits the effect learner inside `meep()`
#' on the three training folds, so by the design of `meep()` it fits each
#' learner on `K_v - 1` inner folds plus once on all training rows (`K_v`
#' learner fits; 128 BART fits and 256 forest-and-BART fits per `dr_vimp()`);
#' the per-fit time implied by the measurement agrees with that count. This is
#' one fit object, that is one contrast: four contrasts take about four
#' times as long (about 2.5 minutes here). A single direct-forest call is
#' about 0.02 seconds. The cost grows linearly with `p` and with `K_v`, and
#' with the effect learner's own cost; `learner = ` with a cheap function, or
#' `moderators = ` / `groups = ` to remove fewer sets, reduces it
#' proportionally. The measurement was made once on this machine and is a
#' guide, not a guarantee.
#'
#' @param fit A [dr_learner()] fit.
#' @param moderators `NULL` (every column of `fit$V` is removed in turn) or
#'   a character vector of the columns to remove in turn (the full model
#'   always uses all of `fit$V`).
#' @param groups `NULL` or a named list of character vectors of column names;
#'   each element is removed together (for example all dummy columns of one
#'   construct). Not combined with `moderators`.
#' @param folds A single even integer `K_v >= 2` (cluster-aware folds from
#'   [dr_folds()] with `seed`) or a length-`n` vector of fold ids with an even
#'   number of distinct values that never splits a cluster. Default 4.
#' @param learner `NULL` or a function, see Details.
#' @param alpha Two-sided intervals have level `1 - alpha`.
#' @param adjust A method of [stats::p.adjust()] across the sets.
#' @param seed Seed of the fold assignment.
#' @param verbose Report progress with `message()`.
#'
#' @return An object of class `"dr_vimp"`, a list with `table` (data.frame:
#'   `term`, `estimate`, `se`, `estimate_rel`, `se_rel`, `z`, `p`, `p_adj`,
#'   `lower`, `upper`, `lower_one`), `mse_full`, `var_phi`, `folds` (list with
#'   `ids` and `in_A`), `n_fits`, `learner` (label), `alpha` and `notes`.
#'   Plot with [plot.dr_vimp()].
#'
#' @references
#' Williamson, B. D., Gilbert, P. B., Simon, N. R. and Carone, M. (2023). A
#' general framework for inference on algorithm-agnostic variable importance.
#' *Journal of the American Statistical Association*, 118(543), 1645-1658.
#'
#' @seealso [dr_learner()], [dr_curve()], [dr_omnibus()], [plot.dr_vimp()]
#' @examples
#' set.seed(1)
#' n <- 400
#' X <- data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n))
#' W <- rbinom(n, 1, 0.5)
#' Y <- X$x1 + W * (1 + X$x2) + rnorm(n)
#' fit <- dr_learner(Y, W, X, e = 0.5, folds = 3, second_stage = "crossfit",
#'                   engine.args = list(frf = list(num.trees = 40)), threads = 1)
#' # a cheap learner through the hook (linear model of the scores)
#' lin <- function(V_train, y_train, w_train, V_test) {
#'   d <- V_train; d$.y <- y_train
#'   as.numeric(predict(lm(.y ~ ., data = d, weights = w_train), V_test))
#' }
#' dr_vimp(fit, learner = lin)
#' \donttest{
#' dr_vimp(fit)  # the fit's own forest effect learner
#' }
#' @export
dr_vimp <- function(fit, moderators = NULL, groups = NULL, folds = 4L, learner = NULL,
                    alpha = 0.05, adjust = "holm", seed = fit$meta$seed, verbose = FALSE) {
  .dr_post_check(fit)
  .dr_check_alpha(alpha)
  if (!is.character(adjust) || length(adjust) != 1L || !(adjust %in% stats::p.adjust.methods)) {
    stop(sprintf("adjust must be one of: %s.", paste(stats::p.adjust.methods, collapse = ", ")),
         call. = FALSE)
  }
  seed <- .dr_check_seed(seed)
  if (!is.logical(verbose) || length(verbose) != 1L || is.na(verbose)) {
    stop("verbose must be TRUE or FALSE.", call. = FALSE)
  }
  vn <- names(fit$V)
  if (!is.null(groups) && !is.null(moderators)) {
    stop("give either `moderators` or `groups`, not both.", call. = FALSE)
  }
  if (!is.null(groups)) {
    if (!is.list(groups) || is.null(names(groups)) || any(!nzchar(names(groups))) ||
        !all(vapply(groups, is.character, logical(1))) || any(lengths(groups) < 1L)) {
      stop("groups must be a named list of non-empty character vectors of column names of fit$V.",
           call. = FALSE)
    }
    bad <- setdiff(unlist(groups), vn)
    if (length(bad)) {
      stop(sprintf("groups name columns not in fit$V: %s.", paste(bad, collapse = ", ")), call. = FALSE)
    }
    sets <- lapply(groups, unique)
  } else {
    mods <- .dr_pick_moderators(fit, moderators)
    sets <- stats::setNames(as.list(mods), mods)
  }
  n <- fit$n
  ids <- .dr_vimp_folds(fit, folds, seed)
  u <- sort(unique(ids)); nh <- length(u) / 2
  in_A <- ids %in% u[seq_len(nh)]
  runner <- .dr_learner_runner(fit, learner)       # refuses a fit without an effect learner
  rng <- .dr_save_rng()
  on.exit(.dr_restore_rng(rng), add = TRUE)
  phi <- fit$scores; w <- .dr_w(fit)
  all_cols <- vn
  msg <- function(...) if (isTRUE(verbose)) message(...)
  predict_fold <- function(k, cols) {
    te <- which(ids == k); tr <- which(ids != k)
    if (!length(cols)) return(rep(sum(w[tr] * phi[tr]) / sum(w[tr]), length(te)))
    runner$fit(tr, te, phi[tr], cols, ids[tr])
  }
  mF <- rep(NA_real_, n)
  for (k in u[seq_len(nh)]) {
    msg(sprintf("dr_vimp: full model, fold %s", k))
    mF[ids == k] <- predict_fold(k, all_cols)
  }
  lF <- (phi - mF)^2
  rowsA <- which(in_A); rowsB <- which(!in_A)
  wa <- .dr_wmean(fit, lF, rowsA)
  res <- vector("list", length(sets))
  for (j in seq_along(sets)) {
    cols <- setdiff(all_cols, sets[[j]])
    mj <- rep(NA_real_, n)
    for (k in u[-seq_len(nh)]) {
      msg(sprintf("dr_vimp: without %s, fold %s", names(sets)[j], k))
      mj[ids == k] <- predict_fold(k, cols)
    }
    lj <- (phi - mj)^2
    wb <- .dr_wmean(fit, lj, rowsB)
    res[[j]] <- c(psi = wb$estimate - wa$estimate, se = sqrt(wa$se^2 + wb$se^2))
  }
  res <- do.call(rbind, res)
  psi <- res[, "psi"]; se <- res[, "se"]
  sw <- sum(w); mphi <- sum(w * phi) / sw
  var_phi <- sum(w * (phi - mphi)^2) / sw
  zst <- psi / se
  p <- stats::pnorm(zst, lower.tail = FALSE)
  zc <- stats::qnorm(1 - alpha / 2)
  tab <- data.frame(term = names(sets), estimate = unname(psi), se = unname(se),
                    estimate_rel = unname(psi) / var_phi, se_rel = unname(se) / var_phi,
                    z = unname(zst), p = unname(p),
                    p_adj = stats::p.adjust(unname(p), method = adjust),
                    lower = unname(psi) - zc * unname(se), upper = unname(psi) + zc * unname(se),
                    lower_one = unname(psi) - stats::qnorm(1 - alpha) * unname(se),
                    stringsAsFactors = FALSE)
  notes <- character()
  if (any(!is.finite(tab$se))) {
    notes <- c(notes, "standard error not identified (NA) for some sets: fewer than two clusters in a half.")
  }
  structure(list(table = tab, mse_full = wa$estimate, var_phi = var_phi,
                 folds = list(ids = ids, in_A = in_A), n_fits = runner$calls$n,
                 learner = runner$label, alpha = alpha, notes = notes, adjust = adjust),
            class = "dr_vimp")
}

.dr_vimp_folds <- function(fit, folds, seed) {
  n <- fit$n
  bad <- function(why) stop(sprintf("folds %s", why), call. = FALSE)
  if (!is.numeric(folds) || anyNA(folds) || any(folds != floor(folds))) {
    bad("must be a whole number K_v or a vector of fold ids.")
  }
  if (length(folds) == 1L) {
    if (folds < 2 || folds %% 2 != 0) bad("must be a single even number >= 2 (the folds are split into two halves).")
    ids <- dr_folds(n, as.integer(folds), fit$clusters, seed)
  } else {
    if (length(folds) != n) bad("must be a single even number or a vector of length n.")
    ids <- as.integer(folds)
    if (length(unique(ids)) < 2L || length(unique(ids)) %% 2L != 0L) {
      bad("must have an even number (>= 2) of distinct ids.")
    }
    if (!is.null(fit$clusters)) {
      split <- tapply(ids, fit$clusters, function(z) length(unique(z)) > 1L)
      if (any(split)) bad("split a cluster across folds; whole clusters must share one fold.")
    }
  }
  ids
}

#' @rdname dr_vimp
#' @param x A `"dr_vimp"` object.
#' @param ... Unused.
#' @export
print.dr_vimp <- function(x, ...) {
  rule <- strrep("-", 62)
  cat(rule, "\nVariable importance of moderators for the effect\n", rule, "\n", sep = "")
  cat(sprintf("  Learner: %s; %d effect-learner fits; MSE of the full model %.4f; Var(phi) %.4f\n",
              x$learner, x$n_fits, x$mse_full, x$var_phi))
  cat(sprintf("  One-sided tests, p adjusted by %s. Relative = estimate / Var(phi).\n", x$adjust))
  tb <- x$table[order(-x$table$estimate), c("term", "estimate", "se", "estimate_rel", "z", "p", "p_adj")]
  print(tb, row.names = FALSE, digits = 3)
  for (nt in x$notes) cat("  Note: ", nt, "\n", sep = "")
  invisible(x)
}
