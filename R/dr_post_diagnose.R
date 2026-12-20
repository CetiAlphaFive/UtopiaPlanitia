#' Diagnostics of a DR-learner fit
#'
#' Out-of-fold fit of each nuisance model, overlap, the tails of the doubly
#' robust scores, the fit of the effect model, and, when several learners were
#' combined, the per-learner cross-validated risk and ensemble weights. Uses
#' only what the fit stores; nothing is refitted.
#'
#' @details
#' All means are weighted by the fit's weights and carry the cluster-robust
#' standard error of [dr_ate()]. Outcome errors use the out-of-fold nuisance
#' predictions on the rows of the arm they predict (`mu0` on control rows,
#' `mu1` on treated rows); for a binary outcome they are on the probability
#' scale (the outcome models are probability models) and `brier = mse`.
#' `r2` is `1 - mse / Var_w(Y)` within the arm. The effect-model fit
#' compares the out-of-fold CATE with the scores: because the scores are noisy,
#' `r2_effect = 1 - mse(phi - tau) / mse(phi - mean(phi))` is small even for a
#' good effect model and can be negative; it is descriptive only.
#'
#' The `learners` table has, per nuisance (`mu0`, `mu1`, `treatment`) and
#' learner, meep's cross-validated loss, the out-of-fold error recomputed from
#' the stored per-learner predictions (`mse_oof`; the Brier score for the
#' treatment) and the stack weight (`NA` without a stack). Fits made by an older release
#' lack the per-learner predictions: their error and loss columns are `NA`
#' (refit to store them). On the direct forest and mlr3 paths there is one
#' learner per nuisance.
#'
#' The propensity calibration slope is not meaningful when the true propensity
#' is constant (a randomised design with an estimated propensity), and a forest
#' propensity with few trees typically gives a slope below 1.
#'
#' @param fit A [dr_learner()] fit.
#' @param alpha Intervals on the errors have level `1 - alpha`.
#' @param bins Number of equal-count bins of the propensity calibration table.
#'
#' @return An object of class `"dr_diagnose"`, a list with `outcome`,
#'   `propensity`, `overlap`, `scores`, `effect` (or `NULL`), `learners`,
#'   `failures`, `notes`, `alpha` (and `plot_data` for the plot method). Plot
#'   with [plot.dr_diagnose()].
#'
#' @seealso [dr_learner()], [plot.dr_diagnose()]
#' @examples
#' set.seed(1)
#' n <- 300
#' X <- data.frame(x1 = rnorm(n), x2 = rnorm(n))
#' W <- rbinom(n, 1, 0.5)
#' Y <- X$x1 + W * (1 + X$x2) + rnorm(n)
#' fit <- dr_learner(Y, W, X, folds = 3, second_stage = "crossfit",
#'                   engine.args = list(frf = list(num.trees = 40)), threads = 1)
#' dr_diagnose(fit)
#' @export
dr_diagnose <- function(fit, alpha = 0.05, bins = 10L) {
  .dr_post_check(fit, need_V = FALSE)
  .dr_check_alpha(alpha)
  if (!.dr_is_whole(bins) || bins < 2) stop("bins must be a single whole number >= 2.", call. = FALSE)
  z <- stats::qnorm(1 - alpha / 2)
  Y <- fit$Y; W <- fit$W; phi <- fit$scores; w <- .dr_w(fit)
  nu <- fit$nuisance
  binary <- identical(fit$meta$outcome_family, "binomial")
  wvar <- function(x, ww = w) { m <- sum(ww * x) / sum(ww); sum(ww * (x - m)^2) / sum(ww) }

  # ---- outcome models ----
  arm_row <- function(label, rows, mu) {
    loss <- (Y - mu)^2
    wm <- .dr_wmean(fit, loss, rows)
    m_arm <- sum(w[rows] * Y[rows]) / sum(w[rows])
    v <- sum(w[rows] * (Y[rows] - m_arm)^2) / sum(w[rows])
    data.frame(arm = label, n = length(rows), mse = wm$estimate, se = wm$se,
               lower = wm$estimate - z * wm$se, upper = wm$estimate + z * wm$se,
               rmse = sqrt(wm$estimate), r2 = 1 - wm$estimate / v,
               auc = if (binary) .dr_wauc(Y[rows], mu[rows], w[rows]) else NA_real_,
               brier = if (binary) wm$estimate else NA_real_, stringsAsFactors = FALSE)
  }
  r0 <- which(W == 0L); r1 <- which(W == 1L)
  mu_own <- ifelse(W == 1L, nu$mu1, nu$mu0)
  pooled <- arm_row("pooled", seq_len(fit$n), mu_own)
  arm_mean <- ifelse(W == 1L, sum(w[r1] * Y[r1]) / sum(w[r1]), sum(w[r0] * Y[r0]) / sum(w[r0]))
  within <- sum(w * (Y - arm_mean)^2) / sum(w)
  pooled$r2 <- 1 - pooled$mse / within
  outcome <- rbind(arm_row("control", r0, nu$mu0), arm_row("treated", r1, nu$mu1), pooled)

  # ---- propensity ----
  e <- nu$e
  if (!isTRUE(nu$e.known) && !is.null(nu$e.raw)) {
    er <- nu$e.raw
    lg <- stats::qlogis(pmin(pmax(er, 1e-6), 1 - 1e-6))
    cal <- tryCatch(suppressWarnings(stats::glm(W ~ lg, family = stats::binomial(), weights = w)),
                    error = function(e) NULL)
    cf <- if (is.null(cal)) c(NA_real_, NA_real_) else unname(stats::coef(cal))
    brier <- .dr_wmean(fit, (W - er)^2)
    br <- unique(stats::quantile(er, seq(0, 1, length.out = bins + 1L), names = FALSE))
    bin <- cut(er, br, include.lowest = TRUE, labels = FALSE)
    calt <- do.call(rbind, lapply(sort(unique(bin)), function(b) {
      i <- which(bin == b)
      data.frame(bin = b, predicted = sum(w[i] * er[i]) / sum(w[i]),
                 observed = sum(w[i] * W[i]) / sum(w[i]), n = length(i))
    }))
    prop <- list(known = FALSE, auc = .dr_wauc(W, er, w), brier = brier$estimate, brier_se = brier$se,
                 calibration_intercept = cf[1L], calibration_slope = cf[2L], calibration = calt,
                 n_clipped = nu$n_clipped, bounds = fit$meta$pscore.bounds)
  } else {
    prop <- list(known = TRUE, summary = .dr_qsum(e), n_clipped = 0L, bounds = NULL)
  }

  # ---- overlap ----
  ess <- function(rows, a) { s <- sum(a[rows]); s^2 / sum(a[rows]^2) }
  a1 <- w / e; a0 <- w / (1 - e)
  eu <- if (!isTRUE(nu$e.known) && !is.null(nu$e.raw)) nu$e.raw else NULL
  bnd <- fit$meta$pscore.bounds
  overlap <- list(
    quantiles = stats::setNames(stats::quantile(e, c(0, 0.01, 0.05, 0.25, 0.5, 0.75, 0.95, 0.99, 1), names = FALSE),
                                c("0%", "1%", "5%", "25%", "50%", "75%", "95%", "99%", "100%")),
    share_below_0.05 = mean(e < 0.05), share_above_0.95 = mean(e > 0.95),
    share_below_bound = if (!is.null(eu) && !is.null(bnd)) mean(eu < bnd[1L]) else NA_real_,
    share_above_bound = if (!is.null(eu) && !is.null(bnd)) mean(eu > bnd[2L]) else NA_real_,
    ess = data.frame(arm = c("control", "treated"), n = c(length(r0), length(r1)),
                     ess = c(ess(r0, a0), ess(r1, a1)),
                     ess_share = c(ess(r0, a0) / length(r0), ess(r1, a1) / length(r1)),
                     stringsAsFactors = FALSE))

  # ---- scores ----
  mphi <- sum(w * phi) / sum(w); sdp <- sqrt(wvar(phi))
  dev <- phi - mphi
  k4 <- sum(w * dev^4) / sum(w) / wvar(phi)^2 - 3
  ord <- order(abs(dev), decreasing = TRUE)
  top <- ord[seq_len(max(1L, ceiling(0.01 * length(phi))))]
  lim <- stats::quantile(phi, c(0.01, 0.99), names = FALSE)
  phw <- pmin(pmax(phi, lim[1L]), lim[2L])
  ate_w <- dr_ate(phw, fit$weights, fit$clusters, alpha)
  scores <- list(
    quantiles = stats::setNames(stats::quantile(phi, c(0, 0.01, 0.05, 0.25, 0.5, 0.75, 0.95, 0.99, 1), names = FALSE),
                                c("0%", "1%", "5%", "25%", "50%", "75%", "95%", "99%", "100%")),
    mean = mphi, sd = sdp, excess_kurtosis = k4,
    n_beyond_5sd = sum(abs(dev) > 5 * sdp), share_beyond_5sd = mean(abs(dev) > 5 * sdp),
    share_ss_top1pct = sum(w[top] * dev[top]^2) / sum(w * dev^2),
    ate = fit$ate$estimate, ate_se = fit$ate$se, ate_wins = ate_w$estimate, ate_wins_se = ate_w$se,
    ate_diff = ate_w$estimate - fit$ate$estimate)

  # ---- effect model ----
  effect <- NULL
  if (!is.null(fit$tau)) {
    m1 <- .dr_wmean(fit, (phi - fit$tau)^2); m0 <- .dr_wmean(fit, (phi - mphi)^2)
    effect <- list(mse = m1$estimate, se = m1$se, mse_const = m0$estimate, se_const = m0$se,
                   r2_effect = 1 - m1$estimate / m0$estimate)
  }

  # ---- learners ----
  notes <- character()
  learners <- .dr_diag_learners(fit, nu, Y, W, w)
  if (any(learners$note)) {
    notes <- c(notes, paste("per-learner errors and losses are NA: this fit stores no per-learner predictions",
                            "(refit with a current UtopiaPlanitia to store them)."))
  }
  learners$note <- NULL

  # ---- failures ----
  ff <- nu$fold_failures
  fcount <- if (!is.null(ff) && nrow(ff)) {
    stats::aggregate(list(failures = rep(1L, nrow(ff))), list(nuisance = ff$nuisance, learner = ff$learner),
                     sum)
  } else NULL
  structure(list(outcome = outcome, propensity = prop, overlap = overlap, scores = scores,
                 effect = effect, learners = learners,
                 failures = list(table = ff, counts = fcount),
                 notes = c(fit$warnings, notes), alpha = alpha, binary = binary,
                 plot_data = list(e = e, e_raw = nu$e.raw, W = W, Y = Y, mu_own = mu_own,
                                  z = dev / sdp, w = w)),
            class = "dr_diagnose")
}

# Weighted AUC (probability that a random positive outranks a random negative,
# ties 1/2) of `score` for the binary `y`.
.dr_wauc <- function(y, score, w) {
  pos <- y == 1
  if (!any(pos) || all(pos)) return(NA_real_)
  o <- order(score)
  s <- score[o]; ww <- w[o]; pp <- pos[o]
  # weight of negatives strictly below each unique score, plus half the ties
  grp <- match(s, unique(s))
  neg_w <- tapply(ww * !pp, grp, sum); pos_w <- tapply(ww * pp, grp, sum)
  neg_w[is.na(neg_w)] <- 0; pos_w[is.na(pos_w)] <- 0
  cum_neg <- cumsum(neg_w) - neg_w
  sum(pos_w * (cum_neg + 0.5 * neg_w)) / (sum(pos_w) * sum(neg_w))
}

.dr_diag_learners <- function(fit, nu, Y, W, w) {
  lo <- nu$learner_oof; lcv <- nu$learner_cv; ew <- nu$ensemble_weights
  rows <- list()
  target <- function(nm) {
    switch(nm, mu0 = list(y = Y, r = which(W == 0L)), mu1 = list(y = Y, r = which(W == 1L)),
           treatment = list(y = as.numeric(W), r = seq_along(W)))
  }
  err <- function(nm, p) {
    tg <- target(nm); r <- tg$r
    sum(w[r] * (tg$y[r] - p[r])^2) / sum(w[r])
  }
  estimating <- !isTRUE(nu$e.known)
  nuis <- c("mu0", "mu1", if (estimating) "treatment")
  lab <- fit$meta$learners$nuisance
  for (nm in nuis) {
    if (!is.null(lo) && !is.null(lo[[nm]])) {
      M <- lo[[nm]]
      lnames <- colnames(M)
      if (is.null(lnames)) lnames <- paste0("learner", seq_len(ncol(M)))
      for (j in seq_len(ncol(M))) {
        cvr <- if (is.null(lcv)) NULL else lcv[lcv$nuisance == nm & lcv$learner == lnames[j], , drop = FALSE]
        wt <- if (is.list(ew) && !is.null(ew[[nm]]) && lnames[j] %in% names(ew[[nm]])) {
          unname(ew[[nm]][lnames[j]])
        } else NA_real_
        rows[[length(rows) + 1L]] <- data.frame(
          nuisance = nm, learner = lnames[j],
          loss = if (!is.null(cvr) && nrow(cvr)) cvr$loss[1L] else NA_real_,
          metric = if (!is.null(cvr) && nrow(cvr)) cvr$metric[1L] else NA_character_,
          mse_oof = err(nm, M[, j]), weight = wt, note = FALSE, stringsAsFactors = FALSE)
      }
    } else {
      p <- switch(nm, mu0 = nu$mu0, mu1 = nu$mu1, treatment = nu$e.raw)
      meep_old <- identical(fit$meta$path, "meep")
      if (meep_old) {
        lnames <- if (is.list(ew) && !is.null(ew[[nm]])) names(ew[[nm]]) else lab
        if (is.null(lnames)) lnames <- lab
        for (l in lnames) {
          wt <- if (is.list(ew) && !is.null(ew[[nm]]) && l %in% names(ew[[nm]])) unname(ew[[nm]][l]) else NA_real_
          rows[[length(rows) + 1L]] <- data.frame(nuisance = nm, learner = l, loss = NA_real_,
                                                  metric = NA_character_,
                                                  mse_oof = if (length(lnames) == 1L) err(nm, p) else NA_real_,
                                                  weight = wt, note = TRUE, stringsAsFactors = FALSE)
        }
      } else {
        rows[[length(rows) + 1L]] <- data.frame(nuisance = nm, learner = lab, loss = NA_real_,
                                                metric = NA_character_, mse_oof = err(nm, p), weight = 1,
                                                note = FALSE, stringsAsFactors = FALSE)
      }
    }
  }
  out <- do.call(rbind, rows)
  out$selected <- ifelse(is.na(out$weight), NA, out$weight > 0)
  out <- out[, c("nuisance", "learner", "loss", "metric", "mse_oof", "weight", "selected", "note")]
  rownames(out) <- NULL
  out
}

#' @rdname dr_diagnose
#' @param x A `"dr_diagnose"` object.
#' @param ... Unused.
#' @export
print.dr_diagnose <- function(x, ...) {
  rule <- strrep("-", 62)
  cat(rule, "\nDiagnostics of the DR-learner fit\n", rule, "\n", sep = "")
  cat("Outcome models (out-of-fold, on the arm they predict)\n")
  print(x$outcome[, c("arm", "n", "mse", "se", "rmse", "r2", "auc")], row.names = FALSE, digits = 3)
  cat("\nPropensity\n")
  p <- x$propensity
  if (isTRUE(p$known)) {
    cat("  known; quantiles:", paste(sprintf("%.3f", p$summary[1:5]), collapse = " "), "\n")
  } else {
    cat(sprintf("  AUC %.3f; Brier %.4f; calibration intercept %.3f, slope %.3f; %d clipped\n",
                p$auc, p$brier, p$calibration_intercept, p$calibration_slope, p$n_clipped))
  }
  o <- x$overlap
  cat(sprintf("\nOverlap: share of e below 0.05 %.3f, above 0.95 %.3f\n",
              o$share_below_0.05, o$share_above_0.95))
  print(o$ess, row.names = FALSE, digits = 3)
  s <- x$scores
  cat(sprintf(paste0("\nScores: sd %.3f, excess kurtosis %.2f, %d beyond 5 sd, ",
                     "top 1%% carry %.1f%% of the squared deviations\n"),
              s$sd, s$excess_kurtosis, s$n_beyond_5sd, 100 * s$share_ss_top1pct))
  cat(sprintf("  ATE %.4f (SE %.4f); winsorised at 1%%/99%% %.4f (SE %.4f); difference %.4f\n",
              s$ate, s$ate_se, s$ate_wins, s$ate_wins_se, s$ate_diff))
  if (!is.null(x$effect)) {
    cat(sprintf("\nEffect model: out-of-fold MSE vs scores %.4f (constant: %.4f), R2 %.4f (descriptive)\n",
                x$effect$mse, x$effect$mse_const, x$effect$r2_effect))
  }
  cat("\nLearners\n")
  print(x$learners, row.names = FALSE, digits = 3)
  if (!is.null(x$failures$counts)) {
    cat("\nLearner fit failures:\n"); print(x$failures$counts, row.names = FALSE)
  }
  for (nt in x$notes) cat("  Note: ", nt, "\n", sep = "")
  invisible(x)
}
