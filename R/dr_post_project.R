#' Projections and tests of the doubly robust scores on the moderators
#'
#' Weighted least squares of the cross-fitted doubly robust scores of a
#' [dr_learner()] fit on one moderator at a time (a screen with multiplicity
#' adjustment), on a named subset, or on all moderators jointly, with
#' heteroskedasticity-robust (HC3) or, when the fit has clusters,
#' cluster-robust (CR1) standard errors, and Wald/F tests of the slopes. The
#' coefficients are the best linear projection of the individual effect on the
#' moderators; a significant slope is evidence that the effect varies with the
#' moderator (and not only linearly).
#'
#' @details
#' Weights and clusters are taken from the fit. The tests need no sample
#' splitting: no model is fitted to the scores, so they are valid for
#' whatever the nuisance learners were, up to the second-order cross-fitting
#' caveats of the scores themselves (see [dr_learner()]).
#'
#' **Design.** Numeric moderators enter as one column, z-scored with the
#' weighted mean and standard deviation of the rows used when `standardize`
#' (the coefficient is the change in the average score per one standard
#' deviation); factor, character and logical moderators enter as
#' treatment-coded dummies (levels in order, unused levels dropped, never
#' standardised). Rows with a missing value in the columns of a regression
#' are dropped for that regression (`n` is reported). Zero-weight rows are
#' dropped. Constant or aliased columns are dropped with a warning and listed
#' in `$skipped`.
#'
#' **Covariance.** Without clusters, HC3,
#' `(X'WX)^-1 [sum_i (w_i e_i / (1 - h_i))^2 x_i x_i'] (X'WX)^-1`, with
#' reference distributions `t(n - q)` and `F(df1, n - q)`. With clusters,
#' CR1 (Liang-Zeger), `c (X'WX)^-1 [sum_g s_g s_g'] (X'WX)^-1`,
#' `s_g = sum_{i in g} w_i e_i x_i`, `c = G/(G - 1) (n - 1)/(n - q)`, with
#' `t(G - 1)` and `F(df1, G - 1)`. Few clusters make cluster-robust tests
#' liberal; there is no small-cluster correction beyond CR1.
#'
#' **Tests.** Per moderator (or `"joint"`) the robust Wald statistic `W` of
#' the block of its slope coefficients, `F_robust = W / df1` against
#' `F(df1, ddf)` (`p`, the headline) and `p_chisq` against the chi-square
#' distribution. `F_classical` and `p_F_classical` are the homoskedastic F of
#' the nested model comparison (intercept only against the full model) for
#' reference; they are NOT robust to heteroskedasticity or clustering. In the
#' screen (`joint = FALSE`) the per-moderator `p` values are adjusted with
#' [stats::p.adjust()] (`adjust`, Holm by default) into `p_adj`.
#'
#' @param fit A [dr_learner()] fit.
#' @param moderators `NULL` (all columns of `fit$V`) or a character vector of
#'   column names of `fit$V`.
#' @param joint `FALSE`: one regression per moderator (a single name is the
#'   "single moderator" case); `TRUE`: one regression on all selected
#'   moderators.
#' @param standardize Z-score numeric moderators (see Details).
#' @param adjust A method of [stats::p.adjust()] for the screen.
#' @param alpha Confidence intervals have level `1 - alpha`.
#'
#' @return An object of class `"dr_project"`, a list with `table` (one row per
#'   coefficient: `moderator`, `term`, `estimate`, `se`, `stat`, `df`, `p`,
#'   `lower`, `upper`, `n`), `tests` (one row per moderator or `"joint"`:
#'   `moderator`, `df1`, `ddf`, `wald`, `F_robust`, `p`, `p_chisq`, `p_adj`,
#'   `F_classical`, `p_F_classical`, `n`, `vcov`), `joint`, `standardize`,
#'   `skipped` and `alpha`.
#'
#' @seealso [dr_learner()], [dr_curve()], [dr_omnibus()]
#' @examples
#' set.seed(1)
#' n <- 300
#' X <- data.frame(x1 = rnorm(n), x2 = rnorm(n), g = factor(sample(c("a", "b"), n, TRUE)))
#' W <- rbinom(n, 1, 0.5)
#' Y <- X$x1 + W * (1 + X$x2) + rnorm(n)
#' fit <- dr_learner(Y, W, X, e = 0.5, folds = 3, second_stage = "none",
#'                   engine.args = list(frf = list(num.trees = 40)), threads = 1)
#' dr_project(fit)
#' dr_project(fit, joint = TRUE)$tests
#' @export
dr_project <- function(fit, moderators = NULL, joint = FALSE, standardize = TRUE,
                       adjust = "holm", alpha = 0.05) {
  .dr_post_check(fit)
  .dr_check_alpha(alpha)
  if (!is.logical(joint) || length(joint) != 1L || is.na(joint)) {
    stop("joint must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.logical(standardize) || length(standardize) != 1L || is.na(standardize)) {
    stop("standardize must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.character(adjust) || length(adjust) != 1L || !(adjust %in% stats::p.adjust.methods)) {
    stop(sprintf("adjust must be one of: %s.", paste(stats::p.adjust.methods, collapse = ", ")),
         call. = FALSE)
  }
  mods <- .dr_pick_moderators(fit, moderators)
  phi <- fit$scores; w <- .dr_w(fit)
  codes <- .dr_cluster_codes(fit$clusters)
  sk <- new.env(parent = emptyenv()); sk$rows <- list()
  add_skip <- function(m, term, why) {
    sk$rows[[length(sk$rows) + 1L]] <- data.frame(moderator = m, term = term, reason = why,
                                                  stringsAsFactors = FALSE)
  }
  groups <- if (joint) list(mods) else as.list(mods)
  labels <- if (joint) "joint" else mods
  tab <- list(); tests <- list()
  for (gi in seq_along(groups)) {
    ms <- groups[[gi]]
    rows <- which(stats::complete.cases(fit$V[, ms, drop = FALSE]) & w > 0)
    if (length(rows) < 3L) {
      for (m in ms) add_skip(m, NA_character_, "fewer than 3 usable rows")
      next
    }
    cols <- list(); owner <- character()
    for (m in ms) {
      x <- fit$V[[m]][rows]
      if (is.factor(x) || is.character(x) || is.logical(x)) {
        x <- if (is.factor(x)) droplevels(x) else factor(x)
        lv <- levels(x)
        if (length(lv) < 2L) { add_skip(m, NA_character_, "constant"); next }
        for (l in lv[-1L]) {
          cols[[paste0(m, l)]] <- as.numeric(x == l); owner[paste0(m, l)] <- m
        }
      } else {
        x <- as.numeric(x)
        mu <- sum(w[rows] * x) / sum(w[rows])
        if (length(unique(x)) < 2L) { add_skip(m, NA_character_, "constant"); next }
        if (standardize) {
          sw <- sum(w[rows])
          s <- sqrt(sum(w[rows] * (x - mu)^2) / (sw - sum(w[rows]^2) / sw))
          x <- (x - mu) / s
        }
        cols[[m]] <- x; owner[m] <- m
      }
    }
    if (!length(cols)) next
    X <- cbind(`(Intercept)` = 1, do.call(cbind, cols))
    colnames(X) <- c("(Intercept)", names(cols))
    cc <- if (is.null(codes)) NULL else codes[rows]
    reg <- .dr_wls_robust(X, phi[rows], w[rows], cc)
    if (length(reg$dropped)) {
      warning(sprintf("aliased column(s) dropped from the regression of %s: %s.",
                      labels[gi], paste(reg$dropped, collapse = ", ")), call. = FALSE)
      for (d in reg$dropped) add_skip(unname(owner[d]), d, "aliased")
    }
    slope <- which(names(reg$coef) != "(Intercept)")
    if (!length(slope)) next
    bt <- .dr_block_test(reg, slope)
    y_r <- phi[rows][reg$keep_row]; w_r <- w[rows][reg$keep_row]
    rss0 <- sum(w_r * (y_r - sum(w_r * y_r) / sum(w_r))^2)
    dfr <- reg$n - reg$q
    fcl <- ((rss0 - reg$rss) / length(slope)) / (reg$rss / dfr)
    tq <- stats::qt(1 - alpha / 2, reg$ddf)
    se <- sqrt(diag(reg$vcov)); est <- reg$coef; stat <- est / se
    own <- ifelse(names(est) == "(Intercept)", "(Intercept)", owner[names(est)])
    tab[[gi]] <- data.frame(moderator = if (joint) own else ifelse(own == "(Intercept)", labels[gi], own),
                            term = names(est), estimate = unname(est), se = unname(se),
                            stat = unname(stat), df = reg$ddf,
                            p = 2 * stats::pt(-abs(unname(stat)), reg$ddf),
                            lower = unname(est - tq * se), upper = unname(est + tq * se), n = reg$n,
                            stringsAsFactors = FALSE)
    tests[[gi]] <- data.frame(moderator = labels[gi], df1 = bt$df1, ddf = bt$ddf, wald = bt$wald,
                              F_robust = bt$F_robust, p = bt$p, p_chisq = bt$p_chisq, p_adj = NA_real_,
                              F_classical = fcl,
                              p_F_classical = stats::pf(fcl, length(slope), dfr, lower.tail = FALSE),
                              n = reg$n, vcov = reg$vcov_type, stringsAsFactors = FALSE)
  }
  skipped <- if (length(sk$rows)) do.call(rbind, sk$rows) else
    data.frame(moderator = character(), term = character(), reason = character(), stringsAsFactors = FALSE)
  tab_df <- if (length(tab)) do.call(rbind, tab) else NULL
  tests_df <- if (length(tests)) do.call(rbind, tests) else NULL
  if (is.null(tests_df)) {
    stop("no moderator could be projected: ",
         paste(sprintf("%s (%s)", skipped$moderator, skipped$reason), collapse = ", "), ".", call. = FALSE)
  }
  tests_df$p_adj <- if (joint) tests_df$p else stats::p.adjust(tests_df$p, method = adjust)
  rownames(tab_df) <- NULL; rownames(tests_df) <- NULL
  structure(list(table = tab_df, tests = tests_df, joint = joint, standardize = standardize,
                 skipped = skipped, alpha = alpha, adjust = if (joint) NA_character_ else adjust),
            class = "dr_project")
}

#' @rdname dr_project
#' @param x A `"dr_project"` object.
#' @param ... Unused.
#' @export
print.dr_project <- function(x, ...) {
  rule <- strrep("-", 62)
  cat(rule, "\nProjection of the doubly robust scores on the moderators\n", rule, "\n", sep = "")
  tt <- x$tests
  cat(sprintf("  Covariance: %s; %s; numeric moderators %s\n", paste(unique(tt$vcov), collapse = "/"),
              if (x$joint) "one joint regression" else
                sprintf("one regression per moderator (p adjusted: %s)", x$adjust),
              if (x$standardize) "standardised" else "on their own scale"))
  show <- tt[, c("moderator", "df1", "ddf", "F_robust", "p", "p_adj", "n")]
  print(show, row.names = FALSE, digits = 3)
  if (nrow(x$skipped)) {
    cat("  Skipped: ", paste(sprintf("%s (%s)", x$skipped$moderator, x$skipped$reason), collapse = ", "),
        "\n", sep = "")
  }
  invisible(x)
}
