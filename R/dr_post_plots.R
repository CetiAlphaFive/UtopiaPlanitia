# ggplot2 plots for the post-estimation tools of dr_learner(). They follow the
# package's plotting conventions (serif theme, grey panel, house colours) and
# return the ggplot object.

.dr_need_ggplot2 <- function() {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Package 'ggplot2' is required but not installed.", call. = FALSE)
  }
  invisible(TRUE)
}

#' Plot moderator curves
#'
#' One panel per moderator: a line with a pointwise interval ribbon for
#' continuous moderators (and a lighter ribbon for the uniform band when
#' `band = TRUE` was used), a point with an interval per level for discrete
#' moderators (levels are drawn at their position and named above the
#' interval). A dashed line marks the average effect and a grey line zero.
#'
#' @param x A [dr_curve()] object.
#' @param moderators `NULL` (all curves in `x`) or a subset of its moderators.
#' @param ncol Number of panel columns (`NULL`: chosen by ggplot2).
#' @param ate Draw the average effect as a dashed line.
#' @param ... Unused.
#' @return A `ggplot` object.
#' @seealso [dr_curve()]
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' set.seed(1)
#' n <- 300
#' X <- data.frame(x1 = rnorm(n), g = factor(sample(c("a", "b"), n, TRUE)))
#' W <- rbinom(n, 1, 0.5)
#' Y <- X$x1 + W * (1 + X$x1) + rnorm(n)
#' fit <- dr_learner(Y, W, X, e = 0.5, folds = 3, second_stage = "none",
#'                   engine.args = list(frf = list(num.trees = 40)), threads = 1)
#' plot(dr_curve(fit, n_grid = 20))
#' @importFrom rlang .data
#' @method plot dr_curve
#' @export
plot.dr_curve <- function(x, moderators = NULL, ncol = NULL, ate = TRUE, ...) {
  .dr_need_ggplot2()
  cv <- x$curves
  if (!nrow(cv)) stop("there are no curves to plot (see $notes).", call. = FALSE)
  if (!is.null(moderators)) {
    bad <- setdiff(moderators, unique(cv$moderator))
    if (length(bad)) {
      stop(sprintf("moderators not in the curves: %s.", paste(bad, collapse = ", ")), call. = FALSE)
    }
    cv <- cv[cv$moderator %in% moderators, , drop = FALSE]
  }
  cv$moderator <- factor(cv$moderator, levels = unique(cv$moderator))
  disc <- cv$type == "discrete"
  cv$pos <- cv$x
  for (m in unique(as.character(cv$moderator[disc]))) {
    i <- which(cv$moderator == m)
    cv$pos[i] <- seq_along(i)
  }
  cont <- cv[!disc, , drop = FALSE]; dsc <- cv[disc, , drop = FALSE]
  blue <- "#1f78b4"
  p <- ggplot2::ggplot(cv, ggplot2::aes(x = .data[["pos"]], y = .data[["estimate"]]))
  p <- p + ggplot2::geom_hline(yintercept = 0, color = "gray60", linewidth = 0.4)
  if (isTRUE(ate)) {
    p <- p + ggplot2::geom_hline(yintercept = x$ate$estimate, linetype = "dashed",
                                 color = "darkorange1", linewidth = 0.5)
  }
  if (nrow(cont)) {
    if (any(is.finite(cont$lower_band))) {
      p <- p + ggplot2::geom_ribbon(data = cont, ggplot2::aes(ymin = .data[["lower_band"]],
                                                              ymax = .data[["upper_band"]]),
                                    fill = blue, alpha = 0.12)
    }
    p <- p +
      ggplot2::geom_ribbon(data = cont, ggplot2::aes(ymin = .data[["lower"]], ymax = .data[["upper"]]),
                           fill = blue, alpha = 0.25) +
      ggplot2::geom_line(data = cont, color = blue, linewidth = 0.8)
  }
  if (nrow(dsc)) {
    p <- p +
      ggplot2::geom_pointrange(data = dsc, ggplot2::aes(ymin = .data[["lower"]], ymax = .data[["upper"]]),
                               color = blue, size = 0.5) +
      ggplot2::geom_text(data = dsc, ggplot2::aes(y = .data[["upper"]], label = .data[["level"]]),
                         vjust = -0.6, size = 3.2, family = "serif", na.rm = TRUE)
  }
  p <- p +
    ggplot2::facet_wrap(ggplot2::vars(.data[["moderator"]]), scales = "free_x", ncol = ncol) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.05, 0.12))) +
    ggplot2::labs(x = NULL, y = "Average doubly robust score (effect)") +
    .utopia_pdp_theme()
  if (!nrow(cont)) p <- p + ggplot2::theme(axis.text.x = ggplot2::element_blank(),
                                           axis.ticks.x = ggplot2::element_blank())
  p
}

#' Plot variable importance of moderators
#'
#' Horizontal bars of the estimated importance sorted descending, with the
#' two-sided confidence interval as whiskers; terms whose adjusted p-value is
#' below `alpha` are drawn in orange.
#'
#' @param x A [dr_vimp()] object.
#' @param scale `"relative"` (importance divided by the variance of the scores)
#'   or `"absolute"`.
#' @param ... Unused.
#' @return A `ggplot` object.
#' @seealso [dr_vimp()]
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' set.seed(1)
#' n <- 300
#' X <- data.frame(x1 = rnorm(n), x2 = rnorm(n))
#' W <- rbinom(n, 1, 0.5)
#' Y <- X$x1 + W * (1 + X$x2) + rnorm(n)
#' fit <- dr_learner(Y, W, X, e = 0.5, folds = 3, second_stage = "crossfit",
#'                   engine.args = list(frf = list(num.trees = 40)), threads = 1)
#' lin <- function(V_train, y_train, w_train, V_test) {
#'   d <- V_train; d$.y <- y_train
#'   as.numeric(predict(lm(.y ~ ., data = d, weights = w_train), V_test))
#' }
#' plot(dr_vimp(fit, learner = lin))
#' @importFrom rlang .data
#' @method plot dr_vimp
#' @export
plot.dr_vimp <- function(x, scale = c("relative", "absolute"), ...) {
  .dr_need_ggplot2()
  scale <- match.arg(scale)
  d <- x$table
  den <- if (scale == "relative") x$var_phi else 1
  d$est <- d$estimate / den; d$lo <- d$lower / den; d$hi <- d$upper / den
  d$sig <- ifelse(is.finite(d$p_adj) & d$p_adj < x$alpha, "sig", "ns")
  d$term <- factor(d$term, levels = d$term[order(d$est)])
  xb <- .utopia_vi_xbreaks(c(d$est, d$lo, d$hi))
  ggplot2::ggplot(d, ggplot2::aes(x = .data[["est"]], y = .data[["term"]])) +
    ggplot2::geom_vline(xintercept = 0, color = "gray60", linewidth = 0.4) +
    ggplot2::geom_col(ggplot2::aes(fill = .data[["sig"]]), alpha = 0.75, width = 0.65) +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = .data[["lo"]], xmax = .data[["hi"]]),
                           width = 0.25, color = "black", orientation = "y") +
    ggplot2::geom_point(size = 3, shape = 18, color = "black") +
    ggplot2::scale_fill_manual(values = c(sig = "darkorange", ns = "#1f78b4"), guide = "none") +
    ggplot2::scale_x_continuous(breaks = xb$breaks, limits = xb$limits,
                                expand = ggplot2::expansion(mult = c(0, 0.02))) +
    ggplot2::labs(title = "Variable importance for the effect",
                  caption = sprintf("Orange: adjusted p < %g (one-sided, %s)", x$alpha, x$adjust),
                  x = if (scale == "relative") "Importance (share of the variance of the scores)" else
                    "Importance (squared error scale)", y = NULL) +
    .utopia_pdp_theme()
}

#' Plot diagnostics of a DR-learner fit
#'
#' @param x A [dr_diagnose()] object.
#' @param which One of `"overlap"` (histogram of the propensity used, by arm,
#'   with the clipping bounds), `"calibration"` (binned propensity calibration
#'   when the propensity was estimated, else binned out-of-fold predicted
#'   against observed outcome by arm), `"learners"` (out-of-fold error, or the
#'   cross-validated loss when errors are unavailable, per learner and
#'   nuisance, labelled with the stack weight) or `"scores"` (histogram of the
#'   standardised scores with marks at plus and minus five standard
#'   deviations).
#' @param ... Unused.
#' @return A `ggplot` object (one plot per call).
#' @seealso [dr_diagnose()]
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' set.seed(1)
#' n <- 300
#' X <- data.frame(x1 = rnorm(n), x2 = rnorm(n))
#' W <- rbinom(n, 1, 0.5)
#' Y <- X$x1 + W * (1 + X$x2) + rnorm(n)
#' fit <- dr_learner(Y, W, X, folds = 3, second_stage = "none",
#'                   engine.args = list(frf = list(num.trees = 40)), threads = 1)
#' plot(dr_diagnose(fit), which = "overlap")
#' @importFrom rlang .data
#' @method plot dr_diagnose
#' @export
plot.dr_diagnose <- function(x, which = c("overlap", "calibration", "learners", "scores"), ...) {
  .dr_need_ggplot2()
  which <- match.arg(which)
  pd <- x$plot_data
  arm_cols <- c(control = "dodgerblue1", treated = "darkorange1")
  arm_lab <- function(W) factor(ifelse(W == 1L, "treated", "control"), levels = c("control", "treated"))
  if (which == "overlap") {
    d <- data.frame(e = pd$e, arm = arm_lab(pd$W))
    p <- ggplot2::ggplot(d, ggplot2::aes(x = .data[["e"]], fill = .data[["arm"]])) +
      ggplot2::geom_histogram(position = "identity", alpha = 0.5, bins = 30, boundary = 0) +
      ggplot2::scale_fill_manual(values = arm_cols, name = NULL) +
      ggplot2::labs(title = "Overlap", x = "Propensity score used", y = "Count") +
      .utopia_pdp_theme()
    b <- x$propensity$bounds
    if (!is.null(b)) {
      p <- p + ggplot2::geom_vline(xintercept = b, linetype = "dashed", color = "gray30")
    }
    return(p)
  }
  if (which == "calibration") {
    if (!isTRUE(x$propensity$known)) {
      d <- x$propensity$calibration
      return(ggplot2::ggplot(d, ggplot2::aes(x = .data[["predicted"]], y = .data[["observed"]])) +
               ggplot2::geom_abline(slope = 1, intercept = 0, color = "gray50", linetype = "dashed") +
               ggplot2::geom_line(color = "#1f78b4") +
               ggplot2::geom_point(ggplot2::aes(size = .data[["n"]]), color = "#1f78b4") +
               ggplot2::scale_size_continuous(guide = "none") +
               ggplot2::labs(title = "Propensity calibration (out-of-fold)",
                             x = "Mean predicted propensity", y = "Observed share treated") +
               .utopia_pdp_theme())
    }
    rows <- lapply(c(0L, 1L), function(a) {
      i <- which(pd$W == a)
      br <- unique(stats::quantile(pd$mu_own[i], seq(0, 1, length.out = 11L), names = FALSE))
      b <- cut(pd$mu_own[i], br, include.lowest = TRUE, labels = FALSE)
      do.call(rbind, lapply(sort(unique(b)), function(k) {
        j <- i[b == k]
        data.frame(arm = arm_lab(a)[1L], predicted = sum(pd$w[j] * pd$mu_own[j]) / sum(pd$w[j]),
                   observed = sum(pd$w[j] * pd$Y[j]) / sum(pd$w[j]), n = length(j))
      }))
    })
    d <- do.call(rbind, rows)
    return(ggplot2::ggplot(d, ggplot2::aes(x = .data[["predicted"]], y = .data[["observed"]],
                                           color = .data[["arm"]])) +
             ggplot2::geom_abline(slope = 1, intercept = 0, color = "gray50", linetype = "dashed") +
             ggplot2::geom_line() + ggplot2::geom_point(size = 2) +
             ggplot2::scale_color_manual(values = arm_cols, name = NULL) +
             ggplot2::labs(title = "Outcome model calibration (out-of-fold, by arm)",
                           x = "Mean predicted outcome", y = "Mean observed outcome") +
             .utopia_pdp_theme())
  }
  if (which == "learners") {
    d <- x$learners
    use_mse <- any(is.finite(d$mse_oof))
    d$value <- if (use_mse) d$mse_oof else d$loss
    d <- d[is.finite(d$value), , drop = FALSE]
    if (!nrow(d)) stop("there are no per-learner errors or losses to plot.", call. = FALSE)
    d$nuisance <- factor(d$nuisance, levels = unique(d$nuisance))
    d$lab <- ifelse(is.na(d$weight), "", sprintf("w = %.2f", d$weight))
    d$sel <- ifelse(!is.na(d$weight) & d$weight > 0, "selected", "other")
    return(ggplot2::ggplot(d, ggplot2::aes(x = .data[["learner"]], y = .data[["value"]])) +
             ggplot2::geom_col(ggplot2::aes(fill = .data[["sel"]]), width = 0.65, alpha = 0.8) +
             ggplot2::geom_text(ggplot2::aes(label = .data[["lab"]]), vjust = -0.4, size = 3.2,
                                family = "serif") +
             ggplot2::scale_fill_manual(values = c(selected = "#1f78b4", other = "gray60"), guide = "none") +
             ggplot2::facet_wrap(ggplot2::vars(.data[["nuisance"]]), scales = "free") +
             ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.15))) +
             ggplot2::labs(title = "Nuisance learners", x = NULL,
                           y = if (use_mse) "Out-of-fold squared error" else "Cross-validated loss") +
             .utopia_pdp_theme())
  }
  d <- data.frame(z = pd$z)
  ggplot2::ggplot(d, ggplot2::aes(x = .data[["z"]])) +
    ggplot2::geom_histogram(bins = 60, fill = "#1f78b4", alpha = 0.75) +
    ggplot2::geom_vline(xintercept = c(-5, 5), linetype = "dashed", color = "darkorange1") +
    ggplot2::labs(title = "Doubly robust scores", x = "Standardised score (SD units)", y = "Count") +
    .utopia_pdp_theme()
}
