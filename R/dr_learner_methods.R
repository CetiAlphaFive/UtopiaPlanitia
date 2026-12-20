# S3 methods for "dr_learner" objects.

.dr_fmt_ate <- function(label, a) {
  sprintf("  %-28s %8.4f  (SE: %7.4f)  [%.4f, %.4f]", label, a$estimate, a$se,
          a$ci[1L], a$ci[2L])
}

#' Methods for dr_learner objects
#'
#' @param x,object A fitted [dr_learner()] object.
#' @param newdata For `predict()`: `NULL` (out-of-fold CATE of the training
#'   rows) or a data.frame/matrix with the effect covariates. Columns are
#'   matched by name (by position for a matrix without column names), extra
#'   columns are ignored, characters become factors, factor levels are
#'   aligned to training (unseen levels become `NA` with a warning) and
#'   `NA` is passed to the learner. Predictions on new data come from the
#'   final effect model and are not subject to cross-fitting honesty.
#' @param ... Unused.
#' @return `print()` returns `x` invisibly; `summary()` an object of class
#'   `"summary.dr_learner"`; `predict()` and `fitted()` numeric vectors.
#' @name dr_learner-methods
NULL

#' @rdname dr_learner-methods
#' @export
print.dr_learner <- function(x, ...) {
  rule <- strrep("-", 62)
  cat(rule, "\n", sep = "")
  cat("Doubly Robust Learner (Kennedy DR-learner)\n")
  cat(rule, "\n", sep = "")
  m <- x$meta
  cat(sprintf("  %-28s %s (%s path)\n", "Engine:", m$engine, m$path))
  cat(sprintf("  %-28s %d (K = %d folds)\n", "Observations:", x$n, x$K))
  cat(sprintf("  %-28s %s\n", "Second stage:", m$second_stage))
  cat(sprintf("  %-28s %s%s\n", "Propensity:", m$propensity,
              if (x$nuisance$n_clipped > 0L)
                sprintf(" (%d clipped)", x$nuisance$n_clipped) else ""))
  cat(sprintf("  %-28s %s\n", "Outcome family:", m$outcome_family))
  if (!is.null(x$clusters)) {
    cat(sprintf("  %-28s %d\n", "Clusters:", x$ate$n_clusters))
  }
  cat(rule, "\n", sep = "")
  cat(.dr_fmt_ate(if (is.null(x$weights)) "Average effect (ATE):" else "Population ATE (weighted):",
                  x$ate), "\n", sep = "")
  if (!is.null(x$ate_sample)) {
    cat(.dr_fmt_ate("Sample ATE (unweighted):", x$ate_sample), "\n", sep = "")
  }
  cat(rule, "\n", sep = "")
  for (w in x$warnings) cat("  Warning: ", w, "\n", sep = "")
  invisible(x)
}

.dr_qsum <- function(v) {
  if (is.null(v)) return(NULL)
  c(stats::quantile(v, c(0, 0.25, 0.5, 0.75, 1), names = FALSE),
    mean = mean(v), sd = stats::sd(v))
}

#' @rdname dr_learner-methods
#' @export
summary.dr_learner <- function(object, ...) {
  nu <- object$nuisance
  qn <- c("min", "q25", "median", "q75", "max", "mean", "sd")
  nm <- function(v) if (is.null(v)) NULL else stats::setNames(v, qn)
  phi <- object$scores
  sdp <- stats::sd(phi)
  ps <- NULL
  if (!is.null(nu$e)) {
    ps <- list(summary = nm(.dr_qsum(nu$e)), n_clipped = nu$n_clipped,
               share_outside = mean(nu$e < 0.05 | nu$e > 0.95),
               known = nu$e.known)
  }
  out <- list(
    ate = object$ate, ate_sample = object$ate_sample, propensity = ps,
    mu0 = nm(.dr_qsum(nu$mu0)), mu1 = nm(.dr_qsum(nu$mu1)),
    scores = c(nm(.dr_qsum(phi)),
               share_extreme = mean(abs(phi - mean(phi)) > 5 * sdp)),
    cate = nm(.dr_qsum(object$tau)),
    fold_sizes = table(factor(object$folds)),
    fold_failures = nu$fold_failures,
    learners = object$meta$learners, timing = object$timing,
    meta = object$meta, n = object$n, K = object$K
  )
  class(out) <- "summary.dr_learner"
  out
}

#' @rdname dr_learner-methods
#' @export
print.summary.dr_learner <- function(x, ...) {
  rule <- strrep("-", 62)
  cat(rule, "\nSummary: Doubly Robust Learner\n", rule, "\n", sep = "")
  cat(sprintf("  %-28s %s / %s\n", "Learners (nuisance/effect):",
              x$learners$nuisance, x$learners$effect))
  cat(.dr_fmt_ate("ATE:", x$ate), "\n", sep = "")
  if (!is.null(x$ate_sample)) cat(.dr_fmt_ate("Sample ATE:", x$ate_sample), "\n", sep = "")
  p <- function(label, v) {
    if (is.null(v)) return(invisible())
    cat(sprintf("  %-12s", label), paste(sprintf("%s=%.3f", names(v), v), collapse = "  "), "\n")
  }
  cat(rule, "\n", sep = "")
  if (!is.null(x$propensity)) {
    p("propensity", x$propensity$summary)
    cat(sprintf("  clipped: %d; share outside [0.05, 0.95]: %.3f\n",
                x$propensity$n_clipped, x$propensity$share_outside))
  }
  p("mu0", x$mu0); p("mu1", x$mu1); p("scores", x$scores); p("CATE", x$cate)
  cat("  fold sizes:", paste(x$fold_sizes, collapse = " "), "\n")
  if (!is.null(x$fold_failures)) {
    cat("  learner fit failures:", nrow(x$fold_failures), "\n")
  }
  cat(sprintf("  time (s): nuisance %.2f, effect %.2f, total %.2f\n",
              x$timing[["nuisance"]], x$timing[["effect"]], x$timing[["total"]]))
  invisible(x)
}

#' @rdname dr_learner-methods
#' @export
predict.dr_learner <- function(object, newdata = NULL, ...) {
  if (is.null(object$effect_model)) {
    stop("this fit has no effect model (second_stage = \"none\"); refit with second_stage = \"nested\" or \"crossfit\".",
         call. = FALSE)
  }
  if (is.null(newdata)) return(object$tau)
  em <- object$effect_model
  nd <- .dr_align_newdata(newdata, em$template)
  p <- switch(em$kind,
    frf = .dr_frf_predict(em$model, nd, FALSE),
    meep = as.numeric(stats::predict(em$model, newdata = nd, nuisance = "outcome")),
    mlr3 = as.numeric(em$model$predict_newdata(nd)$response),
    stop("unknown effect model kind.", call. = FALSE))
  if (length(p) != nrow(nd)) {
    stop("the effect model returned the wrong number of predictions.", call. = FALSE)
  }
  p
}

#' @rdname dr_learner-methods
#' @export
fitted.dr_learner <- function(object, ...) {
  if (is.null(object$tau)) {
    stop("no CATE available (second_stage = \"none\").", call. = FALSE)
  }
  object$tau
}
