# Internal helpers and exported thin wrappers around the compiled core of
# dr_learner(). Validation lives here; the C++ functions are `dr_cpp_*`.

# ---- RNG state (same pattern as MLbalance) ----------------------------------

.dr_save_rng <- function() {
  if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
    get(".Random.seed", envir = globalenv(), inherits = FALSE)
  } else {
    NULL
  }
}

.dr_restore_rng <- function(state) {
  if (is.null(state)) {
    if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
      rm(".Random.seed", envir = globalenv())
    }
  } else {
    assign(".Random.seed", state, envir = globalenv())
  }
  invisible(NULL)
}

# ---- small scalar checks ----------------------------------------------------

.dr_is_whole <- function(x) {
  is.numeric(x) && length(x) == 1L && is.finite(x) && x == floor(x)
}

.dr_check_seed <- function(seed) {
  if (!.dr_is_whole(seed) || abs(seed) > 2^53) {
    stop("seed must be a single finite whole number with |seed| <= 2^53.",
         call. = FALSE)
  }
  as.numeric(seed)
}

# ---- clusters and folds -----------------------------------------------------

.dr_cluster_codes <- function(clusters) {
  if (is.null(clusters)) return(NULL)
  if (is.integer(clusters)) {
    codes <- dr_cpp_dense_codes(as.integer(clusters))
    if (!is.null(codes)) return(codes)
  }
  match(clusters, unique(clusters)) - 1L
}

# Dense sorted mapping of arbitrary fold ids to 1..K.
.dr_fold_map <- function(folds) {
  match(folds, sort(unique(folds)))
}

#' Assign cross-fitting folds
#'
#' Deterministic fold assignment used by [dr_learner()]. Units (rows, or
#' clusters when `clusters` is given) are shuffled with a seeded
#' xoshiro256** generator in compiled code and dealt into `K` folds whose
#' sizes differ by at most one. Whole clusters always share a fold. R's own
#' random number generator is neither read nor changed.
#'
#' @param n Number of rows (positive integer).
#' @param K Number of folds, `2 <= K <=` number of units.
#' @param clusters `NULL` or a vector of length `n` giving the cluster of each
#'   row (any type, no missing values).
#' @param seed Single finite whole number, `|seed| <= 2^53`.
#' @return Integer vector of length `n` with fold ids `1..K`.
#' @examples
#' dr_folds(10, K = 3)
#' dr_folds(6, K = 2, clusters = c(1, 1, 2, 2, 3, 3))
#' @export
dr_folds <- function(n, K = 5L, clusters = NULL, seed = 1995) {
  if (!.dr_is_whole(n) || n < 1) {
    stop("n must be a single positive whole number.", call. = FALSE)
  }
  if (!.dr_is_whole(K) || K < 2) {
    stop("K must be a single whole number >= 2.", call. = FALSE)
  }
  seed <- .dr_check_seed(seed)
  if (!is.null(clusters)) {
    if (length(clusters) != n || anyNA(clusters)) {
      stop("clusters must have length n and no missing values.",
           call. = FALSE)
    }
  }
  codes <- .dr_cluster_codes(clusters)
  n_units <- if (is.null(codes)) n else max(codes) + 1L
  if (K > n_units) {
    stop(sprintf("K (%d) is larger than the number of units (%d).",
                 as.integer(K), as.integer(n_units)), call. = FALSE)
  }
  dr_cpp_folds(as.integer(n), as.integer(K), codes, seed)
}

#' Doubly robust pseudo-outcomes
#'
#' Computes the Kennedy DR-learner score
#' `phi = mu1 - mu0 + W (Y - mu1) / e - (1 - W) (Y - mu0) / (1 - e)`
#' in compiled code. No clipping is applied and missing values propagate.
#'
#' @param Y Numeric outcome.
#' @param W Treatment indicator, 0/1 (numeric, integer or logical).
#' @param e Propensity score: a scalar or a vector of length `length(Y)`,
#'   every non-missing value strictly inside `(0, 1)`.
#' @param mu0,mu1 Numeric vectors of (out-of-fold) outcome predictions under
#'   control and treatment.
#' @return Numeric vector of pseudo-outcomes, same length as `Y`.
#' @examples
#' dr_pseudo(Y = c(1, 2, 3, 4), W = c(0, 1, 0, 1), e = 0.5,
#'           mu0 = c(1, 1, 1, 1), mu1 = c(2, 2, 2, 2))
#' @export
dr_pseudo <- function(Y, W, e, mu0, mu1) {
  n <- length(Y)
  if (!is.numeric(Y) || !(is.numeric(W) || is.logical(W)) || !is.numeric(e) ||
      !is.numeric(mu0) || !is.numeric(mu1)) {
    stop("Y, W, e, mu0 and mu1 must be numeric.", call. = FALSE)
  }
  if (length(W) != n || !(length(e) == 1L || length(e) == n) ||
      length(mu0) != n || length(mu1) != n) {
    stop("Y, W, e, mu0 and mu1 must have the same length (e may be a scalar).",
         call. = FALSE)
  }
  # W is 0/1-checked and e range-checked inside the compiled code (one pass
  # each); a scalar e is used as is rather than recycled.
  dr_cpp_pseudo(Y, W, e, mu0, mu1)
}

#' Average effect and standard error from DR scores
#'
#' Weighted mean of the scores with the (optionally cluster-robust) standard
#' error used by [dr_learner()]: with `vt_i = n w_i / sum(w)`,
#' `r_i = phi_i - tau` and cluster sums `s_h = sum_{i in h} vt_i r_i`, the
#' variance is `sum_h s_h^2 / n^2 * H / (H - 1)`; without clusters every unit
#' is its own cluster. Sums are accumulated in extended precision in compiled
#' code.
#'
#' @param scores Numeric vector of pseudo-outcomes; missing values are an
#'   error (never dropped).
#' @param weights `NULL` or non-negative numeric weights (not all zero).
#' @param clusters `NULL` or a vector of cluster labels, same length as
#'   `scores`. Labels may be of any type but may not be missing: a `NA` label
#'   is an error (rows are never dropped or put in a cluster of their own).
#' @param alpha Confidence level is `1 - alpha`.
#' @return A list with `estimate`, `se` (`NA` with a warning when there is a
#'   single cluster), `ci`, `alpha`, `n`, `n_clusters` and `weighted`.
#' @examples
#' set.seed(1)
#' dr_ate(rnorm(50, mean = 0.5))
#' @export
dr_ate <- function(scores, weights = NULL, clusters = NULL, alpha = 0.05) {
  if (!is.numeric(scores) || length(scores) < 2L) {
    stop("scores must be a numeric vector of length >= 2.", call. = FALSE)
  }
  if (anyNA(scores) || any(!is.finite(scores))) {
    stop("scores contain missing or non-finite values; they are never dropped.",
         call. = FALSE)
  }
  n <- length(scores)
  if (!is.null(weights)) .dr_check_weights(weights, n)
  if (!is.null(clusters)) {
    if (length(clusters) != n || anyNA(clusters)) {
      stop("clusters must have the same length as scores and no missing values.",
           call. = FALSE)
    }
  }
  if (!is.numeric(alpha) || length(alpha) != 1L || !is.finite(alpha) ||
      alpha <= 0 || alpha >= 1) {
    stop("alpha must be a single number in (0, 1).", call. = FALSE)
  }
  res <- dr_cpp_ate(as.numeric(scores),
                    if (is.null(weights)) NULL else as.numeric(weights),
                    .dr_cluster_codes(clusters))
  if (is.na(res$se)) {
    warning("only one cluster: the standard error is not identified (NA).",
            call. = FALSE)
  }
  z <- stats::qnorm(1 - alpha / 2)
  list(estimate = res$estimate, se = res$se,
       ci = c(lower = res$estimate - z * res$se,
              upper = res$estimate + z * res$se),
       alpha = alpha, n = res$n, n_clusters = res$n_clusters,
       weighted = !is.null(weights))
}

.dr_check_weights <- function(weights, n) {
  if (!is.numeric(weights) || length(weights) != n) {
    stop("weights must be a numeric vector of length n.", call. = FALSE)
  }
  if (anyNA(weights) || any(!is.finite(weights))) {
    stop("weights must be finite with no missing values.", call. = FALSE)
  }
  if (any(weights < 0)) stop("weights must be non-negative.", call. = FALSE)
  if (!(sum(weights) > 0)) stop("weights must not all be zero.", call. = FALSE)
  invisible(TRUE)
}

#' Extract the DR scores
#'
#' @param object A fitted [dr_learner()] object.
#' @return Numeric vector of doubly robust pseudo-outcomes (one per row).
#' @export
dr_scores <- function(object) {
  if (!inherits(object, "dr_learner")) {
    stop("object must be a dr_learner fit (see ?dr_learner).", call. = FALSE)
  }
  object$scores
}

# ---- covariate preparation --------------------------------------------------

# Validate and normalise a covariate table. Returns a plain data.frame.
.dr_prep_covariates <- function(X, n = NULL, what = "X") {
  if (is.matrix(X)) {
    if (!(is.numeric(X) || is.logical(X))) {
      stop(sprintf("%s: a matrix must be numeric or logical (use a data.frame for factors or character).",
                   what), call. = FALSE)
    }
    cn <- colnames(X)
    X <- as.data.frame(X, stringsAsFactors = FALSE)
    if (is.null(cn)) names(X) <- paste0("X", seq_len(ncol(X)))
  } else if (is.data.frame(X)) {
    X <- as.data.frame(X, stringsAsFactors = FALSE)
  } else {
    stop(sprintf("%s must be a data.frame or a matrix.", what), call. = FALSE)
  }
  if (ncol(X) < 1L) stop(sprintf("%s must have at least one column.", what),
                         call. = FALSE)
  if (!is.null(n) && nrow(X) != n) {
    stop(sprintf("%s has %d rows but Y has length %d.", what, nrow(X), n),
         call. = FALSE)
  }
  nm <- names(X)
  if (is.null(nm) || anyNA(nm) || any(!nzchar(nm)) || anyDuplicated(nm)) {
    stop(sprintf("%s: column names must be unique and non-empty.", what),
         call. = FALSE)
  }
  if (any(startsWith(nm, ".dr_"))) {
    stop(sprintf("%s: column names must not start with '.dr_'.", what),
         call. = FALSE)
  }
  for (j in seq_along(X)) {
    col <- X[[j]]
    if (is.character(col)) {
      col <- factor(col, levels = sort(unique(col[!is.na(col)])))
    } else if (is.factor(col)) {
      # keep as is (ordered stays ordered)
    } else if (is.numeric(col)) {
      col[is.nan(col)] <- NA
      if (any(is.infinite(col))) {
        stop(sprintf("%s: column '%s' contains infinite values.", what, nm[j]),
             call. = FALSE)
      }
    } else if (is.logical(col)) {
      # kept
    } else {
      stop(sprintf("%s: unsupported column type for '%s' (class %s); use numeric, integer, logical, factor or character.",
                   what, nm[j], paste(class(col), collapse = "/")),
           call. = FALSE)
    }
    if (all(is.na(col))) {
      stop(sprintf("%s: column '%s' is entirely missing.", what, nm[j]),
           call. = FALSE)
    }
    X[[j]] <- col
  }
  rownames(X) <- NULL
  X
}

# Training template (names, classes, levels) used to align newdata.
.dr_template <- function(V) {
  list(names = names(V),
       classes = vapply(V, function(z) {
         if (is.factor(z)) "factor" else if (is.logical(z)) "logical"
         else if (is.integer(z)) "integer" else "numeric"
       }, character(1)),
       levels = lapply(V, function(z) if (is.factor(z)) levels(z) else NULL),
       ordered = vapply(V, is.ordered, logical(1)))
}

# Align newdata to the training template of the effect covariates.
.dr_align_newdata <- function(newdata, template) {
  nms <- template$names
  if (is.matrix(newdata)) {
    cn <- colnames(newdata)
    nd <- as.data.frame(newdata, stringsAsFactors = FALSE)
    if (is.null(cn)) {
      if (ncol(nd) != length(nms)) {
        stop(sprintf("newdata has no column names and %d columns; expected %d (in training order).",
                     ncol(nd), length(nms)), call. = FALSE)
      }
      names(nd) <- nms
    }
  } else if (is.data.frame(newdata)) {
    nd <- as.data.frame(newdata, stringsAsFactors = FALSE)
  } else {
    stop("newdata must be a data.frame or a matrix.", call. = FALSE)
  }
  miss <- setdiff(nms, names(nd))
  if (length(miss)) {
    stop(sprintf("newdata is missing effect-covariate column(s): %s.",
                 paste(miss, collapse = ", ")), call. = FALSE)
  }
  nd <- nd[, nms, drop = FALSE]
  n_unseen <- 0L
  for (j in seq_along(nms)) {
    col <- nd[[j]]
    cls <- template$classes[[j]]
    if (cls == "factor") {
      if (!(is.character(col) || is.factor(col) || all(is.na(col)))) {
        stop(sprintf("newdata column '%s' must be a factor or character.",
                     nms[j]), call. = FALSE)
      }
      chr <- as.character(col)
      lv <- template$levels[[j]]
      bad <- !is.na(chr) & !(chr %in% lv)
      n_unseen <- n_unseen + sum(bad)
      chr[bad] <- NA
      col <- factor(chr, levels = lv, ordered = template$ordered[[j]])
    } else if (cls == "logical") {
      if (!is.logical(col)) {
        stop(sprintf("newdata column '%s' must be logical.", nms[j]),
             call. = FALSE)
      }
    } else {
      if (!is.numeric(col)) {
        stop(sprintf("newdata column '%s' must be numeric.", nms[j]),
             call. = FALSE)
      }
      col[is.nan(col)] <- NA
      if (any(is.infinite(col))) {
        stop(sprintf("newdata column '%s' contains infinite values.", nms[j]),
             call. = FALSE)
      }
    }
    nd[[j]] <- col
  }
  if (n_unseen > 0L) {
    warning(sprintf("%d newdata value(s) have factor levels not seen in training and were set to NA.",
                    n_unseen), call. = FALSE)
  }
  rownames(nd) <- NULL
  nd
}
