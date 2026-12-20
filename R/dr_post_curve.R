#' Moderator curves: the average effect as a function of one moderator
#'
#' For each chosen effect covariate (moderator) of a [dr_learner()] fit, the
#' average treatment effect as a function of that covariate alone,
#' `m_j(v) = E[phi | V_j = v]`, where `phi` are the cross-fitted doubly robust
#' scores of the fit (`dr_scores(fit)`). Discrete moderators give the by-level
#' weighted means; continuous moderators give a local-quadratic smooth with
#' robust bias-corrected pointwise intervals. The curves describe the scores;
#' they are not model-based partial dependence, and no fitted effect model
#' (and no second-stage prediction) enters the inference.
#'
#' @details
#' **Types.** A moderator is discrete if it is a factor, character, logical, or
#' numeric with at most `discrete_max` distinct non-missing values; otherwise
#' continuous. A numeric moderator with fewer than three distinct values is
#' always discrete. `type` overrides the detection by name. Rows with a
#' missing value of the moderator are dropped for that moderator only (the
#' scores are never imputed); `n_used` reports the rows kept.
#'
#' **Discrete moderators.** For each level the weighted mean of the scores and
#' the linearised standard error of [dr_ate()] (cluster-robust, with the
#' small-sample factor `H/(H - 1)` for the `H` clusters present in the level;
#' `NA` when a level has fewer than two clusters). Levels with fewer than
#' `min_n` rows are flagged `sparse`.
#'
#' **Continuous moderators.** At each of `n_grid` equally spaced points between
#' the weighted `trim` and `1 - trim` quantiles, a local quadratic regression
#' with an Epanechnikov kernel (sample weights multiply the kernel). The
#' standard error is the leverage-adjusted (HC3-type) cluster-robust sandwich
#' of the local fit. A single bandwidth `h` per moderator minimises the
#' weighted leave-one-out cross-validation risk of the local-linear fit over a
#' 25-point geometric grid, subject to a floor: every grid point's window must
#' hold at least `max(min_n, 10)` rows and at least four distinct values of the
#' moderator (this is what makes moderators with few distinct values work).
#' Interval validity: the local quadratic at the bandwidth of the local-linear
#' risk is the robust bias-corrected estimator of Calonico, Cattaneo and
#' Titiunik (2014) with equal estimation and bias bandwidths, whose interval
#' is valid at that bandwidth without undersmoothing. The conditions are that
#' the curve is smooth (about three derivatives), that the density of the
#' moderator is bounded away from zero on the grid, and that the bandwidth is
#' in the range of the theory; a user-supplied `bw` is the user's own
#' statement of this and is floored at the minimum window with a note.
#' Cross-validation ignores clustering (selection only).
#'
#' **Bands.** `band = TRUE` adds `lower_band`/`upper_band`, a sup-t band from
#' a multiplier bootstrap of the same cluster influence contributions that
#' enter the standard errors (`B` Gaussian multipliers, one per cluster). It is
#' asymptotic, ignores the smoothing bias, and is never narrower than the
#' pointwise interval. The default claim is pointwise only. Random numbers
#' are drawn from a local stream; the global random number state is
#' restored.
#'
#' @param fit A [dr_learner()] fit.
#' @param moderators `NULL` (all columns of `fit$V`) or a character vector of
#'   column names of `fit$V`.
#' @param type Optional named character vector overriding the detected type,
#'   for example `c(age = "continuous", party = "discrete")`. A factor or
#'   character moderator cannot be continuous.
#' @param discrete_max Numeric moderators with at most this many distinct
#'   values are discrete.
#' @param n_grid Number of grid points of a continuous curve.
#' @param trim Tail fraction (weighted) excluded from the grid on each side.
#' @param bw `NULL` (cross-validated) or a positive number, or a named
#'   numeric vector of bandwidths by moderator, in units of the moderator. The
#'   cross-validated bandwidth is itself noisy: it can occasionally pick a much
#'   smaller bandwidth and give a wiggly curve (the intervals remain valid).
#'   Look at `$bandwidth` and supply `bw` to fix it.
#' @param min_n Minimum rows for a level to be non-sparse, and (with 10) for
#'   the smoothing window; a moderator with fewer than `2 * min_n` usable rows
#'   is skipped.
#' @param band Add uniform sup-t bands (see Details).
#' @param B Number of multiplier draws for the band.
#' @param alpha Intervals have level `1 - alpha`.
#' @param seed Seed of the local random stream used for the band.
#'
#' @return An object of class `"dr_curve"`, a list with `curves` (data.frame:
#'   `moderator`, `type`, `level`, `x`, `estimate`, `se`, `lower`, `upper`,
#'   `n`, `sparse`, `lower_band`, `upper_band`), `bandwidth` (data.frame:
#'   `moderator`, `h`, `h_cv`, `h_floor`, `floored`), `n_used` (named
#'   integer), `ate` (the fit's average effect), `alpha`, `notes` and `call`.
#'   Plot with [plot.dr_curve()].
#'
#' @references
#' Calonico, S., Cattaneo, M. D. and Titiunik, R. (2014). Robust nonparametric
#' confidence intervals for regression-discontinuity designs. *Econometrica*,
#' 82(6), 2295-2326.
#'
#' @seealso [dr_learner()], [dr_project()], [dr_vimp()], [plot.dr_curve()]
#' @examples
#' set.seed(1)
#' n <- 300
#' X <- data.frame(x1 = rnorm(n), x2 = rnorm(n), g = factor(sample(c("a", "b"), n, TRUE)))
#' W <- rbinom(n, 1, 0.5)
#' Y <- X$x1 + W * (1 + X$x2) + rnorm(n)
#' fit <- dr_learner(Y, W, X, e = 0.5, folds = 3, second_stage = "none",
#'                   engine.args = list(frf = list(num.trees = 40)), threads = 1)
#' cv <- dr_curve(fit, n_grid = 20)
#' cv
#' @export
dr_curve <- function(fit, moderators = NULL, type = NULL, discrete_max = 6L,
                     n_grid = 50L, trim = 0.05, bw = NULL, min_n = 10L,
                     band = FALSE, B = 2000L, alpha = 0.05, seed = 1995) {
  cl <- match.call()
  .dr_post_check(fit)
  .dr_check_alpha(alpha)
  if (!.dr_is_whole(discrete_max) || discrete_max < 1) {
    stop("discrete_max must be a single whole number >= 1.", call. = FALSE)
  }
  if (!.dr_is_whole(n_grid) || n_grid < 5) stop("n_grid must be a whole number >= 5.", call. = FALSE)
  if (!is.numeric(trim) || length(trim) != 1L || !is.finite(trim) || trim < 0 || trim >= 0.5) {
    stop("trim must be a single number in [0, 0.5).", call. = FALSE)
  }
  if (!.dr_is_whole(min_n) || min_n < 2) stop("min_n must be a whole number >= 2.", call. = FALSE)
  if (!is.logical(band) || length(band) != 1L || is.na(band)) {
    stop("band must be TRUE or FALSE.", call. = FALSE)
  }
  if (!.dr_is_whole(B) || B < 100) stop("B must be a whole number >= 100.", call. = FALSE)
  seed <- .dr_check_seed(seed)
  mods <- .dr_pick_moderators(fit, moderators)
  if (!is.null(type)) {
    if (!is.character(type) || is.null(names(type)) || !all(type %in% c("continuous", "discrete"))) {
      stop("type must be a named character vector with values \"continuous\" or \"discrete\".",
           call. = FALSE)
    }
    bad <- setdiff(names(type), names(fit$V))
    if (length(bad)) {
      stop(sprintf("type names not found in fit$V: %s.", paste(bad, collapse = ", ")), call. = FALSE)
    }
  }
  if (!is.null(bw)) {
    ok <- is.numeric(bw) && length(bw) >= 1L && all(is.finite(bw)) && all(bw > 0)
    if (!ok || (length(bw) > 1L && is.null(names(bw)))) {
      stop("bw must be a positive number or a named vector of positive numbers.", call. = FALSE)
    }
  }
  rng <- .dr_save_rng()
  on.exit(.dr_restore_rng(rng), add = TRUE)

  phi <- fit$scores
  w <- fit$weights
  codes_all <- .dr_cluster_codes(fit$clusters)
  z <- stats::qnorm(1 - alpha / 2)
  notes <- character()
  curves <- list(); bwd <- list(); n_used <- integer()
  for (m in mods) {
    x0 <- fit$V[[m]]
    ok <- !is.na(x0)
    n_used[m] <- sum(ok)
    if (sum(ok) < 2L * min_n) {
      notes <- c(notes, sprintf("%s: skipped (%d usable rows, fewer than 2 * min_n = %d).",
                                m, sum(ok), 2L * min_n))
      next
    }
    xs <- x0[ok]
    nd <- length(unique(xs))
    if (nd < 2L) {
      notes <- c(notes, sprintf("%s: skipped (constant).", m))
      next
    }
    non_num <- is.factor(xs) || is.character(xs)
    detected <- if (non_num || is.logical(xs) || nd <= discrete_max || nd < 3L) "discrete" else "continuous"
    ty <- if (!is.null(type) && m %in% names(type)) type[[m]] else detected
    if (ty == "continuous" && non_num) {
      stop(sprintf("moderator '%s' is a factor/character and cannot be continuous.", m), call. = FALSE)
    }
    if (ty == "continuous" && nd < 3L) {
      notes <- c(notes, sprintf("%s: fewer than 3 distinct values, treated as discrete.", m))
      ty <- "discrete"
    }
    rows <- which(ok)
    sub_codes <- if (is.null(codes_all)) NULL else match(codes_all[rows], unique(codes_all[rows])) - 1L
    sub_w <- if (is.null(w)) NULL else w[rows]
    if (ty == "discrete") {
      res <- .dr_curve_discrete(m, xs, phi[rows], sub_w, sub_codes, min_n, z, band, B, alpha, seed)
      notes <- c(notes, res$notes)
      curves[[m]] <- res$df
    } else {
      bw_m <- NULL
      if (!is.null(bw)) {
        bw_m <- if (length(bw) == 1L && is.null(names(bw))) bw[[1L]] else if (m %in% names(bw)) bw[[m]] else NULL
      }
      res <- .dr_curve_continuous(m, as.numeric(xs), phi[rows], sub_w, sub_codes, min_n,
                                  n_grid, trim, bw_m, z, band, B, alpha, seed)
      notes <- c(notes, res$notes)
      curves[[m]] <- res$df
      bwd[[m]] <- res$bw
    }
  }
  if (!length(curves)) {
    warning("no moderator could be described; see $notes.", call. = FALSE)
  }
  empty_curves <- data.frame(moderator = character(), type = character(), level = character(),
                             x = numeric(), estimate = numeric(), se = numeric(), lower = numeric(),
                             upper = numeric(), n = integer(), sparse = logical(),
                             lower_band = numeric(), upper_band = numeric(), stringsAsFactors = FALSE)
  curves_df <- if (length(curves)) do.call(rbind, unname(curves)) else empty_curves
  rownames(curves_df) <- NULL
  bw_df <- if (length(bwd)) do.call(rbind, unname(bwd)) else
    data.frame(moderator = character(), h = numeric(), h_cv = numeric(), h_floor = numeric(),
               floored = logical(), stringsAsFactors = FALSE)
  rownames(bw_df) <- NULL
  structure(list(curves = curves_df, bandwidth = bw_df, n_used = n_used, ate = fit$ate,
                 alpha = alpha, notes = notes, call = cl), class = "dr_curve")
}

# ---- discrete moderators -----------------------------------------------------

.dr_curve_discrete <- function(m, xs, phi, w, codes, min_n, z, band, B, alpha, seed) {
  if (is.factor(xs)) {
    xs <- droplevels(xs)
    lev <- levels(xs); chr <- as.character(xs); xnum <- rep(NA_real_, length(lev))
  } else if (is.logical(xs)) {
    lev <- c("FALSE", "TRUE")[c(any(!xs), any(xs))]
    chr <- as.character(xs); xnum <- as.numeric(lev == "TRUE")
  } else if (is.character(xs)) {
    lev <- sort(unique(xs)); chr <- xs; xnum <- rep(NA_real_, length(lev))
  } else {
    u <- sort(unique(xs)); lev <- format(u, trim = TRUE, digits = 15); chr <- format(xs, trim = TRUE, digits = 15)
    xnum <- u
  }
  g <- match(chr, lev) - 1L
  res <- dr_cpp_group_means(phi, w, g, codes, band)
  notes <- character()
  few <- which(res$n_clusters < 2L)
  if (length(few)) {
    notes <- sprintf("%s: level(s) %s have fewer than two clusters: standard error not identified (NA).",
                     m, paste(lev[few], collapse = ", "))
  }
  est <- res$estimate; se <- res$se
  df <- data.frame(moderator = m, type = "discrete", level = lev, x = xnum,
                   estimate = est, se = se, lower = est - z * se, upper = est + z * se,
                   n = res$n, sparse = res$n < min_n, lower_band = NA_real_, upper_band = NA_real_,
                   stringsAsFactors = FALSE)
  if (band) {
    cc <- .dr_supt(res$influence, se, z, B, alpha, seed)
    df$lower_band <- est - cc * se; df$upper_band <- est + cc * se
  }
  list(df = df, notes = notes)
}

# Sup-t critical value from the cluster influence matrix (clusters x points).
.dr_supt <- function(psi, se, z, B, alpha, seed) {
  use <- which(is.finite(se) & se > 0)
  if (!length(use)) return(NA_real_)
  psi <- psi[, use, drop = FALSE]; se <- se[use]
  Hn <- nrow(psi)
  set.seed(seed)
  chunk <- max(1L, min(B, floor(2e6 / max(Hn, 1L))))
  tmax <- numeric(0); done <- 0L
  while (done < B) {
    b <- min(chunk, B - done)
    xi <- matrix(stats::rnorm(b * Hn), b, Hn)
    tt <- abs(xi %*% psi) / rep(se, each = b)
    tmax <- c(tmax, apply(tt, 1L, max))
    done <- done + b
  }
  max(stats::quantile(tmax, 1 - alpha, names = FALSE, type = 7), z)
}

# ---- continuous moderators ---------------------------------------------------

.dr_wquantile <- function(x, w, p) {
  o <- order(x); x <- x[o]; w <- w[o]
  cw <- cumsum(w) / sum(w)
  vapply(p, function(pp) x[which(cw >= pp - 1e-12)[1L]], numeric(1))
}

# Smallest bandwidth such that every grid window (open) has >= m rows and
# >= 4 distinct x values.
.dr_h_floor <- function(x, grid, m) {
  ux <- sort(unique(x))
  hf <- 0
  for (g in grid) {
    d <- sort(abs(x - g))
    dm <- d[min(m, length(d))]
    du <- sort(abs(ux - g))
    d4 <- du[min(4L, length(du))]
    hf <- max(hf, dm, d4)
  }
  hf * (1 + 1e-6) + 1e-12 * max(1, abs(max(x)))
}

.dr_curve_continuous <- function(m, x, phi, w, codes, min_n, n_grid, trim, bw_m, z, band, B, alpha, seed) {
  notes <- character()
  wv <- if (is.null(w)) rep(1, length(x)) else w
  rng_x <- range(x)
  lo <- .dr_wquantile(x, wv, trim)[1L]; hi <- .dr_wquantile(x, wv, 1 - trim)[1L]
  if (!(hi > lo)) { lo <- rng_x[1L]; hi <- rng_x[2L] }
  grid <- seq(lo, hi, length.out = n_grid)
  hf <- .dr_h_floor(x, grid, max(min_n, 10L))
  hmax <- max(0.5 * diff(rng_x), 2 * hf)
  h_cv <- NA_real_
  if (is.null(bw_m)) {
    hgrid <- exp(seq(log(hf), log(hmax), length.out = 25L))
    cvm <- dr_cpp_loclin_cv(x, phi, w, hgrid)
    okr <- rowSums(!is.finite(cvm)) == 0L
    if (sum(okr) >= max(min_n, 10L)) {
      risk <- colSums(cvm[okr, , drop = FALSE])
      h_cv <- hgrid[which.min(risk)]
    } else {
      h_cv <- hf
      notes <- c(notes, sprintf("%s: cross-validation could not be evaluated; the minimum window was used.", m))
    }
    h <- h_cv
  } else {
    h <- bw_m
    if (h < hf) {
      notes <- c(notes, sprintf("%s: bandwidth %.4g is below the minimum window %.4g and was raised to it.",
                                m, h, hf))
      h <- hf
    }
  }
  lp <- dr_cpp_locpoly(x, phi, w, codes, grid, h, band, FALSE)
  est <- lp$estimate; se <- lp$se
  df <- data.frame(moderator = m, type = "continuous", level = NA_character_, x = grid,
                   estimate = est, se = se, lower = est - z * se, upper = est + z * se,
                   n = lp$n, sparse = FALSE, lower_band = NA_real_, upper_band = NA_real_,
                   stringsAsFactors = FALSE)
  if (band) {
    cc <- .dr_supt(lp$influence, se, z, B, alpha, seed)
    df$lower_band <- est - cc * se; df$upper_band <- est + cc * se
  }
  bwf <- data.frame(moderator = m, h = h, h_cv = h_cv, h_floor = hf,
                    floored = !is.null(bw_m) && bw_m < hf, stringsAsFactors = FALSE)
  list(df = df, bw = bwf, notes = notes)
}

#' @rdname dr_curve
#' @param x A `"dr_curve"` object.
#' @param ... Unused.
#' @export
print.dr_curve <- function(x, ...) {
  rule <- strrep("-", 62)
  cat(rule, "\nModerator curves (average doubly robust score)\n", rule, "\n", sep = "")
  cat(sprintf("  Average effect: %.4f  (level %g%%)\n", x$ate$estimate, 100 * (1 - x$alpha)))
  cv <- x$curves
  for (m in unique(cv$moderator)) {
    d <- cv[cv$moderator == m, , drop = FALSE]
    if (d$type[1L] == "discrete") {
      desc <- sprintf("%d levels", nrow(d))
    } else {
      desc <- sprintf("h = %.4g", x$bandwidth$h[x$bandwidth$moderator == m])
    }
    cat(sprintf("  %-18s %-10s n = %5d  %-12s estimate range [%.3f, %.3f]\n", m, d$type[1L],
                x$n_used[[m]], desc, min(d$estimate, na.rm = TRUE), max(d$estimate, na.rm = TRUE)))
  }
  if (nrow(cv)) {
    cat(rule, "\n", sep = "")
    print(utils::head(cv[, c("moderator", "level", "x", "estimate", "se", "lower", "upper", "n")], 6L),
          row.names = FALSE, digits = 3)
  }
  for (nt in x$notes) cat("  Note: ", nt, "\n", sep = "")
  invisible(x)
}
