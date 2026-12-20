# dr_curve(): by-hand level means and sandwich SEs, type detection, invariance, bands, RNG hygiene
library(UtopiaPlanitia)

test_that("discrete curve equals the weighted level mean and its sandwich SE (weights, clusters)", {
  d <- dp_d2(); n <- d$n
  set.seed(9); w <- runif(n, 0.5, 2); cl <- rep(seq_len(n / 5), each = 5)
  for (cfg in c("unw", "w", "w+cl")) {
    f <- switch(cfg, unw = dp_fit(d), w = dp_fit(d, weights = w), `w+cl` = dp_fit(d, weights = w, clusters = cl))
    ww <- if (cfg == "unw") rep(1, n) else w; cc <- if (cfg == "w+cl") cl else NULL
    cu <- dr_curve(f, "G")$curves
    expect_equal(nrow(cu), 3L)
    for (g in c("a", "b", "c")) {
      i <- d$X$G == g; r <- cu[cu$level == g, ]
      expect_lt(abs(r$estimate - weighted.mean(f$scores[i], ww[i])), 1e-10)
      expect_lt(abs(r$se - dp_lvl_se(f$scores[i], ww[i], if (is.null(cc)) NULL else cc[i])), 1e-8)
      expect_equal(r$n, sum(i))
    }
  }
})

test_that("weights = 1 equals NULL weights and clusters = seq_len(n) equals no clusters", {
  d <- dp_d2(); n <- d$n
  a <- dr_curve(dp_fit(d), c("G", "X1"))$curves
  b <- dr_curve(dp_fit(d, weights = rep(1, n)), c("G", "X1"))$curves
  c2 <- dr_curve(dp_fit(d, clusters = seq_len(n)), c("G", "X1"))$curves
  expect_equal(a, b, tolerance = 0); expect_equal(a, c2, tolerance = 1e-12)
})

test_that("type auto-detection, forced types, constants and few-distinct-values moderators", {
  set.seed(3); n <- 400
  X <- data.frame(c2 = sample(0:1, n, TRUE), c4 = sample(1:4, n, TRUE), c12 = sample(1:12, n, TRUE), c40 = sample(1:40, n, TRUE),
                  c7 = sample(1:7, n, TRUE), cst = 1, chr = sample(letters[1:3], n, TRUE), x = rnorm(n))
  W <- rbinom(n, 1, 0.5); Y <- rnorm(n) + W
  f <- UtopiaPlanitia::dr_learner(Y, W, X, V = X, e = 0.5, second_stage = "none", engine.args = dp_ea, threads = 1)
  r <- dr_curve(f, c("c2", "c4", "c12", "c7", "cst", "chr", "x"))
  ty <- unique(r$curves[, c("moderator", "type")]); ty <- setNames(ty$type, ty$moderator)
  expect_identical(unname(ty[c("c2", "c4", "chr")]), rep("discrete", 3))
  expect_identical(unname(ty[c("c12", "c7", "x")]), rep("continuous", 3))
  expect_false("cst" %in% r$curves$moderator); expect_true(any(grepl("cst", r$notes)))
  c7 <- r$curves[r$curves$moderator == "c7", ]
  expect_true(all(is.finite(c7$estimate)) && all(is.finite(c7$se)))
  expect_error(dr_curve(f, "chr", type = c(chr = "continuous")), "continuous")
  expect_no_error(dr_curve(f, "c40", type = c(c40 = "discrete")))
})

test_that("continuous curve: honours bw, notes a floored bw, is affine invariant, band is reproducible and RNG-clean", {
  d <- dp_d1(600, 11, 3); d$X$X3s <- 3 + 2 * d$X$X3
  f <- dp_fit(d, V = d$X[, c("X3", "X3s")])
  b <- dr_curve(f, "X3", bw = 0.8); expect_equal(b$bandwidth$h, 0.8)
  lo <- dr_curve(f, "X3", bw = 1e-4); expect_true(lo$bandwidth$floored); expect_gt(lo$bandwidth$h, 1e-4); expect_true(any(grepl("below", lo$notes)))
  a <- dr_curve(f, "X3"); s <- dr_curve(f, "X3s")
  expect_lt(max(abs(3 + 2 * a$curves$x - s$curves$x)), 1e-10)
  expect_lt(max(abs(a$curves$estimate - s$curves$estimate)), 1e-6); expect_lt(max(abs(a$curves$se - s$curves$se)), 1e-6)
  expect_equal(s$bandwidth$h / a$bandwidth$h, 2, tolerance = 1e-6)
  set.seed(77); s0 <- .Random.seed
  b1 <- dr_curve(f, "X3", band = TRUE, B = 200, seed = 5); expect_identical(.Random.seed, s0)
  b2 <- dr_curve(f, "X3", band = TRUE, B = 200, seed = 5); expect_identical(b1$curves, b2$curves)
  cc <- b1$curves; expect_true(all(cc$lower_band <= cc$lower + 1e-12 & cc$upper_band >= cc$upper - 1e-12))
  expect_identical(dr_curve(f, "X3")$curves, a$curves); expect_identical(.Random.seed, s0)
})

test_that("continuous curve recovers a linear truth (n = 1500)", {
  d <- dp_d1(1500, 5, 3); f <- dp_fit(d); cu <- dr_curve(f, "X3")$curves
  for (v in c(-0.5, 0, 0.5)) { k <- which.min(abs(cu$x - v)); expect_lt(abs(cu$estimate[k] - 0.5 - cu$x[k]), 0.4); expect_gt(cu$upper[k] - cu$lower[k], 0.05) }
})

test_that("invalid input and NA handling give clear messages", {
  d <- dp_d1(); f <- dp_fit(d)
  expect_error(dr_curve(list(1)), "dr_learner"); expect_error(dr_curve(f, "Zzz"), "not found"); expect_error(dr_curve(f, character(0)), "non-empty")
  expect_error(dr_curve(f, alpha = 1), "alpha"); expect_error(dr_curve(f, alpha = 0), "alpha")
  f$V$X1[1:40] <- NA; f$V$X2 <- NA_real_
  r <- dr_curve(f, c("X1", "X2", "X3"))
  expect_equal(r$n_used[["X1"]], 360); expect_equal(r$n_used[["X2"]], 0); expect_true(any(grepl("X2", r$notes)))
  expect_identical(r$curves[r$curves$moderator == "X3", "estimate"], dr_curve(f, "X3")$curves$estimate)
  # a level with a single cluster: se NA with a note, not an error
  d2 <- dp_d2(); cl <- ifelse(d2$X$G == "c", 999L, sample(1:60, d2$n, TRUE))
  r2 <- dr_curve(dp_fit(d2, clusters = cl), "G"); expect_true(is.na(r2$curves$se[r2$curves$level == "c"])); expect_true(length(r2$notes) > 0)
})
