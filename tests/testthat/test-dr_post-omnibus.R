# dr_omnibus(): pooled quantities vs lm / grf, sequential by-hand folds, refusals
library(UtopiaPlanitia)

test_that("oof pooled slope / SE and AUTOC / QINI equal lm and grf (unweighted and weighted + clusters)", {
  skip_if_not_installed("grf")
  d <- dp_d1(500, 41)
  for (cfg in c("plain", "wcl")) {
    if (cfg == "plain") { f <- dp_fit(d, "nested"); w <- rep(1, d$n); cl <- NULL; gw <- NULL }
    else { set.seed(3); w <- runif(d$n, 0.5, 2); cl <- rep(seq_len(d$n / 5), each = 5); f <- dp_fit(d, "nested", weights = w, clusters = cl); gw <- w }
    o <- dr_omnibus(f, "oof")$table
    ct <- f$tau - weighted.mean(f$tau, w); fit <- lm(f$scores ~ ct, weights = w)
    V <- dp_robust_vcov(model.matrix(fit), resid(fit), w, cl)
    expect_lt(abs(o$estimate[o$test == "slope"] - coef(fit)[[2]]), 1e-10); expect_lt(abs(o$se[o$test == "slope"] - sqrt(V[2, 2])), 1e-8)
    for (tg in c("AUTOC", "QINI")) {
      g <- grf::rank_average_treatment_effect.fit(f$scores, f$tau, target = tg, R = 2, sample.weights = gw, clusters = cl)$estimate
      expect_lt(abs(o$estimate[o$test == tg] - g), 1e-10)
    }
    expect_true(all(is.finite(o$p)) && all(o$p >= 0 & o$p <= 1))
  }
})

test_that("sequential folds equal a by-hand recomputation with an OLS learner; combined stat = sum(t)/sqrt(K-1)", {
  skip_if_not_installed("grf")
  d <- dp_d1(500, 42); f <- dp_fit(d, "crossfit"); s <- dr_omnibus(f, "sequential", learner = dp_ols)
  fo <- sort(unique(f$folds)); K <- length(fo); phi <- f$scores
  expect_identical(sort(unique(s$folds$fold)), fo[-1])
  for (k in 2:K) {
    tr <- f$folds %in% fo[seq_len(k - 1)]; te <- f$folds == fo[k]
    pr <- dp_ols(f$V[tr, ], phi[tr], NULL, f$V[te, ]); cc <- pr - mean(pr); fit <- lm(phi[te] ~ cc)
    V <- dp_robust_vcov(model.matrix(fit), resid(fit), rep(1, sum(te)), NULL)
    r <- s$folds[s$folds$test == "slope" & s$folds$fold == fo[k], ]
    expect_lt(abs(r$estimate - coef(fit)[[2]]), 1e-8); expect_lt(abs(r$t - coef(fit)[[2]] / sqrt(V[2, 2])), 1e-8)
    for (tg in c("AUTOC", "QINI")) {
      g <- grf::rank_average_treatment_effect.fit(phi[te], pr, target = tg, R = 2)$estimate
      expect_lt(abs(s$folds$estimate[s$folds$test == tg & s$folds$fold == fo[k]] - g), 1e-8)
    }
  }
  for (tt in c("slope", "AUTOC", "QINI")) {
    expect_lt(abs(s$table$stat[s$table$test == tt] - sum(s$folds$t[s$folds$test == tt]) / sqrt(K - 1)), 1e-8)
    expect_lt(abs(s$table$p[s$table$test == tt] - pnorm(s$table$stat[s$table$test == tt], lower.tail = FALSE)), 1e-10)
  }
})

test_that("the headline sequential p-values reject on a planted effect and not on the null", {
  d <- dp_d1(600, 43); pl <- dr_omnibus(dp_fit(d, "crossfit"))$table
  expect_true(all(pl$p < 0.01)); expect_true(all(pl$p > 0))
  set.seed(44); n <- 600; X <- as.data.frame(matrix(rnorm(n * 4), n, 4)); names(X) <- paste0("X", 1:4); W <- rbinom(n, 1, 0.5)
  dn <- list(Y = X$X1 + W * 0.5 + rnorm(n), W = W, X = X, n = n)
  expect_true(all(dr_omnibus(dp_fit(dn, "crossfit"))$table$p > 0.001))
})

test_that("refusals: none, oof on crossfit, K = 2, constant predictions, bad input", {
  d <- dp_d1(); fn <- dp_fit(d, "none"); fc <- dp_fit(d, "crossfit")
  expect_error(dr_omnibus(fn, "sequential"), "no stored effect learner"); expect_error(dr_omnibus(fn, "oof"), "nested")
  expect_no_error(dr_omnibus(fn, "sequential", learner = dp_ols))
  expect_warning(dr_omnibus(fc, "oof"), "second-order")
  f2 <- dp_fit(d, "crossfit", folds = 2); expect_error(dr_omnibus(f2, "sequential"), "K >= 3")
  r <- suppressWarnings(dr_omnibus(fc, "sequential", learner = function(Vt, yt, wt, Vv) rep(0, nrow(Vv))))
  expect_true(all(is.na(r$table$p))); expect_true(all(!is.na(r$table$reason)))
  expect_error(dr_omnibus(1), "dr_learner")
  set.seed(1); s0 <- .Random.seed; a <- dr_omnibus(fc); b <- dr_omnibus(fc); expect_identical(a, b); expect_identical(.Random.seed, s0)
})

test_that("tiny n warns about fold sizes instead of failing inside a helper", {
  set.seed(1); n <- 40; X <- as.data.frame(matrix(rnorm(n * 3), n, 3)); W <- rbinom(n, 1, 0.5); Y <- X$V1 + W + rnorm(n)
  f <- suppressWarnings(UtopiaPlanitia::dr_learner(Y, W, X, V = X, e = 0.5, second_stage = "crossfit", engine.args = dp_ea, threads = 1))
  expect_warning(o <- dr_omnibus(f), "smallest test fold"); expect_s3_class(o, "dr_omnibus")
})
