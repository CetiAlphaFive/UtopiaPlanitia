# dr_diagnose(): by-hand outcome MSE, AUC, ESS, score tails; works without a second stage
library(UtopiaPlanitia)

dp_auc <- function(y, s) { r <- rank(s); n1 <- sum(y == 1); n0 <- sum(y == 0); (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0) }

test_that("outcome MSE, R2, ESS and score-tail shares match by-hand values (known propensity, weights)", {
  d <- dp_d2(); set.seed(4); w <- runif(d$n, 0.5, 2)
  for (ww in list(NULL, w)) {
    f <- dp_fit(d, "crossfit", weights = ww); dg <- dr_diagnose(f); wv <- if (is.null(ww)) rep(1, d$n) else ww
    mu <- ifelse(f$W == 1, f$nuisance$mu1, f$nuisance$mu0)
    for (arm in 0:1) {
      i <- f$W == arm; m <- weighted.mean(((f$Y - mu)^2)[i], wv[i])
      expect_lt(abs(dg$outcome$mse[dg$outcome$arm == c("control", "treated")[arm + 1]] - m), 1e-10)
      a <- if (arm == 1) wv / f$nuisance$e else wv / (1 - f$nuisance$e); a <- a[i]
      ess <- dg$overlap$ess$ess[arm + 1]; expect_lt(abs(ess - sum(a)^2 / sum(a^2)), 1e-8); expect_lte(ess, sum(i) + 1e-8)
    }
    expect_true(dg$propensity$known); expect_null(dg$propensity$auc)
    ph <- f$scores; expect_equal(dg$scores$share_beyond_5sd, mean(abs(ph - mean(ph)) > 5 * sd(ph)))
  }
})

test_that("estimated propensity: AUC equals the rank AUC of W on e.raw; none fits work and have no effect block", {
  d <- dp_d2(600, 7)
  f <- UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, V = d$X, e = NULL, folds = 5, second_stage = "none", engine.args = dp_ea, threads = 1)
  dg <- dr_diagnose(f)
  expect_false(dg$propensity$known); expect_lt(abs(dg$propensity$auc - dp_auc(f$W, f$nuisance$e.raw)), 1e-10)
  expect_null(dg$effect)
  fk <- dp_fit(d, "crossfit"); expect_false(is.null(dr_diagnose(fk)$effect))
  expect_identical(dr_diagnose(fk), dr_diagnose(fk))
  expect_error(dr_diagnose(mtcars), "dr_learner"); expect_error(dr_diagnose(fk, alpha = 1), "alpha")
})
