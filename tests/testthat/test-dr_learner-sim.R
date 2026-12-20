# Statistical sanity (G1-G6). Simulation; skipped on CRAN.
library(UtopiaPlanitia)

sim_d1 <- function(seed, n = 300) {
  set.seed(seed)
  X <- as.data.frame(matrix(rnorm(n * 5), n, 5)); names(X) <- paste0("X", 1:5)
  W <- rbinom(n, 1, 0.4); Y <- 1 + X$X1 + 0.5 * X$X2 + W * (1 + X$X3) + rnorm(n)
  list(X = X, W = W, Y = Y)
}
ols_args <- function() list(nuisance = "ols", effect = "ols")

test_that("G1 coverage / bias / SE calibration (randomized, ols)", {
  skip_on_cran()
  R <- 200
  res <- t(vapply(seq_len(R), function(r) {
    d <- sim_d1(r)
    fit <- UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, e = 0.4, second_stage = "none", folds = 5L,
                                      learners = ols_args(), threads = 1)
    c(est = fit$ate$estimate, se = fit$ate$se, lo = unname(fit$ate$ci[1]), hi = unname(fit$ate$ci[2]))
  }, numeric(4)))
  cover <- mean(res[, "lo"] <= 1 & res[, "hi"] >= 1)
  message(sprintf("G1: coverage %.3f, mean est %.4f, mean se %.4f, sd est %.4f (ratio %.3f)", cover, mean(res[, "est"]),
                  mean(res[, "se"]), sd(res[, "est"]), mean(res[, "se"]) / sd(res[, "est"])))
  expect_gte(cover, 0.90); expect_lte(cover, 0.99)
  expect_lt(abs(mean(res[, "est"]) - 1), 0.05)
  expect_lt(abs(mean(res[, "se"]) / sd(res[, "est"]) - 1), 0.20)
})

test_that("G2 observational with estimated propensity", {
  skip_on_cran()
  R <- 150
  res <- t(vapply(seq_len(R), function(r) {
    d <- dr_sim_d2(n = 500, seed = 1000 + r)
    fit <- suppressWarnings(UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, second_stage = "none", folds = 5L,
              learners = list(nuisance = c("ols", "logreg"), effect = "ols"), threads = 1))
    c(est = fit$ate$estimate, lo = unname(fit$ate$ci[1]), hi = unname(fit$ate$ci[2]))
  }, numeric(3)))
  cover <- mean(res[, "lo"] <= 1 & res[, "hi"] >= 1)
  message(sprintf("G2: coverage %.3f, bias %.4f", cover, mean(res[, "est"]) - 1))
  expect_gte(cover, 0.88); expect_lte(cover, 0.99); expect_lt(abs(mean(res[, "est"]) - 1), 0.08)
})

test_that("G3 clustered SE restores coverage", {
  skip_on_cran()
  R <- 150
  res <- t(vapply(seq_len(R), function(r) {
    d <- dr_sim_d3(seed = 2000 + r); f <- dr_folds(d$n, 5, d$cluster, seed = r)
    go <- function(cl) UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, e = 0.5, folds = f, clusters = cl, second_stage = "none",
                                                  learners = ols_args(), threads = 1)$ate
    a <- go(d$cluster); b <- go(NULL)
    c(a$ci[1] <= 1 & a$ci[2] >= 1, b$ci[1] <= 1 & b$ci[2] >= 1)
  }, numeric(2)))
  message(sprintf("G3: coverage clustered %.3f, naive %.3f", mean(res[, 1]), mean(res[, 2])))
  expect_gte(mean(res[, 1]), 0.88); expect_lte(mean(res[, 1]), 0.99)
  expect_gte(mean(res[, 1]) - mean(res[, 2]), 0.03)
})

test_that("G4 heterogeneity recovery, nested", {
  skip_on_cran()
  d <- dr_sim_d6()
  fit <- UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, V = paste0("X", 1:4), e = 0.5, second_stage = "nested",
        engine.args = list(frf = list(num.trees = 200)), threads = 1)
  r1 <- cor(fitted(fit), 1 + 2 * d$X$X1)
  fit2 <- UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, V = paste0("X", 1:4), e = 0.5, second_stage = "nested",
        learners = list(nuisance = "frf", effect = "ols"), engine.args = list(frf = list(num.trees = 200)), threads = 1)
  r2 <- cor(fitted(fit2), 1 + 2 * d$X$X1)
  message(sprintf("G4: cor frf effect %.3f, ols effect %.3f", r1, r2))
  expect_gt(r1, 0.5); expect_gt(r2, 0.95)
})

test_that("G5 binary outcome risk difference", {
  skip_on_cran()
  set.seed(5005); m <- 1e6
  x1 <- rnorm(m); x2 <- rnorm(m)
  truth <- mean(plogis(-0.3 + 0.8 * x1 + 0.7 + 0.5 * x2) - plogis(-0.3 + 0.8 * x1))
  d <- dr_sim_d5()
  fit <- UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, e = 0.5, second_stage = "none",
        learners = list(nuisance = c("ols", "logreg"), effect = "ols"), threads = 1)
  message(sprintf("G5: truth %.4f, estimate %.4f", truth, fit$ate$estimate))
  expect_lt(abs(fit$ate$estimate - truth), 0.1)
})

test_that("G6 mixed types with NA, default frf", {
  skip_on_cran()
  for (s in 1:3) {
    d <- dr_sim_d4(seed = 600 + s)
    fit <- UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, e = 0.5, second_stage = "none", threads = 1)
    message(sprintf("G6 seed %d: ATE %.4f", s, fit$ate$estimate))
    expect_lt(abs(fit$ate$estimate - 1.3), 0.35)
  }
})
