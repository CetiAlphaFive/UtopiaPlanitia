# Performance report (P1-P4): report only, no speed thresholds.
library(UtopiaPlanitia)

perf_data <- function(n = 2000, p = 10, seed = 3001) {
  set.seed(seed)
  X <- as.data.frame(matrix(rnorm(n * p), n, p)); names(X) <- paste0("x", seq_len(p))
  W <- rbinom(n, 1, 0.5); Y <- X$x1 + 0.5 * X$x2 + W * (1 + X$x3) + rnorm(n)
  list(X = X, W = W, Y = Y, n = n, p = p)
}
tidyhte_time <- function(d, f, learner, e = 0.5) {
  df <- cbind(d$X, y = d$Y, a = d$W, ps = e, uid = seq_len(d$n))
  cfg <- tidyhte::basic_config() |> tidyhte::add_known_propensity_score("ps") |>
    tidyhte::add_outcome_model(learner) |> tidyhte::remove_vimp()
  covs <- rlang::syms(names(d$X))
  out <- NULL
  tt <- system.time(utils::capture.output(suppressMessages({
    dd <- df |> tidyhte::attach_config(cfg) |> tidyhte::make_splits(uid, .num_splits = 5)
    dd$.split_id <- f
    dd <- tidyhte::produce_plugin_estimates(dd, y, a, !!!covs)
    dd <- tidyhte::construct_pseudo_outcomes(dd, y, a)
    q <- tidyhte::estimate_QoI(dd, x1)
    out <- list(d = dd, q = as.data.frame(q))
  })))[["elapsed"]]
  list(time = tt, out = out)
}

test_that("P1 ours vs tidyhte, shared deterministic learner, n = 2000, p = 10", {
  skip_on_cran(); skip_if_not_installed("tidyhte"); skip_if_not_installed("SuperLearner")
  d <- perf_data(); f <- dr_fixed_folds(d$n, 5, 1)
  run_us <- function() UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, e = 0.5, folds = f, second_stage = "none",
                                      learners = list(nuisance = "ols", effect = "ols"), threads = 1)
  fit <- run_us()
  t_us <- median(vapply(1:3, function(i) system.time(run_us())[["elapsed"]], 0))
  th <- tidyhte_time(d, f, "SL.lm")
  th_t <- median(c(th$time, tidyhte_time(d, f, "SL.lm")$time, tidyhte_time(d, f, "SL.lm")$time))
  expect_close(th$out$d$.pseudo_outcome, dr_scores(fit), 1e-8)
  sate <- th$out$q[th$out$q$estimand == "SATE", ]
  expect_close(sate$estimate, fit$ate$estimate, 1e-8); expect_close(sate$std_error, fit$ate$se, 1e-8)
  message(sprintf("P1: dr_learner(ols, none) %.3fs vs tidyhte(SL.lm) %.3fs; ratio tidyhte/ours = %.1fx (agreement 1e-8 checked)",
                  t_us, th_t, th_t / t_us))
})

test_that("P2 default frf (100 trees, 1 thread) vs tidyhte SL.ranger (100 trees)", {
  skip_on_cran(); skip_if_not_installed("tidyhte"); skip_if_not_installed("SuperLearner"); skip_if_not_installed("ranger")
  d <- perf_data(); f <- dr_fixed_folds(d$n, 5, 1)
  t_us <- system.time(fit <- UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, e = 0.5, folds = f, second_stage = "none",
        threads = 1, engine.args = list(frf = list(num.trees = 100))))[["elapsed"]]
  assign("SL.ranger100", function(...) SuperLearner::SL.ranger(..., num.trees = 100, num.threads = 1), envir = globalenv())
  on.exit(rm("SL.ranger100", envir = globalenv()), add = TRUE)
  th <- tryCatch(tidyhte_time(d, f, "SL.ranger100"), error = function(e) e)
  if (inherits(th, "error")) { message("P2: tidyhte SL.ranger run failed: ", conditionMessage(th)); skip("tidyhte ranger run failed") }
  message(sprintf("P2: dr_learner(frf 100 trees, none) %.2fs vs tidyhte(SL.ranger 100 trees) %.2fs; ratio = %.1fx; ATE ours %.4f vs tidyhte %.4f",
                  t_us, th$time, th$time / t_us, fit$ate$estimate, th$out$q$estimate[th$out$q$estimand == "SATE"]))
  expect_true(is.finite(t_us))
})

test_that("P3 second-stage options with frf", {
  skip_on_cran()
  d <- perf_data(); f <- dr_fixed_folds(d$n, 5, 1)
  tm <- vapply(c("none", "crossfit", "nested"), function(ss) system.time(
    UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, V = paste0("x", 1:3), e = 0.5, folds = f, second_stage = ss,
      threads = 1, engine.args = list(frf = list(num.trees = 100))))[["elapsed"]], 0)
  message(sprintf("P3 (frf 100 trees, 1 thread, n=2000, K=5): none %.2fs, crossfit %.2fs, nested %.2fs (nested/none = %.1fx)",
                  tm[["none"]], tm[["crossfit"]], tm[["nested"]], tm[["nested"]] / tm[["none"]]))
  expect_true(all(is.finite(tm)))
})

test_that("P4 compiled helpers vs plain-R at n = 1e6", {
  skip_on_cran()
  n <- 1e6; set.seed(3004)
  phi <- rnorm(n); cl <- sample.int(1e5, n, TRUE)
  Y <- rnorm(n); W <- rbinom(n, 1, 0.5); m0 <- rnorm(n); m1 <- rnorm(n); e <- runif(n, 0.05, 0.95)
  tf_us <- system.time(f1 <- UtopiaPlanitia::dr_folds(n, 5))[["elapsed"]]
  tf_r <- system.time(f2 <- sample(rep(1:5, length.out = n)))[["elapsed"]]
  tp_us <- system.time(p1 <- UtopiaPlanitia::dr_pseudo(Y, W, e, m0, m1))[["elapsed"]]
  tp_r <- system.time(p2 <- ref_phi(Y, W, e, m0, m1))[["elapsed"]]
  ta_us <- system.time(a1 <- UtopiaPlanitia::dr_ate(phi, clusters = cl))[["elapsed"]]
  ta_r <- system.time(a2 <- ref_ate(phi, cl = cl))[["elapsed"]]
  expect_close(p1, p2, 1e-12); expect_close(a1$se, a2[["se"]], 1e-12)
  message(sprintf("P4: dr_folds %.3fs vs sample() %.3fs (%.1fx); dr_pseudo %.3fs vs vectorised R %.3fs (%.1fx); dr_ate(1e5 clusters) %.3fs vs tapply %.3fs (%.1fx)",
                  tf_us, tf_r, tf_r / tf_us, tp_us, tp_r, tp_r / tp_us, ta_us, ta_r, ta_r / ta_us))
})
