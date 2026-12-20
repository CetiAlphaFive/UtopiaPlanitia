# Agreement with tidyhte 1.0.4 on the same folds, a known propensity and the same deterministic learner (T1-T5)
library(UtopiaPlanitia)

tidyhte_run <- function(Y, W, X1, X2, ps, uid, f, weights = NULL) {
  df <- data.frame(x1 = X1, x2 = X2, y = Y, a = W, ps = ps, uid = uid)
  if (!is.null(weights)) df$w <- weights
  cfg <- tidyhte::basic_config() |> tidyhte::add_known_propensity_score("ps") |>
    tidyhte::add_outcome_model("SL.lm") |> tidyhte::remove_vimp()
  d <- df |> tidyhte::attach_config(cfg) |> tidyhte::make_splits(uid, .num_splits = length(unique(f)))
  d$.split_id <- f
  d <- if (is.null(weights)) tidyhte::produce_plugin_estimates(d, y, a, x1, x2)
       else tidyhte::produce_plugin_estimates(d, y, a, x1, x2, .weights = w)
  d <- tidyhte::construct_pseudo_outcomes(d, y, a)
  q <- suppressWarnings(suppressMessages(tidyhte::estimate_QoI(d, x1)))
  list(d = d, q = as.data.frame(q))
}
skip_tidyhte <- function() {
  skip_if_not_installed("tidyhte"); skip_if_not_installed("dplyr")
  skip_if_not_installed("SuperLearner"); skip_if_not_installed("vimp")
}
quiet <- function(expr) suppressMessages(suppressWarnings(utils::capture.output(v <- force(expr), type = "output")))
run_th <- function(...) { v <- NULL; utils::capture.output(v <- suppressMessages(tidyhte_run(...))); v }

check_agree <- function(th, fit, tol = 1e-8, weighted = FALSE) {
  expect_close(th$d$.pseudo_outcome, dr_scores(fit), tol)
  expect_close(th$d$.mu1_hat, fit$nuisance$mu1, tol); expect_close(th$d$.mu0_hat, fit$nuisance$mu0, tol)
  q <- th$q
  if (!weighted) {
    r <- q[q$estimand == "SATE", ]
    expect_equal(nrow(r), 1L)
    expect_close(r$estimate, fit$ate$estimate, tol); expect_close(r$std_error, fit$ate$se, tol)
  } else {
    p <- q[q$estimand == "PATE", ]; s <- q[q$estimand == "SATE", ]
    expect_equal(nrow(p), 1L); expect_equal(nrow(s), 1L)
    message(sprintf("T3: PATE est diff %.2e se diff %.2e; SATE est diff %.2e se diff %.2e",
      p$estimate - fit$ate$estimate, p$std_error - fit$ate$se,
      s$estimate - fit$ate_sample$estimate, s$std_error - fit$ate_sample$se))
    expect_close(p$estimate, fit$ate$estimate, tol); expect_close(p$std_error, fit$ate$se, tol)
    expect_close(s$estimate, fit$ate_sample$estimate, tol); expect_close(s$std_error, fit$ate_sample$se, tol)
  }
}

test_that("T1 D1 known scalar e", {
  skip_tidyhte()
  d <- dr_sim_d1(); f <- dr_fixed_folds(d$n, 5, 1)
  th <- run_th(d$Y, d$W, d$X$X1, d$X$X2, 0.4, seq_len(d$n), f)
  fit <- UtopiaPlanitia::dr_learner(d$Y, d$W, data.frame(x1 = d$X$X1, x2 = d$X$X2), e = d$e, folds = f,
         learners = list(nuisance = "ols", effect = "ols"), second_stage = "none", threads = 1)
  check_agree(th, fit)
  message(sprintf("T1: scores max abs diff %.2e; SATE est %.6f vs %.6f; SE %.6f vs %.6f", max(abs(th$d$.pseudo_outcome - fit$scores)),
    th$q$estimate[th$q$estimand == "SATE"], fit$ate$estimate, th$q$std_error[th$q$estimand == "SATE"], fit$ate$se))
})

test_that("T2 D2 known vector e", {
  skip_tidyhte()
  d <- dr_sim_d2(); f <- dr_fixed_folds(d$n, 5, 1)
  th <- run_th(d$Y, d$W, d$X$X1, d$X$X2, d$e, seq_len(d$n), f)
  fit <- UtopiaPlanitia::dr_learner(d$Y, d$W, data.frame(x1 = d$X$X1, x2 = d$X$X2), e = d$e, folds = f,
         learners = list(nuisance = "ols", effect = "ols"), second_stage = "none", threads = 1)
  check_agree(th, fit)
})

test_that("T3 weights: PATE and SATE rows", {
  skip_tidyhte()
  d <- dr_sim_d1(); f <- dr_fixed_folds(d$n, 5, 1)
  set.seed(11); w <- runif(d$n, 0.5, 2)
  th <- run_th(d$Y, d$W, d$X$X1, d$X$X2, 0.4, seq_len(d$n), f, weights = w)
  fit <- UtopiaPlanitia::dr_learner(d$Y, d$W, data.frame(x1 = d$X$X1, x2 = d$X$X2), e = d$e, folds = f, weights = w,
         learners = list(nuisance = "ols", effect = "ols"), second_stage = "none", threads = 1)
  check_agree(th, fit, weighted = TRUE)
})

test_that("T4 clustered", {
  skip_tidyhte()
  d <- dr_sim_d3(); f <- dr_folds(d$n, 5, d$cluster, seed = 3)
  th <- run_th(d$Y, d$W, d$X$X1, d$X$X2, 0.5, d$cluster, f)
  fit <- UtopiaPlanitia::dr_learner(d$Y, d$W, data.frame(x1 = d$X$X1, x2 = d$X$X2), e = 0.5, folds = f, clusters = d$cluster,
         learners = list(nuisance = "ols", effect = "ols"), second_stage = "none", threads = 1)
  check_agree(th, fit)
})

test_that("T5 mlr3 engine with regr.lm agrees with tidyhte", {
  skip_tidyhte(); skip_if_no_mlr3()
  d <- dr_sim_d1(); f <- dr_fixed_folds(d$n, 5, 1)
  th <- run_th(d$Y, d$W, d$X$X1, d$X$X2, 0.4, seq_len(d$n), f)
  fit <- UtopiaPlanitia::dr_learner(d$Y, d$W, data.frame(x1 = d$X$X1, x2 = d$X$X2), e = d$e, folds = f, engine = "mlr3",
         learners = list(outcome = mlr3::lrn("regr.lm"), effect = mlr3::lrn("regr.lm")), second_stage = "none")
  check_agree(th, fit)
})

test_that("ref_ate reproduces tidyhte:::clustered_se_of_mean", {
  skip_tidyhte()
  d <- dr_sim_d3(); set.seed(14); phi <- rnorm(d$n); w <- runif(d$n, .5, 2)
  th <- getFromNamespace("clustered_se_of_mean", "tidyhte")
  expect_close(ref_ate(phi, w, d$cluster)[["se"]], th(phi, d$cluster, w), 1e-12)
  expect_close(ref_ate(phi, NULL, d$cluster)[["se"]], th(phi, d$cluster), 1e-12)
  expect_close(ref_ate(phi)[["se"]], th(phi, seq_len(d$n)), 1e-12)
})
