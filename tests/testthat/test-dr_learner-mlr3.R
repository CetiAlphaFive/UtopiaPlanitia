# Engine "mlr3" end to end (M1-M13)
library(UtopiaPlanitia)

mlr3_fit <- function(d, ..., learners, folds, engine = "mlr3") {
  args <- list(Y = d$Y, W = d$W, X = d$X, e = d$e, engine = engine, learners = learners, folds = folds)
  a <- list(...); args[names(a)] <- a
  do.call(UtopiaPlanitia::dr_learner, args)
}
errmsg <- function(expr) tryCatch({ force(expr); NA_character_ }, error = function(e) conditionMessage(e))

test_that("M1 regr.lm for all three schemes equals references and roadrunner ols", {
  skip_if_no_mlr3()
  d <- dr_sim_d1(); f <- dr_fixed_folds(d$n, 5, 1)
  V <- c("X3", "X4"); Vd <- d$X[, V]
  lrn_lm <- list(outcome = mlr3::lrn("regr.lm"), effect = mlr3::lrn("regr.lm"))
  s <- ref_stage1(d$X, d$Y, d$W, f, fit_lm, NULL, 0.4); phi <- ref_phi(d$Y, d$W, 0.4, s$m0, s$m1)
  for (ss in c("crossfit", "nested", "none")) {
    fit <- mlr3_fit(d, V = V, second_stage = ss, learners = lrn_lm, folds = f)
    expect_close(fit$nuisance$mu0, s$m0, 1e-9, info = ss); expect_close(fit$nuisance$mu1, s$m1, 1e-9, info = ss)
    expect_close(fit$scores, phi, 1e-9, info = ss)
    a <- ref_ate(phi)
    expect_close(fit$ate$estimate, a[["estimate"]], 1e-9); expect_close(fit$ate$se, a[["se"]], 1e-9)
    ref_tau <- switch(ss, crossfit = ref_tau_crossfit(Vd, phi, f),
                      nested = ref_tau_nested(d$X, Vd, d$Y, d$W, f, fit_lm, e = 0.4), none = NULL)
    if (is.null(ref_tau)) expect_null(fit$tau) else expect_close(fit$tau, ref_tau, 1e-9, info = ss)
    rr <- fit_ols(d, folds = f, V = V, second_stage = ss)
    expect_close(fit$scores, rr$scores, 1e-9); expect_close(fit$ate$se, rr$ate$se, 1e-9)
    if (ss != "none") expect_close(fit$tau, rr$tau, 1e-9)
    fid <- mlr3_fit(d, V = V, second_stage = ss, learners = list(outcome = "regr.lm", effect = "regr.lm"), folds = f)
    expect_close(fid$scores, fit$scores, 1e-9)
    if (ss != "none") expect_close(fid$tau, fit$tau, 1e-9)
  }
})

test_that("M2 classif.log_reg propensity (prob), clipping, predict_type guard", {
  skip_if_no_mlr3()
  d <- dr_sim_d2(); f <- dr_fixed_folds(d$n, 5, 1)
  mk <- function(pl, ...) mlr3_fit(d, V = c("X1", "X2"), e = NULL, second_stage = "none", pscore.bounds = c(0.2, 0.8), ...,
        learners = list(outcome = mlr3::lrn("regr.lm"), propensity = pl), folds = f)
  r <- collect_warnings(mk(mlr3::lrn("classif.log_reg", predict_type = "prob")))
  fit <- r$value
  s <- ref_stage1(d$X, d$Y, d$W, f, fit_lm, NULL, NULL, fit_glm)
  expect_close(fit$nuisance$e.raw, s$e, 1e-5)
  expect_close(fit$nuisance$e, pmin(pmax(fit$nuisance$e.raw, 0.2), 0.8), 1e-12)
  nc <- sum(fit$nuisance$e.raw < 0.2 | fit$nuisance$e.raw > 0.8)
  expect_equal(fit$nuisance$n_clipped, nc); expect_gt(nc, 0); expect_gte(length(r$warnings), 1)
  expect_close(fit$scores, ref_phi(d$Y, d$W, pmin(pmax(s$e, 0.2), 0.8), s$m0, s$m1), 1e-5)
  # default predict_type of lrn("classif.log_reg") is "response" but the learner can do "prob"
  r2 <- tryCatch(suppressWarnings(mk(mlr3::lrn("classif.log_reg"))), error = function(e) e)
  message("M2: default-predict_type classif.log_reg -> ", if (inherits(r2, "error")) paste("ERROR:", conditionMessage(r2)) else "runs")
  # a learner that can only predict responses
  skip_if_not_installed("R6"); skip_if_not_installed("paradox")
  resp <- make_custom_learner("classif", "classif.resp_only", predict_types = "response")
  expect_match(errmsg(mk(resp)), "predict_type")
})

test_that("M3 rpart on NA + mixed types equals direct rpart", {
  skip_if_no_mlr3(c("rpart"))
  d <- dr_sim_d4(); f <- dr_fixed_folds(d$n, 5, 1)
  fit <- mlr3_fit(d, second_stage = "crossfit", folds = f,
        learners = list(outcome = mlr3::lrn("regr.rpart"), effect = mlr3::lrn("regr.rpart")))
  # NOTE: mlr3 hands rpart the features in alphabetical column order and rpart's tie-breaking among
  # equivalent splits/surrogates depends on column order, so the direct-rpart reference uses the same
  # (sorted) column order. This is a reference detail, not a package behaviour (test-spec M3 is silent).
  Xs <- d$X[, sort(names(d$X))]
  s <- ref_stage1(Xs, d$Y, d$W, f, fit_rpart, NULL, 0.5)
  expect_close(fit$nuisance$mu0, s$m0, 1e-9); expect_close(fit$nuisance$mu1, s$m1, 1e-9)
  for (v in list(fit$nuisance$mu0, fit$nuisance$mu1, fit$nuisance$e, fit$scores, fit$tau)) {
    expect_length(v, d$n); expect_true(all(is.finite(v)))
  }
  phi <- ref_phi(d$Y, d$W, 0.5, s$m0, s$m1)
  expect_close(fit$scores, phi, 1e-9)
  expect_close(fit$tau, ref_tau_crossfit(Xs, phi, f, fitfun = fit_rpart), 1e-9)
})

test_that("M4 ranger with NA and factors", {
  skip_if_no_mlr3("ranger")
  d <- dr_sim_d4(); f <- dr_fixed_folds(d$n, 5, 1)
  r <- collect_warnings(mlr3_fit(d, e = NULL, second_stage = "crossfit", folds = f,
        learners = list(outcome = mlr3::lrn("regr.ranger", num.trees = 50),
                        propensity = mlr3::lrn("classif.ranger", predict_type = "prob", num.trees = 50),
                        effect = mlr3::lrn("regr.ranger", num.trees = 50))))
  fit <- r$value
  for (v in list(fit$nuisance$mu0, fit$nuisance$mu1, fit$nuisance$e, fit$scores, fit$tau)) {
    expect_length(v, d$n); expect_true(all(is.finite(v)))
  }
  expect_lt(abs(fit$ate$estimate - 1.3), 0.5)
  message(sprintf("M4: ATE = %.4f, n_clipped = %d", fit$ate$estimate, fit$nuisance$n_clipped))
})

glmnet_pipe <- function() {
  `%>>%` <- mlr3pipelines::`%>>%`
  mlr3::as_learner(
    mlr3pipelines::po("colapply", id = "chr2fct", applicator = as.factor,
                      affect_columns = mlr3pipelines::selector_type("character")) %>>%
    mlr3pipelines::po("imputemedian") %>>% mlr3pipelines::po("imputemode") %>>%
    mlr3pipelines::po("encode") %>>% mlr3::lrn("regr.cv_glmnet"))
}
test_that("M5 glmnet through a pipeline on NA + mixed types", {
  skip_if_no_mlr3(c("mlr3pipelines", "glmnet"))
  `%>>%` <- mlr3pipelines::`%>>%`
  d <- dr_sim_d4(); f <- dr_fixed_folds(d$n, 5, 1)
  run <- function() mlr3_fit(d, second_stage = "crossfit", folds = f, seed = 3,
        learners = list(outcome = glmnet_pipe(), effect = glmnet_pipe()))
  a <- run(); b <- run()
  for (v in list(a$nuisance$mu0, a$nuisance$mu1, a$scores, a$tau)) { expect_length(v, d$n); expect_true(all(is.finite(v))) }
  expect_identical(a$scores, b$scores); expect_identical(a$tau, b$tau)
  expect_lt(abs(a$ate$estimate - 1.3), 0.5)
})

test_that("M6 bare glmnet is refused on NA / unsupported feature types", {
  skip_if_no_mlr3("glmnet")
  f <- dr_fixed_folds(500, 5, 1)
  d <- dr_sim_d4()
  e1 <- errmsg(mlr3_fit(d, second_stage = "none", folds = f, learners = list(outcome = mlr3::lrn("regr.glmnet"))))
  expect_match(e1, "missing values", ignore.case = TRUE); expect_match(e1, "regr.glmnet", fixed = TRUE)
  expect_match(e1, "outcome", ignore.case = TRUE)
  message("M6 NA message: ", e1)
  d2 <- dr_sim_d4("complete")
  e2 <- errmsg(mlr3_fit(d2, second_stage = "none", folds = f, learners = list(outcome = mlr3::lrn("regr.glmnet"))))
  expect_match(e2, "feature type", ignore.case = TRUE); expect_match(e2, "regr.glmnet", fixed = TRUE)
  expect_match(e2, "outcome", ignore.case = TRUE)
  message("M6 feature-type message: ", e2)
})

test_that("M7 learner without weights support", {
  skip_if_no_mlr3(c("R6", "paradox"))
  d <- dr_sim_d1(); f <- dr_fixed_folds(d$n, 5, 1)
  nw <- make_custom_learner("regr", "regr.noweights", properties = character())
  expect_false("weights" %in% nw$properties)
  expect_match(errmsg(mlr3_fit(d, second_stage = "none", folds = f, weights = rep(1, d$n),
        learners = list(outcome = nw))), "weights", ignore.case = TRUE)
  # without weights the same learner runs
  fit <- mlr3_fit(d, second_stage = "none", folds = f, learners = list(outcome = nw))
  expect_length(fit$scores, d$n)
})

test_that("M8 wrong task types", {
  skip_if_no_mlr3()
  d <- dr_sim_d1(); f <- dr_fixed_folds(d$n, 5, 1)
  expect_match(errmsg(mlr3_fit(d, V = "X3", second_stage = "crossfit", folds = f,
        learners = list(outcome = mlr3::lrn("regr.lm"), effect = mlr3::lrn("classif.log_reg")))), "task type", ignore.case = TRUE)
  d2 <- dr_sim_d2(); f2 <- dr_fixed_folds(d2$n, 5, 1)
  expect_match(errmsg(mlr3_fit(d2, e = NULL, second_stage = "none", folds = f2,
        learners = list(outcome = mlr3::lrn("regr.lm"), propensity = mlr3::lrn("regr.lm")))), "task type", ignore.case = TRUE)
  expect_match(errmsg(mlr3_fit(d, second_stage = "none", folds = f,
        learners = list(outcome = mlr3::lrn("classif.log_reg", predict_type = "prob")))), "task type", ignore.case = TRUE)
})

test_that("M9 binary outcome: classif prob and regr learners", {
  skip_if_no_mlr3()
  d <- dr_sim_d5(); f <- dr_fixed_folds(d$n, 5, 1)
  fc <- mlr3_fit(d, V = c("X1", "X2"), second_stage = "crossfit", folds = f,
        learners = list(outcome = mlr3::lrn("classif.log_reg", predict_type = "prob"), effect = mlr3::lrn("regr.lm")))
  s <- ref_stage1(d$X, d$Y, d$W, f, fit_glm, NULL, 0.5)
  expect_close(fc$nuisance$mu0, s$m0, 1e-5); expect_close(fc$nuisance$mu1, s$m1, 1e-5)
  expect_true(all(fc$nuisance$mu0 >= 0 & fc$nuisance$mu0 <= 1) && all(fc$nuisance$mu1 >= 0 & fc$nuisance$mu1 <= 1))
  expect_close(fc$scores, ref_phi(d$Y, d$W, 0.5, s$m0, s$m1), 1e-5)
  fr <- mlr3_fit(d, V = c("X1", "X2"), second_stage = "crossfit", folds = f,
        learners = list(outcome = mlr3::lrn("regr.lm"), effect = mlr3::lrn("regr.lm")))
  expect_true(all(is.finite(fr$scores))); expect_length(fr$scores, d$n)
})

test_that("M10 engine.args with mlr3; default ranger learners", {
  skip_if_no_mlr3("ranger")
  d <- dr_sim_d1()
  err <- errmsg(UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, e = 0.4, engine = "mlr3", engine.args = list(frf = list())))
  expect_match(err, "mlr3|engine.args", ignore.case = TRUE)
  err2 <- errmsg(UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, e = 0.4, engine = "mlr3", engine.args = list(frf = list(num.trees = 10))))
  expect_match(err2, "mlr3|engine.args", ignore.case = TRUE)
  fit <- UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, e = 0.4, engine = "mlr3", second_stage = "none", folds = 3L)
  expect_length(fit$scores, d$n); expect_true(all(is.finite(fit$scores)))
})

test_that("M11 learner failing in train surfaces 'failed on fold' and the original text", {
  skip_if_no_mlr3(c("R6", "paradox"))
  d <- dr_sim_d1(); f <- dr_fixed_folds(d$n, 5, 1)
  bad <- make_custom_learner("regr", "regr.kaboom", train_fun = function(task) stop("kaboom original"))
  err <- errmsg(mlr3_fit(d, second_stage = "none", folds = f, learners = list(outcome = bad)))
  expect_match(err, "failed on fold", ignore.case = TRUE); expect_match(err, "kaboom original", fixed = TRUE)
  message("M11 message: ", err)
})

test_that("M12 user learner objects are not mutated (plain and GraphLearner)", {
  skip_if_no_mlr3(c("mlr3pipelines", "glmnet"))
  `%>>%` <- mlr3pipelines::`%>>%`
  d <- dr_sim_d4(); f <- dr_fixed_folds(d$n, 5, 1)
  gl <- glmnet_pipe(); lm1 <- mlr3::lrn("regr.rpart", cp = 0.02)
  v0 <- gl$param_set$values; v1 <- lm1$param_set$values
  fit <- mlr3_fit(d, second_stage = "crossfit", folds = f, learners = list(outcome = gl, effect = lm1))
  expect_null(gl$state); expect_null(lm1$state); expect_null(lm1$model)
  expect_identical(gl$param_set$values, v0); expect_identical(lm1$param_set$values, v1)
  expect_equal(lm1$param_set$values$cp, 0.02)
})

test_that("M13 threads: deterministic learners identical; ranger reported", {
  skip_if_no_mlr3(c("rpart", "ranger"))
  d <- dr_sim_d1(); f <- dr_fixed_folds(d$n, 5, 1)
  for (id in c("regr.lm", "regr.rpart")) {
    mk <- function(th) mlr3_fit(d, V = c("X3", "X4"), second_stage = "crossfit", folds = f, threads = th,
          learners = list(outcome = mlr3::lrn(id), effect = mlr3::lrn(id)))
    a <- mk(1); b <- mk(2)
    if (id == "regr.rpart") {  # bit-identity only for a BLAS-free learner
      expect_identical(a$scores, b$scores, info = id); expect_identical(a$tau, b$tau, info = id)
    } else {                   # lm: tolerance 1e-9 (lm is not bit-reproducible under some MKL builds)
      expect_close(a$scores, b$scores, 1e-9, info = id); expect_close(a$tau, b$tau, 1e-9, info = id)
    }
  }
  mk <- function(th) mlr3_fit(d, V = c("X3", "X4"), second_stage = "none", folds = f, threads = th,
        learners = list(outcome = mlr3::lrn("regr.ranger", num.trees = 50)))
  same <- identical(mk(1)$scores, mk(2)$scores)
  message("M13: ranger scores identical across threads 1 vs 2: ", same, " (report only)")
})
