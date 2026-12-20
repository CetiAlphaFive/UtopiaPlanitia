# Determinism, threads, RNG hygiene, serialisation (E1-E7)
library(UtopiaPlanitia)

frf50 <- list(frf = list(num.trees = 50))
same_fit <- function(a, b, nms = c("scores", "tau", "nuisance", "ate", "folds")) {
  for (nm in nms) expect_identical(a[[nm]], b[[nm]], info = nm)
}
fit_frf <- function(d, ..., threads = 1) {
  args <- list(Y = d$Y, W = d$W, X = d$X, e = d$e, threads = threads, engine.args = frf50)
  a <- list(...); args[names(a)] <- a
  do.call(UtopiaPlanitia::dr_learner, args)
}
fit_ols2 <- function(d, ..., threads = 1) {
  args <- list(Y = d$Y, W = d$W, X = d$X, e = d$e, threads = threads, learners = list(nuisance = "ols", effect = "ols"))
  a <- list(...); args[names(a)] <- a
  do.call(UtopiaPlanitia::dr_learner, args)
}
# Bit-identity is asserted with regr.rpart (no BLAS); regr.lm is only compared at 1e-9 because lm()
# is not bit-reproducible under some MKL builds.
fit_mlr3lm <- function(d, ..., id = "regr.rpart") {
  args <- list(Y = d$Y, W = d$W, X = d$X, e = d$e, engine = "mlr3",
               learners = list(outcome = mlr3::lrn(id), effect = mlr3::lrn(id)))
  a <- list(...); args[names(a)] <- a
  do.call(UtopiaPlanitia::dr_learner, args)
}

test_that("E1 repeat calls identical (frf, ols, mlr3 lm)", {
  d <- dr_sim_d4()
  same_fit(fit_frf(d), fit_frf(d))
  d1 <- dr_sim_d1()
  same_fit(fit_ols2(d1), fit_ols2(d1))
  skip_if_no_mlr3()
  same_fit(fit_mlr3lm(d1), fit_mlr3lm(d1))
  a <- fit_mlr3lm(d1, id = "regr.lm"); b <- fit_mlr3lm(d1, id = "regr.lm")
  expect_close(a$scores, b$scores, 1e-9); expect_close(a$tau, b$tau, 1e-9); expect_close(a$ate$se, b$ate$se, 1e-9)
})

test_that("E2 seed changes folds and frf fits", {
  d <- dr_sim_d6(n = 600)
  a <- fit_frf(d, seed = 1); b <- fit_frf(d, seed = 2)
  expect_false(identical(a$folds, b$folds)); expect_false(identical(a$scores, b$scores))
  expect_false(identical(a$ate, b$ate))
  expect_lt(abs(a$ate$estimate - b$ate$estimate), 0.5)
})

test_that("E3 thread invariance (frf and ols)", {
  skip_on_cran()
  for (d in list(dr_sim_d4(), dr_sim_d6(n = 600))) {
    base <- fit_frf(d, threads = 1)
    for (th in c(2, 4)) same_fit(base, fit_frf(d, threads = th))
  }
  d1 <- dr_sim_d1(); base <- fit_ols2(d1, threads = 1)
  for (th in c(2, 4)) same_fit(base, fit_ols2(d1, threads = th))
})

test_that("E4 caller RNG untouched", {
  d <- dr_sim_d1()
  set.seed(42); a <- runif(3)
  set.seed(42); invisible(fit_ols2(d)); b <- runif(3)
  expect_identical(a, b)
  set.seed(42); invisible(fit_frf(d, second_stage = "none")); b2 <- runif(3)
  expect_identical(a, b2)
  set.seed(5); s0 <- .Random.seed; invisible(fit_ols2(d)); expect_identical(.Random.seed, s0)
  rm(list = ".Random.seed", envir = globalenv())
  invisible(fit_ols2(d))
  expect_false(exists(".Random.seed", envir = globalenv(), inherits = FALSE))
  invisible(fit_frf(d, second_stage = "none"))
  expect_false(exists(".Random.seed", envir = globalenv(), inherits = FALSE))
  set.seed(1)
})

test_that("E5 independent of prior RNG use", {
  d <- dr_sim_d4()
  set.seed(1); invisible(runif(100)); a <- fit_frf(d)
  set.seed(2); invisible(rnorm(5)); b <- fit_frf(d)
  same_fit(a, b)
})

test_that("E6 saveRDS round trip", {
  d <- dr_sim_d1(); set.seed(6); nd <- data.frame(X3 = rnorm(10), X4 = rnorm(10))
  chk <- function(fit) {
    p <- tempfile(fileext = ".rds"); on.exit(unlink(p)); saveRDS(fit, p); g <- readRDS(p)
    expect_identical(predict(g, newdata = nd), predict(fit, newdata = nd))
    expect_output(print(g)); expect_output(print(summary(g)))
  }
  chk(fit_frf(d, V = c("X3", "X4")))
  chk(fit_ols2(d, V = c("X3", "X4"), second_stage = "crossfit"))
  skip_if_no_mlr3()
  chk(fit_mlr3lm(d, V = c("X3", "X4"), second_stage = "crossfit"))
})

test_that("E7 memory smoke guard", {
  skip_on_cran()
  d <- dr_sim_d6(); fit <- fit_frf(d, second_stage = "crossfit")
  expect_true(is.finite(as.numeric(object.size(fit))))
  sz <- length(serialize(fit, NULL))
  message(sprintf("E7: serialized fit %.2f MB, object.size(X) %.2f MB", sz / 1e6, as.numeric(object.size(d$X)) / 1e6))
  expect_lt(sz, 20 * as.numeric(object.size(d$X)) + 5e6)
})
