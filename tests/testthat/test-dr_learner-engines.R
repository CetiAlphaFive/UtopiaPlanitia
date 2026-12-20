# Native missing values and factors, roadrunner engine (N1-N13)
library(UtopiaPlanitia)

frf50 <- list(frf = list(num.trees = 50))
run_frf <- function(d, ..., threads = 1) {
  args <- list(Y = d$Y, W = d$W, X = d$X, e = d$e, threads = threads, engine.args = frf50)
  a <- list(...); args[names(a)] <- a
  do.call(UtopiaPlanitia::dr_learner, args)
}
run_ols <- function(d, ..., X = d$X) {
  args <- list(Y = d$Y, W = d$W, X = X, e = d$e, folds = 5L, second_stage = "none", threads = 1,
               learners = list(nuisance = "ols", effect = "ols"))
  a <- list(...); args[names(a)] <- a
  do.call(UtopiaPlanitia::dr_learner, args)
}
capture_all <- function(expr) {
  msgs <- character(); w <- character()
  v <- withCallingHandlers(expr,
    warning = function(c) { w <<- c(w, conditionMessage(c)); invokeRestart("muffleWarning") },
    message = function(c) { msgs <<- c(msgs, conditionMessage(c)); invokeRestart("muffleMessage") })
  list(value = v, warnings = w, messages = msgs)
}

test_that("N1 default frf handles NA + mixed types natively", {
  d <- dr_sim_d4()
  expect_true(anyNA(d$X$x1) && anyNA(d$X$f3) && anyNA(d$X$s))
  r <- capture_all(run_frf(d, V = c("x1", "f3"), folds = 5L))
  fit <- r$value; n <- d$n
  expect_false(any(grepl("imput", c(r$warnings, r$messages), ignore.case = TRUE)))
  for (v in list(fit$nuisance$mu0, fit$nuisance$mu1, fit$nuisance$e, fit$scores, fit$tau)) {
    expect_length(v, n); expect_true(all(is.finite(v)))
  }
  expect_equal(nrow(fit$V), n)
  expect_true(is.factor(fit$V$f3)); expect_identical(levels(fit$V$f3), c("a", "b", "c"))
  expect_lt(abs(fit$ate$estimate - 1.3), 0.4)
  expect_true(anyNA(fit$V$x1))  # NA never imputed in the stored effect covariates
  message(sprintf("N1: ATE = %.4f (truth 1.3); warnings: %d, messages: %d", fit$ate$estimate, length(r$warnings), length(r$messages)))
})

test_that("N2 default learner equals a direct roadrunner::frf call", {
  d <- dr_sim_d4(); f <- dr_fixed_folds(d$n, 5, 1)
  fit <- run_frf(d, folds = f, seed = 7, second_stage = "none")
  tr <- which(f != 1); te <- which(f == 1); rows <- tr[d$W[tr] == 1]
  m <- roadrunner::frf(x = d$X[rows, ], y = d$Y[rows], num.trees = 50, num.threads = 1, seed = 7)
  p <- as.numeric(roadrunner::predictions(predict(m, data = d$X[te, ])))
  message(sprintf("N2: max abs diff = %.3e", max(abs(fit$nuisance$mu1[te] - p))))
  expect_lte(max(abs(fit$nuisance$mu1[te] - p)), 1e-12)
  rows0 <- tr[d$W[tr] == 0]
  m0 <- roadrunner::frf(x = d$X[rows0, ], y = d$Y[rows0], num.trees = 50, num.threads = 1, seed = 7)
  expect_lte(max(abs(fit$nuisance$mu0[te] - as.numeric(roadrunner::predictions(predict(m0, data = d$X[te, ]))))), 1e-12)
})

test_that("N3 built-in ols refuses NA under native", {
  d <- dr_sim_d4("numNA")
  expect_true(anyNA(d$X))
  err <- tryCatch(run_ols(d), error = function(e) conditionMessage(e))
  expect_type(err, "character")
  expect_match(err, "missing values", ignore.case = TRUE); expect_match(err, "ols")
  message("N3 message: ", err)
  expect_match(err, "frf|mlr3|impute")
})

test_that("N4 na.action = impute runs with at most one imputation notice", {
  d <- dr_sim_d4("numNA")
  r <- capture_all(run_ols(d, na.action = "impute"))
  fit <- r$value
  expect_lte(length(r$warnings), 1)
  message(sprintf("N4: warnings = %d, messages = %d", length(r$warnings), length(r$messages)))
  expect_lte(length(r$warnings) + length(r$messages), 1)
  expect_true(all(is.finite(fit$scores))); expect_length(fit$scores, d$n)
})

test_that("N5 NaN like NA; Inf rejected", {
  d <- dr_sim_d4(); f <- dr_fixed_folds(d$n, 5, 1)
  d2 <- d; d2$X$x1[is.na(d2$X$x1)] <- NaN; d2$X$x2[is.na(d2$X$x2)] <- NaN
  expect_true(any(is.nan(d2$X$x1)))
  a <- run_frf(d, folds = f, second_stage = "none"); b <- run_frf(d2, folds = f, second_stage = "none")
  expect_identical(a$scores, b$scores)
  d3 <- d; d3$X$x1[5] <- Inf
  expect_error(run_frf(d3, folds = f, second_stage = "none"), "infinite", ignore.case = TRUE)
  d3$X$x1[5] <- -Inf
  expect_error(run_frf(d3, folds = f, second_stage = "none"), "infinite", ignore.case = TRUE)
})

test_that("N6 character columns become factors", {
  d <- dr_sim_d4(); f <- dr_fixed_folds(d$n, 5, 1)
  d2 <- d; d2$X$s <- factor(d2$X$s)
  a <- run_frf(d, folds = f, V = c("x1", "s")); b <- run_frf(d2, folds = f, V = c("x1", "s"))
  expect_true(is.factor(a$V$s)); expect_identical(levels(a$V$s), levels(b$V$s))
  expect_identical(a$scores, b$scores); expect_identical(a$tau, b$tau)
  nd <- data.frame(x1 = c(0, 1), s = c("p", "q"))
  nd2 <- data.frame(x1 = c(0, 1), s = factor(c("p", "q")))
  expect_identical(predict(a, newdata = nd), predict(b, newdata = nd2))
})

test_that("N7/N8 predict with NA and unseen factor level", {
  d <- dr_sim_d4(); f <- dr_fixed_folds(d$n, 5, 1)
  fit <- run_frf(d, folds = f, V = c("x1", "f3"), second_stage = "crossfit")
  nd <- data.frame(x1 = c(NA, 0.3, 1), f3 = factor(c("a", NA, "c"), levels = c("a", "b", "c")))
  p <- predict(fit, newdata = nd)
  expect_length(p, 3); expect_true(all(is.finite(p)))
  nd2 <- data.frame(x1 = c(0.1, 0.3, 1), f3 = factor(c("a", "zzz", "c")))
  r <- collect_warnings(predict(fit, newdata = nd2))
  expect_length(r$value, 3); expect_gte(length(r$warnings), 1)
  message("N8 warning: ", r$warnings[1])
  expect_match(r$warnings[1], "level", ignore.case = TRUE); expect_match(r$warnings[1], "1")
  nd3 <- nd2; nd3$f3 <- as.character(nd3$f3)
  r3 <- collect_warnings(predict(fit, newdata = nd3)); expect_length(r3$value, 3)
})

test_that("N9 predict newdata handling", {
  d <- dr_sim_d1()
  fit <- UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, V = c("X3", "X4"), e = 0.4, second_stage = "crossfit",
         threads = 1, engine.args = frf50)
  set.seed(9); nd <- data.frame(X3 = rnorm(15), X4 = rnorm(15))
  base <- predict(fit, newdata = nd)
  shuffled <- data.frame(extra = 1:15, X4 = nd$X4, junk = "a", X3 = nd$X3)
  expect_identical(predict(fit, newdata = shuffled), base)
  err <- tryCatch(predict(fit, newdata = nd["X3"]), error = function(e) conditionMessage(e))
  expect_type(err, "character"); expect_match(err, "X4")
  m <- unname(as.matrix(nd)); expect_identical(predict(fit, newdata = m), base)
  expect_error(predict(fit, newdata = m[, 1, drop = FALSE]))
})

test_that("N10 unsupported column class; N11 degenerate X", {
  d <- dr_sim_d1(); f <- dr_fixed_folds(d$n, 5, 1)
  X <- d$X; X$dt <- as.Date("2020-01-01") + seq_len(d$n)
  expect_error(run_frf(list(Y = d$Y, W = d$W, X = X, e = 0.4), folds = f, second_stage = "none"), "unsupported column type", ignore.case = TRUE)
  X <- d$X; X$lst <- I(as.list(seq_len(d$n)))
  expect_error(run_frf(list(Y = d$Y, W = d$W, X = X, e = 0.4), folds = f, second_stage = "none"), "unsupported column type", ignore.case = TRUE)
  X <- d$X; X$allna <- NA_real_
  expect_error(run_frf(list(Y = d$Y, W = d$W, X = X, e = 0.4), folds = f, second_stage = "none"))
  expect_error(run_frf(list(Y = d$Y, W = d$W, X = d$X[, 0], e = 0.4), folds = f, second_stage = "none"))
  X <- d$X; names(X)[2] <- "X1"
  expect_error(run_frf(list(Y = d$Y, W = d$W, X = X, e = 0.4), folds = f, second_stage = "none"))
})

test_that("N12 treatment codings", {
  d <- dr_sim_d1(); f <- dr_fixed_folds(d$n, 5, 1)
  base <- run_ols(d, folds = f)
  for (W in list(d$W == 1, as.integer(d$W), factor(d$W, levels = 0:1, labels = c("ctl", "trt")),
                 ifelse(d$W == 1, "yes", "no"), ifelse(d$W == 1, "b", "a"))) {
    dd <- d; dd$W <- W
    fit <- run_ols(dd, folds = f)
    expect_identical(fit$scores, base$scores, info = paste(class(W), collapse = "/"))
    expect_identical(fit$ate$estimate, base$ate$estimate)
  }
  dd <- d; dd$W <- sample(c("a", "b", "c"), d$n, TRUE)
  expect_error(run_ols(dd, folds = f), "binary")
  dd$W <- factor(sample(c("a", "b", "c"), d$n, TRUE)); expect_error(run_ols(dd, folds = f), "binary")
})

test_that("N13 non-finite inputs rejected", {
  d <- dr_sim_d1(); f <- dr_fixed_folds(d$n, 5, 1); n <- d$n
  bad <- function(v, val) { v[7] <- val; v }
  for (val in list(NA, NaN, Inf)) {
    dd <- d; dd$Y <- bad(d$Y, val); expect_error(run_ols(dd, folds = f), "Y")
    dd <- d; dd$W <- bad(d$W, val); expect_error(run_ols(dd, folds = f))
    expect_error(run_ols(d, folds = f, weights = bad(rep(1, n), val)), "weights")
    expect_error(run_ols(d, folds = f, e = bad(rep(0.4, n), val)), "e must")
  }
  expect_error(run_ols(d, folds = 5L, clusters = bad(rep(1:100, 4), NA)))
})

test_that("B5b clipping path with tight bounds is exercised and matches the reference", {
  d <- dr_sim_d2(); f <- dr_fixed_folds(d$n, 5, 1)
  r <- collect_warnings(UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, V = c("X1", "X2"), folds = f, second_stage = "none",
        learners = list(nuisance = c("ols", "logreg"), effect = "ols"), pscore.bounds = c(0.2, 0.8), threads = 1))
  fit <- r$value
  s <- ref_stage1(d$X, d$Y, d$W, f, fit_lm, NULL, NULL, fit_glm)
  e <- pmin(pmax(s$e, 0.2), 0.8)
  expect_equal(fit$nuisance$n_clipped, sum(s$e < 0.2 | s$e > 0.8)); expect_gt(fit$nuisance$n_clipped, 0)
  expect_gte(length(r$warnings), 1)
  expect_close(fit$scores, ref_phi(d$Y, d$W, e, s$m0, s$m1), 1e-5)
})
