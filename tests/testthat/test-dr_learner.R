# End-to-end exact references with roadrunner "ols" (B), leakage (F), API (H)
library(UtopiaPlanitia)

b1 <- function() {
  d <- dr_sim_d1(); f <- dr_fixed_folds(d$n, 5, 1)
  list(d = d, f = f, fit = fit_ols(d, folds = f, V = c("X3", "X4")))
}

test_that("B1 crossfit with known e matches plain-R references", {
  z <- b1(); d <- z$d; f <- z$f; fit <- z$fit
  s <- ref_stage1(d$X, d$Y, d$W, f, fit_lm, NULL, 0.4)
  phi <- ref_phi(d$Y, d$W, 0.4, s$m0, s$m1)
  expect_close(fit$nuisance$mu0, s$m0, 1e-9); expect_close(fit$nuisance$mu1, s$m1, 1e-9)
  expect_close(fit$scores, phi, 1e-9)
  a <- ref_ate(phi)
  expect_close(fit$ate$estimate, a[["estimate"]], 1e-9); expect_close(fit$ate$se, a[["se"]], 1e-9)
  V <- d$X[, c("X3", "X4")]
  tau <- ref_tau_crossfit(V, phi, f)
  expect_close(fit$tau, tau, 1e-9)
  expect_close(predict(fit), tau, 1e-9)
  set.seed(5); nd <- data.frame(X3 = rnorm(25), X4 = rnorm(25))
  fin <- lm(phi ~ ., V)
  expect_close(predict(fit, newdata = nd), as.numeric(predict(fin, nd)), 1e-9)
  expect_true(all(fit$nuisance$e == 0.4)); expect_true(fit$nuisance$e.known)
  expect_identical(as.integer(fit$folds), as.integer(f))
})

test_that("B2 nested matches the nested reference; scores/ate unchanged vs B1", {
  z <- b1(); d <- z$d; f <- z$f
  fit2 <- fit_ols(d, folds = f, V = c("X3", "X4"), second_stage = "nested")
  tau <- ref_tau_nested(d$X, d$X[, c("X3", "X4")], d$Y, d$W, f, fit_lm, e = 0.4)
  expect_close(fit2$tau, tau, 1e-9)
  expect_identical(fit2$scores, z$fit$scores); expect_identical(fit2$ate, z$fit$ate)
  set.seed(5); nd <- data.frame(X3 = rnorm(25), X4 = rnorm(25))
  expect_close(predict(fit2, newdata = nd), predict(z$fit, newdata = nd), 1e-12)
})

test_that("B3 second_stage none", {
  z <- b1()
  fit3 <- fit_ols(z$d, folds = z$f, V = c("X3", "X4"), second_stage = "none")
  expect_null(fit3$tau)
  expect_error(fitted(fit3)); expect_error(predict(fit3), "second_stage")
  expect_error(predict(fit3, newdata = data.frame(X3 = 1, X4 = 2)), "second_stage")
  expect_identical(fit3$scores, z$fit$scores); expect_identical(fit3$ate, z$fit$ate)
})

test_that("B4 D2 known vector e", {
  d <- dr_sim_d2(); f <- dr_fixed_folds(d$n, 5, 1)
  fit <- fit_ols(d, folds = f, V = c("X1", "X2"), e = d$e)
  s <- ref_stage1(d$X, d$Y, d$W, f, fit_lm, NULL, d$e)
  phi <- ref_phi(d$Y, d$W, d$e, s$m0, s$m1)
  expect_close(fit$nuisance$mu0, s$m0, 1e-9); expect_close(fit$scores, phi, 1e-9)
  a <- ref_ate(phi)
  expect_close(fit$ate$estimate, a[["estimate"]], 1e-9); expect_close(fit$ate$se, a[["se"]], 1e-9)
  expect_close(fit$tau, ref_tau_crossfit(d$X[, c("X1", "X2")], phi, f), 1e-9)
  expect_close(fit$nuisance$e, d$e, 1e-12)
})

test_that("B5 estimated propensity (ols + logreg), bounds 0.05/0.95", {
  d <- dr_sim_d2(); f <- dr_fixed_folds(d$n, 5, 1)
  r <- collect_warnings(UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, V = c("X1", "X2"), folds = f,
         second_stage = "crossfit", learners = list(nuisance = c("ols", "logreg"), effect = "ols"),
         pscore.bounds = c(0.05, 0.95), threads = 1))
  fit <- r$value
  s <- ref_stage1(d$X, d$Y, d$W, f, fit_lm, NULL, NULL, fit_glm)
  expect_close(fit$nuisance$e.raw, s$e, 1e-5)
  expect_close(fit$nuisance$e, pmin(pmax(fit$nuisance$e.raw, 0.05), 0.95), 1e-12)
  nc <- sum(fit$nuisance$e.raw < 0.05 | fit$nuisance$e.raw > 0.95)
  expect_equal(fit$nuisance$n_clipped, nc)
  if (nc > 0) expect_gte(length(r$warnings), 1)
  e <- pmin(pmax(s$e, 0.05), 0.95)
  phi <- ref_phi(d$Y, d$W, e, s$m0, s$m1)
  expect_close(fit$scores, phi, 1e-5)
  a <- ref_ate(phi)
  expect_close(fit$ate$estimate, a[["estimate"]], 1e-5); expect_close(fit$ate$se, a[["se"]], 1e-5)
  expect_false(fit$nuisance$e.known)
  message(sprintf("B5: n_clipped = %d, warnings = %d", nc, length(r$warnings)))
})

test_that("B6 no clipping with pscore.bounds = NULL", {
  d <- dr_sim_d2(); f <- dr_fixed_folds(d$n, 5, 1)
  fit <- UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, V = c("X1", "X2"), folds = f, second_stage = "none",
         learners = list(nuisance = c("ols", "logreg"), effect = "ols"), pscore.bounds = NULL, threads = 1)
  expect_equal(fit$nuisance$n_clipped, 0)
  expect_identical(fit$nuisance$e, fit$nuisance$e.raw)
})

test_that("B7 weights", {
  d <- dr_sim_d1(); f <- dr_fixed_folds(d$n, 5, 1)
  set.seed(11); w <- runif(d$n, 0.5, 2)
  fit <- fit_ols(d, folds = f, V = c("X3", "X4"), weights = w)
  s <- ref_stage1(d$X, d$Y, d$W, f, fit_lm, w, 0.4)
  phi <- ref_phi(d$Y, d$W, 0.4, s$m0, s$m1)
  expect_close(fit$nuisance$mu0, s$m0, 1e-9); expect_close(fit$nuisance$mu1, s$m1, 1e-9)
  expect_close(fit$scores, phi, 1e-9)
  a <- ref_ate(phi, w)
  expect_close(fit$ate$estimate, a[["estimate"]], 1e-9); expect_close(fit$ate$se, a[["se"]], 1e-9)
  expect_true(isTRUE(fit$ate$weighted))
  expect_false(is.null(fit$ate_sample))
  u <- ref_ate(phi)
  expect_close(fit$ate_sample$estimate, u[["estimate"]], 1e-9); expect_close(fit$ate_sample$se, u[["se"]], 1e-9)
  expect_close(fit$tau, ref_tau_crossfit(d$X[, c("X3", "X4")], phi, f, w), 1e-9)
})

test_that("B8 clustered SE (integer and character cluster ids)", {
  d <- dr_sim_d3(); n <- d$n
  f <- dr_folds(n, 5, d$cluster, seed = 3)
  run <- function(cl) UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, e = 0.5, folds = f, clusters = cl,
         second_stage = "none", learners = list(nuisance = "ols", effect = "ols"), threads = 1)
  s <- ref_stage1(d$X, d$Y, d$W, f, fit_lm, NULL, 0.5)
  phi <- ref_phi(d$Y, d$W, 0.5, s$m0, s$m1)
  a <- ref_ate(phi, cl = d$cluster)
  for (cl in list(d$cluster, paste0("c", d$cluster))) {
    fit <- run(cl)
    expect_close(fit$ate$se, a[["se"]], 1e-9); expect_close(fit$ate$estimate, a[["estimate"]], 1e-9)
    expect_equal(fit$ate$n_clusters, 80)
  }
  se0 <- ref_ate(phi)[["se"]]
  message(sprintf("B8: clustered SE %.5f vs unclustered %.5f (rel diff %.1f%%)", a[["se"]], se0, 100 * (a[["se"]] / se0 - 1)))
  expect_gt(abs(a[["se"]] / se0 - 1), 0.05)
  expect_equal(run(NULL)$ate$n_clusters, n)
})

test_that("B9 fold vector splitting a cluster errors", {
  d <- dr_sim_d3(); bad <- dr_fixed_folds(d$n, 5, 1)
  expect_error(UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, e = 0.5, folds = bad, clusters = d$cluster,
         second_stage = "none", learners = list(nuisance = "ols", effect = "ols")), "folds")
})

test_that("B10 binary outcome ols+logreg", {
  d <- dr_sim_d5(); f <- dr_fixed_folds(d$n, 5, 1)
  fit <- UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, V = c("X1", "X2"), e = 0.5, folds = f, second_stage = "crossfit",
         learners = list(nuisance = c("ols", "logreg"), effect = "ols"), threads = 1)
  s <- ref_stage1(d$X, d$Y, d$W, f, fit_glm, NULL, 0.5)
  expect_true(all(fit$nuisance$mu0 >= 0 & fit$nuisance$mu0 <= 1) && all(fit$nuisance$mu1 >= 0 & fit$nuisance$mu1 <= 1))
  expect_close(fit$nuisance$mu0, s$m0, 1e-5); expect_close(fit$nuisance$mu1, s$m1, 1e-5)
  phi <- ref_phi(d$Y, d$W, 0.5, s$m0, s$m1)
  expect_close(fit$scores, phi, 1e-5)
  a <- ref_ate(phi); expect_close(fit$ate$estimate, a[["estimate"]], 1e-5)
})

test_that("B11 V forms", {
  d <- dr_sim_d1(); f <- dr_fixed_folds(d$n, 5, 1)
  s <- ref_stage1(d$X, d$Y, d$W, f, fit_lm, NULL, 0.4)
  phi <- ref_phi(d$Y, d$W, 0.4, s$m0, s$m1)
  forms <- list(
    list(V = NULL, cols = paste0("X", 1:5), Vref = d$X),
    list(V = "X3", cols = "X3", Vref = d$X[, "X3", drop = FALSE]),
    list(V = 3L, cols = "X3", Vref = d$X[, 3, drop = FALSE]),
    list(V = c("X3", "X4"), cols = c("X3", "X4"), Vref = d$X[, c("X3", "X4")]),
    list(V = data.frame(Z = d$X$X3), cols = "Z", Vref = data.frame(Z = d$X$X3)))
  set.seed(8); nd0 <- as.data.frame(matrix(rnorm(25 * 5), 25, 5)); names(nd0) <- paste0("X", 1:5)
  for (i in seq_along(forms)) {
    fm <- forms[[i]]
    fit <- fit_ols(d, folds = f, V = fm$V)
    expect_identical(names(fit$V), fm$cols, info = paste("form", i))
    expect_equal(nrow(fit$V), d$n)
    expect_close(fit$tau, ref_tau_crossfit(fm$Vref, phi, f), 1e-9, info = paste("form", i))
    nd <- if (identical(fm$cols, "Z")) data.frame(Z = nd0$X3) else nd0[, fm$cols, drop = FALSE]
    fin <- lm(phi ~ ., fm$Vref)
    expect_close(predict(fit, newdata = nd), as.numeric(predict(fin, nd)), 1e-9, info = paste("predict form", i))
  }
})

test_that("B12 scalar e equals the same value as a vector", {
  d <- dr_sim_d1(); f <- dr_fixed_folds(d$n, 5, 1)
  a <- fit_ols(d, folds = f, V = "X3", e = 0.4)
  b <- fit_ols(d, folds = f, V = "X3", e = rep(0.4, d$n))
  for (nm in c("scores", "tau", "nuisance", "ate")) expect_identical(a[[nm]], b[[nm]], info = nm)
})

# ---- F: leakage ----
leak_setup <- function(what = c("Y", "X", "W")) {
  what <- match.arg(what)
  d <- dr_sim_d1(); f <- dr_fixed_folds(d$n, 5, 1)
  i <- which(f == 1)[3]
  d2 <- d
  if (what == "Y") d2$Y[i] <- d2$Y[i] + 50
  if (what == "X") d2$X$X3[i] <- d2$X$X3[i] + 5
  if (what == "W") d2$W[i] <- 1 - d2$W[i]
  list(d = d, d2 = d2, f = f, i = i)
}
test_that("F1/F3 nested: fold-1 OOF CATE does not depend on fold-1 data; other folds do", {
  for (what in c("Y", "X", "W")) {
    z <- leak_setup(what)
    a <- fit_ols(z$d, folds = z$f, V = c("X3", "X4"), second_stage = "nested")
    b <- fit_ols(z$d2, folds = z$f, V = c("X3", "X4"), second_stage = "nested")
    # For an X perturbation the unit's own prediction legitimately moves (it is evaluated at a new X3);
    # test-spec F3 does not account for this, so unit i itself is excluded for what == "X".
    keep <- z$f == 1 & !(what == "X" & seq_along(z$f) == z$i)
    expect_lte(max(abs(a$tau[keep] - b$tau[keep])), 1e-12, label = paste("perturb", what))
    if (what == "X") expect_gt(abs(a$tau[z$i] - b$tau[z$i]), 1e-3)
    expect_gt(max(abs(a$tau[z$f != 1] - b$tau[z$f != 1])), 1e-6)
    expect_false(identical(a$ate, b$ate))
  }
})
test_that("F2 crossfit: fold-1 CATE has second-order dependence on fold-1 data", {
  z <- leak_setup("Y")
  a <- fit_ols(z$d, folds = z$f, V = c("X3", "X4"), second_stage = "crossfit")
  b <- fit_ols(z$d2, folds = z$f, V = c("X3", "X4"), second_stage = "crossfit")
  dif <- max(abs(a$tau[z$f == 1] - b$tau[z$f == 1]))
  message(sprintf("F2: max |dtau| on perturbed fold = %.3e", dif))
  expect_gt(dif, 1e-8)
})
test_that("F4 nested needs K >= 3", {
  d <- dr_sim_d1()
  expect_error(fit_ols(d, folds = 2L, second_stage = "nested"), "second_stage")
  expect_error(fit_ols(d, folds = 2L, second_stage = "nested"), "K >= 3")
  expect_s3_class(fit_ols(d, folds = 2L, second_stage = "crossfit"), "dr_learner")
  expect_s3_class(fit_ols(d, folds = 2L, second_stage = "none"), "dr_learner")
})
test_that("F5 nested and crossfit CATEs agree (frf, D6)", {
  skip_on_cran()
  d <- dr_sim_d6(); f <- dr_fixed_folds(d$n, 5, 1)
  run <- function(ss) UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, e = 0.5, folds = f, second_stage = ss,
        engine.args = list(frf = list(num.trees = 50)), threads = 1)
  r <- cor(fitted(run("nested")), fitted(run("crossfit")))
  message(sprintf("F5: cor(nested, crossfit) = %.3f", r))
  expect_gt(r, 0.8)
})

# ---- H: API ----
test_that("H1 object contract", {
  z <- b1(); fit <- z$fit; n <- z$d$n
  nm <- c("call", "meta", "n", "K", "folds", "clusters", "weights", "Y", "W", "V", "x.names", "nuisance",
          "scores", "ate", "ate_sample", "tau", "effect_model", "timing", "warnings")
  expect_true(all(setdiff(nm, c("clusters", "weights", "ate_sample")) %in% names(fit)))
  expect_s3_class(fit, "dr_learner"); expect_identical(fit$meta$schema, 1L)
  expect_length(fit$scores, n); expect_length(fit$tau, n); expect_length(fit$Y, n); expect_length(fit$W, n)
  expect_equal(fit$n, n); expect_equal(fit$K, 5)
  expect_true(all(c("mu0", "mu1", "e", "e.raw", "e.known", "n_clipped", "fold_failures") %in% names(fit$nuisance)))
  expect_true(all(c("estimate", "se", "ci", "alpha", "n", "n_clusters", "weighted") %in% names(fit$ate)))
  expect_length(fit$ate$ci, 2); expect_lt(fit$ate$ci[1], fit$ate$estimate); expect_gt(fit$ate$ci[2], fit$ate$estimate)
  expect_identical(dr_scores(fit), fit$scores); expect_error(dr_scores(1:3))
  expect_identical(fitted(fit), fit$tau)
})
test_that("H2 print and summary", {
  z <- b1(); fit <- z$fit
  out <- capture.output(r <- withVisible(print(fit)))
  expect_false(r$visible); expect_identical(r$value, fit)
  txt <- paste(out, collapse = "\n")
  expect_match(txt, sprintf("%.4f", fit$ate$estimate), fixed = TRUE)
  expect_match(txt, "SE"); expect_match(txt, "5"); expect_match(txt, "roadrunner", ignore.case = TRUE)
  for (ss in c("nested", "crossfit", "none")) {
    ft <- fit_ols(z$d, folds = z$f, V = c("X3", "X4"), second_stage = ss)
    s <- summary(ft); expect_s3_class(s, "summary.dr_learner")
    expect_output(print(s)); expect_output(print(ft))
  }
  d3 <- dr_sim_d3(); f3 <- dr_folds(d3$n, 5, d3$cluster, seed = 3)
  set.seed(3); w <- runif(d3$n, .5, 2)
  fc <- UtopiaPlanitia::dr_learner(d3$Y, d3$W, d3$X, e = 0.5, folds = f3, clusters = d3$cluster, weights = w,
        second_stage = "none", learners = list(nuisance = "ols", effect = "ols"), threads = 1)
  o1 <- paste(capture.output(print(fc)), collapse = "\n"); o2 <- paste(capture.output(print(summary(fc))), collapse = "\n")
  expect_match(paste(o1, o2), "80")
  expect_match(paste(o1, o2), "sample", ignore.case = TRUE)
})
test_that("H3 folds forms", {
  d <- dr_sim_d1()
  a <- fit_ols(d, folds = 5L, V = "X3"); b <- fit_ols(d, folds = dr_folds(d$n, 5, seed = 1995), V = "X3")
  for (nm in c("scores", "tau", "nuisance", "ate", "folds")) expect_identical(a[[nm]], b[[nm]], info = nm)
  f <- c(3L, 7L, 9L, 12L)[dr_fixed_folds(d$n, 4, 2)]
  fit <- fit_ols(d, folds = f, V = "X3")
  expect_equal(as.integer(fit$folds), f); expect_equal(fit$K, 4)
  s <- ref_stage1(d$X, d$Y, d$W, f, fit_lm, NULL, 0.4)
  expect_close(fit$nuisance$mu1, s$m1, 1e-9)
  expect_error(fit_ols(d, folds = rep(1L, d$n), V = "X3"), "folds")
  fna <- dr_fixed_folds(d$n, 5); fna[3] <- NA
  expect_error(fit_ols(d, folds = fna, V = "X3"), "folds")
})
test_that("H4 thin arms", {
  d <- dr_sim_d7(); n <- d$n
  f <- rep(1:5, length.out = n)
  W <- rep(0L, n); W[which(f == 1)[1:8]] <- 1L
  d$W <- W
  t0 <- Sys.time()
  e <- tryCatch(fit_ols(d, folds = f, second_stage = "none"), error = function(e) conditionMessage(e))
  expect_type(e, "character"); expect_match(e, "arm", ignore.case = TRUE); expect_match(e, "training", ignore.case = TRUE)
  expect_lt(as.numeric(difftime(Sys.time(), t0, units = "secs")), 5)
  W2 <- rep(0L, n); W2[c(2, 3)] <- 1L; d$W <- W2
  expect_error(fit_ols(d, folds = 5L, second_stage = "none"))
  d3 <- dr_sim_d2(n = 100, seed = 5); d3$W <- rep(0L, 100); d3$W[sample.int(100, 12)] <- 1L
  r <- collect_warnings(try(UtopiaPlanitia::dr_learner(d3$Y, d3$W, d3$X, e = 0.12, folds = 5L, second_stage = "none",
        learners = list(nuisance = "ols", effect = "ols"), threads = 1), silent = TRUE))
  expect_gte(length(r$warnings), 1)
})
test_that("H5 validation catalogue", {
  d <- dr_sim_d1(); X <- d$X; n <- d$n
  call <- function(...) {
    a <- list(Y = d$Y, W = d$W, X = X, e = 0.4, folds = 5L, second_stage = "none",
              learners = list(nuisance = "ols", effect = "ols"), threads = 1)
    a[names(list(...))] <- list(...)
    do.call(UtopiaPlanitia::dr_learner, a)
  }
  Y2 <- d$Y; Y2[4] <- NA; expect_error(call(Y = Y2), "Y"); expect_error(call(Y = Y2), "missing|non-finite")
  Y3 <- d$Y; Y3[4] <- Inf; expect_error(call(Y = Y3), "missing|non-finite")
  W2 <- d$W; W2[2] <- NA; expect_error(call(W = W2), "binary")
  expect_error(call(W = rep(1, n)), "binary")
  expect_error(call(weights = c(-1, rep(1, n - 1))), "weights")
  expect_error(call(weights = rep(0, n)), "weights")
  expect_error(call(weights = c(NA, rep(1, n - 1))), "weights")
  expect_error(call(weights = rep(1, n - 1)), "weights")
  for (bad in list(0, 1, 1.5, -1, NA, rep(0.4, n - 1), c(rep(0.4, n - 1), 0))) expect_error(call(e = bad), "e must")
  expect_error(call(folds = n + 1L), "units")
  expect_error(call(clusters = rep(1:3, length.out = n), folds = 5L), "units")
  for (a in list(0, 1, -0.1, 2, NA, c(.1, .2))) expect_error(call(alpha = a))
  for (b in list(c(0.9, 0.1), c(0, 1.5), 0.5, c(NA, 0.9), "a", c(0.1, 0.5, 0.9))) expect_error(call(pscore.bounds = b))
  expect_error(call(seed = NA)); expect_error(call(seed = c(1, 2))); expect_error(call(seed = "a"))
  expect_error(call(V = "nonexistent"), "nonexistent"); expect_error(call(V = 99L))
  expect_error(call(engine = "foo"))
})
test_that("H6 pscore.bounds default clips extreme estimated propensity; known e is never clipped", {
  d <- dr_sim_d2(n = 600, seed = 6, strength = c(4, 0)); f <- dr_fixed_folds(d$n, 5, 1)
  r <- collect_warnings(UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, V = "X1", folds = f, second_stage = "none",
        learners = list(nuisance = c("ols", "logreg"), effect = "ols"), threads = 1))
  fit <- r$value
  expect_gte(min(fit$nuisance$e), 0.01); expect_lte(max(fit$nuisance$e), 0.99)
  nc <- sum(fit$nuisance$e.raw < 0.01 | fit$nuisance$e.raw > 0.99)
  expect_equal(fit$nuisance$n_clipped, nc); expect_gt(nc, 0)
  message(sprintf("H6: n_clipped = %d; warnings: %s", nc, paste(r$warnings, collapse = " | ")))
  expect_equal(length(r$warnings), 1)
  d1 <- dr_sim_d1(); f1 <- dr_fixed_folds(d1$n, 5, 1)
  fit2 <- fit_ols(d1, folds = f1, V = "X3", e = 0.001)
  expect_true(all(fit2$nuisance$e == 0.001))
  expect_error(fit_ols(d1, folds = f1, V = "X3", e = 0), "e must")
})
test_that("H7 roadrunner version guard declared and satisfied", {
  imp <- packageDescription("UtopiaPlanitia")$Imports
  expect_match(imp, "roadrunner \\(>= 0\\.0\\.0\\.9085\\)")
  expect_gte(packageVersion("roadrunner"), "0.0.0.9085")
})
test_that("H9 verbosity", {
  d <- dr_sim_d1()
  expect_silent(UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, e = 0.4, second_stage = "none", threads = 1,
        engine.args = list(frf = list(num.trees = 30))))
  expect_message(UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, e = 0.4, second_stage = "none", threads = 1, verbose = TRUE,
        engine.args = list(frf = list(num.trees = 30))))
  expect_no_warning(suppressMessages(UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, e = 0.4, second_stage = "none", threads = 1,
        verbose = TRUE, engine.args = list(frf = list(num.trees = 30)))))
})
test_that("H10 frf must run alone; unknown learner names", {
  d <- dr_sim_d1()
  new_rr <- "meep_learners" %in% getNamespaceExports("roadrunner") &&
    "nuisances" %in% names(formals(roadrunner::meep))
  if (new_rr) {
    # run 2: c("frf", "ols") is a valid stack on the upgraded roadrunner
    fit10 <- UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, e = 0.4, second_stage = "none",
          learners = list(nuisance = c("frf", "ols")))
    expect_s3_class(fit10, "dr_learner")
  } else {
    expect_error(UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, e = 0.4, second_stage = "none",
          learners = list(nuisance = c("frf", "ols"))), "frf")
  }
  err <- tryCatch(UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, e = 0.4, second_stage = "none",
        learners = list(nuisance = "notalearner", effect = "ols")), error = function(e) conditionMessage(e))
  expect_match(err, "notalearner"); expect_match(err, "ols")
})

test_that("H8 user adapter error surfaced", {
  d <- dr_sim_d1()
  bad <- list(boomer = list(fit = function(X, y, family, weights, hp) stop("boom"),
                            predict = function(model, newX, family) rep(0, nrow(newX))))
  expect_error(UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, e = 0.4, second_stage = "none", threads = 1,
        learners = list(nuisance = bad, effect = "ols")), "boom")
})
