# dr_project(): by-hand slopes, HC3 / CR1 SEs, joint Wald and classical F, Holm, factor blocks
library(UtopiaPlanitia)

proj_check <- function(f, cl, w) {
  n <- f$n; ww <- if (is.null(w)) rep(1, n) else w
  pr <- dr_project(f, standardize = FALSE)$table
  for (m in names(f$V)) {
    r <- pr[pr$moderator == m & pr$term == m, ]
    X <- cbind(1, f$V[[m]]); fit <- lm(f$scores ~ f$V[[m]], weights = ww)
    expect_lt(abs(r$estimate - coef(fit)[[2]]), 1e-10)
    V <- dp_robust_vcov(X, resid(fit), ww, cl); expect_lt(abs(r$se - sqrt(V[2, 2])), 1e-8)
    dfv <- if (is.null(cl)) n - 2 else length(unique(cl)) - 1
    expect_lt(abs(r$p - 2 * pt(-abs(r$estimate / sqrt(V[2, 2])), dfv)), 1e-12)
  }
}

test_that("single-moderator slopes, HC3 and CR1 SEs and t p-values match by-hand computations", {
  skip_if_not_installed("sandwich")
  d <- dp_d1(); f <- dp_fit(d); proj_check(f, NULL, NULL)
  set.seed(5); w <- runif(d$n, 0.5, 2); proj_check(dp_fit(d, weights = w), NULL, w)
  cl <- rep(seq_len(d$n / 4), each = 4); proj_check(dp_fit(d, weights = w, clusters = cl), cl, w)
  m <- lm(f$scores ~ f$V$X3); pr <- dr_project(f, standardize = FALSE)$table
  expect_lt(abs(sqrt(sandwich::vcovHC(m, "HC3")[2, 2]) - pr$se[pr$moderator == "X3" & pr$term == "X3"]), 1e-8)
})

test_that("standardize multiplies the slope by the sd of the moderator", {
  d <- dp_d1(); f <- dp_fit(d)
  u <- dr_project(f, standardize = FALSE)$table; s <- dr_project(f)$table
  k <- u$term %in% names(f$V)
  expect_equal(s$estimate[k], unname(u$estimate[k] * sapply(u$term[k], function(m) sd(f$V[[m]]))), tolerance = 1e-10)
})

test_that("joint Wald, classical F, Holm adjustment and the factor block test match by hand", {
  d <- dp_d1(); f <- dp_fit(d)
  pj <- dr_project(f, joint = TRUE, standardize = FALSE)$tests
  fm <- lm(f$scores ~ ., f$V); X <- model.matrix(fm); br <- solve(crossprod(X))
  V <- br %*% crossprod(X * (resid(fm) / (1 - hatvalues(fm)))) %*% br; b <- coef(fm)[-1]
  expect_lt(abs(pj$wald - as.numeric(t(b) %*% solve(V[-1, -1]) %*% b)), 1e-6)
  an <- anova(lm(f$scores ~ 1), fm); expect_lt(abs(pj$F_classical - an$F[2]), 1e-8)
  set.seed(5); w <- runif(d$n, 0.5, 2); fw <- dp_fit(d, weights = w)
  pjw <- dr_project(fw, joint = TRUE)$tests; anw <- anova(lm(fw$scores ~ 1, weights = w), lm(fw$scores ~ ., fw$V, weights = w))
  expect_lt(abs(pjw$F_classical - anw$F[2]), 1e-8)
  pa <- dr_project(f)$tests; expect_equal(pa$p_adj, p.adjust(pa$p, "holm"))
  d2 <- dp_d2(); f2 <- dp_fit(d2); p2 <- dr_project(f2, "G", standardize = FALSE)$tests
  fg <- lm(f2$scores ~ G, d2$X); Xg <- model.matrix(fg); bg <- solve(crossprod(Xg))
  Vg <- bg %*% crossprod(Xg * (resid(fg) / (1 - hatvalues(fg)))) %*% bg; cg <- coef(fg)[-1]
  expect_equal(p2$df1, 2); expect_lt(abs(p2$wald - as.numeric(t(cg) %*% solve(Vg[-1, -1]) %*% cg)), 1e-6)
})

test_that("column order of V does not change the numbers; collinear columns warn; results are deterministic and RNG-clean", {
  d <- dp_d1(); f <- dp_fit(d); fr <- f; fr$V <- f$V[, rev(names(f$V))]
  a <- dr_project(f, joint = TRUE, standardize = FALSE); b <- dr_project(fr, joint = TRUE, standardize = FALSE)
  expect_lt(abs(a$tests$wald - b$tests$wald), 1e-8)
  ta <- dr_project(f, standardize = FALSE)$table; tb <- dr_project(fr, standardize = FALSE)$table
  expect_equal(ta[order(ta$moderator, ta$term), "estimate"], tb[order(tb$moderator, tb$term), "estimate"], tolerance = 1e-12)
  f$V$dup <- 2 * f$V$X1
  expect_warning(r <- dr_project(f, joint = TRUE), "aliased"); expect_true(is.finite(r$tests$wald))
  set.seed(1); s0 <- .Random.seed; q1 <- dr_project(dp_fit(d)); q2 <- dr_project(dp_fit(d)); expect_identical(q1, q2); expect_identical(.Random.seed, s0)
})

test_that("invalid input and missing moderator values", {
  d <- dp_d1(); f <- dp_fit(d)
  expect_error(dr_project(1), "dr_learner"); expect_error(dr_project(f, "Zzz"), "not found"); expect_error(dr_project(f, alpha = 2), "alpha")
  f$V$X1[1:50] <- NA; f$V$X2 <- NA_real_
  p <- dr_project(f); expect_equal(p$tests$n[p$tests$moderator == "X1"], 350); expect_false("X2" %in% p$tests$moderator); expect_true("X2" %in% p$skipped$moderator)
})
