# dr_vimp(): by-hand importance and SE, groups, K_v / learner validation, call counts, clusters
library(UtopiaPlanitia)

vimp_hand <- function(f, sets, ids, w = NULL, cl = NULL) {
  phi <- f$scores; V <- f$V; n <- length(phi); ww <- if (is.null(w)) rep(1, n) else w; cc <- if (is.null(cl)) seq_len(n) else cl
  u <- sort(unique(ids)); A <- u[seq_len(length(u) / 2)]; Bf <- setdiff(u, A)
  pred <- function(keep, k) {
    tr <- ids != k; te <- ids == k
    if (length(keep) == 0) rep(sum(ww[tr] * phi[tr]) / sum(ww[tr]), sum(te))
    else dp_ols(V[tr, keep, drop = FALSE], phi[tr], if (is.null(w)) NULL else ww[tr], V[te, keep, drop = FALSE])
  }
  lA <- numeric(n); for (k in A) lA[ids == k] <- (phi[ids == k] - pred(names(V), k))^2
  iA <- ids %in% A; iB <- ids %in% Bf
  wv <- function(l, w, cl) { H <- length(unique(cl)); m <- sum(w * l) / sum(w); H / (H - 1) * sum(tapply(w * (l - m), cl, sum)^2) / sum(w)^2 }
  out <- lapply(sets, function(s) {
    lB <- numeric(n); for (k in Bf) lB[ids == k] <- (phi[ids == k] - pred(setdiff(names(V), s), k))^2
    c(est = sum(ww[iB] * lB[iB]) / sum(ww[iB]) - sum(ww[iA] * lA[iA]) / sum(ww[iA]),
      se = sqrt(wv(lB[iB], ww[iB], cc[iB]) + wv(lA[iA], ww[iA], cc[iA])))
  })
  do.call(rbind, out)
}

test_that("importance and SE match the by-hand definition (unweighted, weighted), groups, single-column V", {
  d <- dp_d1(400, 51)
  set.seed(9); ids <- sample(rep(1:4, 100)); sets <- setNames(as.list(paste0("X", 1:4)), paste0("X", 1:4))
  for (cfg in c("unw", "w")) {
    w <- if (cfg == "w") { set.seed(8); runif(d$n, 0.5, 2) } else NULL
    f <- dp_fit(d, "crossfit", weights = w); v <- dr_vimp(f, folds = ids, learner = dp_ols)
    bh <- vimp_hand(f, sets, ids, w); tb <- v$table[match(rownames(bh), v$table$term), ]
    expect_lt(max(abs(tb$estimate - bh[, "est"])), 1e-8); expect_lt(max(abs(tb$se - bh[, "se"])), 1e-8)
    expect_lt(max(abs(v$table$p - (1 - pnorm(v$table$estimate / v$table$se)))), 1e-10)
    expect_equal(v$table$p_adj, p.adjust(v$table$p, "holm"))
    expect_identical(v$table$term[which.max(v$table$estimate)], "X3")
    vg <- dr_vimp(f, groups = list(a = c("X1", "X2")), folds = ids, learner = dp_ols); bg <- vimp_hand(f, list(a = c("X1", "X2")), ids, w)
    expect_lt(abs(vg$table$estimate[vg$table$term == "a"] - bg[1, "est"]), 1e-8); expect_lt(abs(vg$table$se[vg$table$term == "a"] - bg[1, "se"]), 1e-8)
    fr <- f; fr$V <- f$V[, rev(names(f$V))]; v2 <- dr_vimp(fr, folds = ids, learner = dp_ols)
    expect_equal(v$table$estimate[order(v$table$term)], v2$table$estimate[order(v2$table$term)], tolerance = 1e-10)
  }
  f1 <- dp_fit(d, "crossfit", V = d$X["X3"]); v1 <- dr_vimp(f1, folds = ids, learner = dp_ols); b1 <- vimp_hand(f1, list(X3 = "X3"), ids)
  expect_lt(abs(v1$table$estimate - b1[1, "est"]), 1e-8); expect_lt(abs(v1$table$se - b1[1, "se"]), 1e-8)
})

test_that("clusters and weights: by-hand match, cluster-splitting ids refused", {
  d <- dp_d1(400, 52); set.seed(2); w <- runif(d$n, 0.5, 2); cl <- rep(seq_len(100), each = 4)
  f <- dp_fit(d, "crossfit", weights = w, clusters = cl); set.seed(1); ids <- sample(rep(1:4, 25))[cl]
  v <- dr_vimp(f, folds = ids, learner = dp_ols); bh <- vimp_hand(f, setNames(as.list(paste0("X", 1:4)), paste0("X", 1:4)), ids, w, cl)
  tb <- v$table[match(rownames(bh), v$table$term), ]
  expect_lt(max(abs(tb$estimate - bh[, "est"])), 1e-8); expect_lt(max(abs(tb$se - bh[, "se"])), 1e-8)
  bad <- ids; bad[cl == 1][1] <- if (ids[cl == 1][1] == 3L) 4L else 3L
  expect_error(dr_vimp(f, folds = bad, learner = dp_ols), "split a cluster")
})

test_that("n_fits equals (sets + 1) * K_v / 2 and equals the number of learner calls; w_train is NULL when unweighted", {
  d <- dp_d1(400, 53); f <- dp_fit(d, "crossfit"); set.seed(9); ids <- sample(rep(1:4, 100))
  cnt <- 0L; nul <- logical(0)
  v <- dr_vimp(f, folds = ids, learner = function(Vt, yt, wt, Vv) { cnt <<- cnt + 1L; nul <<- c(nul, is.null(wt)); dp_ols(Vt, yt, wt, Vv) })
  expect_equal(v$n_fits, (4 + 1) * 2); expect_equal(cnt, v$n_fits); expect_true(all(nul))
  vd <- dr_vimp(f); expect_equal(vd$n_fits, (4 + 1) * 4 / 2)
  set.seed(1); s0 <- .Random.seed; expect_identical(dr_vimp(f)$table, vd$table); expect_identical(.Random.seed, s0)
})

test_that("input validation: folds, learner output, moderators, refusals", {
  d <- dp_d1(); f <- dp_fit(d, "crossfit")
  expect_error(dr_vimp(f, folds = 3), "even"); expect_error(dr_vimp(f, folds = 1), "even")
  expect_error(dr_vimp(f, learner = function(Vt, yt, wt, Vv) c(1, 2)), "received")
  expect_error(dr_vimp(f, moderators = "X1", groups = list(a = "X2")), "not both"); expect_error(dr_vimp(f, "Zzz"), "not found")
  expect_error(dr_vimp(f, alpha = 3), "alpha"); expect_error(dr_vimp(1), "dr_learner")
  expect_error(dr_vimp(dp_fit(d, "none")), "no stored effect learner")
  expect_no_error(dr_vimp(dp_fit(d, "none"), learner = dp_ols))
})

test_that("a planted moderator ranks first with the default learner", {
  d <- dp_d1(600, 54); v <- dr_vimp(dp_fit(d, "crossfit"))
  expect_identical(v$table$term[which.max(v$table$estimate)], "X3")
  expect_true(all(is.finite(v$table$estimate_rel)))
})
