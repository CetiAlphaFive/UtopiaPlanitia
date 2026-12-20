# dr_learner() with learners by name (run 2, step A). Independent validation against test-spec.md.
# Simulated data only; no Python is started unless UTOPIA_TEST_TABPFN=true (T4).

# ===================== 4. old build (roadrunner 0.0.0.9085) =====================
test_that("O1 new names on the old roadrunner: informative early error", {
  skip_if_new_roadrunner()
  d <- genA(1, 200)
  ver <- as.character(utils::packageVersion("roadrunner"))
  for (lr in list("bart", list(nuisance = "bart", effect = "ols"), "boosted_trees", "enet", "tabpfn")) {
    t <- system.time(m <- err_msg(drl(d, e = 0.5, learners = lr)))[3]
    nm <- if (is.list(lr)) "bart" else lr
    expect_has(m, nm, "roadrunner", ver, "meep_learners", "0.0.0.9086")
    expect_false(grepl("'arg' should be one of", m, fixed = TRUE), info = m)
    expect_lt(t, 1)
  }
})
test_that("O2 old build: c(frf, ols) and unknown names", {
  skip_if_new_roadrunner()
  d <- genA(1, 200)
  expect_has(err_msg(drl(d, e = 0.5, learners = list(nuisance = c("frf", "ols")))), "frf")
  m <- err_msg(drl(d, e = 0.5, learners = list(nuisance = "notalearner", effect = "ols")))
  expect_has(m, "notalearner", "ols")
})
test_that("O3 old build: engine.args for a new learner", {
  skip_if_new_roadrunner()
  d <- genA(1, 200)
  expect_has(err_msg(drl(d, e = 0.5, learners = "ols", engine.args = list(bart = list()))), "roadrunner")
})
test_that("O4 old build: run-1 calls still work; bare frf == NULL", {
  skip_if_new_roadrunner()
  d <- genA(1, 200); ea <- list(frf = list(num.trees = 50))
  a <- drl(d, e = 0.5, learners = NULL, engine.args = ea)
  b <- drl(d, e = 0.5, learners = "frf", engine.args = ea)
  expect_identical(a$ate$estimate, b$ate$estimate); expect_identical(a$scores, b$scores)
  expect_identical(a$tau, b$tau)
  for (lr in list(list(nuisance = "ols", effect = "ols"), "ols", c("ols", "logreg")))
    expect_true(is.finite(drl(d, e = 0.5, learners = lr)$ate$estimate))
})

# ===================== 5.1 names and shorthand =====================
test_that("L1 bare shorthand, known and estimated e", {
  skip_if_no_new_roadrunner()
  d <- genA(11, 300); f <- dr_folds(300, 5L, NULL, 7)
  ea <- list(bart = list(n.trees = 50), boosted_trees = list(iterations = 100), frf = list(num.trees = 100))
  for (lr in list("frf", "bart", "boosted_trees", c("frf", "bart"), "ols")) for (known in c(TRUE, FALSE)) {
    fit <- drl(d, e = if (known) d$e else NULL, folds = f, second_stage = "crossfit", learners = lr, engine.args = ea)
    expect_s3_class(fit, "dr_learner")
    expect_true(is.finite(fit$ate$estimate))
    expect_identical(fit$meta$path, if (identical(lr, "frf")) "direct" else "meep")
    if (!identical(lr, "frf")) for (nm in lr) expect_true(grepl(nm, paste(fit$meta$learners$nuisance, collapse = " "), fixed = TRUE),
                                                           info = paste(lr, collapse = "+"))
  }
  a <- drl(d, e = d$e, folds = f, second_stage = "crossfit", learners = NULL, engine.args = ea)
  b <- drl(d, e = d$e, folds = f, second_stage = "crossfit", learners = "frf", engine.args = ea)
  expect_identical(a$ate$estimate, b$ate$estimate); expect_identical(a$scores, b$scores); expect_identical(a$tau, b$tau)
})
test_that("L2 list form equals shorthand; L3 mixed stages; L4 c(frf, ols)", {
  skip_if_no_new_roadrunner()
  d <- genA(11, 300); f <- dr_folds(300, 5L, NULL, 7)
  ea <- list(bart = list(n.trees = 50), frf = list(num.trees = 100))
  a <- drl(d, e = 0.5, folds = f, second_stage = "crossfit", learners = "bart", engine.args = ea)
  b <- drl(d, e = 0.5, folds = f, second_stage = "crossfit", learners = list(nuisance = "bart", effect = "bart"), engine.args = ea)
  expect_identical(a$ate$estimate, b$ate$estimate); expect_identical(a$scores, b$scores); expect_identical(a$tau, b$tau)
  for (lr in list(list(nuisance = "frf", effect = "bart"), list(nuisance = "bart", effect = "frf")))
    expect_true(is.finite(drl(d, e = 0.5, folds = f, second_stage = "crossfit", learners = lr, engine.args = ea)$ate$estimate))
  expect_true(is.finite(drl(d, e = 0.5, folds = f, second_stage = "crossfit", learners = c("frf", "ols"), engine.args = ea)$ate$estimate))
})
test_that("L5 unknown names: table-driven message", {
  skip_if_no_new_roadrunner()
  d <- genA(11, 100); tbl <- roadrunner::meep_learners()
  valid <- tbl$learner[tbl$channel == "learners"]
  m <- err_msg(drl(d, e = 0.5, learners = "notalearner"))
  expect_has(m, "notalearner", valid)
  m <- err_msg(drl(d, e = 0.5, learners = "forest"))
  expect_false(is.na(m)); expect_true(has(m, "frf") || has(m, "mlr3"), info = m)
  expect_true("forest" %in% tbl$learner[tbl$channel == "extra.learners"])
  for (nm in c("Bart", "bar")) expect_false(is.na(err_msg(drl(d, e = 0.5, learners = nm))), info = nm)
})
test_that("L6 binary-only learners", {
  skip_if_no_new_roadrunner()
  dA <- genA(11, 300); dB <- genB(11, 300)
  t <- system.time(m <- err_msg(drl(dA, e = 0.5, learners = "enet")))[3]
  expect_has(m, "enet"); expect_true(has(m, "continuous") || has(m, "gaussian"), info = m); expect_lt(t, 1)
  fB <- dr_folds(300, 3L, NULL, 7)
  expect_s3_class(drl(dB, e = dB$e, folds = fB, second_stage = "crossfit", learners = list(nuisance = "enet", effect = "frf"),
                      engine.args = list(frf = list(num.trees = 50))), "dr_learner")
  m <- err_msg(drl(dB, e = dB$e, folds = fB, second_stage = "crossfit", learners = "enet"))
  expect_has(m, "list(nuisance")
  fA <- dr_folds(300, 3L, NULL, 7)
  expect_s3_class(drl(dA, e = 0.5, folds = fA, second_stage = "none", learners = list(nuisance = c("enet", "frf"), effect = "frf"),
                      engine.args = list(frf = list(num.trees = 50))), "dr_learner")
})
test_that("L7 seed too large", {
  skip_if_no_new_roadrunner()
  d <- genA(11, 100)
  for (lr in list(NULL, "bart")) {
    t <- system.time(m <- err_msg(drl(d, e = 0.5, learners = lr, seed = 2^40)))[3]
    expect_has(m, "seed", "2147483647"); expect_lt(t, 1)
  }
})

# ===================== 5.2 recovery =====================
cells52 <- list(
  list(lr = "frf", zmax = 3, rmin = .5), list(lr = "bart", zmax = 3, rmin = .7),
  list(lr = "boosted_trees", zmax = 3, rmin = .45), list(lr = c("frf", "bart"), zmax = 3, rmin = .7))
for (cl in cells52) for (known in c(TRUE, FALSE)) local({
  cl <- cl; known <- known
  id <- paste0("5.2 ", paste(cl$lr, collapse = "+"), " e=", if (known) "known" else "est")
  test_that(id, {
    skip_if_no_new_roadrunner()
    d <- genA(201); f <- dr_folds(500, 5L, NULL, 7)
    fit <- UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, V = c("x1", "x2", "x3"), e = if (known) d$e else NULL, folds = f,
      second_stage = "crossfit", learners = cl$lr, engine.args = list(frf = list(num.trees = 200)), threads = 1, seed = 1995)
    z <- (fit$ate$estimate - d$ate) / fit$ate$se; r <- cor(fit$tau, d$tau)
    rmse_ratio <- sqrt(mean((fit$tau - d$tau)^2)) / sqrt(mean((mean(d$tau) - d$tau)^2))
    rec(id, z = z, r = r, thr_z = cl$zmax, thr_r = cl$rmin, rmse_ratio = rmse_ratio)
    expect_lt(abs(z), cl$zmax); expect_gt(r, cl$rmin)
  })
})
test_that("R1 binary outcome", {
  skip_if_no_new_roadrunner()
  d <- genB(301); f <- dr_folds(600, 5L, NULL, 7)
  for (lr in c("frf", "bart", "boosted_trees")) {
    fit <- UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, V = c("x1", "x2", "x3"), folds = f, second_stage = "crossfit", learners = lr,
      engine.args = list(frf = list(num.trees = 200)), threads = 1, seed = 1995)
    z <- (fit$ate$estimate - d$ate) / fit$ate$se; r <- cor(fit$tau, d$tau)
    rec(paste0("R1 ", lr), z = z, r = r, thr_z = 3.5)
    expect_lt(abs(z), 3.5, label = paste("|z|", lr))
    if (lr == "bart") expect_gt(r, 0.4)
  }
})
test_that("R2 NA and factors native, no warning", {
  skip_if_no_new_roadrunner()
  d <- genC(301); f <- dr_folds(600, 5L, NULL, 7)
  expect_true(anyNA(d$X)); expect_true(is.factor(d$X$f))
  for (lr in c("frf", "boosted_trees")) {
    expect_no_warning(fit <- UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, V = c("x1", "x2", "x3"), folds = f, second_stage = "crossfit",
      learners = lr, engine.args = list(frf = list(num.trees = 200)), threads = 1, seed = 1995))
    z <- (fit$ate$estimate - d$ate) / fit$ate$se; r <- cor(fit$tau, d$tau)
    rec(paste0("R2 ", lr), z = z, r = r, thr_z = 3, thr_r = 0.4)
    expect_lt(abs(z), 3); expect_gt(r, 0.4); expect_true(anyNA(fit$V))
  }
})
test_that("R3 legacy ols smoke", {
  skip_if_no_new_roadrunner()
  d <- genA(201); f <- dr_folds(500, 5L, NULL, 7)
  fit <- UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, V = c("x1", "x2", "x3"), folds = f, second_stage = "crossfit", learners = "ols", threads = 1, seed = 1995)
  z <- (fit$ate$estimate - d$ate) / fit$ate$se; rec("R3 ols", z = z, thr_z = 4)
  expect_true(is.finite(fit$ate$estimate)); expect_lt(abs(z), 4)
})

# ===================== 5.3 honesty and references =====================
h <- new.env()
h$d <- NULL
h_setup <- function() { d <- genA(401, 300); list(d = d, f = dr_folds(300, 5L, NULL, 7)) }
h_fit <- function(Y, W, X, f, lr, e = 0.5, ea = drl_ea, ...) {
  UtopiaPlanitia::dr_learner(Y, W, X, e = e, folds = f, second_stage = "none", learners = lr, engine.args = ea, threads = 1, seed = 1995, ...)
}
test_that("H1 out-of-fold honesty (noise on fold-1 Y)", {
  skip_if_no_new_roadrunner()
  s <- h_setup(); d <- s$d; f <- s$f; i1 <- which(f == 1)
  set.seed(9); Y2 <- d$Y; Y2[i1] <- Y2[i1] + rnorm(length(i1), 0, 20)
  chk <- function(lr, ea = drl_ea, exact = TRUE) {
    a <- h_fit(d$Y, d$W, d$X, f, lr, ea = ea); b <- h_fit(Y2, d$W, d$X, f, lr, ea = ea)
    expect_true(all(is.finite(b$nuisance$mu0)))
    if (exact) {
      d0 <- max(abs(a$nuisance$mu0[i1] - b$nuisance$mu0[i1]), abs(a$nuisance$mu1[i1] - b$nuisance$mu1[i1]))
      oth <- max(abs(a$nuisance$mu0[-i1] - b$nuisance$mu0[-i1]))
      rec(paste0("H1 ", paste(lr, collapse = "+")), fold1_maxdiff = d0, other_maxdiff = oth)
      expect_lte(d0, 1e-10); expect_gt(oth, 1)
    }
  }
  for (lr in c("frf", "bart", "boosted_trees")) chk(lr)
  ea2 <- drl_ea; ea2$meep <- list(ensemble = "average")
  chk(c("frf", "bart"), ea = ea2)
  chk(c("frf", "bart"), exact = FALSE)
})
test_that("H2 estimated-e honesty (flip W on fold-1 rows, bart)", {
  skip_if_no_new_roadrunner()
  s <- h_setup(); d <- s$d; f <- s$f; i1 <- which(f == 1)
  set.seed(10); W2 <- d$W; j <- sample(i1, round(.3 * length(i1))); W2[j] <- 1 - W2[j]
  a <- h_fit(d$Y, d$W, d$X, f, "bart", e = NULL); b <- h_fit(d$Y, W2, d$X, f, "bart", e = NULL)
  dd <- c(max(abs(a$nuisance$e.raw[i1] - b$nuisance$e.raw[i1])), max(abs(a$nuisance$mu0[i1] - b$nuisance$mu0[i1])),
          max(abs(a$nuisance$mu1[i1] - b$nuisance$mu1[i1])))
  rec("H2", e.raw = dd[1], mu0 = dd[2], mu1 = dd[3]); expect_lte(max(dd), 1e-10)
})
test_that("H3 nested honesty with a meep effect learner", {
  skip_if_no_new_roadrunner()
  d <- genA(401, 300); f <- dr_folds(300, 3L, NULL, 7); i1 <- which(f == 1)
  set.seed(11); Y2 <- d$Y; Y2[i1] <- Y2[i1] + rnorm(length(i1), 0, 20)
  W2 <- d$W; j <- sample(i1, round(.3 * length(i1))); W2[j] <- 1 - W2[j]
  ea <- list(bart = list(n.trees = 50), frf = list(num.trees = 100))
  go <- function(Y, W) UtopiaPlanitia::dr_learner(Y, W, d$X, e = 0.5, folds = f, second_stage = "nested",
        learners = list(nuisance = "frf", effect = "bart"), engine.args = ea, threads = 1, seed = 1995)
  a <- go(d$Y, d$W); b <- go(Y2, W2)
  d1 <- max(abs(a$tau[i1] - b$tau[i1])); d2 <- max(abs(a$tau[-i1] - b$tau[-i1]))
  rec("H3", fold1_maxdiff = d1, other_maxdiff = d2); expect_lte(d1, 1e-8); expect_gt(d2, 0)
})
ref_loop <- function(kind, X, Y, W, f, ntr, ...) {
  mu <- list(m0 = numeric(length(Y)), m1 = numeric(length(Y)))
  for (k in sort(unique(f))) { te <- which(f == k)
    for (a in 0:1) { tr <- which(f != k & W == a)
      p <- switch(kind,
        bart = predict(roadrunner::bart(x = X[tr, ], y = Y[tr], family = "gaussian", seed = 1995, nthreads = 1, n.trees = ntr), X[te, ], type = "response"),
        boosted_trees = predict(roadrunner::boosted_trees(X[tr, ], Y[tr], loss_function = "RMSE", seed = 1995, nthreads = 1, iterations = ntr), X[te, ], type = "response"),
        frf = roadrunner::predictions(predict(roadrunner::frf(x = X[tr, ], y = Y[tr], num.trees = ntr, num.threads = 1, seed = 1995), data = X[te, ])))
      if (a == 0) mu$m0[te] <- p else mu$m1[te] <- p } }
  mu
}
test_that("E1 exact reference loops; E4 scores; G1 engine.args equals loops", {
  skip_if_no_new_roadrunner()
  s <- h_setup(); d <- s$d; f <- s$f
  for (cs in list(list("bart", 50), list("boosted_trees", 100), list("frf", 100), list("bart", 20), list("boosted_trees", 50))) {
    kind <- cs[[1]]; ntr <- cs[[2]]
    ea <- drl_ea; if (kind == "bart") ea$bart$n.trees <- ntr; if (kind == "boosted_trees") ea$boosted_trees$iterations <- ntr
    fit <- h_fit(d$Y, d$W, d$X, f, kind, ea = ea); ref <- ref_loop(kind, d$X, d$Y, d$W, f, ntr)
    df <- max(abs(fit$nuisance$mu0 - ref$m0), abs(fit$nuisance$mu1 - ref$m1))
    rec(paste0("E1/G1 ", kind, " ", ntr), maxdiff = df); expect_lte(df, 1e-10)
    expect_close(fit$scores, ref_phi(d$Y, d$W, 0.5, fit$nuisance$mu0, fit$nuisance$mu1), 1e-12)
  }
  a <- h_fit(d$Y, d$W, d$X, f, "bart", ea = list(bart = list(n.trees = 20)))
  b <- h_fit(d$Y, d$W, d$X, f, "bart", ea = list(bart = list(n.trees = 50)))
  expect_gt(max(abs(a$nuisance$mu0 - b$nuisance$mu0)), 1e-6)
})
test_that("E2 average of two learners", {
  skip_if_no_new_roadrunner()
  s <- h_setup(); d <- s$d; f <- s$f
  ea <- drl_ea; ea$meep <- list(ensemble = "average")
  st <- h_fit(d$Y, d$W, d$X, f, c("frf", "bart"), ea = ea)
  a <- h_fit(d$Y, d$W, d$X, f, "frf"); b <- h_fit(d$Y, d$W, d$X, f, "bart")
  df <- max(abs(st$nuisance$mu0 - (a$nuisance$mu0 + b$nuisance$mu0) / 2), abs(st$nuisance$mu1 - (a$nuisance$mu1 + b$nuisance$mu1) / 2))
  rec("E2", maxdiff = df); expect_lte(df, 1e-10)
})
test_that("E3 estimated e: clipping bookkeeping; E4 scores", {
  skip_if_no_new_roadrunner()
  s <- h_setup(); d <- s$d; f <- s$f
  for (lr in c("bart", "frf", "boosted_trees")) {
    fit <- h_fit(d$Y, d$W, d$X, f, lr, e = NULL)
    er <- fit$nuisance$e.raw
    expect_length(er, 300); expect_true(all(is.finite(er)) && all(er > 0 & er < 1))
    expect_equal(fit$nuisance$e, pmin(pmax(er, .01), .99), tolerance = 0)
    expect_identical(as.integer(fit$nuisance$n_clipped), sum(er < .01 | er > .99))
    expect_close(fit$scores, ref_phi(d$Y, d$W, fit$nuisance$e, fit$nuisance$mu0, fit$nuisance$mu1), 1e-12)
  }
})

# ===================== 5.5 clusters and folds =====================
test_that("K1 cluster-whole folds with a meep learner", {
  skip_if_no_new_roadrunner()
  d <- dr_sim_d3(); ea <- list(bart = list(n.trees = 50))
  go <- function(Y, folds) UtopiaPlanitia::dr_learner(Y, d$W, d$X, e = 0.5, clusters = d$cluster, folds = folds, second_stage = "none",
        learners = "bart", engine.args = ea, threads = 1, seed = 1995)
  a <- go(d$Y, 5L)
  expect_true(all(tapply(a$folds, d$cluster, function(x) length(unique(x))) == 1))
  chk <- function(fit, fo) { cl1 <- unique(d$cluster[fo == 1])[1]; rows <- which(d$cluster == cl1)
    Y2 <- d$Y; Y2[rows] <- Y2[rows] + 50; b <- go(Y2, fo)
    i1 <- which(fo == 1); max(abs(fit$nuisance$mu0[i1] - b$nuisance$mu0[i1]), abs(fit$nuisance$mu1[i1] - b$nuisance$mu1[i1])) }
  d1 <- chk(a, a$folds); rec("K1 auto folds", fold1_maxdiff = d1); expect_lte(d1, 1e-10)
  f <- dr_folds(d$n, 5L, d$cluster, 7); b <- go(d$Y, f)
  expect_identical(as.integer(b$folds), as.integer(f))
  d2 <- chk(b, f); rec("K1 user folds", fold1_maxdiff = d2); expect_lte(d2, 1e-10)
})
test_that("K2 nested second stage with a meep nuisance learner", {
  skip_if_no_new_roadrunner()
  d <- genA(402, 240)
  fit <- drl(d, e = 0.5, folds = 3L, second_stage = "nested", learners = "bart", engine.args = list(bart = list(n.trees = 30)))
  expect_true(all(is.finite(fit$tau))); expect_true(is.finite(fit$ate$estimate))
})

# ===================== 5.6 capabilities =====================
test_that("M1 frf/boosted_trees take NA and factors; V keeps NA", {
  skip_if_no_new_roadrunner()
  d <- genC(301); f <- dr_folds(600, 5L, NULL, 7)
  for (lr in c("frf", "boosted_trees")) {
    fit <- drl(d, e = 0.5, folds = f, learners = lr, engine.args = list(frf = list(num.trees = 50), boosted_trees = list(iterations = 50)))
    expect_s3_class(fit, "dr_learner"); expect_true(anyNA(fit$V))
  }
})
# Amendment 3: NA handling is defined by the installed roadrunner's capability table, not by learner name.
na_native_of <- function(lr) {
  tb <- roadrunner::meep_learners(); tb <- tb[tb$channel == "learners", ]
  stats::setNames(vapply(lr, function(x) isTRUE(tb$na_native[tb$learner == x]), logical(1)), lr)
}
m23_sets <- function() {
  tb <- roadrunner::meep_learners(); tb <- tb[tb$channel == "learners", ]
  non <- if (!all(tb$na_native[tb$learner == "ols"])) "ols" else tb$learner[!tb$na_native & tb$gaussian][1]
  list("bart", c("frf", "bart"), c(non, "frf"), c("bart", non), non)
}
m23_ea <- list(frf = list(num.trees = 30), bart = list(n.trees = 30), boosted_trees = list(iterations = 30))
test_that("M2 NA with learners the capability table calls non-native: error naming exactly them; NA-native sets run (table-driven)", {
  skip_if_no_new_roadrunner()
  d <- genC(301, 300); f <- dr_folds(300, 3L, NULL, 7)
  tb <- roadrunner::meep_learners(); native_all <- tb$learner[tb$channel == "learners" & tb$na_native]
  for (lr in m23_sets()) {
    nn <- lr[!na_native_of(lr)]; label <- paste(lr, collapse = "+")
    if (length(nn) > 0) {
      t <- system.time(m <- err_msg(drl(d, e = 0.5, folds = f, learners = lr, engine.args = m23_ea)))[3]
      expect_has(m, "missing values"); expect_lt(t, 1)
      seg <- sub(".*learner\\(s\\) (.*?) cannot take.*", "\\1", m, perl = TRUE)
      rep <- strsplit(seg, ", ", fixed = TRUE)[[1]]
      # every learner asked for that the table calls non-native is named; nothing NA-native is named.
      # (a lone legacy "ols" expands to the ols + logreg pair, both non-native, so the reported set may be larger)
      expect_true(all(nn %in% rep), info = paste(label, ":", seg)); expect_false(any(na_native_of(rep)), info = paste(label, ":", seg))
      expect_false(any(rep %in% lr[na_native_of(lr)]))
      for (x in native_all) expect_true(grepl(x, m, fixed = TRUE), info = paste(label, "lists native", x))
      rec(paste0("M2 ", label), n_non_native = length(nn), errored = 1)
    } else {
      msgs <- character()
      fit <- withCallingHandlers(drl(d, e = 0.5, folds = f, learners = lr, engine.args = m23_ea),
        message = function(c) { msgs <<- c(msgs, conditionMessage(c)); invokeRestart("muffleMessage") })
      expect_true(all(is.finite(fit$nuisance$mu0)) && all(is.finite(fit$nuisance$mu1)))
      expect_true(NROW(fit$nuisance$fold_failures) == 0L)
      expect_false(any(grepl("imput", msgs, ignore.case = TRUE))); expect_true(anyNA(fit$V))
      rec(paste0("M2 ", label), n_non_native = 0, errored = 0)
    }
  }
})
test_that("M3 na.action = impute: one message naming imputed/native learners, or a no-effect warning (table-driven)", {
  skip_if_no_new_roadrunner()
  d <- genC(301, 300); f <- dr_folds(300, 3L, NULL, 7)
  for (lr in m23_sets()) {
    nn <- lr[!na_native_of(lr)]; nat <- lr[na_native_of(lr)]; label <- paste(lr, collapse = "+")
    msgs <- character(); wrn <- character()
    fit <- withCallingHandlers(drl(d, e = 0.5, folds = f, learners = lr, na.action = "impute", engine.args = m23_ea),
      warning = function(c) { wrn <<- c(wrn, conditionMessage(c)); invokeRestart("muffleWarning") },
      message = function(c) { msgs <<- c(msgs, conditionMessage(c)); invokeRestart("muffleMessage") })
    expect_true(is.finite(fit$ate$estimate)); expect_true(anyNA(fit$V))
    imsg <- msgs[grepl("imput", msgs, ignore.case = TRUE)]
    if (length(nn) > 0) {
      expect_length(imsg, 1L); for (x in c(nn, nat)) expect_true(grepl(x, imsg, fixed = TRUE), info = paste(label, x))
      expect_length(wrn, 0L)                                   # no per-fit imputation warnings
    } else {
      expect_length(imsg, 0L); expect_length(wrn, 1L)
      expect_true(grepl("no effect", wrn, fixed = TRUE)); for (x in nat) expect_true(grepl(x, wrn, fixed = TRUE), info = paste(label, x))
    }
    rec(paste0("M3 ", label), n_msgs = length(msgs), n_warn = length(wrn), n_imput_msgs = length(imsg))
  }
})
test_that("M4 impute with frf only: one no-effect warning, same ATE", {
  skip_if_no_new_roadrunner()
  d <- genC(301); f <- dr_folds(600, 5L, NULL, 7); ea <- list(frf = list(num.trees = 50))
  cw <- collect_warnings(drl(d, e = 0.5, folds = f, learners = "frf", na.action = "impute", engine.args = ea))
  expect_length(cw$warnings, 1L)
  nat <- drl(d, e = 0.5, folds = f, learners = "frf", na.action = "native", engine.args = ea)
  expect_identical(cw$value$ate$estimate, nat$ate$estimate)
})
test_that("M5 factors stay factors (complete cases)", {
  skip_if_no_new_roadrunner()
  d <- genC(301); ok <- stats::complete.cases(d$X); expect_gt(sum(ok), 300)
  d2 <- list(X = d$X[ok, ], W = d$W[ok], Y = d$Y[ok], e = d$e[ok]); lv <- levels(d$X$f)
  for (lr in c("frf", "boosted_trees", "bart")) {
    fit <- drl(d2, e = 0.5, V = c("x1", "x3", "f"), folds = dr_folds(sum(ok), 5L, NULL, 7), learners = lr,
               engine.args = list(frf = list(num.trees = 50), boosted_trees = list(iterations = 50), bart = list(n.trees = 30)))
    expect_true(is.finite(fit$ate$estimate)); expect_true(is.factor(fit$V$f)); expect_identical(levels(fit$V$f), lv)
  }
})
test_that("M6 predict with NA and unseen level", {
  skip_if_no_new_roadrunner()
  d <- genC(301)
  fit <- drl(d, e = 0.5, V = c("x1", "x3", "f"), folds = dr_folds(600, 5L, NULL, 7), second_stage = "crossfit", learners = "frf",
             engine.args = list(frf = list(num.trees = 50)))
  nd <- d$X[1:10, ]; nd$x1[1] <- NA
  p <- predict(fit, newdata = nd); expect_true(is.finite(p[1]))
  nd2 <- d$X[1:5, ]; nd2$f <- factor(c("zz", "a", "b", "a", "c"), levels = c("a", "b", "c", "zz"))
  p2 <- NULL; w2 <- character()
  p2 <- withCallingHandlers(predict(fit, newdata = nd2), warning = function(w) { w2 <<- c(w2, conditionMessage(w)); invokeRestart("muffleWarning") })
  rec("M6", p2_1 = p2[1], n_warn = length(w2))
  expect_gte(length(w2), 1L); expect_true(grepl("NA", w2[1], fixed = TRUE))
  expect_true(is.na(p2[1]) || is.finite(p2[1]))  # covariate set to NA; native frf then predicts (run-1 N8 contract)
})
test_that("W1-W4 weights", {
  skip_if_no_new_roadrunner()
  d <- genA(11, 300); set.seed(5); w <- runif(300, .5, 2); f <- dr_folds(300, 5L, NULL, 7)
  ea <- list(bart = list(n.trees = 30), frf = list(num.trees = 50))
  a <- drl(d, e = 0.5, folds = f, learners = "bart", engine.args = ea)
  b <- drl(d, e = 0.5, folds = f, learners = "bart", weights = w, engine.args = ea)
  expect_true(is.finite(b$ate$estimate)); expect_false(identical(a$ate$estimate, b$ate$estimate))
  for (lr in list("bart", c("frf", "bart"))) {
    t <- system.time(m <- err_msg(drl(d, folds = f, learners = lr, weights = w)))[3]
    expect_has(m, "bart", "weights"); expect_lt(t, 1)
  }
  for (lr in c("boosted_trees", "frf")) expect_s3_class(drl(d, folds = f, learners = lr, weights = w, engine.args = list(boosted_trees = list(iterations = 50), frf = list(num.trees = 50))), "dr_learner")
  for (cs in list(list("tabpfn", "tabpfn"), list(c("frf", "tabpfn"), "tabpfn"), list(c("ols", "plda"), "plda"))) {
    tabpfn_defensive_env()
    t <- system.time(m <- err_msg(drl(d, e = 0.5, folds = f, learners = cs[[1]], weights = w)))[3]
    expect_has(m, cs[[2]], "weights"); expect_lt(t, 1)
  }
  dB <- genB(11, 300); fB <- dr_folds(300, 5L, NULL, 7); wB <- runif(300, .5, 2)
  expect_has(err_msg(drl(dB, e = dB$e, folds = fB, learners = "bart", weights = wB)), "bart", "weights")
})

# ===================== 5.7 propensity weighting on every path =====================
test_that("P1 default forest path weights the propensity (exact loop)", {
  skip_if_no_new_roadrunner()
  d <- genA(501, 800); set.seed(77); w <- runif(800, 0.3, 3); f <- dr_folds(800, 5L, NULL, 7)
  fit <- drl(d, folds = f, weights = w, pscore.bounds = NULL)
  er <- numeric(800); eu <- numeric(800); m0 <- m1 <- numeric(800)
  for (k in 1:5) { te <- which(f == k); tr <- which(f != k)
    for (wt in c(TRUE, FALSE)) {
      m <- roadrunner::frf(x = d$X[tr, ], y = factor(d$W[tr], levels = 0:1), num.trees = 500, num.threads = 1, seed = 1995, probability = TRUE,
                           sample.weights = if (wt) w[tr] else NULL)
      p <- roadrunner::predictions(predict(m, data = d$X[te, ], type = "prob"))[, "1"]
      if (wt) er[te] <- p else eu[te] <- p }
    for (a in 0:1) { rows <- tr[d$W[tr] == a]
      p <- roadrunner::predictions(predict(roadrunner::frf(x = d$X[rows, ], y = d$Y[rows], num.trees = 500, num.threads = 1, seed = 1995, sample.weights = w[rows]), data = d$X[te, ]))
      if (a == 0) m0[te] <- p else m1[te] <- p } }
  dd <- max(abs(fit$nuisance$e.raw - er)); du <- max(abs(fit$nuisance$e.raw - eu)); dm <- max(abs(fit$nuisance$mu0 - m0), abs(fit$nuisance$mu1 - m1))
  rec("P1", maxdiff_weighted_loop = dd, maxdiff_vs_unweighted = du, mu_maxdiff = dm); expect_lte(dd, 1e-12); expect_gt(du, 0.02); expect_lte(dm, 1e-12)
})
test_that("P2 mlr3 path weights the propensity (glm reference)", {
  skip_if_no_mlr3(); skip_if_not_installed("withr")
  d <- genA(501, 800); set.seed(77); w <- runif(800, 0.3, 3); f <- dr_folds(800, 5L, NULL, 7)
  fit <- suppressWarnings(drl(d, folds = f, weights = w, pscore.bounds = NULL, engine = "mlr3",
    learners = list(outcome = mlr3::lrn("regr.lm"), propensity = mlr3::lrn("classif.log_reg"), effect = mlr3::lrn("regr.lm"))))
  er <- eu <- numeric(800)
  for (k in 1:5) { te <- which(f == k); tr <- which(f != k)
    er[te] <- fit_glm(d$X[tr, ], d$W[tr], w[tr])(d$X[te, ]); eu[te] <- fit_glm(d$X[tr, ], d$W[tr], NULL)(d$X[te, ]) }
  dd <- max(abs(fit$nuisance$e.raw - er)); du <- max(abs(fit$nuisance$e.raw - eu))
  rec("P2", maxdiff_weighted_glm = dd, maxdiff_vs_unweighted = du); expect_lte(dd, 1e-8); expect_gt(du, 1e-3)
})
test_that("P3 mlr3 propensity weight-support rule", {
  skip_if_no_mlr3()
  # classif.featureless supports weights in the installed mlr3; use another classifier without weight support
  pl <- NULL
  for (k in c("classif.featureless", "classif.lda", "classif.naive_bayes", "classif.qda"))
    if (is.null(pl)) { cand <- tryCatch(suppressWarnings(mlr3::lrn(k)), error = function(e) NULL)
      if (!is.null(cand) && !("weights" %in% cand$properties) && "prob" %in% cand$predict_types) pl <- cand }
  skip_if(is.null(pl), "no installed classifier without weight support")
  message("P3 propensity learner: ", pl$id)
  d <- genA(501, 300); set.seed(3); w <- runif(300, .5, 2); f <- dr_folds(300, 5L, NULL, 7)
  lr <- list(outcome = mlr3::lrn("regr.lm"), propensity = pl)
  expect_has(err_msg(drl(d, folds = f, weights = w, engine = "mlr3", learners = lr)), "propensity", "weights")
  expect_s3_class(suppressWarnings(drl(d, e = 0.5, folds = f, weights = w, engine = "mlr3", learners = lr)), "dr_learner")
  expect_s3_class(suppressWarnings(drl(d, folds = f, engine = "mlr3", learners = lr)), "dr_learner")
})
test_that("P4 meep legacy path weights the propensity", {
  d <- genA(501, 300); set.seed(3); w <- runif(300, .5, 2); f <- dr_folds(300, 5L, NULL, 7)
  a <- suppressWarnings(drl(d, folds = f, learners = c("ols", "logreg"), weights = w, pscore.bounds = NULL))
  b <- suppressWarnings(drl(d, folds = f, learners = c("ols", "logreg"), pscore.bounds = NULL))
  df <- max(abs(a$nuisance$e.raw - b$nuisance$e.raw)); rec("P4", maxdiff = df)
  expect_gt(df, 1e-3); expect_true(a$ate$weighted); expect_false(is.null(a$ate_sample))
})

# ===================== 5.8 second stage =====================
test_that("S1 second-stage schemes with meep effect learners", {
  skip_if_no_new_roadrunner()
  d <- genA(401, 300); f <- dr_folds(300, 3L, NULL, 7); ea <- list(bart = list(n.trees = 30), frf = list(num.trees = 50))
  for (eff in list("bart", c("frf", "bart"))) {
    fits <- lapply(c("crossfit", "nested", "none"), function(ss)
      drl(d, e = 0.5, folds = f, V = c("x1", "x2", "x3"), second_stage = ss, learners = list(nuisance = "frf", effect = eff), engine.args = ea))
    expect_true(all(is.finite(fits[[1]]$tau))); expect_true(all(is.finite(fits[[2]]$tau)))
    expect_null(fits[[3]]$tau); expect_null(fits[[3]]$effect_model)
    expect_has(err_msg(predict(fits[[3]], newdata = d$X[1:5, ])), "second_stage")
    expect_identical(fits[[1]]$ate$estimate, fits[[2]]$ate$estimate); expect_identical(fits[[1]]$ate$estimate, fits[[3]]$ate$estimate)
    expect_identical(fits[[1]]$scores, fits[[2]]$scores); expect_identical(fits[[1]]$scores, fits[[3]]$scores)
  }
})
test_that("S2 predict() for a meep effect model", {
  skip_if_no_new_roadrunner()
  d <- genA(201); f <- dr_folds(500, 5L, NULL, 7); nw <- genA(999, 500)
  fit <- drl(d, e = d$e, folds = f, V = c("x1", "x2", "x3"), second_stage = "crossfit", learners = list(nuisance = "frf", effect = "bart"),
             engine.args = list(frf = list(num.trees = 100)))
  p1 <- predict(fit, newdata = nw$X); p2 <- predict(fit, newdata = nw$X)
  expect_true(is.numeric(p1) && length(p1) == 500 && all(is.finite(p1))); expect_identical(p1, p2)
  expect_equal(as.numeric(predict(fit)), as.numeric(fit$tau))
  r <- cor(p1, nw$tau); rec("S2", r = r, thr = 0.5); expect_gt(r, 0.5)
})
test_that("S3 saveRDS/readRDS round trip with meep effect models", {
  skip_if_no_new_roadrunner()
  d <- genA(401, 200); f <- dr_folds(200, 3L, NULL, 7); ea <- list(bart = list(n.trees = 30), boosted_trees = list(iterations = 50), frf = list(num.trees = 50))
  for (eff in list("bart", "boosted_trees", c("frf", "bart"))) {
    fit <- drl(d, e = 0.5, folds = f, V = c("x1", "x2", "x3"), second_stage = "crossfit", learners = list(nuisance = "frf", effect = eff), engine.args = ea)
    tf <- tempfile(fileext = ".rds"); saveRDS(fit, tf); fit2 <- readRDS(tf); unlink(tf)
    expect_identical(predict(fit2, newdata = d$X[1:30, ]), predict(fit, newdata = d$X[1:30, ]))
  }
})

# ===================== 5.9 engine.args, threads, reproducibility =====================
test_that("G1 protected and unknown engine.args", {
  skip_if_no_new_roadrunner()
  d <- genA(401, 150); f <- dr_folds(150, 3L, NULL, 7)
  go <- function(lr, ea) err_msg(drl(d, e = 0.5, folds = f, learners = lr, engine.args = ea))
  expect_has(go("bart", list(bart = list(x = 1))), "cannot set")
  expect_has(go(c("frf", "bart"), list(meep = list(folds = 1))), "cannot set")
  expect_has(go(c("frf", "bart"), list(meep = list(nuisances = "outcome"))), "cannot set")
  expect_has(go(c("frf", "bart"), list(frf = list(probability = TRUE))), "cannot set")
  expect_false(is.na(go("bart", list(foo = list()))))
})
test_that("G1b frf args change the frf component of a stack", {
  skip_if_no_new_roadrunner()
  d <- genA(401, 200); f <- dr_folds(200, 3L, NULL, 7)
  a <- drl(d, e = 0.5, folds = f, learners = c("frf", "bart"), engine.args = list(frf = list(num.trees = 30), bart = list(n.trees = 30)))
  b <- drl(d, e = 0.5, folds = f, learners = c("frf", "bart"), engine.args = list(frf = list(num.trees = 100), bart = list(n.trees = 30)))
  expect_gt(max(abs(a$nuisance$mu0 - b$nuisance$mu0), abs(a$nuisance$mu1 - b$nuisance$mu1)), 1e-6)
})
test_that("G2 thread invariance", {
  skip_if_no_new_roadrunner()
  d <- genA(401, 300); f <- dr_folds(300, 5L, NULL, 7)
  for (lr in c("bart", "boosted_trees")) {
    a <- drl(d, e = 0.5, folds = f, learners = lr, engine.args = drl_ea, threads = 1); b <- drl(d, e = 0.5, folds = f, learners = lr, engine.args = drl_ea, threads = 2)
    df <- max(abs(a$nuisance$mu0 - b$nuisance$mu0), abs(a$nuisance$mu1 - b$nuisance$mu1), abs(a$scores - b$scores))
    rec(paste0("G2 ", lr), maxdiff = df); expect_lte(df, 1e-10)
  }
})
test_that("G3 reproducible; RNG state untouched", {
  skip_if_no_new_roadrunner()
  d <- genA(401, 200); f <- dr_folds(200, 3L, NULL, 7); ea <- list(bart = list(n.trees = 30))
  a <- drl(d, e = 0.5, folds = f, second_stage = "crossfit", learners = "bart", engine.args = ea)
  set.seed(42); s0 <- .Random.seed
  b <- drl(d, e = 0.5, folds = f, second_stage = "crossfit", learners = "bart", engine.args = ea)
  expect_identical(.Random.seed, s0)
  expect_identical(a$ate$estimate, b$ate$estimate); expect_identical(a$scores, b$scores); expect_identical(a$tau, b$tau)
  rm(.Random.seed, envir = globalenv())
  b2 <- drl(d, e = 0.5, folds = f, learners = "bart", engine.args = ea)
  expect_false(exists(".Random.seed", envir = globalenv(), inherits = FALSE))
})

# ===================== 5.10 TabPFN =====================
test_that("T1 tabpfn with weights errors without Python", {
  skip_if_no_new_roadrunner(); tabpfn_defensive_env()
  d <- genA(11, 100); set.seed(1); w <- runif(100, .5, 2)
  t <- system.time(m <- err_msg(drl(d, e = 0.5, learners = "tabpfn", weights = w)))[3]
  expect_has(m, "tabpfn", "weights"); expect_lt(t, 1)
})
test_that("T2 tabpfn row limit", {
  skip_if_no_new_roadrunner(); tabpfn_defensive_env()
  d <- genA(601, 5200); f <- dr_folds(5200, 5L, NULL, 7)
  t <- system.time(m <- err_msg(drl(d, e = 0.5, folds = f, second_stage = "crossfit", learners = list(nuisance = "frf", effect = "tabpfn"))))[3]
  expect_has(m, "tabpfn", "5000"); expect_lt(t, 5)
  fit <- drl(d, e = 0.5, folds = f, second_stage = "none", learners = list(nuisance = "frf", effect = "tabpfn"), engine.args = list(frf = list(num.trees = 50)))
  expect_true(is.finite(fit$ate$estimate))
})
test_that("T4 live tabpfn (opt-in)", {
  skip_if_no_new_roadrunner(); skip_unless_tabpfn_live()
  d <- genA(11, 150)
  fit <- drl(d, e = 0.5, folds = 3L, second_stage = "crossfit", learners = "tabpfn")
  z <- (fit$ate$estimate - d$ate) / fit$ate$se; rec("T4", z = z, thr = 4)
  expect_true(is.finite(fit$ate$estimate)); expect_lt(abs(z), 4); expect_identical(fit$meta$path, "meep")
})

# ===================== 7. edge cases =====================
test_that("E-binary: boosted_trees and frf with binary Y", {
  skip_if_no_new_roadrunner()
  d <- genB(11, 300); f <- dr_folds(300, 5L, NULL, 7)
  for (lr in c("boosted_trees", "frf")) {
    fit <- drl(d, folds = f, learners = lr, engine.args = list(frf = list(num.trees = 50), boosted_trees = list(iterations = 50)))
    expect_true(all(fit$nuisance$mu0 >= 0 & fit$nuisance$mu0 <= 1) && all(fit$nuisance$mu1 >= 0 & fit$nuisance$mu1 <= 1))
    expect_identical(fit$meta$outcome_family, "binomial")
  }
})
test_that("E-single-class fold: no silent NA", {
  skip_if_no_new_roadrunner()
  d <- genB(11, 40); f <- dr_folds(40, 5L, NULL, 7); d$Y[d$W == 1][1:12] <- 0
  r <- tryCatch(suppressWarnings(drl(d, e = d$e, folds = f, learners = "bart", engine.args = list(bart = list(n.trees = 20)))), error = function(e) conditionMessage(e))
  if (is.character(r)) expect_true(grepl("fold", r, ignore.case = TRUE), info = r)
  else expect_true(all(is.finite(r$nuisance$mu0)) && all(is.finite(r$nuisance$mu1)))
})
test_that("E-misc: duplicates, threads NULL, enet effect with second_stage none", {
  skip_if_no_new_roadrunner()
  d <- genA(11, 200); f <- dr_folds(200, 3L, NULL, 7); ea <- list(bart = list(n.trees = 30))
  a <- drl(d, e = 0.5, folds = f, learners = "bart", engine.args = ea); b <- drl(d, e = 0.5, folds = f, learners = c("bart", "bart"), engine.args = ea)
  expect_identical(a$ate$estimate, b$ate$estimate); expect_identical(a$scores, b$scores)
  expect_true(is.finite(drl(d, e = 0.5, folds = f, learners = "bart", engine.args = ea, threads = NULL)$ate$estimate))
  expect_s3_class(drl(d, e = 0.5, folds = f, second_stage = "none", learners = list(nuisance = "frf", effect = "enet"), engine.args = list(frf = list(num.trees = 30))), "dr_learner")
  expect_false(is.na(err_msg(drl(d, e = 0.5, folds = f, second_stage = "crossfit", learners = list(nuisance = "frf", effect = "enet"), engine.args = list(frf = list(num.trees = 30))))))
})


# ===================== Amendment 2: R-A failed fits reported in full; R-B no capability lookup on default path =====================
test_that("R-A failed learner fits are reported one row per fit", {
  skip_if_no_new_roadrunner()
  d <- genA(11, 150); f <- dr_folds(150, 3L, NULL, 7)
  ea <- list(frf = list(num.trees = 30), bart = list(n.trees = -5))
  w <- character()
  fit <- withCallingHandlers(drl(d, e = 0.5, folds = f, learners = c("frf", "bart"), engine.args = ea),
    warning = function(c) { w <<- c(w, conditionMessage(c)); invokeRestart("muffleWarning") })
  ff <- fit$nuisance$fold_failures
  expect_s3_class(ff, "data.frame")
  expect_true(all(c("nuisance", "fold", "learner", "reason") %in% names(ff)))
  expect_equal(nrow(ff), 3L * 2L)          # folds x arm nuisances
  expect_true(all(ff$learner == "bart"))
  expect_true(all(is.finite(fit$nuisance$mu0)) && all(is.finite(fit$nuisance$mu1)))
  expect_true(is.finite(fit$ate$estimate))
  rec("R-A", nrow_ff = nrow(ff), n_warn = length(w), w1 = nchar(w[1]))
  message("R-A warnings: ", paste(w, collapse = " || "))
  nm <- sort(unique(ff$nuisance)); expect_true(any(grepl("6", w, fixed = TRUE)), info = paste(w, collapse = " | "))
  expect_true(any(grepl("bart", w, fixed = TRUE)))
  expect_true(any(grepl("every", w, ignore.case = TRUE)), info = paste(w, collapse = " | "))
  for (n in nm) expect_true(any(grepl(n, w, fixed = TRUE)), info = n)
  # only learner fails: error with roadrunner's message
  m <- err_msg(drl(d, e = 0.5, folds = f, learners = "bart", engine.args = list(bart = list(n.trees = -5))))
  expect_false(is.na(m)); message("R-A sole-learner error: ", m)
  # no failure: no warnings, zero-row or NULL fold_failures
  w2 <- character()
  ok <- withCallingHandlers(drl(d, e = 0.5, folds = f, learners = c("frf", "bart"), engine.args = list(frf = list(num.trees = 30), bart = list(n.trees = 30))),
    warning = function(c) { w2 <<- c(w2, conditionMessage(c)); invokeRestart("muffleWarning") })
  expect_length(w2, 0L)
  expect_true(is.null(ok$nuisance$fold_failures) || NROW(ok$nuisance$fold_failures) == 0L)
})
test_that("R-B default path never calls meep_learners(); by-name call does", {
  skip_if_no_new_roadrunner()
  d <- genA(11, 150); f <- dr_folds(150, 3L, NULL, 7); set.seed(2); w <- runif(150, .5, 2)
  cnt <- new.env(); cnt$n <- 0L
  ns <- asNamespace("roadrunner")
  suppressMessages(trace("meep_learners", tracer = substitute(assign("n", get("n", envir = E) + 1L, envir = E), list(E = cnt)),
                         print = FALSE, where = ns))
  on.exit(suppressMessages(untrace("meep_learners", where = ns)), add = TRUE)
  ea <- list(frf = list(num.trees = 30), boosted_trees = list(iterations = 30))
  drl(d, e = 0.5, folds = f, learners = NULL, engine.args = ea)
  drl(d, folds = f, learners = NULL, engine.args = ea, weights = w)
  drl(d, e = 0.5, folds = f, engine.args = ea, weights = w)
  n_default <- cnt$n
  drl(d, e = 0.5, folds = f, learners = "boosted_trees", engine.args = ea)
  n_named <- cnt$n
  rec("R-B", calls_default = n_default, calls_after_named = n_named)
  expect_identical(n_default, 0L); expect_gt(n_named, 0L)
})

# ===================== T5: nothing started Python =====================
test_that("T5 no Python session started by this file", {
  skip_if_not_installed("reticulate")
  skip_if(identical(tolower(Sys.getenv("UTOPIA_TEST_TABPFN")), "true"), "live TabPFN opt-in run")
  expect_false(reticulate::py_available(initialize = FALSE))
})
