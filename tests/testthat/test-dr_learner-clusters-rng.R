# Cluster-label handling (public interface) and RNG-state regression (D1). Only base packages + the package itself.
library(UtopiaPlanitia)

labels_for <- function(cl) {
  u <- sort(unique(cl))
  list(int = as.integer(cl), dbl = as.numeric(cl), neg = as.integer(-1000L * cl - 7L),
       chr = paste0("c", sprintf("%03d", cl)), fct = factor(paste0("g", cl)), shuffled_chr = paste0("z", rev(u))[match(cl, u)])
}

test_that("CL1 dr_ate is invariant to cluster label type", {
  d <- dr_sim_d3(); set.seed(31); phi <- rnorm(d$n, 1); w <- runif(d$n, .5, 2)
  L <- labels_for(d$cluster)
  base <- dr_ate(phi, w, L$int)
  for (nm in names(L)) {
    o <- dr_ate(phi, w, L[[nm]])
    expect_close(o$estimate, base$estimate, 1e-12, info = nm); expect_close(o$se, base$se, 1e-12, info = nm)
    expect_equal(o$n_clusters, 80, info = nm)
  }
  p <- sample(d$n)
  o <- dr_ate(phi[p], w[p], L$chr[p]); expect_close(o$se, base$se, 1e-12); expect_equal(o$n_clusters, 80)
})

test_that("CL2 dr_folds keeps clusters whole for every label type; same structure gives same folds", {
  d <- dr_sim_d3(); L <- labels_for(d$cluster)
  folds <- lapply(L, function(l) dr_folds(d$n, 5, l, seed = 4))
  for (nm in names(folds)) {
    f <- folds[[nm]]
    expect_true(all(tapply(f, d$cluster, function(z) length(unique(z))) == 1), info = nm)
    expect_equal(sort(unique(f)), 1:5, info = nm)
    expect_lte(diff(range(tabulate(f[!duplicated(d$cluster)]))), 1)
  }
  # documentation promises whole-cluster folds, not label-independent fold ids; the following is
  # reported (not asserted) for information.
  same_int_dbl <- identical(folds$int, folds$dbl)
  expect_true(same_int_dbl)  # integer vs double with identical values must agree
  message("CL2 info: identical folds int/neg: ", identical(folds$int, folds$neg), "; int/chr: ", identical(folds$int, folds$chr),
          "; int/fct: ", identical(folds$int, folds$fct), "; int/shuffled_chr: ", identical(folds$int, folds$shuffled_chr))
  # rows permuted consistently: clusters still whole
  p <- sample(d$n); f <- dr_folds(d$n, 5, L$chr[p], seed = 4)
  expect_true(all(tapply(f, d$cluster[p], function(z) length(unique(z))) == 1))
})

test_that("CL3 NA cluster labels", {
  d <- dr_sim_d3(); cl <- d$cluster; cl[5] <- NA
  expect_error(dr_folds(d$n, 5, cl))                      # documented: "no missing values"
  expect_error(dr_folds(d$n, 5, as.character(cl)))
  r <- tryCatch(dr_ate(rnorm(d$n), clusters = cl), error = function(e) "error")
  message("CL3 info: dr_ate with an NA cluster label -> ", if (identical(r, "error")) "error" else "returned a value (docs silent)")
  expect_error(UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, e = 0.5, clusters = cl, folds = 5L, second_stage = "none",
                 learners = list(nuisance = "ols", effect = "ols")))
})

test_that("RNG1 helpers: absent .Random.seed stays absent, present stays identical", {
  keep_seed <- function() { if (exists(".Random.seed", globalenv(), inherits = FALSE)) get(".Random.seed", globalenv()) else NULL }
  restore <- function(s) if (is.null(s)) { if (exists(".Random.seed", globalenv(), inherits = FALSE)) rm(".Random.seed", envir = globalenv()) } else assign(".Random.seed", s, globalenv())
  old <- keep_seed(); on.exit(restore(old), add = TRUE)
  set.seed(1); phi <- rnorm(30); W <- rep(0:1, 15); cl <- rep(1:10, 3)
  calls <- list(
    folds = function() dr_folds(30, 5, seed = 2), folds_cl = function() dr_folds(30, 5, cl, seed = 2),
    ate = function() dr_ate(phi), ate_cl = function() dr_ate(phi, clusters = cl, weights = rep(1, 30)),
    pseudo = function() dr_pseudo(phi, W, 0.5, phi / 2, phi / 3))
  for (nm in names(calls)) {
    rm(list = ".Random.seed", envir = globalenv())
    calls[[nm]]()
    expect_false(exists(".Random.seed", globalenv(), inherits = FALSE), info = paste("absent:", nm))
    set.seed(9); s0 <- .Random.seed; calls[[nm]]()
    expect_identical(.Random.seed, s0, info = paste("present:", nm))
  }
})

test_that("RNG2 dr_learner: absent stays absent, present identical (ols and frf)", {
  restore <- function(s) if (is.null(s)) { if (exists(".Random.seed", globalenv(), inherits = FALSE)) rm(".Random.seed", envir = globalenv()) } else assign(".Random.seed", s, globalenv())
  old <- if (exists(".Random.seed", globalenv(), inherits = FALSE)) get(".Random.seed", globalenv()) else NULL
  on.exit(restore(old), add = TRUE)
  d <- dr_sim_d7()
  runs <- list(
    ols = function() UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, e = 0.5, folds = 4L, second_stage = "crossfit",
            learners = list(nuisance = "ols", effect = "ols"), threads = 1),
    frf = function() UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, e = 0.5, folds = 4L, second_stage = "none", threads = 1,
            engine.args = list(frf = list(num.trees = 20))))
  for (nm in names(runs)) {
    rm(list = ".Random.seed", envir = globalenv()); runs[[nm]]()
    expect_false(exists(".Random.seed", globalenv(), inherits = FALSE), info = nm)
    set.seed(3); s0 <- .Random.seed; runs[[nm]](); expect_identical(.Random.seed, s0, info = nm)
  }
})
