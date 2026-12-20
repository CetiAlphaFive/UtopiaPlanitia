# Compiled helpers: dr_pseudo, dr_ate, dr_folds (scenarios A1-A13)
library(UtopiaPlanitia)

test_that("A1 dr_pseudo equals the plain-R formula (scalar and vector e)", {
  set.seed(2001); n <- 1e4
  Y <- rnorm(n, 3, 2); W <- rbinom(n, 1, 0.5); m0 <- rnorm(n); m1 <- rnorm(n)
  ev <- runif(n, 0.05, 0.95)
  expect_close(dr_pseudo(Y, W, ev, m0, m1), ref_phi(Y, W, ev, m0, m1), 1e-12)
  expect_close(dr_pseudo(Y, W, 0.3, m0, m1), ref_phi(Y, W, 0.3, m0, m1), 1e-12)
  expect_close(dr_pseudo(Y, as.logical(W), ev, m0, m1), ref_phi(Y, W, ev, m0, m1), 1e-12)
})

test_that("A2 dr_pseudo rejects invalid inputs", {
  Y <- c(1, 2, 3, 4); W <- c(0, 1, 0, 1); m <- rep(0, 4)
  for (bad in c(0, 1, -0.1, 1.2)) {
    expect_error(dr_pseudo(Y, W, bad, m, m), info = paste("scalar e =", bad))
    expect_error(dr_pseudo(Y, W, c(0.5, bad, 0.5, 0.5), m, m), info = paste("vector e =", bad))
  }
  expect_error(dr_pseudo(Y, c(0, 2, 0, 1), 0.5, m, m))
  expect_error(dr_pseudo(Y, W[-1], 0.5, m, m))
  expect_error(dr_pseudo(Y, W, 0.5, m[-1], m))
  expect_error(dr_pseudo(Y, W, 0.5, m, m[-1]))
  expect_error(dr_pseudo(Y, W, c(0.5, 0.5), m, m))
})

test_that("A3 dr_pseudo propagates NA only at the affected position", {
  set.seed(2003); n <- 50
  Y <- rnorm(n); W <- rbinom(n, 1, 0.5); m0 <- rnorm(n); m1 <- rnorm(n); e <- 0.4
  ref <- ref_phi(Y, W, e, m0, m1)
  for (which_arg in c("Y", "mu0", "mu1")) for (pos in c(1, 17, n)) {
    Y2 <- Y; a0 <- m0; a1 <- m1
    if (which_arg == "Y") Y2[pos] <- NA else if (which_arg == "mu0") a0[pos] <- NA else a1[pos] <- NA
    out <- dr_pseudo(Y2, W, e, a0, a1)
    expect_true(is.na(out[pos]), info = paste(which_arg, pos))
    expect_equal(sum(is.na(out)), 1L, info = paste(which_arg, pos))
    expect_close(out[-pos], ref[-pos], 1e-12)
  }
})

test_that("A4 dr_ate equals the reference for plain/weighted/clustered/both", {
  d <- dr_sim_d3(); n <- d$n
  set.seed(2004); w <- runif(n, 0.5, 2)
  phi <- ref_phi(d$Y, d$W, 0.5, rnorm(n), rnorm(n))
  cases <- list(plain = list(NULL, NULL), weighted = list(w, NULL), clustered = list(NULL, d$cluster),
                both = list(w, d$cluster))
  for (nm in names(cases)) {
    w_ <- cases[[nm]][[1]]; cl_ <- cases[[nm]][[2]]
    out <- dr_ate(phi, weights = w_, clusters = cl_, alpha = 0.1)
    ref <- ref_ate(phi, w_, cl_)
    expect_close(out$estimate, ref[["estimate"]], 1e-12, info = nm)
    expect_close(out$se, ref[["se"]], 1e-12, info = nm)
    expect_equal(out$n, n, info = nm)
    expect_equal(out$n_clusters, if (is.null(cl_)) n else length(unique(cl_)), info = nm)
    expect_close(unname(out$ci), out$estimate + c(-1, 1) * qnorm(0.95) * out$se, 1e-12, info = nm)
    expect_equal(out$alpha, 0.1)
    expect_identical(isTRUE(out$weighted), !is.null(w_), info = nm)
  }
})

test_that("A5 dr_ate invariances", {
  d <- dr_sim_d3(); n <- d$n
  set.seed(2005); w <- runif(n, 0.5, 2); phi <- rnorm(n, 1)
  base <- dr_ate(phi, w, d$cluster)
  same <- function(o) { expect_close(o$estimate, base$estimate, 1e-12); expect_close(o$se, base$se, 1e-12) }
  same(dr_ate(phi, w * 7.3, d$cluster))
  p <- sample(n)
  same(dr_ate(phi[p], w[p], d$cluster[p]))
  same(dr_ate(phi, w, as.character(d$cluster)))
  same(dr_ate(phi, w, factor(d$cluster)))
  same(dr_ate(phi, w, paste0("g", d$cluster)))
  same(dr_ate(phi, w, rev(unique(d$cluster))[match(d$cluster, unique(d$cluster))]))
  a <- dr_ate(phi); b <- dr_ate(phi, clusters = seq_len(n))
  expect_close(a$se, b$se, 1e-12); expect_equal(b$n_clusters, n)
})

test_that("A6 dr_ate edge cases", {
  phi <- rnorm(10)
  expect_warning(o <- dr_ate(phi, clusters = rep(1, 10)))
  expect_true(is.na(o$se))
  expect_error(dr_ate(1))
  p2 <- phi; p2[3] <- NA; expect_error(dr_ate(p2))
  expect_error(dr_ate(phi, weights = c(-1, rep(1, 9))))
  expect_error(dr_ate(phi, weights = rep(1, 9)))
  expect_error(dr_ate(phi, clusters = rep(1:2, 4)))
  expect_error(dr_ate(phi, weights = rep(0, 10)))
})

test_that("A7 dr_ate with singleton clusters equals the closed form", {
  set.seed(2007); n <- 500; phi <- rnorm(n, 2)
  closed <- sqrt(sum((phi - mean(phi))^2) / n^2 * n / (n - 1))
  expect_close(dr_ate(phi)$se, closed, 1e-12)
  expect_close(dr_ate(phi, clusters = seq_len(n))$se, closed, 1e-12)
})

test_that("A8 dr_folds sizes", {
  f <- dr_folds(1000, 5, seed = 1)
  expect_type(f, "integer"); expect_length(f, 1000)
  expect_equal(sort(unique(f)), 1:5)
  expect_lte(diff(range(tabulate(f))), 1)
  f2 <- dr_folds(1003, 7, seed = 2)
  expect_equal(sort(unique(f2)), 1:7); expect_lte(diff(range(tabulate(f2))), 1)
})

test_that("A9 dr_folds keeps clusters together and balanced", {
  d <- dr_sim_d3()
  f <- dr_folds(d$n, 5, d$cluster, seed = 1)
  expect_equal(sort(unique(f)), 1:5)
  per <- tapply(f, d$cluster, function(z) length(unique(z)))
  expect_true(all(per == 1))
  ncl <- tabulate(f[!duplicated(d$cluster)])
  expect_lte(diff(range(ncl)), 1)
  f3 <- dr_folds(d$n, 4, as.character(d$cluster), seed = 9)
  expect_true(all(tapply(f3, d$cluster, function(z) length(unique(z))) == 1))
})

test_that("A10 dr_folds determinism, seed dependence, RNG hygiene", {
  a <- dr_folds(500, 5, seed = 3); b <- dr_folds(500, 5, seed = 3); c <- dr_folds(500, 5, seed = 4)
  expect_identical(a, b); expect_false(identical(a, c))
  set.seed(1); r1 <- runif(3); set.seed(1); invisible(dr_folds(500, 5, seed = 3)); r2 <- runif(3)
  expect_identical(r1, r2)
  set.seed(77); s0 <- .Random.seed; invisible(dr_folds(500, 5, seed = 3)); expect_identical(.Random.seed, s0)
  rm(list = ".Random.seed", envir = globalenv())
  invisible(dr_folds(500, 5, seed = 3))
  expect_false(exists(".Random.seed", envir = globalenv(), inherits = FALSE))
  set.seed(1)  # restore an RNG state for subsequent tests
})

test_that("A11 dr_folds validation", {
  expect_error(dr_folds(10, 1)); expect_error(dr_folds(10, 0)); expect_error(dr_folds(10, 11))
  expect_error(dr_folds(10, 2.5)); expect_error(dr_folds(10, NA)); expect_error(dr_folds(10, c(2, 3)))
  expect_error(dr_folds(6, 4, clusters = c(1, 1, 2, 2, 3, 3)))
  expect_error(dr_folds(6, 2, clusters = c(1, 1, 2, 2)))
  expect_error(dr_folds(6, 2, clusters = c(1, 1, 2, 2, 3, NA)))
  expect_error(dr_folds(-5, 2)); expect_error(dr_folds(10, 2, seed = NA))
})

test_that("A12 scale: 1e6 rows complete", {
  skip_on_cran()
  n <- 1e6; set.seed(2012)
  t1 <- system.time(f <- dr_folds(n, 5))[["elapsed"]]
  expect_equal(sort(unique(f)), 1:5)
  phi <- rnorm(n); cl <- sample.int(1e5, n, TRUE)
  t2 <- system.time(o <- dr_ate(phi, clusters = cl))[["elapsed"]]
  expect_true(is.finite(o$se)); expect_equal(o$n_clusters, length(unique(cl)))
  Y <- rnorm(n); W <- rbinom(n, 1, 0.5); m0 <- rnorm(n); m1 <- rnorm(n); e <- runif(n, 0.05, 0.95)
  t3 <- system.time(p <- dr_pseudo(Y, W, e, m0, m1))[["elapsed"]]
  expect_length(p, n)
  message(sprintf("A12 elapsed: dr_folds %.3fs, dr_ate(1e5 clusters) %.3fs, dr_pseudo %.3fs", t1, t2, t3))
})

test_that("A13 helpers identical across OMP thread counts and in-process", {
  skip_on_cran()
  skip_if_not_installed("callr")
  # The subprocess must run the code under test: when the package is dev-loaded (devtools::test /
  # load_all) the child loads the same source tree; otherwise it uses the installed package that this
  # session itself loaded. If the dev case cannot be handled, skip rather than test another build.
  src <- NULL
  if (isNamespaceLoaded("pkgload") && pkgload::is_dev_package("UtopiaPlanitia")) {
    src <- normalizePath(find.package("UtopiaPlanitia"), mustWork = FALSE)
    if (!file.exists(file.path(src, "DESCRIPTION")) || !file.exists(file.path(src, "src")))
      skip("dev-loaded package: cannot locate the source tree for the subprocess")
  }
  job <- function(src) {
    if (!is.null(src)) pkgload::load_all(src, quiet = TRUE, export_all = FALSE)
    set.seed(5); n <- 20000
    phi <- rnorm(n); w <- runif(n, .5, 2); cl <- sample.int(300, n, TRUE)
    list(f = UtopiaPlanitia::dr_folds(n, 5, cl, seed = 3), a = UtopiaPlanitia::dr_ate(phi, w, cl),
         p = UtopiaPlanitia::dr_pseudo(phi, rbinom(n, 1, .5), 0.4, phi / 2, phi / 3))
  }
  run <- function(th) callr::r(job, args = list(src = src), env = c(callr::rcmd_safe_env(), OMP_NUM_THREADS = th))
  r1 <- run("1"); r4 <- run("4")
  expect_identical(r1, r4)
  expect_identical(r1, job(NULL))
})
