# Simulated data (D1-D7) and plain-R reference implementations for the dr_learner tests.
# Everything here is simulated; no real data.

dr_fixed_folds <- function(n, K = 5L, seed = 1) {
  set.seed(seed)
  sample(rep(seq_len(K), length.out = n))
}

dr_sim_d1 <- function() {
  set.seed(101); n <- 400
  X <- as.data.frame(matrix(rnorm(n * 5), n, 5)); names(X) <- paste0("X", 1:5)
  W <- rbinom(n, 1, 0.4)
  Y <- 1 + X$X1 + 0.5 * X$X2 + W * (1 + X$X3) + rnorm(n)
  list(X = X, W = W, Y = Y, e = 0.4, n = n)
}
dr_sim_d2 <- function(n = 600, seed = 102, strength = c(0.7, -0.5)) {
  set.seed(seed)
  X <- as.data.frame(matrix(rnorm(n * 5), n, 5)); names(X) <- paste0("X", 1:5)
  ex <- plogis(strength[1] * X$X1 + strength[2] * X$X2)
  W <- rbinom(n, 1, ex)
  Y <- X$X1 + 0.3 * X$X2^2 + W * (1 + 0.5 * X$X1) + rnorm(n)
  list(X = X, W = W, Y = Y, e = ex, n = n)
}
dr_sim_d3 <- function(seed = 103, G = 80) {
  set.seed(seed)
  sizes <- sample(3:8, G, replace = TRUE)
  cl <- rep(seq_len(G), sizes); n <- length(cl)
  u <- rnorm(G)[cl]; X1 <- rnorm(G)[cl]; X2 <- rnorm(n)
  W <- rbinom(G, 1, 0.5)[cl]
  Y <- u + X1 + W * (1 + X2) + rnorm(n)
  list(X = data.frame(X1 = X1, X2 = X2), W = W, Y = Y, cluster = cl, e = 0.5, n = n)
}
dr_sim_d4 <- function(variant = c("full", "numNA", "complete"), seed = 104) {
  variant <- match.arg(variant)
  set.seed(seed); n <- 500
  x1 <- rnorm(n); x2 <- rnorm(n); x3 <- as.integer(rpois(n, 3))
  b <- rbinom(n, 1, 0.5) == 1
  f3 <- factor(sample(c("a", "b", "c"), n, TRUE, prob = c(0.5, 0.3, 0.2)), levels = c("a", "b", "c"))
  o <- factor(sample(c("low", "mid", "high"), n, TRUE), levels = c("low", "mid", "high"), ordered = TRUE)
  s <- sample(c("p", "q"), n, TRUE)
  W <- rbinom(n, 1, 0.5)
  Y <- x1 + (f3 == "a") + W * (1 + (f3 == "b")) + rnorm(n)
  X <- data.frame(x1 = x1, x2 = x2, x3 = x3, b = b, f3 = f3, o = o, s = s, stringsAsFactors = FALSE)
  if (variant != "complete") {
    cols <- if (variant == "full") c("x1", "x3", "f3", "o", "s") else c("x1", "x3")
    for (cc in cols) X[[cc]][runif(n) < 0.1] <- NA
    X$x2[runif(n) < plogis(-1 + x1)] <- NA
  }
  list(X = X, W = W, Y = Y, e = 0.5, n = n, truth = 1.3)
}
dr_sim_d5 <- function(seed = 105, n = 800) {
  set.seed(seed)
  X <- as.data.frame(matrix(rnorm(n * 3), n, 3)); names(X) <- paste0("X", 1:3)
  W <- rbinom(n, 1, 0.5)
  Y <- rbinom(n, 1, plogis(-0.3 + 0.8 * X$X1 + W * (0.7 + 0.5 * X$X2)))
  list(X = X, W = W, Y = Y, e = 0.5, n = n)
}
dr_sim_d6 <- function(seed = 106, n = 1500) {
  set.seed(seed)
  X <- as.data.frame(matrix(rnorm(n * 4), n, 4)); names(X) <- paste0("X", 1:4)
  W <- rbinom(n, 1, 0.5)
  Y <- X$X2 + W * (1 + 2 * X$X1) + rnorm(n)
  list(X = X, W = W, Y = Y, e = 0.5, n = n)
}
dr_sim_d7 <- function(seed = 107, n = 40) {
  set.seed(seed)
  X <- data.frame(X1 = rnorm(n), X2 = rnorm(n))
  W <- rbinom(n, 1, 0.5)
  Y <- X$X1 + 0.5 * X$X2 + W + rnorm(n)
  list(X = X, W = W, Y = Y, e = 0.5, n = n)
}

# ---- plain-R references (test-spec section 4) ----
ref_phi <- function(Y, W, e, m0, m1) m1 - m0 + W * (Y - m1) / e - (1 - W) * (Y - m0) / (1 - e)
ref_ate <- function(phi, w = NULL, cl = NULL) {
  n <- length(phi); if (is.null(w)) w <- rep(1, n); if (is.null(cl)) cl <- seq_len(n)
  vt <- w / sum(w) * n; tau <- sum(w * phi) / sum(w); r <- phi - tau
  s <- tapply(vt * r, cl, sum); H <- length(s)
  c(estimate = tau, se = sqrt(sum(s^2) / n^2 * H / (H - 1)))
}
ref_stage1 <- function(X, Y, W, f, fitfun, w = NULL, e = NULL, efit = NULL) {
  n <- length(Y); m0 <- m1 <- eh <- numeric(n)
  for (k in sort(unique(f))) {
    te <- which(f == k); tr <- which(f != k)
    for (a in 0:1) {
      rows <- tr[W[tr] == a]; p <- fitfun(X[rows, , drop = FALSE], Y[rows], w[rows])
      if (a == 0) m0[te] <- p(X[te, , drop = FALSE]) else m1[te] <- p(X[te, , drop = FALSE])
    }
    if (is.null(e)) { p <- efit(X[tr, , drop = FALSE], W[tr], w[tr]); eh[te] <- p(X[te, , drop = FALSE]) }
  }
  list(m0 = m0, m1 = m1, e = eh)
}
fit_lm <- function(X, y, w) {
  d <- cbind(X, .y = y)
  m <- if (is.null(w)) lm(.y ~ ., d) else lm(.y ~ ., d, weights = w)
  function(nd) as.numeric(predict(m, nd))
}
fit_rpart <- function(X, y, w) {
  d <- cbind(X, .y = y)
  m <- if (is.null(w)) rpart::rpart(.y ~ ., d, control = rpart::rpart.control(xval = 0))
       else rpart::rpart(.y ~ ., d, weights = w, control = rpart::rpart.control(xval = 0))
  function(nd) as.numeric(predict(m, nd))
}
fit_glm <- function(X, y, w) {
  d <- cbind(X, .y = y)
  m <- suppressWarnings(if (is.null(w)) glm(.y ~ ., d, family = binomial)
                        else glm(.y ~ ., d, family = binomial, weights = w))
  function(nd) as.numeric(predict(m, nd, type = "response"))
}
ref_tau_crossfit <- function(V, phi, f, w = NULL, fitfun = fit_lm) {
  tau <- numeric(length(phi))
  for (k in sort(unique(f))) {
    tr <- which(f != k); te <- which(f == k)
    tau[te] <- fitfun(V[tr, , drop = FALSE], phi[tr], w[tr])(V[te, , drop = FALSE])
  }
  tau
}
ref_tau_nested <- function(X, V, Y, W, f, fitfun1, e = NULL, efit = NULL, w = NULL, fitfun2 = fit_lm,
                           bounds = c(0.01, 0.99)) {
  tau <- numeric(length(Y))
  for (k in sort(unique(f))) {
    R <- which(f != k); te <- which(f == k)
    s <- ref_stage1(X[R, , drop = FALSE], Y[R], W[R], f[R], fitfun1, w[R],
                    if (is.null(e)) NULL else rep_len(e, length(Y))[R], efit)
    ee <- if (is.null(e)) pmin(pmax(s$e, bounds[1]), bounds[2]) else rep_len(e, length(Y))[R]
    phi <- ref_phi(Y[R], W[R], ee, s$m0, s$m1)
    tau[te] <- fitfun2(V[R, , drop = FALSE], phi, w[R])(V[te, , drop = FALSE])
  }
  tau
}

# ---- utilities ----
dr_relerr <- function(a, b) max(abs(a - b) / pmax(1, abs(b)))
expect_close <- function(a, b, tol, info = NULL) {
  testthat::expect_true(is.numeric(a) && length(a) == length(b), info = info)
  testthat::expect_lte(dr_relerr(as.numeric(a), as.numeric(b)), tol)
}
collect_warnings <- function(expr) {
  w <- character()
  v <- withCallingHandlers(expr, warning = function(c) { w <<- c(w, conditionMessage(c)); invokeRestart("muffleWarning") })
  list(value = v, warnings = w)
}
skip_if_no_mlr3 <- function(extra = character()) {
  testthat::skip_if_not_installed("mlr3"); testthat::skip_if_not_installed("mlr3learners")
  for (p in extra) testthat::skip_if_not_installed(p)
  suppressMessages(loadNamespace("mlr3learners"))
  lgr::get_logger("mlr3")$set_threshold("warn")
  invisible(TRUE)
}
# fit helper: roadrunner ols engine with explicit folds
fit_ols <- function(d, ..., folds, V = NULL, second_stage = "crossfit", e = d$e, threads = 1) {
  UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, V = V, e = e, folds = folds, second_stage = second_stage,
                             learners = list(nuisance = "ols", effect = "ols"), threads = threads, ...)
}

# custom mlr3 learners (built lazily; need mlr3 + R6)
make_custom_learner <- function(type = c("regr", "classif"), id, properties = character(),
                                predict_types = NULL, train_fun = NULL) {
  type <- match.arg(type)
  base <- if (type == "regr") mlr3::LearnerRegr else mlr3::LearnerClassif
  if (is.null(predict_types)) predict_types <- if (type == "regr") "response" else c("response", "prob")
  cls <- R6::R6Class(paste0("Learner_", id), inherit = base,
    public = list(initialize = function() {
      super$initialize(id = id, param_set = paradox::ps(), predict_types = predict_types,
                       feature_types = c("numeric", "integer"), properties = properties, packages = "stats")
    }),
    private = list(
      .train = function(task) {
        if (!is.null(train_fun)) train_fun(task)
        d <- task$data(); y <- task$truth()
        if (type == "regr") list(m = mean(y)) else list(lv = task$class_names, p = mean(y == task$positive))
      },
      .predict = function(task) {
        n <- task$nrow; m <- self$model
        if (type == "regr") list(response = rep(m$m, n))
        else if ("prob" %in% self$predict_types) {
          pr <- cbind(m$p, 1 - m$p); colnames(pr) <- c(task$positive, task$negative); list(prob = pr)
        } else list(response = factor(rep(task$positive, n), levels = task$class_names))
      }))
  cls$new()
}
