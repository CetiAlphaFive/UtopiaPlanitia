# Shared simulated data and by-hand references for the dr_post tests (curve / project / vimp / omnibus / diagnose).
# Everything is simulated; no TabPFN, no Python. Small and fast.
dp_ea <- list(frf = list(num.trees = 40))

dp_d1 <- function(n = 400, seed = 1, k = 4) {
  set.seed(seed)
  X <- as.data.frame(matrix(rnorm(n * k), n, k)); names(X) <- paste0("X", seq_len(k))
  W <- rbinom(n, 1, 0.5)
  Y <- X$X1 + 0.5 * X$X2 + W * (0.5 + X$X3) + rnorm(n)
  list(Y = Y, W = W, X = X, n = n)
}
dp_d2 <- function(n = 400, seed = 2) {
  set.seed(seed)
  X <- as.data.frame(matrix(rnorm(n * 2), n, 2)); names(X) <- c("X1", "X2")
  X$G <- factor(sample(c("a", "b", "c"), n, TRUE, prob = c(0.5, 0.3, 0.2)))
  W <- rbinom(n, 1, 0.5)
  tau <- 0.5 + 0.8 * (X$G == "b") - 0.4 * (X$G == "c") + 0.6 * sin(1.5 * X$X1)
  Y <- X$X1 + W * tau + rnorm(n)
  list(Y = Y, W = W, X = X, n = n)
}
dp_fit <- function(d, second_stage = "none", weights = NULL, clusters = NULL, folds = 5, V = d$X, e = 0.5, seed = 1995) {
  UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, V = V, e = e, weights = weights, clusters = clusters, folds = folds,
                             second_stage = second_stage, engine.args = dp_ea, threads = 1, seed = seed)
}
dp_ols <- function(Vt, yt, wt, Vv) as.numeric(predict(lm(yt ~ ., data = cbind(yt = yt, Vt), weights = wt), Vv))
# weighted-mean sandwich SE with H clusters (each row its own cluster when cl is NULL)
dp_lvl_se <- function(phi, w, cl = NULL) {
  if (is.null(cl)) cl <- seq_along(phi)
  H <- length(unique(cl)); m <- sum(w * phi) / sum(w)
  sqrt(H / (H - 1) * sum(tapply(w * (phi - m), cl, sum)^2) / sum(w)^2)
}
# by-hand HC3 (cl = NULL) or CR1 (cl given) covariance for a weighted linear regression design X
dp_robust_vcov <- function(X, e, w, cl = NULL) {
  n <- nrow(X); br <- solve(crossprod(X, X * w))
  if (is.null(cl)) {
    h <- w * rowSums((X %*% br) * X); br %*% crossprod(X * (w * e / (1 - h))) %*% br
  } else {
    S <- rowsum(X * (w * e), cl); G <- nrow(S)
    G / (G - 1) * (n - 1) / (n - ncol(X)) * br %*% crossprod(S) %*% br
  }
}
