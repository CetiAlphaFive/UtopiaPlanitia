# Helpers for the by-name learners tests (run 2, step A). Simulated data only.

nrr_new <- function() {
  "meep_learners" %in% getNamespaceExports("roadrunner") &&
    "nuisances" %in% names(formals(roadrunner::meep))
}
skip_if_no_new_roadrunner <- function() {
  testthat::skip_if_not(nrr_new(), "needs roadrunner with the upgraded meep() (meep_learners)")
}
skip_if_new_roadrunner <- function() {
  testthat::skip_if(nrr_new(), "old-roadrunner behaviour only")
}
# Defensive environment: even if a pre-check fails to fire, nothing can be downloaded.
tabpfn_defensive_env <- function(env = parent.frame()) {
  testthat::skip_if_not_installed("tabpfn")
  withr::local_envvar(c(RETICULATE_USE_MANAGED_VENV = "no", HF_HUB_OFFLINE = "1",
                        TRANSFORMERS_OFFLINE = "1"), .local_envir = env)
}
skip_unless_tabpfn_live <- function(env = parent.frame()) {
  testthat::skip_if(!identical(tolower(Sys.getenv("UTOPIA_TEST_TABPFN")), "true"),
                    "TabPFN live tests are opt-in: set UTOPIA_TEST_TABPFN=true")
  testthat::skip_if_not_installed("tabpfn")
  py <- Sys.getenv("RETICULATE_PYTHON")
  testthat::skip_if(!nzchar(py) || !file.exists(py), "RETICULATE_PYTHON not set to an existing interpreter")
  withr::local_envvar(c(RETICULATE_USE_MANAGED_VENV = "no", HF_HUB_OFFLINE = "1",
                        TRANSFORMERS_OFFLINE = "1"), .local_envir = env)
  ok <- tryCatch({
    set.seed(1); x <- data.frame(a = rnorm(30), b = rnorm(30)); y <- x$a + rnorm(30)
    m <- tabpfn::tab_pfn(x, y); p <- predict(m, x[1:3, ]); length(p) > 0
  }, error = function(e) FALSE)
  testthat::skip_if(!isTRUE(ok), "live TabPFN probe fit failed in this environment")
}

# ---- simulated data (test-spec section 3) ----
genA <- function(seed, n = 500) { set.seed(seed)
  X <- as.data.frame(matrix(rnorm(n * 5), n, 5)); names(X) <- paste0("x", 1:5)
  e <- plogis(0.5 * X$x1); W <- rbinom(n, 1, e)
  tau <- 1 + X$x3; Y <- X$x1 + 0.5 * X$x2 + W * tau + rnorm(n)
  list(X = X, W = W, Y = Y, e = e, tau = tau, ate = mean(tau)) }
genB <- function(seed, n = 600) { set.seed(seed)
  X <- as.data.frame(matrix(rnorm(n * 5), n, 5)); names(X) <- paste0("x", 1:5)
  e <- plogis(0.5 * X$x1); W <- rbinom(n, 1, e)
  p0 <- plogis(-.3 + .6 * X$x1); p1 <- plogis(-.3 + .6 * X$x1 + .8 + .6 * X$x3)
  tau <- p1 - p0; Y <- rbinom(n, 1, ifelse(W == 1, p1, p0))
  list(X = X, W = W, Y = Y, e = e, tau = tau, ate = mean(tau)) }
genC <- function(seed, n = 600) { set.seed(seed)
  X <- as.data.frame(matrix(rnorm(n * 5), n, 5)); names(X) <- paste0("x", 1:5)
  X$f <- factor(sample(c("a", "b", "c"), n, TRUE, prob = c(.5, .3, .2)))
  e <- plogis(0.5 * X$x1); W <- rbinom(n, 1, e)
  tau <- 1 + X$x3 + 0.8 * (X$f == "b"); Y <- X$x1 + .5 * X$x2 + (X$f == "a") + W * tau + rnorm(n)
  X$x1[runif(n) < .1] <- NA; X$x2[runif(n) < .1] <- NA; X$f[runif(n) < .1] <- NA
  list(X = X, W = W, Y = Y, e = e, tau = tau, ate = mean(tau)) }

# ---- convenience ----
drl <- function(d, ..., e = NULL, V = NULL, second_stage = "none", threads = 1, seed = 1995) {
  UtopiaPlanitia::dr_learner(d$Y, d$W, d$X, V = V, e = e, second_stage = second_stage,
                             threads = threads, seed = seed, ...)
}
err_msg <- function(expr) tryCatch({ force(expr); NA_character_ }, error = function(e) conditionMessage(e))
has <- function(msg, ...) {
  stopifnot(is.character(msg), length(msg) == 1)
  all(vapply(c(...), function(p) grepl(tolower(p), tolower(msg), fixed = TRUE), logical(1)))
}
expect_has <- function(msg, ...) {
  testthat::expect_false(is.na(msg), info = "expected an error but the call returned")
  for (p in c(...)) testthat::expect_true(grepl(tolower(p), tolower(msg), fixed = TRUE),
                                          info = paste0("message lacks '", p, "': ", msg))
}
# record observed values for the audit (appended to $DRL_RECORD if set)
rec <- function(id, ...) {
  f <- Sys.getenv("DRL_RECORD"); if (!nzchar(f)) return(invisible())
  v <- list(...)
  cat(sprintf("%s\t%s\n", id, paste(names(v), vapply(v, function(x) paste(signif(x, 5), collapse = ","), ""), sep = "=", collapse = "\t")),
      file = f, append = TRUE)
}
drl_ea <- list(bart = list(n.trees = 50), boosted_trees = list(iterations = 100), frf = list(num.trees = 100))
