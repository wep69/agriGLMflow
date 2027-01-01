# Phase E: uncertainty and calibration.
test_that("Webb weights have mean zero and unit variance in expectation", {
  vals <- c(-sqrt(3 / 2), -1, -sqrt(1 / 2), sqrt(1 / 2), 1, sqrt(3 / 2))
  expect_equal(mean(vals), 0)
  expect_equal(mean(vals^2), 1)
  expect_equal(mean(vals^3), 0)
  set.seed(1)
  w <- .webb_weights(6000)
  expect_true(all(w %in% vals))
  expect_lt(abs(mean(w)), 0.05)
})

test_that("wild cluster bootstrap runs for stats GLM and refuses other engines", {
  set.seed(42)
  G <- 8L
  d <- data.frame(
    block = factor(rep(seq_len(G), each = 4)),
    trt = factor(rep(c("A", "B"), G * 2)),
    y = stats::rpois(G * 4, lambda = rep(c(5, 9), G * 2)))
  m <- agri_model(d, formula = y ~ trt + block, family = "poisson", engine = "stats")
  skip_if_not(.model_admissible(m), "fixture fit inadmissible")
  b <- suppressWarnings(agri_bootstrap(m, R = 60L, type = "wild_cluster",
                                       unit = "block", seed = 7L))
  expect_identical(b$type, "wild_cluster")
  expect_identical(b$sampling, "wild_cluster")
  expect_equal(b$n_units, G)
  expect_gt(b$successful, 50L)
  iv <- agri_bootstrap_intervals(b, method = "t")
  expect_true(all(is.finite(iv$lower.CL)))
  expect_identical(attr(iv, "agri_inference")$few_blocks, FALSE)
  expect_error(agri_bootstrap(m, R = 10L, type = "cluster", weights = "webb"),
               "only applicable to wild")
  expect_error(suppressWarnings(agri_bootstrap(m, R = 10L, type = "wild_cluster",
                                               unit = "missing")),
               "highest independent cluster")
})

test_that("transformed and t intervals respect estimand domain", {
  draws <- exp(stats::rnorm(500, log(2), 0.2))
  z <- .bootstrap_interval_limits_wald(draws, 2, 0.95, "transformed", kind = "ratio")
  expect_gt(z$ci[1], 0)
  expect_identical(z$transform, "log")
  p <- stats::rbeta(500, 20, 30)
  z2 <- .bootstrap_interval_limits_wald(p, 0.4, 0.95, "transformed",
                                        kind = "reference_mean")
  expect_true(z2$ci[1] > 0 && z2$ci[2] < 1)
  expect_identical(z2$transform, "logit")
  # t with few df is wider than normal
  x <- stats::rnorm(500)
  zt <- .bootstrap_interval_limits_wald(x, 0, 0.95, "t", df = 3L)
  zn <- .bootstrap_interval_limits_wald(x, 0, 0.95, "t", df = Inf)
  expect_gt(diff(zt$ci), diff(zn$ci))
  expect_match(.bootstrap_interval_limits_wald(x[1:10], 0, 0.95, "t")$reason,
               "at least 50")
})

test_that("cluster-robust CR1/CR0 are PD and CR2 needs clubSandwich", {
  set.seed(3)
  G <- 10L
  d <- data.frame(block = factor(rep(seq_len(G), each = 6)),
                  trt = factor(rep(c("A", "B"), G * 3)),
                  y = stats::rpois(G * 6, lambda = rep(c(4, 7), G * 3)))
  m <- agri_model(d, formula = y ~ trt, family = "poisson", engine = "stats")
  skip_if_not(.model_admissible(m), "fixture fit inadmissible")
  V1 <- .cluster_robust_vcov(m, "block", "CR1")
  V0 <- .cluster_robust_vcov(m, "block", "CR0")
  expect_true(all(eigen(V1, symmetric = TRUE, only.values = TRUE)$values > 0))
  expect_equal(attr(V1, "agri_cluster_robust")$n_clusters, G)
  expect_true(all(diag(V1) >= diag(V0)))
  if (!requireNamespace("clubSandwich", quietly = TRUE)) {
    expect_error(.cluster_robust_vcov(m, "block", "CR2"), "clubSandwich")
  } else {
    V2 <- .cluster_robust_vcov(m, "block", "CR2")
    expect_true(all(eigen(V2, symmetric = TRUE, only.values = TRUE)$values > 0))
  }
  ct <- suppressWarnings(agri_contrasts(m, "trt", cluster = "block",
                                        cluster_type = "CR1"))
  expect_equal(ct$cluster_robust$n_clusters, G)
  expect_true(all(ct$table$df == G - 1L))
})

test_that("Gaussian CR0/CR1 and wild cluster match the manual sandwich (no sigma^2 inflation)", {
  # Regression test: pairing stats::vcov(fit) (dispersion included) with
  # the unscaled score inflated Gaussian SEs by phi = sigma^2 itself.
  set.seed(20270101)
  G <- 12L
  block <- factor(rep(seq_len(G), each = 6))
  trt <- factor(rep(c("A", "B"), G * 3))
  b <- stats::rnorm(G, 0, 1.5)[as.integer(block)]
  y <- 10 + ifelse(trt == "B", 2, 0) + b + stats::rnorm(G * 6, 0, 3)
  d <- data.frame(block = block, trt = trt, y = y)
  m <- agri_model(d, formula = y ~ trt, family = "gaussian", engine = "stats")
  skip_if_not(.model_admissible(m), "fixture fit inadmissible")
  fit <- m$engine_fit
  phi <- summary(fit)$dispersion
  expect_gt(phi, 4)  # fixture must keep phi far from 1 or the test is vacuous
  # Independent manual cluster sandwich for the Gaussian linear model.
  X <- stats::model.matrix(fit); e <- stats::residuals(fit)
  bread0 <- solve(crossprod(X))
  meat <- matrix(0, ncol(X), ncol(X))
  for (g in split(seq_len(nrow(X)), d$block)) {
    s <- colSums(X[g, , drop = FALSE] * e[g])
    meat <- meat + tcrossprod(s)
  }
  V_ref <- bread0 %*% meat %*% bread0
  V0 <- .cluster_robust_vcov(m, "block", "CR0")
  V1 <- .cluster_robust_vcov(m, "block", "CR1")
  expect_equal(unname(as.matrix(V0)), unname(V_ref), tolerance = 1e-8,
               ignore_attr = TRUE)
  n <- nrow(X); p <- ncol(X)
  expect_equal(unname(as.matrix(V1)),
               unname(V_ref * (G / (G - 1)) * ((n - 1) / (n - p))),
               tolerance = 1e-8, ignore_attr = TRUE)
  # Wild cluster: implied covariance bread meat bread equals CR0, and the
  # replicate spread matches it (Webb weights have unit variance).
  plan <- .wild_cluster_plan(m, "block")
  expect_equal(unname(plan$bread), unname(bread0), tolerance = 1e-8)
  V_wild <- plan$bread %*% crossprod(plan$cluster_scores) %*% plan$bread
  expect_equal(unname(V_wild), unname(V_ref), tolerance = 1e-8)
  boot <- suppressWarnings(agri_bootstrap(m, R = 2000L, type = "wild_cluster",
                                          unit = "block", seed = 7L))
  sd_trt <- stats::sd(boot$matrix[, "trtB"])
  expect_lt(abs(sd_trt / sqrt(V_ref[2, 2]) - 1), 0.15)
})

test_that("estimated-dispersion families (Gamma, quasi-Poisson) are not rescaled by phi", {
  # Same regression as the Gaussian case, phi on both sides of 1: the
  # sandwich must equal I^-1 meat I^-1 with I = X'WX and the unscaled
  # score, with no extra phi factor from stats::vcov(fit).
  set.seed(20270102)
  G <- 12L
  block <- factor(rep(seq_len(G), each = 6))
  trt <- factor(rep(c("A", "B"), G * 3))
  fixtures <- list(
    Gamma = data.frame(block = block, trt = trt,
                       y = stats::rgamma(G * 6, shape = 4,
                                         scale = rep(c(1.2, 1.8), G * 3))),
    quasipoisson = data.frame(block = block, trt = trt,
                              y = stats::rnbinom(G * 6, mu = rep(c(4, 7), G * 3),
                                                 size = 1.5)))
  for (fam in names(fixtures)) {
    d <- fixtures[[fam]]
    m <- agri_model(d, formula = y ~ trt, family = fam, engine = "stats")
    skip_if_not(.model_admissible(m), "fixture fit inadmissible")
    fit <- m$engine_fit
    phi <- summary(fit)$dispersion
    expect_true(abs(phi - 1) > 0.2,
                info = paste(fam, "fixture phi too close to 1:", phi))
    X <- stats::model.matrix(fit); mu <- as.numeric(stats::fitted(fit))
    eta <- as.numeric(stats::predict(fit, type = "link"))
    dmu <- fit$family$mu.eta(eta); var_mu <- fit$family$variance(mu)
    S <- X * ((d$y - mu) * dmu / var_mu)
    meat <- matrix(0, ncol(X), ncol(X))
    for (g in split(seq_len(nrow(X)), d$block)) {
      s <- colSums(S[g, , drop = FALSE])
      meat <- meat + tcrossprod(s)
    }
    bread0 <- solve(crossprod(X * (dmu^2 / var_mu), X))
    V_ref <- bread0 %*% meat %*% bread0
    V0 <- .cluster_robust_vcov(m, "block", "CR0")
    expect_equal(unname(as.matrix(V0)), unname(V_ref), tolerance = 1e-8,
                 ignore_attr = TRUE, info = fam)
    plan <- .wild_cluster_plan(m, "block")
    V_wild <- plan$bread %*% crossprod(plan$cluster_scores) %*% plan$bread
    expect_equal(unname(V_wild), unname(V_ref), tolerance = 1e-8, info = fam)
  }
})

test_that("KR/Satterthwaite refused outside lme4, df screened", {
  set.seed(5)
  d <- data.frame(block = factor(rep(1:6, each = 4)),
                  trt = factor(rep(c("A", "B"), 12)),
                  y = stats::rpois(24, lambda = rep(c(5, 8), 12)))
  m <- agri_model(d, formula = y ~ trt + block, family = "poisson", engine = "stats")
  skip_if_not(.model_admissible(m), "fixture fit inadmissible")
  expect_error(agri_means(m, "trt", df_method = "kenward-roger"), "lme4 fits only")
  expect_error(.check_df_admissible(data.frame(df = c(5, Inf)), "satterthwaite"),
               "infinite df")
  expect_error(.check_df_admissible(data.frame(df = c(5, 0)), "asymptotic"),
               "nonpositive")
  expect_true(.check_df_admissible(data.frame(df = c(5, Inf)), "asymptotic"))
})

test_that("calibration harness returns coverage with MC error by blocks", {
  h <- .calibration_harness(blocks = c(4L, 8L), nsim = 12L, R = 99L,
                            family = "gaussian", seed = 11L)
  expect_equal(nrow(h), 6L)
  expect_true(all(h$coverage >= 0 & h$coverage <= 1))
  expect_true(all(h$mc_se >= 0))
  expect_true(all(h$few_blocks[h$blocks == 4L]))
  expect_false(any(h$few_blocks[h$blocks == 8L]))
  expect_match(attr(h, "note"), "not a universal")
})

test_that("VGAM half-stepping alone does not block admissibility", {
  skip_if_not_installed("VGAM")
  .de <- new.env(); data(agri_composition_data, envir = .de)
  dm <- agri_composition(.de$agri_composition_data, cbind(root, stem, leaf) ~ treatment)
  expect_true(.model_admissible(dm))
  cm <- agri_means(dm, "treatment")
  expect_identical(cm$inference$estimand_component, "expected_component_share")
})
