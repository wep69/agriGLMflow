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
