.boot09b_fixture <- function(draws, target, status = rep("ok", nrow(draws))) {
  R <- length(status)
  rownames(draws) <- as.character(which(status == "ok"))
  structure(list(matrix = draws, target = target, successful = nrow(draws), R = R,
    ledger = data.frame(replicate = seq_len(R), status = status, reason = rep("", R)),
    statistic = "prediction", type = "parametric", sampling = "fixed_design_parametric", seed = 1,
    model = list(family = "binomial", link = "logit", engine = "stats", response = list(type = "binomial_count"))),
    class = "agri_bootstrap")
}

test_that("weighted means and nonlinear contrasts use the same fixed reference draws", {
  set.seed(31)
  mat <- cbind(a = runif(2000, .2, .4), b = runif(2000, .5, .7))
  x <- .boot09b_fixture(mat, c(a = .3, b = .6))
  W <- rbind(A = c(a = 1, b = 0), B = c(a = 0, b = 1))
  C <- rbind(B_A = c(A = -1, B = 1))
  Q <- rbind(RR = c("B", "A")); O <- rbind(OR = c("B", "A"))
  z <- agri_bootstrap_intervals(x, means = W[, c("b", "a")], contrasts = C, ratios = Q, odds_ratios = O)
  expect_equal(z$estimate, c(.3, .6, .3, 2, 3.5))
  expect_equal(z$lower.CL[3], unname(quantile(mat[,2] - mat[,1], .025, type = 6)))
  expect_equal(z$upper.CL[4], unname(quantile(mat[,2] / mat[,1], .975, type = 6)))
  expect_true(all(z$status == "pending_calibration"))
  expect_error(agri_bootstrap_intervals(x, means = W * 2), "summing to one")
  expect_error(agri_bootstrap_intervals(x, means = W, contrasts = C + 1), "sum to zero")
  expect_error(agri_bootstrap_intervals(x, method = "bca"), "parametric")
})

test_that("invalid transformed replicates stay in denominator and block intervals", {
  mat <- cbind(a = rep(c(0, .3), c(101, 899)), b = seq(.5, .7, length.out = 1000))
  x <- .boot09b_fixture(mat, c(a = .3, b = .6))
  W <- rbind(A = c(a = 1, b = 0), B = c(a = 0, b = 1))
  z <- agri_bootstrap_intervals(x, means = W, ratios = rbind(RR = c("B", "A")))
  expect_equal(z$successful, rep(899L, 3))
  expect_true(all(is.na(z$lower.CL)))
  expect_equal(sum(attr(z, "agri_bootstrap_ledger")$status == "functional"), 101)
  tabs <- agri_publication_tables(z)
  expect_equal(tabs$tables$bootstrap_intervals$data, z)
  expect_equal(nrow(tabs$tables$bootstrap_ledger$data), 1000)
})

test_that("BCa formula agrees approximately with boot.ci on a common draw set", {
  skip_if_not_installed("boot")
  set.seed(123)
  d <- rexp(40)
  b <- boot::boot(d, function(x, i) mean(x[i]), R = 5000)
  j <- vapply(seq_along(d), function(i) mean(d[-i]), numeric(1))
  q <- agriGLMflow:::.bootstrap_interval_limits(as.numeric(b$t), b$t0, .95, "bca", j)
  ref <- boot::boot.ci(b, type = "bca", L = mean(j) - j)$bca[4:5]
  # Type 6 interpolation differs from boot.ci's normal-scale interpolation.
  expect_equal(q$ci, unname(ref), tolerance = .005)
  expect_true(is.finite(q$z0)); expect_true(is.finite(q$acceleration))
  expect_true(all(is.na(agriGLMflow:::.bootstrap_interval_limits(rep(1, 2000), 1, .95, "percentile")$ci)))
  expect_true(all(is.na(agriGLMflow:::.bootstrap_interval_limits(b$t[,1], b$t0, .95, "bca", rep(1, 40))$ci)))
})

test_that("native parametric Poisson reference means and differences are identifiable", {
  d <- data.frame(trt = factor(rep(c("A", "B"), each = 8)), y = c(2:9, 5:12))
  des <- agri_design(d, "crd", treatment = "trt")
  m <- agri_model(d, response = "y", design = des, family = "poisson", engine = "stats")
  nd <- data.frame(trt = factor(c("A", "B"), levels = levels(d$trt)), row.names = c("a", "b"))
  b <- suppressWarnings(agri_bootstrap(m, R = 500, type = "parametric", statistic = "prediction", newdata = nd))
  W <- rbind(A = c(a = 1, b = 0), B = c(a = 0, b = 1))
  z <- agri_bootstrap_intervals(b, means = W, contrasts = rbind(B_A = c(A = -1, B = 1)))
  expect_equal(z$estimate, c(mean(d$y[1:8]), mean(d$y[9:16]), 3), tolerance = 1e-6)
  expect_true(all(z$status == "preliminary"))
  expect_true(all(is.finite(z$lower.CL)))
})

test_that("BCa rejects multistratum deletion rather than guessing acceleration", {
  d <- data.frame(trt = factor(rep(c("A", "B"), each = 10)), y = c(2:11, 4:13))
  des <- agri_design(d, "crd", treatment = "trt")
  m <- agri_model(d, response = "y", design = des, family = "poisson", engine = "stats")
  expect_error(agriGLMflow:::.bootstrap_jackknife(list(type = "cluster", model = m, unit = NULL), NULL), "multiple sampling strata")
})
