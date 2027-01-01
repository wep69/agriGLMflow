test_that("cluster plans preserve entire random blocks and nested plots", {
  d <- expand.grid(block = factor(1:4), A = factor(1:2), B = factor(1:3))
  d$plot <- d$A
  d$y <- seq_len(nrow(d))
  des <- agri_design(d, "split_plot", block = "block", whole_plot_factor = "A",
                     subplot_factor = "B", whole_plot_id = "plot")
  plan <- list(unit = "block", mode = "whole_random_blocks", strata = split(seq_len(nrow(d)), d$block))
  bd <- agriGLMflow:::.bootstrap_sample(d, plan)
  expect_equal(nrow(bd), nrow(d))
  expect_equal(as.integer(table(bd$block)), rep(6L, 4))
  expect_equal(as.integer(table(bd$block, bd$A)), rep(3L, 8))
  expect_true(length(des$random_terms) == 2L)
})

test_that("grouped simulation accepts only aligned success and failure pairs", {
  d <- data.frame(y = c(2, 3), n = c(5, 7))
  m <- list(data = d, response = list(name = "y", denominator = "n"))
  z <- agriGLMflow:::.bootstrap_response(m, cbind(c(1, 4), c(4, 3)))
  expect_equal(z$n, d$n)
  expect_equal(z$y, c(1, 4))
  expect_error(agriGLMflow:::.bootstrap_response(m, c(1, 4)), "success/failure")
  expect_error(agriGLMflow:::.bootstrap_response(m, cbind(c(1, 4), c(3, 3))), "denominators")
})

test_that("parametric grouped binomial bootstrap preserves reference and seed ledger", {
  d <- data.frame(trt = factor(rep(c("A", "B"), each = 6)), n = rep(20L, 12),
                  y = c(5, 7, 8, 6, 4, 7, 11, 12, 13, 10, 9, 12))
  des <- agri_design(d, "crd", treatment = "trt")
  m <- agri_model(d, response = "y", denominator = "n", design = des, family = "binomial", engine = "stats")
  set.seed(42); before <- .Random.seed
  b <- suppressWarnings(agri_bootstrap(m, R = 8, type = "parametric", statistic = "prediction", seed = 31))
  c <- suppressWarnings(agri_bootstrap(m, R = 8, type = "parametric", statistic = "prediction", seed = 31))
  expect_identical(.Random.seed, before)
  expect_identical(b$ledger$seed, c$ledger$seed)
  expect_equal(b$matrix, c$matrix)
  expect_identical(b$reference, d)
  expect_equal(nrow(b$ledger), 8)
  expect_equal(b$successful + b$failed, 8)
  expect_gt(b$successful, 0)
  expect_equal(ncol(b$matrix), nrow(d))
})

test_that("fixed blocks cannot be resampled as exchangeable random clusters", {
  d <- expand.grid(block = factor(1:6), trt = factor(c("A", "B")))
  d$y <- c(2, 4, 6, 3, 5, 7, 5, 6, 8, 4, 9, 10)
  des <- agri_design(d, "rcbd", treatment = "trt", block = "block", block_effect = "fixed")
  m <- agri_model(d, response = "y", design = des, family = "poisson", engine = "stats")
  expect_error(agri_bootstrap(m, R = 2), "fixed blocks")
  expect_error(agri_bootstrap(m, R = 2, type = "parametric", unit = "block"), "only applicable")
  expect_error(agri_bootstrap(m, R = 0), "positive integers")
})

test_that("unblocked bootstrap retains treatment-cell sample sizes", {
  d <- data.frame(trt = factor(rep(c("A", "B"), c(4, 6))), y = c(2, 3, 4, 5, 5, 6, 7, 8, 9, 10))
  des <- agri_design(d, "crd", treatment = "trt")
  m <- agri_model(d, response = "y", design = des, family = "poisson", engine = "stats")
  plan <- suppressWarnings(agriGLMflow:::.bootstrap_plan(m, "cluster"))
  bd <- agriGLMflow:::.bootstrap_sample(d, plan)
  expect_equal(table(bd$trt), table(d$trt))
  expect_error(agri_bootstrap(m, R = 2, unit = "trt"), "arbitrary unit")
})

test_that("failed replicate retains an explicit stage and reason", {
  d <- data.frame(trt = factor(rep(c("A", "B"), each = 6)), y = c(2:7, 5:10))
  des <- agri_design(d, "crd", treatment = "trt")
  m <- agri_model(d, response = "y", design = des, family = "poisson", engine = "stats")
  plan <- agriGLMflow:::.bootstrap_plan(m, "parametric")
  bad <- agriGLMflow:::.bootstrap_one(1L, m, plan, "coef", NULL, "response",
                                      c(wrong = 0), 123L)
  expect_null(bad$value)
  expect_false(bad$status == "ok")
  expect_true(nzchar(bad$reason))
})
