.bootstrap_fixture_09d <- function(family = "poisson") {
  set.seed(909)
  d <- expand.grid(A = factor(c("a-1", "a-2")), B = factor(c("b1", "b2")), C = factor(c("c1", "c2")), rep = seq_len(25))
  d$n <- 40L
  d$y <- if (family == "poisson") rpois(nrow(d), exp(1.6 + .35*(d$A == "a-2"))) else rbinom(nrow(d), d$n, plogis(-.5 + .4*(d$A == "a-2")))
  agri_model(d, response = "y", denominator = if (family == "binomial") "n" else NULL,
    design = agri_design(d, "factorial", treatment = c("A", "B", "C")), family = family, engine = "stats")
}

test_that("emmeans bootstrap repeats the analytic estimand with fixed reference", {
  skip_if_not_installed("emmeans")
  m <- .bootstrap_fixture_09d()
  a <- agri_means(m, "A", adjust = "none")
  b <- suppressWarnings(agri_means(m, "A", adjust = "none", bootstrap = 6L, bootstrap_seed = 31L))
  expect_equal(b$table$estimate, as.numeric(a$table[[b$table$estimate_column[1]]]))
  expect_identical(b$bootstrap$reference, m$data)
  expect_equal(nrow(b$bootstrap$ledger), 6L)
  expect_false("p.value" %in% names(b$table))
  expect_error(agri_means(m, c("A", "B"), bootstrap = 6L), "single treatment factor")
})

test_that("grouped binomial bootstrap preserves contrast scale and explicit adjustment", {
  skip_if_not_installed("emmeans")
  m <- .bootstrap_fixture_09d("binomial")
  a <- agri_contrasts(m, "A", adjust = "none")
  b <- suppressWarnings(agri_contrasts(m, "A", adjust = "none", bootstrap = 6L))
  expect_equal(b$table$estimate, as.numeric(a$table[[b$table$estimate_column[1]]]))
  expect_false("p.value" %in% names(b$table))
  expect_error(agri_contrasts(m, "A", bootstrap = 6L), "pointwise intervals only")
  expect_error(agri_contrasts(m, "A", adjust = "none", method = "dunnett", bootstrap = 6L), "control explicitly")
})

test_that("factorial stability repeats all planned families and does not alter original letters", {
  skip_if_not_installed("emmeans"); skip_if_not_installed("multcompView")
  m <- .bootstrap_fixture_09d()
  a <- agri_factorial_cld(m, c("A", "B", "C"), adjust = "holm", scope = "global")
  z <- suppressWarnings(agri_bootstrap_cld(m, c("A", "B", "C"), adjust = "holm", scope = "global", R = 6L, seed = 91L))
  expect_equal(z$original$.cld, a$.cld)
  expect_equal(length(z$shared_matrices), 12L)
  expect_equal(nrow(z$table), 12L)
  expect_equal(nrow(z$ledger), 6L)
  expect_equal(z$table$original_reject, attr(a, "agri_cld_pair_ledger")$p.value < .05)
  expect_true(all(z$table$rejection_min <= z$table$rejection_max))
  expect_false("p.value" %in% names(z$table))
  expect_true("cld_stability" %in% names(agri_publication_tables(z)$tables))
  expect_error(agri_bootstrap_intervals(z$bootstrap), "not continuous estimands")
})

test_that("same seed repeats stability draws and records preliminary status", {
  skip_if_not_installed("emmeans"); skip_if_not_installed("multcompView")
  m <- .bootstrap_fixture_09d("binomial")
  run <- function() suppressWarnings(agri_bootstrap_cld(m, c("A", "B", "C"), R = 4L, seed = 99L))
  a <- run(); b <- run()
  expect_identical(a$bootstrap$matrix, b$bootstrap$matrix)
  expect_true(all(a$table$status %in% c("preliminary", "blocked_failures")))
  expect_equal(a$table$rejection_max - a$table$rejection_min, rep(a$bootstrap$failed/4, nrow(a$table)))
})

test_that("PSOCK and serial factorial stability agree for identical seeds", {
  skip_on_cran(); skip_if_not_installed("emmeans"); skip_if_not_installed("multcompView")
  m <- .bootstrap_fixture_09d()
  run <- function(w) suppressWarnings(agri_bootstrap_cld(m, c("A", "B", "C"), R = 4L, seed = 75L, workers = w))
  a <- run(1L); b <- run(2L)
  expect_identical(a$bootstrap$matrix, b$bootstrap$matrix)
  expect_identical(a$ledger$status, b$ledger$status)
})
