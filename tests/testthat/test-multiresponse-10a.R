.multi_fixture_10a <- function() {
  data.frame(trt = factor(rep(c("A", "B"), each = 8)),
    count = c(2, 3, 5, 4, 3, 6, 7, 5, 5, 8, 7, 4, 6, 9, 6, 8),
    successes = c(3, 5, 4, 6, 5, 4, 3, 6, 7, 8, 6, 7, 8, 9, 5, 7),
    total = rep(c(10L, 12L), 8))
}

test_that("independent count and grouped binomial fits preserve rows and audit", {
  d <- .multi_fixture_10a()
  z <- agri_multiresponse(d, c("count", "successes"), treatment = "trt",
    response_args = list(count = list(family = "poisson"),
      successes = list(family = "binomial", denominator = "total")),
    workflow_args = list(posthoc = FALSE))
  expect_s3_class(z, "agri_multiresponse")
  expect_identical(names(z$results), c("count", "successes"))
  expect_identical(z$multiplicity, "within_response_only")
  expect_equal(z$ledger$n_engine, rep(nrow(d), 2))
  expect_equal(z$ledger$selected_family, c("poisson", "binomial"))
  expect_identical(z$results$successes$response$denominator, "total")
  expect_identical(z$results$count$selected_model$data, d)
  expect_equal(stats::coef(z$results$count$selected_model$engine_fit),
    stats::coef(stats::glm(count ~ trt, data = d, family = stats::poisson())))
  expect_equal(stats::coef(z$results$successes$selected_model$engine_fit),
    stats::coef(stats::glm(cbind(successes, total - successes) ~ trt,
      data = d, family = stats::binomial())))
  expect_setequal(agri_audit(z)$response, c("count", "successes"))
})

test_that("response failures do not remove other results or planned rows", {
  d <- .multi_fixture_10a(); d$missing <- d$count; d$missing[2] <- NA
  d$invalid <- d$count; d$wrong_family <- d$count
  z <- agri_multiresponse(d, c("missing", "invalid", "wrong_family", "count"), treatment = "trt",
    workflow_args = list(posthoc = FALSE, family = "poisson"),
    response_args = list(invalid = list(denominator = c("total", "unknown")),
      wrong_family = list(family = "not_a_registered_family")))
  expect_equal(nrow(z$ledger), 4)
  expect_equal(z$ledger$status[1:2], c("blocked", "blocked"))
  expect_equal(z$ledger$status[3], "failed")
  expect_null(z$results$missing)
  expect_null(z$results$invalid)
  expect_null(z$results$wrong_family)
  expect_s3_class(z$results$count, "agri_workflow")
  expect_equal(z$ledger$n_input, rep(nrow(d), 4))
})

test_that("screening only retains all response requests without fitting", {
  d <- .multi_fixture_10a()
  z <- agri_multiresponse(d, c("count", "successes"), treatment = "trt",
    response_args = list(successes = list(denominator = "total")),
    workflow_args = list(select = FALSE, fit_scan = FALSE, posthoc = FALSE))
  expect_equal(z$ledger$status, rep("screen_only", 2))
  expect_true(all(vapply(z$screening, is.data.frame, logical(1))))
  expect_true(all(vapply(z$results, function(w) is.null(w$selected_model), logical(1))))
  expect_error(agri_multiresponse(d, c("count", "count"), treatment = "trt"), "unique")
  expect_error(agri_multiresponse(d, "count", treatment = "trt", workers = 2), "workers")
  expect_error(agri_multiresponse(d, "count", treatment = "count"), "design variables")
})

test_that("common seed is restored and response seeds are deterministic", {
  d <- .multi_fixture_10a()
  set.seed(44); old <- .Random.seed
  a <- agri_multiresponse(d, c("count", "successes"), treatment = "trt",
    workflow_args = list(select = FALSE, fit_scan = FALSE), seed = 17L)
  expect_identical(.Random.seed, old)
  b <- agri_multiresponse(d, c("count", "successes"), treatment = "trt",
    workflow_args = list(select = FALSE, fit_scan = FALSE), seed = 17L)
  expect_identical(a$seeds, b$seeds)
  expect_equal(length(unique(a$seeds)), 2)
})

test_that("installed PSOCK batch preserves response order and estimates", {
  skip_on_cran()
  skip_if(Sys.getenv("AGRI_TEST_PSOCK") != "true", "Enable on installed package locally.")
  d <- .multi_fixture_10a()
  args <- list(data = d, responses = c("count", "successes"), treatment = "trt",
    response_args = list(count = list(family = "poisson"),
      successes = list(family = "binomial", denominator = "total")),
    workflow_args = list(posthoc = FALSE))
  a <- do.call(agri_multiresponse, args)
  b <- do.call(agri_multiresponse, c(args, list(workers = 2L)))
  expect_identical(a$seeds, b$seeds)
  expect_equal(a$ledger$status, b$ledger$status)
  expect_equal(lapply(a$results, function(w) stats::coef(w$selected_model$engine_fit)),
    lapply(b$results, function(w) stats::coef(w$selected_model$engine_fit)))
})

test_that("common random block structure is retained by compatible engines", {
  skip_if_not_installed("glmmTMB")
  d <- expand.grid(trt = factor(c("A", "B")), block = factor(seq_len(12)))
  d$count <- rep(c(3, 6, 9, 17, 22, 30, 4, 8, 12, 19, 27, 35), each = 2) + rep(c(0, 2), 12)
  d$other <- d$count + rep(c(1, 3, 0), length.out = nrow(d))
  z <- agri_multiresponse(d, c("count", "other"), treatment = "trt", design = "rcbd",
    design_args = list(block = "block", block_effect = "random"),
    workflow_args = list(family = "poisson", model_args = list(engine = "glmmTMB"), posthoc = FALSE))
  expect_equal(z$ledger$engine, rep("glmmTMB", 2))
  expect_true(all(vapply(z$results, function(w) identical(w$selected_model$design$random_terms,
    z$design$random_terms), logical(1))))
  expect_equal(z$ledger$n_engine, rep(nrow(d), 2))
})
