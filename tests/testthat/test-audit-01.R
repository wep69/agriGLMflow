test_that("grouped binomial denominator is retained even with zero and one successes", {
  d <- data.frame(treatment = factor(rep(c("A", "B"), each = 4)),
                  y = c(0,1,0,1,1,0,1,1), n = rep(10L, 8))
  expect_equal(agri_response(d, "y", denominator = "n")$type, "binomial_count")
  w <- agri_workflow(d, "y", denominator = "n", treatment = "treatment",
                     design = "crd", family = "binomial", posthoc = FALSE)
  ref <- stats::glm(cbind(y, n-y) ~ treatment, data = d, family = stats::binomial())
  expect_equal(coef(w$selected_model$engine_fit), coef(ref))
  d$n[1] <- 0
  expect_error(agri_response(d, "y", denominator = "n"), "positive denominators")
})

test_that("declared random unit terms cannot be omitted by formula", {
  d <- data.frame(block = factor(rep(1:4, each = 2)), trt = factor(rep(c("A", "B"), 4)), y = 1:8)
  des <- agri_design(d, "rcbd", treatment = "trt", block = "block")
  expect_error(agri_model(d, "y", design = des, formula = y ~ trt, family = "poisson"), "experimental-unit random terms")
})

test_that("refit preserves explicit link and model settings", {
  d <- data.frame(x = 1:10, y = c(1,2,1,3,2,4,3,4,5,5))
  m <- agri_model(d, formula = y ~ x, family = "poisson", link = "identity", engine = "stats")
  r <- agri_refit(m)
  expect_equal(r$engine, m$engine)
  expect_equal(r$engine_fit$family$link, "identity")
  expect_equal(coef(r$engine_fit), coef(m$engine_fit))
})

test_that("model comparison cannot choose an ambiguous admissible model by AIC", {
  d <- data.frame(x = 1:10, y = c(1,2,1,3,2,4,3,4,5,5))
  m <- agri_model(d, formula = y ~ x, family = "poisson")
  cmp <- agri_compare_models(a = m, b = m, strategy = "AIC")
  expect_null(cmp$selected)
  expect_true(all(is.na(cmp$table$delta_AIC)))
})

test_that("DHARMa reports settings and exploratory tests", {
  skip_if_not_installed("DHARMa")
  set.seed(42)
  d <- data.frame(x = rep(0:1, each = 40), y = rpois(80, 5))
  m <- agri_model(d, formula = y ~ x, family = "poisson")
  before <- .Random.seed
  a <- agri_diagnose(m, simulate = TRUE, nsim = 50L, seed = 21)
  expect_identical(.Random.seed, before)
  expect_true(a$DHARMa_details$status %in% c("available", "review"))
  expect_true(all(c("uniformity", "dispersion", "outliers", "quantiles", "zeros") %in% a$DHARMa_details$tests$test))
  expect_equal(a$DHARMa_details$mode, "no_random_effects")
})
