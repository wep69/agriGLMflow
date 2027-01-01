# Phase F: brms opt-in with prior governance, GLMM separation priors,
# CRPS scoring, frontier engines refused explicitly.

test_that("frontier engines are registered and refused, never substituted", {
  en <- agri_engines()
  fr <- c("mclogit", "coxme", "drcte", "gllvm")
  expect_true(all(fr %in% en$engine))
  expect_equal(en$adapter_status[match(fr, en$engine)],
               rep("frontier_opt_in_not_implemented", 4))
  d <- data.frame(y = rpois(12, 3), x = rep(0:1, 6))
  for (e in fr)
    expect_error(agri_model(d, formula = y ~ x, family = "poisson", engine = e),
                 "frontier engine")
})

test_that("brms is explicit opt-in only and prior governance is declared", {
  gov <- agriGLMflow:::.brms_prior_governance("binomial", list())
  expect_identical(gov$source, "declared_default_weakly_informative")
  expect_true(any(gov$priors$prior == "normal(0, 2.5)" & gov$priors$class == "b"))
  gov2 <- agriGLMflow:::.brms_prior_governance("poisson",
                                               list(prior = "normal(0, 1)"))
  expect_identical(gov2$source, "user_supplied")
  expect_error(agriGLMflow:::.brms_prior_governance("poisson", list(prior = 42)),
               "prior")
  # Auto routing never resolves to brms.
  expect_false(identical(agriGLMflow:::.route_engine("binomial"), "brms"))
  # Undeclared family mapping refused before any backend call.
  expect_error(agriGLMflow:::.check_engine_contract(
    agri_family_info("compois"), "brms", y ~ x), "no compatible")
  # Priors do not travel between engines.
  expect_error(agriGLMflow:::.check_engine_contract(
    agri_family_info("binomial"), "glmmTMB", y ~ x + (1 | b),
    engine_args = list(prior = "normal(0,1)")), "not transferred")
  expect_error(agriGLMflow:::.check_engine_contract(
    agri_family_info("binomial"), "brms", y ~ x,
    engine_args = list(file = "x")), "allow only")
})

test_that("brms fit runs only when brms is installed (NOT RUN otherwise)", {
  skip_if_not_installed("brms")
  set.seed(1)
  d <- data.frame(y = rpois(40, exp(0.5 + rep(c(0, 0.8), each = 20))),
                  trt = factor(rep(c("A", "B"), each = 20)),
                  blk = factor(rep(1:5, 8)))
  m <- agri_model(d, formula = y ~ trt + (1 | blk), family = "poisson",
                  engine = "brms",
                  engine_args = list(chains = 2, iter = 1000, seed = 7))
  expect_identical(m$prior_governance$source,
                   "declared_default_weakly_informative")
  expect_true(is.na(m$model_metrics$AIC))
  pr <- agri_predict(m, type = "typical")
  expect_length(pr, 40)
  expect_error(agri_means(m, "trt"), "frequentist")
  expect_error(agri_compare_models(m, m, strategy = "AIC"), "never mixed")
})

test_that("glmmTMB separation prior is explicit and shrinks separated fits", {
  skip_if_not_installed("glmmTMB")
  set.seed(2)
  d <- data.frame(y = rep(c(0, 1), each = 30),
                  trt = factor(rep(c("A", "B"), each = 30)),
                  blk = factor(rep(1:6, 10)))
  m0 <- agri_model(d, formula = y ~ trt + (1 | blk), family = "binomial",
                   engine = "glmmTMB")
  expect_identical(m0$convergence$separation$status, "suspected")
  m1 <- agri_model(d, formula = y ~ trt + (1 | blk), family = "binomial",
                   engine = "glmmTMB",
                   engine_args = list(separation_prior = "weakly_informative"))
  cf0 <- abs(glmmTMB::fixef(m0$engine_fit)$cond["trtB"])
  cf1 <- abs(glmmTMB::fixef(m1$engine_fit)$cond["trtB"])
  expect_true(is.finite(cf1) && cf1 < cf0)
  expect_error(agri_model(d, formula = y ~ trt + (1 | blk),
                          family = "binomial", engine = "lme4",
                          engine_args = list(separation_prior = "weakly_informative")),
               "only for glmmTMB")
})

test_that("CRPS closed forms and ensemble agree with known values", {
  # Normal CRPS at y = mu: sigma * (2/sqrt(2pi) - 1/sqrt(pi))
  expect_equal(agriGLMflow:::.crps_normal(0, 0, 1),
               2 / sqrt(2 * pi) - 1 / sqrt(pi), tolerance = 1e-10)
  # Degenerate ensemble at y: CRPS 0; spread ensemble: known value.
  expect_equal(agriGLMflow:::.crps_ensemble(1, matrix(1, 1, 4)), 0)
  expect_equal(agriGLMflow:::.crps_ensemble(0, matrix(c(-1, 1), 1, 2)), 0.5)
  # Poisson CRPS is positive and smaller at the true mean.
  expect_true(agriGLMflow:::.crps_poisson(3, 3) <
              agriGLMflow:::.crps_poisson(3, 8))
  expect_true(is.na(agriGLMflow:::.crps_normal(0, 0, -1)))
})

test_that("agri_cv reports CRPS with a declared predictive note", {
  set.seed(3)
  d <- data.frame(y = rpois(60, exp(1 + rep(c(0, 0.5), each = 30))),
                  trt = factor(rep(c("A", "B"), each = 30)),
                  blk = factor(rep(1:10, 6)))
  m <- agri_model(d, formula = y ~ trt + (1 | blk), family = "poisson",
                  engine = "glmmTMB")
  cv <- agri_cv(m, v = 5, unit = "blk", seed = 1)
  expect_true("CRPS" %in% names(cv$table))
  expect_true(all(is.finite(cv$table$CRPS[cv$table$success])))
  expect_true(all(grepl("Poisson", cv$table$crps_note[cv$table$success])))
  expect_true(is.finite(cv$summary[["CRPS"]]))
})
