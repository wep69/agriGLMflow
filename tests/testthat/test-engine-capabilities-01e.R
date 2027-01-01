test_that("installed packages do not imply implemented adapters", {
  en <- agri_engines()
  expect_identical(names(en), names(agri_dependencies()))
  expect_equal(en$adapter_status[en$engine == "mgcv"], "not_implemented")
  expect_equal(en$adapter_status[en$engine == "brms"], "implemented_unvalidated")
  expect_true(en$random_effects[en$engine == "brms"])
  expect_equal(en$adapter_status[match(c("mclogit", "coxme", "drcte", "gllvm"), en$engine)],
               rep("frontier_opt_in_not_implemented", 4))
  expect_true(en$random_effects[en$engine == "glmmTMB"])
  expect_false(en$random_effects[en$engine == "VGAM"])
  expect_identical(agriGLMflow:::.route_engine("gamlss_GA", requested = "gamlss2"), "gamlss2")
})

test_that("known alternative random effect syntax does not bypass contracts", {
  d <- data.frame(y = as.numeric(1:6) + 0.1, b = factor(rep(1:3, each = 2)), x = rep(0:1, 3))
  expect_error(agri_model(d, formula = y ~ x + gamlss::random(b), family = "gamlss_GA"), "Unmapped random-effect")
  expect_error(agri_model(d, formula = y ~ x + s(b, bs = "re"), family = "gamlss_GA"), "Unmapped random-effect")
  expect_error(agri_model(d, formula = y ~ x, family = "gamlss_GA", engine_args = list(sigma.formula = ~re(b))), "unsupported random effects")
})

test_that("distributional formulas have a unique explicit specification", {
  d <- data.frame(y = as.numeric(1:6) + 0.1, x = rep(0:1, 3))
  expect_error(agri_model(d, formula = y ~ x, family = "gamlss_GA", engine_args = list(sigma.formula = y ~ x)), "one-sided")
  expect_error(agri_model(d, formula = y ~ x, family = "gamlss_GA", engine_args = list(sigma.fo = ~x)), "Use full")
  expect_error(agri_gamlss(data = d, formula = y ~ x, sigma = ~1, engine_args = list(sigma.formula = ~x)), "only once")
})

test_that("constructor schema determines active GAMLSS parameters", {
  fam <- list(parameters = list(mu = TRUE, sigma = TRUE))
  expect_identical(agriGLMflow:::.check_gamlss_parameters(fam, list(sigma.formula = ~x)), c("mu", "sigma"))
  expect_error(agriGLMflow:::.check_gamlss_parameters(fam, list(tau.formula = ~1)), "no requested parameter: tau")
  expect_error(agriGLMflow:::.gamlss_parameter_names(list()), "did not identify")
})

test_that("GAMLSS constructor schema matches the real GA and BCPE families", {
  skip_if_not_installed("gamlss.dist")
  expect_identical(agriGLMflow:::.gamlss_parameter_names(gamlss.dist::GA()), c("mu", "sigma"))
  expect_setequal(agriGLMflow:::.gamlss_parameter_names(gamlss.dist::BCPE()), c("mu", "sigma", "nu", "tau"))
})

test_that("GLMMadaptive complex structure is rejected before backend fitting", {
  info <- agri_family_info("poisson")
  expect_error(agriGLMflow:::.check_engine_contract(info, "GLMMadaptive", y ~ x + (1|b) + (1|p)), "exactly one random-effects term")
  expect_error(agriGLMflow:::.check_engine_contract(agri_family_info("zip"), "GLMMadaptive", y ~ x + (1|b), ziformula = ~(1|b)), "fixed-effects only")
})
