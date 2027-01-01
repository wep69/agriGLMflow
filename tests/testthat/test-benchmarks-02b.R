benchmark_env_02b <- function() {
  e <- new.env(parent = globalenv())
  sys.source(system.file("simulation", "12_backend_parameterization.R", package = "agriGLMflow"), envir = e)
  e
}

test_that("canonical NB and zero-inflated moments are correctly mapped", {
  e <- benchmark_env_02b()
  m <- e$backend_nb_moments(4, 2, .25)
  expect_equal(m$mean, 3)
  expect_equal(m$variance, .75*12 + .25*.75*16)
  expect_equal(m$observed_zero, .25 + .75*(2/6)^2)
  expect_equal(e$backend_nb_moments(4, 2)$variance, 12)
  expect_error(e$backend_nb_moments(4, 0))
})

test_that("beta-binomial precision and rho refer to count variance", {
  e <- benchmark_env_02b()
  x <- e$backend_bb_moments(.4, 1/(1+9), 20)
  expect_equal(x$mean_count, 8)
  expect_equal(x$variance_count, 20*.4*.6*(1+19*.1))
  expect_error(e$backend_bb_moments(.4, .1, 0))
})

test_that("benchmark comparison rejects incompatible or nonfinite estimands", {
  e <- benchmark_env_02b()
  a <- data.frame(p = c(.2,.5), v = c(1,2))
  expect_true(all(e$backend_compare(a, a)$within_tolerance))
  b <- a; b$p[1] <- .3
  expect_false(e$backend_compare(a, b)$within_tolerance[1L])
  expect_error(e$backend_compare(a, b[2:1]))
  b$p[1] <- NA_real_
  expect_error(e$backend_compare(a, b))
})

test_that("fixed-block grouped binomial and emmeans agree with native references", {
  skip_if_not_installed("emmeans")
  d <- expand.grid(treatment = factor(c("A","B","C")), block = factor(1:8))
  d$total <- 20L + as.integer(d$block)
  d$success <- c(5,9,12, 7,8,14, 6,11,13, 8,10,15, 7,9,12, 6,10,14, 5,8,13, 8,12,15)
  des <- agri_design(d, design = "rcbd", treatment = "treatment", block = "block", block_effect = "fixed")
  f <- cbind(success,total-success) ~ treatment + block
  native <- stats::glm(f, data = d, family = stats::binomial())
  m <- agri_model(d, formula = f, design = des, family = "binomial", engine = "stats")
  expect_equal(stats::coef(m$engine_fit), stats::coef(native), tolerance = 1e-9)
  expect_equal(as.numeric(agri_predict(m)), as.numeric(stats::predict(native, type = "response")), tolerance = 1e-9)
  ref <- as.data.frame(summary(emmeans::emmeans(native, ~treatment, type = "response"), infer = c(TRUE, TRUE), adjust = "none", level = .95))
  out <- agri_means(m, ~treatment, scale = "response", adjust = "none")$table
  expect_equal(as.character(out$treatment), as.character(ref$treatment))
  expect_true(all(c("prob", "SE") %in% names(out)))
  expect_true(all(c("prob", "SE") %in% names(ref)))
  expect_equal(out$prob, ref$prob, tolerance = 1e-8)
  expect_equal(out$SE, ref$SE, tolerance = 1e-8)
})

test_that("L runner preserves requested counts, RNG and status accounting", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("VGAM")
  e <- benchmark_env_02b()
  sc <- data.frame(dgp = "NB_VGAM_vs_glmmTMB", n = 100, dispersion = 1, effect = .35, zero_probability = .2)
  set.seed(515); before <- .Random.seed
  res <- e$run_backend_scenario(sc, seed = 500L, reps = 1L)
  expect_identical(.Random.seed, before)
  expect_equal(res$attempted, 1)
  expect_equal(sum(res$summary$n), 1)
  expect_equal(sum(res$summary$rate), 1)
  expect_length(res$replicates, 1)
  # Do not assert convergence for a single stochastic sample. The local full
  # battery assesses disagreement and failure rates with Monte Carlo uncertainty.
})

test_that("Poisson CRD wrapper matches native GLM on link and response scales", {
  d <- data.frame(treatment = factor(rep(c("A", "B"), each = 8)),
                  y = c(2,4,3,5,2,6,4,5,7,8,4,5,9,5,6,7))
  des <- agri_design(d, design = "crd", treatment = "treatment")
  m <- agri_model(d, design = des, formula = y ~ treatment, family = "poisson", engine = "stats")
  ref <- stats::glm(y ~ treatment, data = d, family = stats::poisson())
  expect_equal(stats::coef(m$engine_fit), stats::coef(ref), tolerance = 1e-9)
  for (type in c("link", "response"))
    expect_equal(as.numeric(agri_predict(m, type = type)), as.numeric(stats::predict(ref, type = type)), tolerance = 1e-9)
})

test_that("random block Poisson wrapper retains the native glmmTMB model", {
  skip_if_not_installed("glmmTMB")
  d <- expand.grid(treatment = factor(c("A","B","C")), block = factor(1:10))
  d$y <- c(2,3,4, 3,5,4, 6,8,7, 10,11,14, 15,18,20, 22,28,25,
           4,5,8, 8,10,12, 12,18,17, 30,40,38)
  des <- agri_design(d, design = "rcbd", treatment = "treatment", block = "block")
  f <- y ~ treatment + (1|block)
  m <- agri_model(d, design = des, formula = f, family = "poisson", engine = "glmmTMB")
  ref <- glmmTMB::glmmTMB(f, data = d, family = stats::poisson(), ziformula = ~0, dispformula = ~1)
  expect_equal(glmmTMB::fixef(m$engine_fit)$cond, glmmTMB::fixef(ref)$cond, tolerance = 1e-8)
  expect_equal(as.numeric(glmmTMB::VarCorr(m$engine_fit)$cond$block),
               as.numeric(glmmTMB::VarCorr(ref)$cond$block), tolerance = 1e-8)
  expect_equal(as.numeric(agri_predict(m, type = "marginal")),
               as.numeric(stats::predict(ref, type = "response", re.form = NA)), tolerance = 1e-8)
})

test_that("GAMLSS GA wrapper preserves native location and scale fits", {
  skip_if_not_installed("gamlss")
  skip_if_not_installed("gamlss.dist")
  d <- agri_distreg
  f <- biomass ~ dose + treatment
  sf <- ~dose
  m <- agri_model(d, formula = f, family = "gamlss_GA", engine = "gamlss",
                  engine_args = list(sigma.formula = sf))
  ref <- gamlss::gamlss(f, sigma.formula = sf, data = d, family = gamlss.dist::GA(), control = gamlss::gamlss.control(trace = FALSE))
  expect_length(m$engine_fit$mu.fv, nrow(d))
  expect_length(m$engine_fit$sigma.fv, nrow(d))
  expect_equal(m$engine_fit$mu.fv, ref$mu.fv, tolerance = 1e-8)
  expect_equal(m$engine_fit$sigma.fv, ref$sigma.fv, tolerance = 1e-8)
})
