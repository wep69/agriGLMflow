.g2_data <- function() {
  set.seed(1303)
  d <- expand.grid(block = factor(1:12), trt = factor(letters[1:3]), rep = 1:3)
  d$y <- stats::rgamma(nrow(d), shape = 8, scale = exp(0.8 + 0.2 * as.integer(d$trt) + 0.02 * as.integer(d$block))/8)
  d
}

test_that("gamlss2 requires explicit opt-in and compatible family", {
  expect_identical(agriGLMflow:::.route_engine("gamlss_GA"), "gamlss")
  expect_identical(agriGLMflow:::.route_engine("gamlss_GA", requested = "gamlss2"), "gamlss2")
  expect_length(agri_families(engine = "gamlss2")$id, 8L)
  expect_true(all(agri_families(engine = "gamlss2")$engine == "gamlss"))
  expect_error(agri_model(.g2_data(), formula = y ~ trt, family = "Gamma", engine = "gamlss2"), "no compatible")
})

test_that("gamlss2 blocks lost experimental units and unsupported arguments", {
  d <- .g2_data()
  dr <- agri_design(d, design = "rcbd", treatment = "trt", block = "block")
  expect_error(agri_gamlss(design = dr, response = "y", engine = "gamlss2"), "random structure")
  df <- agri_design(d, design = "rcbd", treatment = "trt", block = "block", block_effect = "fixed")
  expect_error(agri_gamlss(design = df, formula = y ~ trt, engine = "gamlss2"), "omits declared fixed")
  expect_error(agri_gamlss(data = d, formula = y ~ trt, sigma = ~(1|block), engine = "gamlss2"), "unsupported random")
  expect_error(agri_gamlss(data = d, formula = y ~ trt, engine = "gamlss2", engine_args = list(weights = rep(1, nrow(d)))), "allow only")
})

test_that("distributional formulas use canonical order and reject unsafe terms", {
  d <- .g2_data()
  fs <- agriGLMflow:::.gamlss2_formulas(y ~ trt + block, c("mu", "sigma", "nu", "tau"), list(tau.formula = ~trt, sigma.formula = ~block), d)
  expect_identical(names(fs$formulas), c("mu", "sigma", "nu", "tau"))
  expect_identical(fs$formulas$nu[[2L]], 1)
  expect_error(agriGLMflow:::.gamlss2_formulas(y ~ trt + s(rep), c("mu", "sigma"), list(), d), "ordinary fixed")
  d$x <- d$rep
  expect_error(agriGLMflow:::.gamlss2_formulas(y ~ rep + x, c("mu", "sigma"), list(), d), "full-rank")
})

test_that("native gamlss2 fit and predictions agree on fixed-block Gamma", {
  skip_if_not_installed("gamlss2")
  skip_if_not_installed("gamlss.dist")
  d <- .g2_data()
  des <- agri_design(d, design = "rcbd", treatment = "trt", block = "block", block_effect = "fixed")
  z <- agri_gamlss(design = des, formula = y ~ trt + block, family = "gamlss_GA", sigma = ~trt, engine = "gamlss2")
  native <- gamlss2::gamlss2(y ~ trt + block | trt, data = d, family = gamlss.dist::GA(), na.action = stats::na.fail, control = gamlss2::gamlss2_control(trace = FALSE))
  expect_s3_class(z$engine_fit, "gamlss2")
  expect_identical(z$engine, "gamlss2")
  expect_identical(attr(z$engine_fit, "agri_distribution_parameters"), c("mu", "sigma"))
  for (p in c("mu", "sigma")) {
    expect_equal(as.numeric(agri_predict(z, type = "parameter", what = p)), as.numeric(stats::predict(native, parameter = p, type = "parameter")), tolerance = 1e-6)
  }
  expect_equal(as.numeric(agri_predict(z)), as.numeric(agri_predict(z, type = "parameter")), tolerance = 1e-10)
  expect_equal(as.numeric(stats::logLik(z$engine_fit)), as.numeric(stats::logLik(native)), tolerance = 1e-6)
  expect_error(agri_predict(z, type = "parameter", what = "tau"), "not active")
  expect_error(agri_predict(z, newdata = d["trt"]), "all distributional predictors")
  expect_error(agri_means(z, "trt"), "not enabled")
  dg <- agri_diagnose(z, seed = 42)
  expect_identical(dg$GAMLSS$status, "available")
  expect_length(dg$GAMLSS$randomized_quantile_residuals, nrow(d))
  expect_length(dg$dispersion$pearson_residuals, 0L)
})

test_that("Gamma fixed-block likelihood and parameters agree across GAMLSS implementations", {
  skip_if_not_installed("gamlss2")
  skip_if_not_installed("gamlss")
  skip_if_not_installed("gamlss.dist")
  d <- .g2_data()
  a <- agri_gamlss(data = d, formula = y ~ trt + block, family = "gamlss_GA", sigma = ~trt, engine = "gamlss2")
  b <- agri_gamlss(data = d, formula = y ~ trt + block, family = "gamlss_GA", sigma = ~trt)
  expect_true(isTRUE(a$convergence$ok))
  expect_true(isTRUE(b$convergence$ok))
  for (p in c("mu", "sigma")) {
    u <- as.numeric(agri_predict(a, type = "parameter", what = p))
    v <- as.numeric(stats::fitted(b$engine_fit, what = p))
    expect_true(all(abs(u-v) <= 1e-5 + 0.01 * abs(v)))
  }
  expect_lt(abs(as.numeric(stats::logLik(a$engine_fit)) - as.numeric(stats::logLik(b$engine_fit))), 0.1)
})
