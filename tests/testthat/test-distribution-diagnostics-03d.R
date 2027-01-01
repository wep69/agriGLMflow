test_that("analytical PIT agrees with continuous CDF and preserves RNG", {
  skip_if_not_installed("gamlss.dist")
  p <- data.frame(mu = c(2, 4, 6), sigma = c(.3, .4, .5))
  y <- c(1, 3, 5)
  set.seed(31); before <- .Random.seed
  a <- agriGLMflow:::.distribution_pit("gamlss_GA", p, y, 11L)
  expect_equal(a$pit, gamlss.dist::pGA(y, p$mu, p$sigma))
  expect_identical(.Random.seed, before)
  b <- agriGLMflow:::.distribution_pit("gamlss_NBI", p, c(0, 2, 3), 11L)
  expect_equal(b$lower[1], 0)
  expect_equal(b$lower[-1], gamlss.dist::pNBI(c(1, 2), p$mu[-1], p$sigma[-1]))
  expect_true(all(b$pit >= b$lower & b$pit <= b$upper))
  expect_identical(.Random.seed, before)
})

test_that("BEINF randomizes both boundary masses exactly", {
  skip_if_not_installed("gamlss.dist")
  p <- data.frame(mu = c(.4, .5, .6), sigma = c(.3, .4, .5), nu = c(.2, .3, .4), tau = c(.6, .5, .4))
  a <- agriGLMflow:::.distribution_pit("gamlss_BEINF", p, c(0, .5, 1), 32L)
  expect_equal(a$lower[1], 0)
  expect_equal(a$upper[1], p$nu[1]/(1 + p$nu[1] + p$tau[1]))
  expect_equal(a$lower[3], (1 + p$nu[3])/(1 + p$nu[3] + p$tau[3]))
  expect_equal(a$upper[3], 1)
  expect_equal(a$upper[2], a$lower[2])
  expect_equal(a, agriGLMflow:::.distribution_pit("gamlss_BEINF", p, c(0, .5, 1), 32L))
})

.diagnostic_data_03d <- function() {
  set.seed(3034)
  d <- data.frame(trt = factor(rep(letters[1:3], each = 80)), day = 1:240,
                  east = rep(1:20, 12), north = rep(1:12, each = 20))
  d$y <- rgamma(nrow(d), shape = 8, scale = as.integer(d$trt)/8)
  d
}

test_that("GAMLSS diagnostics retain fitted rows, joint residual data and RNG", {
  skip_if_not_installed("gamlss")
  skip_if_not_installed("gamlss.dist")
  skip_if_not_installed("DHARMa")
  d <- .diagnostic_data_03d()
  m <- agri_gamlss(data = d, formula = y ~ trt, sigma = ~trt)
  set.seed(31); before <- .Random.seed
  a <- agri_diagnose(m, simulate = TRUE, nsim = 100L, seed = 3034L, time = "day", spatial = c("east", "north"))
  expect_identical(.Random.seed, before)
  expect_identical(a$DHARMa_details$simulation_source, "fixed_parameter_external_PIT")
  expect_equal(dim(a$DHARMa$simulatedResponse), c(nrow(d), 100L))
  expect_equal(a$DHARMa$observedResponse, d$y)
  expect_equal(nrow(a$GAMLSS$worm), nrow(d))
  expect_equal(nrow(a$GAMLSS$by_parameter), nrow(d)*2L)
  expect_true(all(c("uniformity", "dispersion", "outliers", "quantiles") %in% a$DHARMa_details$tests$test))
  b <- agri_diagnose(m, simulate = TRUE, nsim = 100L, seed = 3034L)
  expect_equal(a$DHARMa$scaledResiduals, b$DHARMa$scaledResiduals)
  expect_identical(agriGLMflow:::.dharma_dependence(m, a$DHARMa, "day", "temporal", "trt", 123)$status, "unavailable")
  expect_identical(agriGLMflow:::.dharma_dependence(m, a$DHARMa, c("east", "east"), "spatial", NULL, 123)$status, "unavailable")
  expect_error(agri_diagnose(m, simulate = TRUE, nsim = 1), "nsim")
})

test_that("gamlss2 fixed Gamma external simulations and residuals are available", {
  skip_if_not_installed("gamlss2")
  skip_if_not_installed("gamlss.dist")
  skip_if_not_installed("DHARMa")
  d <- .diagnostic_data_03d()
  m <- agri_gamlss(data = d, formula = y ~ trt, sigma = ~trt, engine = "gamlss2")
  a <- agri_diagnose(m, simulate = TRUE, nsim = 100L, seed = 3034L)
  expect_equal(dim(a$DHARMa$simulatedResponse), c(nrow(d), 100L))
  expect_equal(a$GAMLSS$pit, gamlss.dist::pGA(d$y,
    agri_predict(m, type = "parameter", what = "mu"), agri_predict(m, type = "parameter", what = "sigma")))
  expect_true(all(is.finite(a$GAMLSS$randomized_quantile_residuals)))
})
