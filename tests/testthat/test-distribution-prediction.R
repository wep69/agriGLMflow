test_that("registered Gamma and count distribution evaluations preserve rows", {
  skip_if_not_installed("gamlss.dist")
  p <- data.frame(mu = c(2, 4, 6), sigma = c(.3, .4, .5))
  ev <- agriGLMflow:::.distribution_eval
  expect_equal(ev("gamlss_GA", p, "quantile", .5), gamlss.dist::qGA(.5, p$mu, p$sigma))
  expect_equal(ev("gamlss_GA", p, "cdf", 3), gamlss.dist::pGA(3, p$mu, p$sigma))
  expect_equal(ev("gamlss_NBI", p, "cdf", 0), gamlss.dist::pNBI(0, p$mu, p$sigma))
  expect_true(all(ev("gamlss_NBI", p, "quantile", .9) %% 1 == 0))
})

test_that("GAMLSS point centiles, probabilities and GAIC use native parameters", {
  skip_if_not_installed("gamlss")
  skip_if_not_installed("gamlss.dist")
  set.seed(3032)
  d <- expand.grid(block = factor(1:6), trt = factor(letters[1:3]), rep = 1:8)
  d$y <- rgamma(nrow(d), shape = 8, scale = as.integer(d$trt)/8)
  a <- agri_gamlss(data = d, formula = y ~ trt + block, family = "gamlss_GA")
  b <- agri_gamlss(data = d, formula = y ~ trt + block, family = "gamlss_GA", sigma = ~trt)
  pp <- agri_distribution_predict(b)
  mu <- as.numeric(stats::fitted(b$engine_fit, what = "mu"))
  si <- as.numeric(stats::fitted(b$engine_fit, what = "sigma"))
  expect_equal(pp$estimate[pp$parameter == "sigma"], si)
  expect_equal(as.numeric(agri_predict(b, type = "parameter", what = "sigma")), si)
  q <- agri_distribution_predict(b, type = "quantile", probs = .5)
  expect_equal(q$estimate, gamlss.dist::qGA(.5, mu, si))
  cdf <- agri_distribution_predict(b, type = "cdf", threshold = 2)
  expect_equal(cdf$estimate, gamlss.dist::pGA(2, mu, si))
  expect_error(agri_distribution_predict(b, type = "quantile", probs = 0), "strictly")
  expect_error(agri_distribution_predict(b, newdata = data.frame(trt = "a", block = "unknown")), "Unknown level")
  expect_error(agri_distribution_predict(b, type = "cdf", threshold = 1, draws = 200), "gamlss2")
  tab <- agri_gaic(a = a, b = b)
  expect_identical(tab$model, c("a", "b"))
  expect_equal(tab$GAIC, c(stats::AIC(a$engine_fit), stats::AIC(b$engine_fit)))
  expect_null(attr(tab, "selected"))
  changed <- b; changed$data$y[1] <- changed$data$y[1] + 1
  expect_error(agri_gaic(a, changed), "identical")
  nd <- d[c(3, 1), c("block", "trt")]
  pred <- agri_distribution_predict(b, newdata = nd)
  expect_equal(pred$estimate[pred$parameter == "mu"], mu[c(3, 1)], tolerance = 1e-6)
  set.seed(11); before <- .Random.seed
  sim <- agriGLMflow:::.distribution_simulations(b, nsim = 10, seed = 32)
  expect_identical(.Random.seed, before)
  expect_equal(dim(sim), c(nrow(d), 10))
  expect_equal(sim, agriGLMflow:::.distribution_simulations(b, nsim = 10, seed = 32))
})

test_that("gamlss2 native joint draws return pointwise uncertainty for Gamma", {
  skip_if_not_installed("gamlss2")
  skip_if_not_installed("gamlss.dist")
  skip_if_not_installed("distributions3")
  set.seed(3033)
  d <- data.frame(trt = factor(rep(letters[1:3], each = 80)))
  d$y <- rgamma(nrow(d), shape = 8, scale = as.integer(d$trt)/8)
  b <- agri_gamlss(data = d, formula = y ~ trt, family = "gamlss_GA", sigma = ~trt, engine = "gamlss2")
  nd <- d[c(1, 81, 161), "trt", drop = FALSE]
  q <- agri_distribution_predict(b, nd, type = "quantile", probs = .5, draws = 200, seed = 31)
  expect_equal(nrow(q), 3)
  expect_true(all(q$lower <= q$upper))
  expect_equal(q, agri_distribution_predict(b, nd, type = "quantile", probs = .5, draws = 200, seed = 31))
  p <- agri_distribution_predict(b, nd, type = "cdf", threshold = 2, draws = 200, seed = 31)
  expect_true(all(p$lower >= 0 & p$upper <= 1 & p$lower <= p$upper))
})

test_that("CDF boundary values and all eight registered quantile paths are explicit", {
  skip_if_not_installed("gamlss.dist")
  ev <- agriGLMflow:::.distribution_eval
  grid <- list(NO = data.frame(mu = c(1, 2), sigma = c(.5, .8)),
    GA = data.frame(mu = c(1, 2), sigma = c(.5, .8)),
    LOGNO = data.frame(mu = c(0, 1), sigma = c(.5, .8)),
    NBI = data.frame(mu = c(1, 2), sigma = c(.5, .8)),
    NBII = data.frame(mu = c(1, 2), sigma = c(.5, .8)),
    BE = data.frame(mu = c(.4, .6), sigma = c(.3, .4)),
    BEINF = data.frame(mu = c(.4, .6), sigma = c(.3, .4), nu = c(.2, .3), tau = c(.2, .3)),
    BCPE = data.frame(mu = c(1, 2), sigma = c(.3, .4), nu = c(1, 1), tau = c(2, 2)))
  for (nm in names(grid)) {
    p <- grid[[nm]]
    native <- getExportedValue("gamlss.dist", paste0("q", nm))
    q <- ev(paste0("gamlss_", nm), p, "quantile", .5)
    expect_equal(q, as.numeric(do.call(native, c(list(p = rep(.5, nrow(p))), as.list(p)))))
  }
  expect_equal(ev("gamlss_GA", grid$GA, "cdf", -1), c(0, 0))
  expect_equal(ev("gamlss_BEINF", grid$BEINF, "cdf", 1), c(1, 1))
  expect_equal(ev("gamlss_BEINF", grid$BEINF, "cdf", 0), gamlss.dist::pBEINF(0, grid$BEINF$mu, grid$BEINF$sigma, grid$BEINF$nu, grid$BEINF$tau))
})
