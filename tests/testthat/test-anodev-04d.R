.variance04d_data <- function() {
  set.seed(4404)
  d <- expand.grid(a = factor(1:3), block = factor(1:20), rep = 1:2)
  d$y <- rpois(nrow(d), exp(2 + .2 * as.integer(d$a) + rnorm(20, sd = .6)[d$block]))
  d
}

test_that("boundary statistic and bootstrap bounds do not treat failures as nonrejections", {
  expect_equal(agriGLMflow:::.variance_lr_stat(-20, -18), 4)
  expect_error(agriGLMflow:::.variance_lr_stat(-20, -21), "below")
  z <- agriGLMflow:::.variance_boot_summary(2, c(rep(0, 94), rep(3, 3), rep(NA_real_, 3)))
  expect_equal(z$p_lower, 4/101)
  expect_equal(z$p_upper, 7/101)
  expect_equal(z$p, z$p_upper)
  expect_equal(z$failed, 3)
  expect_true(is.na(agriGLMflow:::.variance_boot_summary(2, c(rep(0, 94), rep(NA_real_, 6)))$p))
  expect_equal(agriGLMflow:::.variance_boot_summary(0, rep(0, 99))$p, 1)
})

test_that("single variance mixture matches native Poisson likelihoods", {
  skip_if_not_installed("lme4")
  d <- .variance04d_data()
  m <- agri_model(d, formula = y ~ a + (1|block), family = "poisson", engine = "lme4")
  t <- agri_variance_test(m, method = "mixture")
  D <- 2 * as.numeric(logLik(m$engine_fit) - logLik(glm(y ~ a, data = d, family = poisson())))
  expect_equal(t$statistic, D, tolerance = 1e-5)
  expect_equal(t$p.value, .5 * pchisq(D, 1, lower.tail = FALSE), tolerance = 1e-5)
  expect_equal(t$scope, "random")
  expect_true(is.na(t$percent_deviance))
  expect_equal(attr(t, "variance_test")$groups, 20)
  expect_true(any(agri_anova(m, type = "III")$status == "retained"))
})

test_that("bootstrap keeps all attempts and restores RNG state", {
  skip_if_not_installed("lme4")
  d <- .variance04d_data()
  m <- agri_model(d, formula = y ~ a + (1|block), family = "poisson", engine = "lme4")
  before <- .Random.seed
  t <- agri_variance_test(m, B = 99, seed = 4405)
  expect_identical(.Random.seed, before)
  meta <- attr(t, "variance_test")
  expect_equal(nrow(meta$replicates), 99)
  expect_equal(meta$bootstrap$successful + meta$bootstrap$failed, 99)
  expect_true(meta$bootstrap$p_upper >= meta$bootstrap$p_lower)
  if (meta$bootstrap$failed > 4.95) expect_true(is.na(t$p.value)) else expect_equal(t$p.value, meta$bootstrap$p_upper)
  expect_equal(meta$seed, 4405)
})

test_that("unsupported family, weights, and few-group mixture are blocked", {
  skip_if_not_installed("lme4")
  d <- .variance04d_data()
  m <- agri_model(d, formula = y ~ a, family = "poisson", engine = "stats")
  expect_error(agri_variance_test(m), "lme4 Poisson")
  d$z <- as.integer(d$y > median(d$y))
  m <- agri_model(d, formula = z ~ a+(1|block), family = "binomial", engine = "lme4")
  expect_error(agri_variance_test(m), "Poisson with log link")
  d <- droplevels(d[d$block %in% 1:4, ])
  m <- agri_model(d, formula = y ~ a+(1|block), family = "poisson", engine = "lme4")
  expect_error(agri_variance_test(m, method = "mixture"), "fewer than 10")
  expect_error(agri_variance_test(m, B = 5), "integer B")
})
