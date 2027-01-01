test_that("process override cannot falsify observed support", {
  expect_error(agri_response(data.frame(y = c(-1, 2)), "y", process = "count"), "incompatible")
  expect_error(agri_response(data.frame(y = c(0, .5)), "y", process = "proportion_open"), "incompatible")
  expect_error(agri_response(data.frame(a = c(0,.2), b = c(1,.8)), c("a", "b"), process = "composition"), "matrix support")
  expect_equal(agri_response(data.frame(y = 1:4), "y", process = "continuous")$type, "continuous")
})

test_that("explicit family and scan respect support before invoking engines", {
  d <- data.frame(y = c(0, .2, .7, 1), x = 1:4)
  expect_error(agri_model(d, formula = y ~ x, family = "beta"), "response support")
  expect_error(agri_model(d, formula = y ~ x, family = "gamlss_BEZI"), "observations at one")
  s <- agri_family_scan(d, "y", candidates = c("beta", "ordbeta"), fit = FALSE, formula = y ~ x)
  expect_equal(s$table$status, c("incompatible", "candidate"))
  d$y <- c(0L, 1L, 2L, 3L)
  expect_error(agri_model(d, formula = y ~ x, family = "truncated_poisson"), "strictly positive")
})

test_that("response metadata is rechecked and denominator cannot disappear", {
  d <- data.frame(y = c(1,2,3,2,4,3), n = 8L, x = rep(0:1, each = 3))
  r <- agri_response(d, "y", denominator = "n")
  expect_error(agri_model(d, response = r, formula = y ~ x, family = "binomial"), "denominator")
  m <- agri_model(d, formula = cbind(y, n-y) ~ x, family = "binomial")
  expect_equal(m$response$denominator, "n")
  expect_equal(coef(m$engine_fit), coef(glm(cbind(y,n-y) ~ x, data=d, family=binomial())))
  d$n[1] <- 0
  expect_error(agri_model(d, response = r, formula = cbind(y,n-y) ~ x, family = "binomial"), "positive denominators")
})

test_that("fixed blocks and current experimental data are checked", {
  d <- data.frame(block = factor(rep(1:3, each = 2)), trt = factor(rep(c("A","B"), 3)), y = 1:6)
  des <- agri_design(d, "rcbd", treatment = "trt", block = "block", block_effect = "fixed")
  expect_error(agri_model(d, "y", design = des, formula = y ~ trt, family = "poisson"), "fixed blocking")
  m <- agri_model(d, "y", design = des, family = "poisson")
  expect_true("block" %in% all.vars(m$formula))
  d$block[1] <- NA
  expect_error(agri_model(d, "y", design = des, family = "poisson"), "contains missing values")
})

test_that("unsupported adapter and arguments fail explicitly", {
  d <- data.frame(y = 1:6, x = rep(0:1, each = 3))
  expect_error(agri_model(d, formula = y ~ x, family = "nbinom2", engine = "stats"), "compatible implemented adapter")
  expect_error(agri_model(d, formula = y ~ x, family = "poisson", ziformula = ~1), "ziformula")
  expect_error(agri_model(d, formula = y ~ x, family = "poisson", family_args = list(link = "identity")), "family_args")
  expect_error(agri_model(d, formula = y ~ x, family = "poisson", engine_args = list(method = "glm.fit")), "adapter-owned")
  expect_error(agri_model(d, formula = y ~ x, family = "poisson", wrong_arg = TRUE), "Unused arguments")
  expect_error(agri_model(d, formula = y ~ x, family = "zip", ziformula = ~0), "cannot disable")
})

test_that("refitting preserves the count process and blocks stale row arguments", {
  d <- data.frame(y = c(1,2,3,2,4,3), x = rep(0:1, each = 3))
  m <- agri_model(d, formula = y ~ x, family = "poisson")
  d2 <- d; d2$y <- c(0,1,1,0,1,0)
  m2 <- agri_refit(m, data = d2)
  expect_equal(m2$response$type, "count")
  w <- agri_model(d, formula = y ~ x, family = "poisson", engine_args = list(weights = rep(1, nrow(d))))
  expect_error(agri_refit(w, data = d2), "row-dependent")
})

test_that("custom automatic fit cannot select on a different specification", {
  d <- data.frame(y = 1:6, x = factor(rep(0:1, each = 3)))
  expect_error(agri_model(d, formula = y ~ x, link = "identity"), "Specify a family explicitly")
  expect_error(agri_workflow(d, "y", treatment = "x", model_args = list(link = "identity")), "explicit family")
})

 test_that("optional null denominator and non-syntactic response names survive refits", {
  d <- data.frame(`grain count` = 1:6, x = rep(0:1, each = 3), check.names = FALSE)
  r <- agri_response(d, "grain count")
  m <- agri_model(d, response = r, formula = `grain count` ~ x, family = "poisson")
  expect_null(m$response$denominator)
  expect_equal(coef(agri_refit(m)$engine_fit), coef(m$engine_fit))
  expect_equal(agri_model(d, formula = `grain count` ~ x, family = "poisson")$response$name, "grain count")
})
